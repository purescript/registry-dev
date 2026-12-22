module Registry.App.Iris.Registry where

import Registry.App.Prelude

import Iris.Effect (class Has, None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.App.Effect.Log as LegacyLog
import Registry.App.Effect.Registry as Registry
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Log (Log(..))
import Run as Run

newtype RegistryRead = RegistryRead
  { readLatestPackageSet :: Eff None String (Maybe PackageSet)
  , readAllMetadata :: Eff None String (Map PackageName Metadata)
  , readAllManifests :: Eff None String ManifestIndex
  }

readLatestPackageSet :: forall s. Has RegistryRead s => Eff s String (Maybe PackageSet)
readLatestPackageSet = Eff.call \(RegistryRead ops) -> ops.readLatestPackageSet

readAllMetadata :: forall s. Has RegistryRead s => Eff s String (Map PackageName Metadata)
readAllMetadata = Eff.call \(RegistryRead ops) -> ops.readAllMetadata

readAllManifests :: forall s. Has RegistryRead s => Eff s String ManifestIndex
readAllManifests = Eff.call \(RegistryRead ops) -> ops.readAllManifests

-- Reuse the server's checkout, debouncer and cache while the server still uses Run.
live :: forall s e. Has Log s => Registry.RegistryEnv -> Eff s e RegistryRead
live env = do
  Log write <- Eff.service @Log
  let
    read :: forall a. Registry.RegistryRead (Either String a) -> Eff None String a
    read operation = do
      result <- Registry.handleRead env operation # Run.run
        ( Run.match
            { aff: Iris.fromAff
            , effect: Eff.liftEffect
            , log: \(LegacyLog.Log level message next) -> write level message $> next
            }
        )
      either Eff.fail pure result
  pure $ RegistryRead
    { readLatestPackageSet: read (Registry.ReadLatestPackageSet identity)
    , readAllMetadata: read (Registry.ReadAllMetadata identity)
    , readAllManifests: read (Registry.ReadAllManifests identity)
    }
