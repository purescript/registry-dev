module Registry.App.CLI.PursVersions where

import Registry.App.Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.String as String
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.ChildProcess.Types (Exit(..))
import Node.Library.Execa as Execa
import Registry.App.CLI.Process as Process
import Registry.App.Iris.Aff as Iris
import Registry.Version as Version

-- | Returns a sorted array of PureScript compilers supported by the Registry
pursVersions :: forall s. Eff s String (NonEmptyArray Version)
pursVersions = do
  result <- Iris.fromAff $ Process.run $ Execa.execa "purs-versions" [] identity
  case result.exit of
    Normally 0 -> pure unit
    _ -> Eff.fail $ result.stdout <> result.stderr
  let { fail, success } = partitionEithers $ map Version.parse (String.split (String.Pattern " ") result.stdout)

  when (Array.length fail > 0) do
    Eff.fail (String.joinWith ", " fail)

  case NEA.fromArray success of
    Nothing -> Eff.fail "No purs versions"
    Just arr -> pure $ NEA.sort arr
