module Test.Registry.App.Iris.Aff (spec) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Effect.Aff.AVar as AVar
import Iris.Effect (None)
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.App.Iris.Aff as Iris
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = do
  Spec.it "keeps typed failures separate from Aff exceptions" do
    let run = Iris.toAff :: Eff None String Unit -> Aff (Either String Unit)
    failure <- run (Eff.fail "unavailable")
    failure `shouldEqual` Left "unavailable"
    defect <- Aff.attempt $ run $ Iris.fromAff $ Aff.throwError (Aff.error "unexpected")
    lmap Aff.message defect `shouldEqual` Left "unexpected"

  Spec.it "waits for Aff cleanup when the caller cancels an Iris program" do
    started <- AVar.empty
    cleaned <- AVar.empty
    let
      cleanup = Aff.delay (Aff.Milliseconds 10.0) *> AVar.put unit cleaned
      blocked = AVar.put unit started *> Aff.never

      program :: Eff None String Unit
      program = Iris.fromAff (Aff.finally cleanup blocked)
    fiber <- Aff.forkAff (Iris.toAff program)
    AVar.take started
    Aff.killFiber (Aff.error "stop") fiber
    result <- AVar.tryTake cleaned
    result `shouldEqual` Just unit
