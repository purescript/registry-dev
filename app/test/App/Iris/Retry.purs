module Test.Registry.App.Iris.Retry (spec) where

import Registry.App.Prelude

import Data.Time.Duration (Milliseconds(..))
import Effect.Aff as Aff
import Effect.Exception as Exception
import Effect.Ref as Ref
import Iris.Effect (None)
import Iris.Effect.Deferred as Deferred
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Retry as Retry
import Registry.Test.Assert as Assert
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.it "limits every attempt and joins cleanup before restarting" do
    events <- liftEffect $ Ref.new []
    let
      record event = Eff.liftEffect $ Ref.modify_ (_ <> [ event ]) events

      attempt :: Eff None String Unit
      attempt = Eff.finally (Time.sleep 5 *> record "released") do
        record "started"
        Time.sleep 60_000
    result <- Iris.toAff $ Time.timeout 5_000 $ Eff.attempt $ Retry.run (Milliseconds 25.0) (\_ _ -> true) attempt
    Assert.shouldEqualRight (Just (Left Retry.TimedOut)) result
    liftEffect (Ref.read events) >>= Assert.shouldEqual
      [ "started", "released", "started", "released", "started", "released", "started", "released" ]

  Spec.it "does not retry after interrupted checkout cleanup fails" do
    count <- liftEffect $ Ref.new 0
    let
      attempt :: Eff None String Unit
      attempt = Eff.finally (Eff.liftEffect $ Exception.throw "dirty checkout") do
        Eff.liftEffect $ Ref.modify_ (_ + 1) count
        Time.sleep 60_000
    result <- Aff.attempt $ Iris.toAff $ Retry.run (Milliseconds 25.0) (\_ _ -> true) attempt
    lmap Exception.message result `Assert.shouldEqual` Left "dirty checkout"
    liftEffect (Ref.read count) >>= Assert.shouldEqual 1

  Spec.it "retries transient errors and preserves the first permanent error" do
    count <- liftEffect $ Ref.new 0
    let
      retryable _ (Retry.Rejected 503) = true
      retryable _ _ = false

      attempt :: Eff None Int Unit
      attempt = do
        n <- Eff.liftEffect $ Ref.modify (_ + 1) count
        Eff.fail (if n == 1 then 503 else 404)
    result <- Iris.toAff $ Retry.run (Milliseconds 500.0) retryable attempt
    result `Assert.shouldEqual` Left (Retry.Rejected 404)
    liftEffect (Ref.read count) >>= Assert.shouldEqual 2

  Spec.it "does not catch defects or parent cancellation as a timeout" do
    count <- liftEffect $ Ref.new 0
    let
      run :: Eff None String Unit -> Eff None (Retry.Failure String) Unit
      run action = Retry.run (Milliseconds 10_000.0) (\_ _ -> true) do
        Eff.liftEffect $ Ref.modify_ (_ + 1) count
        action
    defect <- Aff.attempt $ Iris.toAff $ run $ Eff.liftEffect $ Exception.throw "defect"
    lmap Exception.message defect `Assert.shouldEqual` Left "defect"
    result <- Iris.toAff $ Eff.supervise do
      ready <- Deferred.new
      child <- Eff.fork $ run (void (Deferred.complete ready unit) *> Time.sleep 60_000)
      Deferred.await ready
      Eff.kill child
    Assert.shouldEqualRight unit result
    liftEffect (Ref.read count) >>= Assert.shouldEqual 2
