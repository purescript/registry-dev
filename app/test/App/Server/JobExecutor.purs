module Test.Registry.App.Server.JobExecutor (spec) where

import Registry.App.Prelude

import Data.Time.Duration (Minutes(..))
import Effect.Aff as Aff
import Effect.Exception as Exception
import Effect.Ref as Ref
import Iris.Effect (None)
import Iris.Effect.Deferred as Deferred
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Iris.Effect.Time as Time
import Node.FS.Sync as FS
import Registry.API.V1 as V1
import Registry.App.Iris.Aff as Iris
import Registry.App.Iris.Temp as Temp
import Registry.App.Server.JobExecutor as Jobs
import Test.Spec as Spec
import Test.Spec.Assertions as Assert

spec :: Spec.Spec Unit
spec = do
  Spec.it "reports both rejected jobs and defects without catching defects as typed errors" do
    let
      run :: Eff None String Unit -> Aff (Either String (Either String Unit))
      run job = Iris.toAff $ map (lmap _.message) $ Jobs.runTimedJob (Minutes 1.0) job
    failure <- run (Eff.fail "rejected")
    failure `Assert.shouldEqual` Right (Left "rejected")
    defect <- run $ Eff.catch (Eff.liftEffect (Exception.throw "defect")) (const (pure unit))
    defect `Assert.shouldEqual` Right (Left "defect")

  Spec.it "observes defects during timeout cleanup before returning" do
    let job = Eff.finally (Eff.liftEffect $ Exception.throw "cleanup failed") (Time.sleep 60_000)
    result <- Iris.toAff $ Jobs.runTimedJob (Minutes 0.001) job
    case result of
      Right (Left { code: V1.JobFailed, message: "cleanup failed" }) -> pure unit
      _ -> Assert.fail "Expected the cleanup failure instead of a timeout"

  Spec.it "waits for the interrupted job to release its work directory before returning a timeout" do
    path <- liftEffect $ Ref.new Nothing
    let
      job :: Eff None String Unit
      job = Temp.withTempDir \dir -> do
        Eff.liftEffect $ Ref.write (Just dir) path
        Time.sleep 60_000
    result <- Iris.toAff $ Jobs.runTimedJob (Minutes 0.001) job
    case result of
      Right (Left { code: V1.JobTimedOut }) -> pure unit
      _ -> Assert.fail "Expected job-timeout"
    exists <- liftEffect $ traverse FS.exists =<< Ref.read path
    exists `Assert.shouldEqual` Just false

  Spec.it "shutdown waits for cleanup and leaves the job unfinished for the next executor" do
    events <- liftEffect $ Ref.new []
    let
      record event = Eff.liftEffect $ Ref.modify_ (_ <> [ event ]) events

      shutdown :: Eff None String Unit
      shutdown = Eff.supervise do
        started <- Deferred.new
        let
          cleanup = Time.sleep 10 *> record "released"
          job = Eff.finally cleanup $ Deferred.complete started unit *> Time.sleep 60_000
        _ <- Eff.fork do
          _ <- Jobs.runTimedJob (Minutes 1.0) job
          record "finished"
        Deferred.await started
    result <- Iris.toAff shutdown
    result `Assert.shouldEqual` Right unit
    liftEffect (Ref.read events) >>= Assert.shouldEqual [ "released" ]
