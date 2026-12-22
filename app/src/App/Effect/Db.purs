module Registry.App.Effect.Db where

import Registry.App.Prelude

import Data.Array as Array
import Data.String as String
import Iris.Effect (class Has, type (&))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.API.V1 (Job)
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.SQLite (SQLite, SelectJobRequest, SelectJobsRequest)
import Registry.App.SQLite as SQLite

newtype Db = Db SQLite

execute :: forall s e a. Has Db s => (SQLite -> Effect a) -> Eff s e a
execute action = do
  Db db <- Eff.service @Db
  Eff.liftEffect (action db)

query :: forall s a. Has Db s => (SQLite -> Effect (Either String a)) -> Eff s String a
query action = execute action >>= either Eff.fail pure

selectJob :: forall s. Has (Db & Log) s => SelectJobRequest -> Eff s String (Maybe Job)
selectJob request = do
  { unreadableLogs, job } <- execute \db -> SQLite.selectJob db request
  unless (Array.null unreadableLogs) do
    Log.warn $ "Some logs were not readable: " <> String.joinWith "\n" unreadableLogs
  either Eff.fail pure job

selectJobs :: forall s e. Has (Db & Log) s => SelectJobsRequest -> Eff s e (Array Job)
selectJobs request = do
  { failed, jobs } <- execute \db -> SQLite.selectJobs db request
  unless (Array.null failed) do
    Log.warn $ "Some jobs were not readable: " <> String.joinWith "\n" failed
  pure jobs
