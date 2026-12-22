module Registry.App.Effect.Db
  ( Db
  , finishJob
  , insertMatrixJob
  , insertPackageSetJob
  , insertPublishJob
  , insertTransferJob
  , insertUnpublishJob
  , live
  , resetIncompleteJobs
  , selectJob
  , selectJobs
  , selectNextMatrixJob
  , selectNextPackageSetJob
  , selectNextPublishJob
  , selectNextTransferJob
  , selectNextUnpublishJob
  , selectPackageSetJobByPayload
  , selectTransferJob
  , selectUnpublishJob
  , shouldResumePublish
  , startJob
  ) where

import Registry.App.Prelude

import Data.Array as Array
import Data.DateTime (DateTime)
import Data.String as String
import Iris.Effect (class Has, type (&))
import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Registry.API.V1 (Job, JobError, JobId, PublishJobDisposition)
import Registry.API.V1 as V1
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Log as Log
import Registry.App.SQLite (InsertMatrixJob, InsertPackageSetJob, InsertPublishJob, InsertPublishJobResult, InsertTransferJob, InsertUnpublishJob, MatrixJobDetails, PackageSetJobDetails, PublishJobDetails, SQLite, SelectJobRequest, SelectJobsRequest, StartJob, TransferJobDetails, UnpublishJobDetails)
import Registry.App.SQLite as SQLite
import Registry.Operation (PackageSetOperation)

newtype Db = Db SQLite

live :: SQLite -> Db
live = Db

execute :: forall s e a. Has Db s => (SQLite -> Effect a) -> Eff s e a
execute action = do
  Db db <- Eff.service @Db
  Eff.liftEffect (action db)

query :: forall s a. Has Db s => (SQLite -> Effect (Either String a)) -> Eff s String a
query action = execute action >>= either Eff.fail pure

insertPublishJob :: forall s e. Has Db s => InsertPublishJob -> Eff s e InsertPublishJobResult
insertPublishJob job = execute (SQLite.insertPublishJob _ job)

insertUnpublishJob :: forall s e. Has Db s => InsertUnpublishJob -> Eff s e JobId
insertUnpublishJob job = execute (SQLite.insertUnpublishJob _ job)

insertTransferJob :: forall s e. Has Db s => InsertTransferJob -> Eff s e JobId
insertTransferJob job = execute (SQLite.insertTransferJob _ job)

insertMatrixJob :: forall s e. Has Db s => InsertMatrixJob -> Eff s e JobId
insertMatrixJob job = execute (SQLite.insertMatrixJob _ job)

insertPackageSetJob :: forall s e. Has Db s => InsertPackageSetJob -> Eff s e JobId
insertPackageSetJob job = execute (SQLite.insertPackageSetJob _ job)

startJob :: forall s e. Has Db s => StartJob -> Eff s e Unit
startJob job = execute (SQLite.startJob _ job)

-- Keep the failure log and terminal status in one synchronous action so the
-- executor cannot be cancelled between the two writes.
finishJob :: forall s e. Has Db s => JobId -> DateTime -> Either JobError (Maybe PublishJobDisposition) -> Eff s e Unit
finishJob jobId finishedAt result = execute \db -> case result of
  Left error -> do
    SQLite.insertLogLine db { level: V1.Error, message: error.message, jobId, timestamp: finishedAt }
    SQLite.finishJob db { jobId, finishedAt, success: false, disposition: Nothing, error: Just error }
  Right disposition ->
    SQLite.finishJob db { jobId, finishedAt, success: true, disposition, error: Nothing }

resetIncompleteJobs :: forall s e. Has Db s => Eff s e (Array JobId)
resetIncompleteJobs = execute SQLite.resetIncompleteJobs

shouldResumePublish :: forall s e. Has Db s => JobId -> Eff s e Boolean
shouldResumePublish jobId = execute (SQLite.shouldResumePublish _ jobId)

selectNextPublishJob :: forall s. Has Db s => Eff s String (Maybe PublishJobDetails)
selectNextPublishJob = query SQLite.selectNextPublishJob

selectNextUnpublishJob :: forall s. Has Db s => Eff s String (Maybe UnpublishJobDetails)
selectNextUnpublishJob = query SQLite.selectNextUnpublishJob

selectNextTransferJob :: forall s. Has Db s => Eff s String (Maybe TransferJobDetails)
selectNextTransferJob = query SQLite.selectNextTransferJob

selectNextMatrixJob :: forall s. Has Db s => Eff s String (Maybe MatrixJobDetails)
selectNextMatrixJob = query SQLite.selectNextMatrixJob

selectNextPackageSetJob :: forall s. Has Db s => Eff s String (Maybe PackageSetJobDetails)
selectNextPackageSetJob = query SQLite.selectNextPackageSetJob

selectUnpublishJob :: forall s. Has Db s => PackageName -> Version -> Eff s String (Maybe UnpublishJobDetails)
selectUnpublishJob name version = query (SQLite.selectUnpublishJob _ name version)

selectTransferJob :: forall s. Has Db s => PackageName -> Eff s String (Maybe TransferJobDetails)
selectTransferJob name = query (SQLite.selectTransferJob _ name)

selectPackageSetJobByPayload :: forall s. Has Db s => PackageSetOperation -> Eff s String (Maybe PackageSetJobDetails)
selectPackageSetJobByPayload payload = query (SQLite.selectPackageSetJobByPayload _ payload)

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
