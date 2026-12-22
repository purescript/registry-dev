module Test.Registry.App.Effect.Storage (spec) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment as Environment
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Promise.Aff (Promise)
import Promise.Aff as Promise
import Registry.App.Effect.Log (Log)
import Registry.App.Effect.Storage as Storage
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.Test.Assert as Assert
import Registry.Test.Utils (unsafePackageName, unsafeVersion)
import Test.Spec as Spec

type Bucket = { url :: URL, requests :: Effect (Array String), close :: Effect Unit }

foreign import startBucket :: Array Int -> Effect (Promise Bucket)

spec :: Spec.Spec Unit
spec = do
  Spec.it "skips DELETE and evicts the cache when a previous attempt removed the key" do
    check [ 404 ] [ "HEAD" ] true
  Spec.it "deletes a present key once" do
    check [ 200, 204 ] [ "HEAD", "DELETE" ] true
  Spec.it "retries a transient initial HEAD before deleting" do
    for_ [ 503, 0 ] \failure ->
      check [ failure, 200, 204 ] [ "HEAD", "HEAD", "DELETE" ] true
  Spec.it "reconciles a lost DELETE reply only on confirmed absence" do
    check [ 200, 0, 404 ] [ "HEAD", "DELETE", "HEAD" ] true
    check [ 200, 0, 200 ] [ "HEAD", "DELETE", "HEAD" ] false
  Spec.it "retries only the confirmation HEAD after a lost DELETE reply" do
    for_ [ 503, 0 ] \failure ->
      check [ 200, 0, failure, 404 ] [ "HEAD", "DELETE", "HEAD", "HEAD" ] true
  Spec.it "keeps the cache when HEAD retries are exhausted" do
    for_ [ 500, 0 ] \failure -> do
      check [ failure, failure, failure ] [ "HEAD", "HEAD", "HEAD" ] false
      check [ 200, 0, failure, failure, failure ] [ "HEAD", "DELETE", "HEAD", "HEAD", "HEAD" ] false
  Spec.it "does not retry denied HEAD requests or mistake them for absence" do
    for_ [ 401, 403 ] \failure -> do
      check [ failure ] [ "HEAD" ] false
      check [ 200, 0, failure ] [ "HEAD", "DELETE", "HEAD" ] false
  where
  check statuses methods success = Aff.bracket Tmp.mkTmpDir FS.Extra.remove \cache ->
    Aff.bracket (Promise.toAffE (startBucket statuses)) (liftEffect <<< _.close) \bucket -> do
      let cached = "prelude-6.0.1"
      FS.Aff.writeTextFile UTF8 (Path.concat [ cache, cached ]) "cached tarball"
      result <- Iris.toAff do
        storage <- Eff.provide (Environment.singleton (mempty :: Log)) $ Storage.live
          { s3: { key: "test", secret: "test" }, cache, s3ApiUrl: bucket.url, s3BucketUrl: bucket.url }
        Eff.provide (Environment.singleton storage) $ Storage.delete (unsafePackageName "prelude") (unsafeVersion "6.0.1")
      requests <- liftEffect bucket.requests
      requests `Assert.shouldEqual` map (_ <> " /purescript-registry/prelude/6.0.1.tar.gz") methods
      isRight result `Assert.shouldEqual` success
      FS.Aff.readdir cache >>= Assert.shouldEqual (if success then [] else [ cached ])
