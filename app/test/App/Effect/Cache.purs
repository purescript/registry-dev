module Test.Registry.App.Effect.Cache (spec) where

import Registry.App.Prelude

import Data.Codec.JSON as CJ
import Effect.Aff as Aff
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.Effect.Cache (class CacheKey, class FsEncodable)
import Registry.App.Effect.Cache as Cache
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff (runBaseEffects)
import Test.Spec as Spec

newtype Count = Count String

instance CacheKey Count Int where
  keyId (Count name) = name

instance FsEncodable Count Int where
  encoding _ = Cache.json CJ.int

spec :: Spec.Spec Unit
spec = do
  Spec.it "updates and invalidates independently typed entries in one family" do
    let
      count = Proxy @"count"
      name = Proxy @"name"
    cache <- Cache.family { count: Nothing :: Maybe Int, name: Nothing :: Maybe String }
    runBaseEffects (Cache.put cache name "prelude")
    liftEffect $ Cache.alter cache count (map (_ + 1))
    runBaseEffects (Cache.get cache count) >>= Assert.shouldEqual Nothing
    runBaseEffects (Cache.put cache count 7)
    liftEffect $ Cache.alter cache count (map (_ + 1))
    runBaseEffects (Cache.get cache name) >>= Assert.shouldEqual (Just "prelude")
    runBaseEffects (Cache.delete cache name)
    runBaseEffects (Cache.get cache name) >>= Assert.shouldEqual Nothing
    runBaseEffects (Cache.get cache count) >>= Assert.shouldEqual (Just 8)

  Spec.it "promotes disk hits and writes and deletes through both layers" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      front <- Cache.memory :: Aff (Cache.Cache Count Int)
      disk <- runBaseEffects $ Cache.fs @Count dir
      let
        cache = Cache.layered front disk
        key = Count "foo/bar @1"
      runBaseEffects (Cache.put disk key 17)
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual (Just 17)
      runBaseEffects (Cache.delete disk key)
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual (Just 17)
      runBaseEffects (Cache.put cache key 23)
      runBaseEffects (Cache.get disk key) >>= Assert.shouldEqual (Just 23)
      runBaseEffects (Cache.get front key) >>= Assert.shouldEqual (Just 23)
      runBaseEffects (Cache.delete cache key)
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual Nothing
      FS.Aff.readdir dir >>= Assert.shouldEqual []

  Spec.it "keeps dynamic names separate from legacy entries and tarballs" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      disk <- runBaseEffects $ Cache.fs @Count dir
      let keys = [ "a/b", "a_b", "a b", "a__b", "a@b", "a$b", "..", "", "effect-4.0.0" ]
      forWithIndex_ keys \i key -> runBaseEffects (Cache.put disk (Count key) i)
      forWithIndex_ keys \i key -> runBaseEffects (Cache.get disk (Count key)) >>= Assert.shouldEqual (Just i)
      FS.Aff.readTextFile UTF8 (Path.concat [ dir, "effect-4.0.0" ]) >>= Assert.shouldEqual "8\n"

  Spec.it "evicts invalid JSON and values of the wrong type without losing other entries" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      disk <- runBaseEffects $ Cache.fs @Count dir
      runBaseEffects (Cache.put disk (Count "good") 42)
      for_ [ "{", "\"42\"" ] \contents -> do
        FS.Aff.writeTextFile UTF8 (Path.concat [ dir, "bad" ]) contents
        runBaseEffects (Cache.get disk (Count "bad")) >>= Assert.shouldEqual Nothing
        FS.Aff.readdir dir >>= Assert.shouldEqual [ "good" ]
      runBaseEffects (Cache.get disk (Count "good")) >>= Assert.shouldEqual (Just 42)
