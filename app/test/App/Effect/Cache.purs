module Test.Registry.App.Effect.Cache (spec) where

import Registry.App.Prelude

import Data.Codec.JSON as CJ
import Effect.Aff as Aff
import Node.FS.Aff as FS.Aff
import Node.Path as Path
import Registry.App.Effect.Cache (class CacheKey, class FsEncodable, Cache)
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
  Spec.it "promotes disk hits and writes and deletes through both layers" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      front <- Cache.memory
      let
        disk = Cache.fs dir
        cache = Cache.layered front disk
        key = Count "foo/bar @1"
        path = Path.concat [ dir, "foo_bar__%241" ]
      FS.Aff.writeTextFile UTF8 path "17"
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual (Just 17)
      runBaseEffects (Cache.delete disk key)
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual (Just 17)
      runBaseEffects (Cache.put cache key 23)
      runBaseEffects (Cache.get disk key) >>= Assert.shouldEqual (Just 23)
      runBaseEffects (Cache.get front key) >>= Assert.shouldEqual (Just 23)
      runBaseEffects (Cache.delete cache key)
      runBaseEffects (Cache.get cache key) >>= Assert.shouldEqual Nothing
      FS.Aff.readdir dir >>= Assert.shouldEqual []

  Spec.it "evicts invalid JSON and values of the wrong type without losing other entries" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \dir -> do
      let disk = Cache.fs dir :: Cache Count Int
      runBaseEffects (Cache.put disk (Count "good") 42)
      for_ [ "{", "\"42\"" ] \contents -> do
        FS.Aff.writeTextFile UTF8 (Path.concat [ dir, "bad" ]) contents
        runBaseEffects (Cache.get disk (Count "bad")) >>= Assert.shouldEqual Nothing
        FS.Aff.readdir dir >>= Assert.shouldEqual [ "good" ]
      runBaseEffects (Cache.get disk (Count "good")) >>= Assert.shouldEqual (Just 42)
