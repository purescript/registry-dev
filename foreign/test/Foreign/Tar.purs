module Test.Registry.Foreign.Tar (spec) where

import Prelude

import Data.Maybe (Maybe(..), fromMaybe)
import Node.ChildProcess.Types (Exit(..))
import Node.Encoding (Encoding(..))
import Node.FS.Aff as FS.Aff
import Node.Library.Execa as Execa
import Node.Path as Path
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tar as Tar
import Registry.Foreign.Tmp as Tmp
import Registry.Test.Assert as Assert
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.describe "getToplevelDir" do
    Spec.it "Finds the top-level directory of a gzipped tarball" do
      tmp <- Tmp.mkTmpDir
      let srcDir = Path.concat [ tmp, "package-1.0.0", "src" ]
      FS.Extra.ensureDirectory srcDir
      FS.Aff.writeTextFile UTF8 (Path.concat [ srcDir, "Main.purs" ]) "module Main where\n"
      result <- _.getResult =<< Execa.execa "tar" [ "-czf", "package.tar.gz", "package-1.0.0" ] (_ { cwd = Just tmp })
      case result.exit of
        Normally 0 -> pure unit
        _ -> Assert.fail $ fromMaybe result.message result.originalMessage
      toplevel <- Tar.getToplevelDir (Path.concat [ tmp, "package.tar.gz" ])
      toplevel `Assert.shouldEqual` Just "package-1.0.0/"
