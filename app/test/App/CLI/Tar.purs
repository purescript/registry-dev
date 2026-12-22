module Test.Registry.App.CLI.Tar where

import Registry.App.Prelude

import Data.Either as Either
import Effect.Aff as Aff
import Node.FS.Aff as FS.Aff
import Node.FS.Stats as FS.Stats
import Node.Path as Path
import Registry.App.CLI.Process as Process
import Registry.App.CLI.Tar as Tar
import Registry.App.Iris.Aff as Iris
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Tmp as Tmp
import Registry.Sha256 as Sha256
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff (runBaseEffects)
import Test.Spec as Spec

spec :: Spec.Spec Unit
spec = do
  Spec.it "Successfully produces tarball from directory" do
    { bytes } <- createTarball
    bytes `Assert.shouldSatisfy` (_ > 30.0)

  Spec.it "Tarballs are identical if contents are identical" do
    tarball1 <- createTarball
    Aff.delay (Aff.Milliseconds 1010.0)
    tarball2 <- createTarball
    tarball1 `Assert.shouldEqual` tarball2

  Spec.it "reports a missing source even if gzip could compress an empty archive" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \cwd -> do
    result <- Iris.toAff $ Tar.create { cwd, folderName: "missing" }
    result `Assert.shouldSatisfy` Either.isLeft

  Spec.it "cancels subprocesses holding the command's pipes before releasing the directory" $ Aff.bracket Tmp.mkTmpDir FS.Extra.remove \cwd -> do
    -- Like tar and gzip, both descendants inherit the command's pipes. One
    -- acknowledges TERM; the other would overwrite its marker without KILL.
    let
      script =
        """
        (trap 'echo stopped > status; exit' TERM; sleep 3) &
        (trap '' TERM; sleep 3; echo finished > status) &
        wait
        """
    fiber <- Aff.forkAff $ Process.run "sh" [ "-c", script ] (Just cwd)
    Aff.delay (Aff.Milliseconds 300.0)
    Aff.killFiber (Aff.error "cancel command") fiber
    status <- FS.Aff.readTextFile UTF8 (Path.concat [ cwd, "status" ])
    status `Assert.shouldEqual` "stopped\n"
  where
  createTarball = Aff.bracket Tmp.mkTmpDir FS.Extra.remove \packageTmp -> do
    let packagePath = Path.concat [ packageTmp, "package" ]
    FS.Extra.ensureDirectory packagePath
    writeTmp packagePath "README.md" "# README\nThis is my package."
    writeTmp packagePath "purs.json" "{ \"name\": \"project\" }"
    runBaseEffects $ Tar.create { cwd: packageTmp, folderName: "package" }
    -- Before we complete the process, a quick check to verify that our tarball
    -- does indeed include the contents we expect.
    FS.Extra.remove packagePath
    runBaseEffects $ Tar.extract { cwd: packageTmp, archive: "package.tar.gz" }
    files <- FS.Aff.readdir packagePath
    if files == [ "README.md", "purs.json" ] then
      hashAndBytes (packagePath <> ".tar.gz")
    else
      unsafeCrashWith "Tar extraction failed."

  writeTmp tmp name contents =
    FS.Aff.writeTextFile UTF8 (Path.concat [ tmp, name ]) contents

  hashAndBytes path = do
    stats <- FS.Aff.stat path
    hash <- Sha256.hashFile path
    pure { hash, bytes: FS.Stats.size stats }
