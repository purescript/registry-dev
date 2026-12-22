module Registry.App.CLI.Tar
  ( create
  , extract
  ) where

import Registry.App.Prelude

import Iris.Effect.Eff (Eff)
import Iris.Effect.Eff as Eff
import Node.ChildProcess.Types (Exit(..))
import Node.Library.Execa as Execa
import Registry.App.CLI.Process as Process
import Registry.App.Iris.Aff as Iris

type ExtractArgs = { cwd :: String, archive :: FilePath }

extract :: forall s. ExtractArgs -> Eff s String Unit
extract { cwd, archive } = tar cwd [ "-xzf", archive ]

type CreateArgs = { cwd :: String, folderName :: String }

-- Keep package hashes reproducible: https://reproducible-builds.org/docs/archives/
create :: forall s. CreateArgs -> Eff s String Unit
create { cwd, folderName } = tar cwd
  [ "--sort=name"
  , "--mtime=@0"
  , "--owner=0"
  , "--group=0"
  , "--numeric-owner"
  , "--pax-option=exthdr.name=%d/PaxHeaders/%f,delete=atime,delete=ctime"
  , "-czf"
  , folderName <> ".tar.gz"
  , "--"
  , folderName
  ]

tar :: forall s. FilePath -> Array String -> Eff s String Unit
tar cwd args = do
  result <- Iris.fromAff $ Process.run $ Execa.execa "tar" args (_ { cwd = Just cwd })
  case result.exit of
    Normally 0 -> pure unit
    _ -> Eff.fail $ "tar failed: " <> result.stderr
