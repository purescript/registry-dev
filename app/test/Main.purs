module Test.Registry.Main (main) where

import Registry.App.Prelude

import Data.Time.Duration (Milliseconds(..))
import Test.Registry.App.API as Test.API
import Test.Registry.App.Auth as Test.Auth
import Test.Registry.App.CLI.Licensee as Test.CLI.Licensee
import Test.Registry.App.CLI.Purs as Test.CLI.Purs
import Test.Registry.App.CLI.PursVersions as Test.CLI.PursVersions
import Test.Registry.App.CLI.Tar as Test.CLI.Tar
import Test.Registry.App.Effect.Cache as Test.Effect.Cache
import Test.Registry.App.Effect.GitHub as Test.Effect.GitHub
import Test.Registry.App.Effect.PackageSets as Test.Effect.PackageSets
import Test.Registry.App.Effect.Registry as Test.Effect.Registry
import Test.Registry.App.Effect.Storage as Test.Effect.Storage
import Test.Registry.App.GitHubIssue as Test.GitHubIssue
import Test.Registry.App.Iris.Aff as Test.Iris.Aff
import Test.Registry.App.Iris.Retry as Test.Iris.Retry
import Test.Registry.App.Legacy.LenientRange as Test.Legacy.LenientRange
import Test.Registry.App.Legacy.LenientVersion as Test.Legacy.LenientVersion
import Test.Registry.App.Legacy.Manifest as Test.Legacy.Manifest
import Test.Registry.App.Legacy.PackageSet as Test.Legacy.PackageSet
import Test.Registry.App.Manifest.SpagoYaml as Test.Manifest.SpagoYaml
import Test.Registry.App.SQLite as Test.SQLite
import Test.Registry.App.Server.JobExecutor as Test.Server.JobExecutor
import Test.Registry.App.Server.MatrixBuilder as Test.Server.MatrixBuilder
import Test.Registry.App.Server.Router as Test.Server.Router
import Test.Spec as Spec
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess')
import Test.Spec.Runner.Node.Config as Cfg

main :: Effect Unit
main = runSpecAndExitProcess' config [ consoleReporter ] do
  Spec.describe "Registry.App.API" do
    Test.API.spec

  Spec.describe "Registry.App.Auth" do
    Test.Auth.spec

  Spec.describe "Registry.App.CLI" do
    Spec.describe "Licensee" Test.CLI.Licensee.spec
    Spec.describe "Tar" Test.CLI.Tar.spec
    Spec.describe "Purs" Test.CLI.Purs.spec
    Spec.describe "PursVersions" Test.CLI.PursVersions.spec

  Spec.describe "Registry.App.Effect" do
    Spec.describe "Cache" Test.Effect.Cache.spec
    Spec.describe "GitHub" Test.Effect.GitHub.spec
    Test.Effect.PackageSets.spec
    Spec.describe "Registry" Test.Effect.Registry.spec
    Spec.describe "Storage" Test.Effect.Storage.spec

  Spec.describe "Registry.App.GitHubIssue" do
    Test.GitHubIssue.spec

  Spec.describe "Registry.App.Iris.Aff" Test.Iris.Aff.spec
  Spec.describe "Registry.App.Iris.Retry" Test.Iris.Retry.spec

  Spec.describe "Registry.App.Legacy" do
    Spec.describe "Lenient Version" Test.Legacy.LenientVersion.spec
    Spec.describe "Lenient Range" Test.Legacy.LenientRange.spec
    Spec.describe "Legacy Manifest" Test.Legacy.Manifest.spec
    Spec.describe "Legacy PackageSet" Test.Legacy.PackageSet.spec

  Spec.describe "Registry.App.Manifest" do
    Spec.describe "SpagoYaml" Test.Manifest.SpagoYaml.spec

  Spec.describe "Registry.App.Server" do
    Spec.describe "JobExecutor" Test.Server.JobExecutor.spec
    Spec.describe "MatrixBuilder" Test.Server.MatrixBuilder.spec
    Spec.describe "Router" Test.Server.Router.spec

  Spec.describe "Registry.App.SQLite" Test.SQLite.spec
  where
  config =
    { defaultConfig: Cfg.defaultConfig { timeout = Just $ Milliseconds 300_000.0 }
    , parseCLIOptions: false
    }
