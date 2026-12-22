module Test.Registry.App.Effect.GitHub (spec) where

import Registry.App.Prelude

import Effect.Aff as Aff
import Iris.Effect.Eff as Eff
import Iris.Effect.Environment as Environment
import Promise.Aff (Promise)
import Promise.Aff as Promise
import Registry.App.Effect.GitHub as GitHub
import Registry.App.Iris.Aff as Iris
import Registry.App.Legacy.Types (RawVersion(..))
import Registry.Foreign.FSExtra as FS.Extra
import Registry.Foreign.Octokit as Octokit
import Registry.Foreign.Tmp as Tmp
import Registry.Test.Assert as Assert
import Registry.Test.Assert.Eff as Test.Eff
import Test.Spec as Spec

foreign import startGitHub :: Effect (Promise { url :: URL, requests :: Effect (Array String), close :: Effect Unit })

spec :: Spec.Spec Unit
spec = do
  Spec.it "retries only the failed page and decodes a single ref from the response body" do
    Aff.bracket Tmp.mkTmpDir FS.Extra.remove \cache ->
      Aff.bracket (Promise.toAffE startGitHub) (liftEffect <<< _.close) \server -> do
        let address = { owner: "test", repo: "library" }
        octokit <- Octokit.newOctokit (Octokit.GitHubToken "test") server.url
        ref <- GitHub.newCacheRef
        github <- Test.Eff.runBaseEffects $ GitHub.live { ref, cache, octokit, githubApiUrl: server.url }
        result <- Iris.toAff $ Eff.provide (Environment.singleton github) do
          tags <- GitHub.listTags address
          sha <- GitHub.getRefCommit address (RawVersion "tags/v1")
          pure { tags: map _.name tags, sha }
        Assert.shouldEqualRight { tags: [ "v2", "v1" ], sha: "abc" } (lmap Octokit.printGitHubError result)
        requests <- liftEffect server.requests
        requests `Assert.shouldEqual`
          [ "/repos/test/library/tags?per_page=100"
          , "/repos/test/library/tags?per_page=100&page=2"
          , "/repos/test/library/tags?per_page=100&page=2"
          , "/repos/test/library/git/ref/tags/v1"
          ]
