# Contributing to the PureScript Registry

Welcome to the PureScript Registry development repository! This file helps you get up to speed contributing to the registry.

## Getting Started

You can get all the tools you need to work on this repository via Nix by entering the Nix shell:

```sh
nix develop
```

If you have direnv with nix-direnv configured for your shell, run `direnv allow` to activate the environment automatically when entering this repository.

Install the locked JavaScript dependencies inside the Nix shell, then build and test:

```sh
# Install JavaScript dependencies
npm ci --omit=optional --no-audit --no-fund

# Build the source
iris build

# Run the tests
iris test
```

Repeat the npm install step when the dependencies or Node version change.

[Iris](https://github.com/purefunctor/purescript-iris) compiles the Registry itself. It calls Spago to fetch dependencies from `spago.lock`. The Registry still uses `purs` to compile packages submitted for publication and check compiler compatibility. The Nix shell supplies both compilers and the tools the tests need.

## Repository Structure

The registry is a significant PureScript application split into several runnable modules.

- `app` is the main application and contains the registry server and the GitHub-based API. App code goes here.
- `foreign` contains library code for FFI bindings to JavaScript libraries. Any FFI you write should go here.
- `lib` contains library code meant for other PureScript packages (such as Spago) to reuse. Core registry types and functions go here, and we are careful not to introduce breaking changes unless absolutely necessary.
- `scripts` contains runnable modules written on top of the app for performing registry tasks like uploading and transferring packages.

There are two additional PureScript directories focused on testing only:

- `app-e2e` contains tests that exercise the server API, which requires that a server and associated wiremock services are running
- `test-utils` contains utility code intended only for tests

There is one additional directory for the web dashboard:

- `dashboard` contains the static HTML/CSS/JS dashboard for monitoring registry jobs. It is deployed independently to GitHub Pages and requires no build step.

There are three more directories containing code for the registry.

- `db` contains schemas and migrations for the sqlite3 database used by the server.
- `nix` contains Nix code for building and deploying the registry server to Digital Ocean.
- `types` contains Dhall specifications for the core registry types

Finally, the `flake.nix` file orchestrates builds for the whole repository.

## Running the Registry Server Locally

The registry server requires a `.env` file and an initialized database. To run the server for development:

```sh
# 1. Ensure database is initialized (only needed once)
dbmate up

# 2. Run the server (from the nix shell)
iris run -p registry-app
```

The server will load environment variables from the `.env` file in the project root and run on port 8080 by default.

### Healthchecks Reporting

Set `HEALTHCHECKS_URL` to a Healthchecks success ping URL to enable operational reports. After a one-minute startup allowance, the server sends a POST every five minutes, including a short diagnostic body. This expects a simple schedule with five-minute internals and ten minutes of grace.

## Quick Start: Running Integration Tests

There are two kinds of tests we use to verify the registry server. The first is a smoke test which runs in a Nix VM and is used to verify deployment only. The second is a lightweight combination of the server with wiremock instances to mock external services. Here's how to run them:

### Smoke Test

You can run the smoke test with the following -- Linux-only.

```sh
nix build .#checks.x86_64-linux.smoke -L
```

### Integration Test

You can run the integration tests with the following on Linux:

```sh
nix build .#checks.x86_64-linux.integration -L
```

On macOS or for iterative development, you can instead start the test environment and run the tests separately.

```sh
# Terminal 1: Start the test environment (wiremock mocks + registry server)
nix run .#test-env

# Terminal 2: Run E2E tests once server is ready
spago-test-e2e
```

The test environment:
- Starts wiremock services mocking GitHub, S3, Pursuit, etc.
- Starts the registry server with a temporary SQLite database
- Uses fixture data from `app/fixtures/`
- State is stored in `/tmp/registry-test-env` and cleaned up on each `nix run .#test-env`

Press `Ctrl+C` in Terminal 1 to stop all services.

All arguments after `--` are passed directly to process-compose:

```sh
# Use interactive TUI instead of log streaming
nix run .#test-env -- --tui

# Run detached (background mode)
nix run .#test-env -- --detached

# When detached, manage with process-compose:
process-compose attach           # Attach TUI
process-compose down             # Stop all services
```

To examine state after a test run (e.g., for debugging), stop the test-env but don't restart it. The state remains in `/tmp/registry-test-env`:
- `db/registry.sqlite3` — SQLite database
- `scratch/registry/` — Local registry clone with metadata
- `scratch/registry-index/` — Local manifest index clone
- `repo-fixtures/` — Git fixture repositories

## Available Nix Commands

You can also run the packaged registry server:

```sh
nix run .#server
```

You can also run any of the modules listed in the [scripts](./scripts/) directory by converting the camel-case file name to kebab-case, such as:

```sh
# To run `PackageTransferrer.purs`
nix run .#package-transferrer

# To run `DailyImporter.purs`
nix run .#daily-importer
```

### Required Environment Variables

The [.env.example](./.env.example) file lists out a number of environment variables that you can set. Scripts that require environment variables will fail at startup if the required env var is not found, so you can add only the ones you need to your .env file.

## Upgrading the PureScript Compiler for Published Packages

When a new compiler release is added to `purescript-overlay`, the registry needs a small set of changes:

```sh
# Update the Nix input that provides purs and the compiler binaries
nix flake update purescript-overlay

# Confirm the dev shell now exposes the expected compiler version
nix develop --command purs --version
```

Update the expected compiler list in [`app/test/App/CLI/PursVersions.purs`](./app/test/App/CLI/PursVersions.purs), then verify with `nix flake check`.

The `iris` flake input pins the workspace compiler separately. [Our Nix build](./nix/iris.nix) patches Iris so `-p` compiles tests only for the selected package. When updating Iris, check whether `iris build -p registry-dashboard` and `iris test -p registry-app` work without the patch.

Deploying the updated server is normally enough to start the registry-wide compiler matrix rollout. On server startup, the job executor checks whether the newest compiler known to `purs-versions` is missing from the latest `prelude` metadata; if so, it enqueues matrix jobs for packages without dependencies, and those jobs cascade through the rest of the registry.

In practice this means:

- Push the compiler upgrade to `master` and let the normal deploy workflow roll it out, or deploy manually with `colmena apply`.
- After deploy, watch `journalctl -u server.service` or the jobs API if you want to confirm the new compiler matrix has started.

## Testing

The usual PureScript testing workflow applies in the registry — from within a Nix shell, you can execute all tests:

```sh
iris test
```

There are also a number of checks run by the Nix flake for non-PureScript code, such as verifying Dhall types. Run them:

```sh
nix flake check -L
```

### Solver Benchmarks

Run the local Minibench workloads with:

```sh
iris run -p registry-scripts --main Registry.Scripts.BenchSolver -- --samples 40 > before.json
```

Use `--baseline before.json` to check identical resolutions and diagnostics, and `--case NAME` to filter workloads.
Optional `--snapshot PATH` adds registry cases; its JSON contains `manifests` (manifest array), `metadata` (package-name map), and `compilers` (nonempty version array).
Reports contain mean, standard deviation, minimum, and maximum in nanoseconds; input preparation and validation are untimed.
Compare repeated before/after runs on the same machine and snapshot, without concurrent builds; these measure dependency solving, not compilation or scheduling.

#### Compare Iris JavaScript and native code generation

On Linux, run the same `Registry.Solver.solve` workloads on Node and in a native executable.
This command selects the experimental Iris compiler for both builds without changing `flake.lock`:

```sh
nix develop --override-input iris github:purefunctor/purescript-iris/2435981d05483eecd86135db4d4f4376f0fdc5f6 \
  --command nix shell --inputs-from . nixpkgs#clang nixpkgs#lld \
  -c node scripts/bench-backends.mjs "$HOME/.cache/spago-nodejs/registry-index"
```

Omit the index path to run only the six synthetic cases. With an index, the driver also solves the
dependencies of the latest `aff`, `halogen`, `spec` and `tidy` releases. It reads the index once and
passes the same names, versions and ranges to both executables. Each checks its plans against the
dependency ranges. The driver compares the full plans and error messages across all runs.

Times are medians of 120 solves per target (three processes, each with ten warmups and 40 timed
solves). The timer excludes input parsing, validation and process startup. This measures the solver
alone. The HTTP server still requires Node, including the JavaScript runtime for `iris-effect`.

### Testing Guidelines

The PureScript code in the registry is well-tested, ranging from tests for individual functions to full end-to-end tests for the registry server running in a NixOS machine configured the same way as the deployed machine. The smaller and more pure the test, the easier it is to write and maintain; most code is tested via unit tests written with `spec`, and only the core pipelines are run in the integration test.

Each PureScript workspace has a `test` directory containing tests written with `spec`. For example, see the [`lib`](./lib/test/), [`foreign`](./foreign/test/), or [`app`](./app/test/) test directories. If you write a new function in e.g. the `foreign` workspace, then write tests in the `foreign/test` directory.

In general we prefer that tests are self-contained in PureScript. For example, if you need to decode some JSON data, prefer to write that data in a PureScript string and decode the string rather than read a JSON file from disk. If a function must read from disk, prefer to generate test data and write it to a `tmp` directory rather than commit test files to the repository.

If you need to store test data in the repository, use the `fixtures` directory. See the [`lib` fixtures](./lib/fixtures/) or the [`app` fixtures](./app/fixtures/). Keep them outside `test` so `iris test` doesn't compile PureScript files in the fixtures.

### Mock Tests

The registry uses [Iris services](./app/src/App/Effect) to separate package operations from their dependencies. For example, `publish` requires `Has PublishServices s`. The [server](./app/src/App/Server/Env.purs) builds those services with `Assembly.do`. It chooses the logger first so that a download through `Storage` records its progress against the right job.

Tests supply the same services with `Eff.provide`. See [`runPublishMock`](./app/test/Test/Assert/Eff.purs) for an example that keeps the registry and tarballs across retries. To simulate a partial upload, the test storage service writes the tarball and then calls `Eff.fail`. The retry must verify the stored tarball before it can finish publishing.

Use the [tarballs](./app/fixtures/registry-storage/), [package sources](./app/fixtures/github-packages/), and [manifest index](./app/fixtures/registry-index) in `app/fixtures` instead of calling external services. For smaller tests, start with `emptyRegistryRead` or `emptyStorage` and override only the methods you expect the test to call.

### Notes on Mocking External Services

The registry relies heavily on external services like git forges (via `git`), as well as the Pursuit, GitHub, S3, and other APIs. We mock these services so we can test the server locally without modifying any sensitive data. Below is our approach.

#### Intercepting Git

Git can use a local file path instead of a remote URL, such that `git clone my-path new-repo` clones to `new-repo` and sets as its origin `my-path`. You can even make changes and push to the upstream if the upstream has been configured with `receive.denyCurrentBranch` set to `ignore`, though this wrecks the upstream's working index. For the sake of tests this doesn't matter.

To support the integration test we supply a wrapped version of `git` that replaces URLs of the form `https://...<domain>/...` with `file://...<path>/...`, where `<path>` is a temporary directory set up with fake repositories built from the fixtures at runtime. For example, this path for the registry-index repository might be `file:///tmp/repo-fixtures/purescript/registry-index`. In this way we can replace various possible Git servers the registry may contact with local fixtures instead.

The wrapped git needs to know where the fixture data lives on the integration test virtual machine, and so we thread a `REPO_FIXTURES_DIR` environment variable through the systemd service for the server to the wrapper script. Packages will be cloned from that directory instead of from GitHub.

#### Intercepting HTTPS

Likewise, we can replace HTTP requests with [wiremock](https://wiremock.org). This tool allows us to return fixture results to HTTP requests. Each API we access has its own wiremock service set up with fixture data. The wiremock configuration (ports, mappings, and fixture files) is centralized in [`nix/test/config.nix`](./nix/test/config.nix). Environment variables are defined in [`nix/lib/env.nix`](./nix/lib/env.nix). Instead of sending requests to e.g. the GitHub API at https://api.github.com we send them to the local Wiremock server. To do that, we configure our integration test with the base URLs for each API we hit. For example:

```sh
# Requests to the GitHub API via Octokit
GITHUB_API_URL=http://localhost:9001

# Requests to packages.registry.purescript.org, e.g. downloads
S3_API_URL=https://localhost:9002

# Requests to the underlying S3 bucket, e.g. 'listObjects'
S3_BUCKET_URL=https://localhost:9003

# Requests to pursuit.purescript.org
PURSUIT_API_URL=https://localhost:9004
```

For each service definition we include request/response pairs we intend to be available on our local API, written in Nix. Here's a short example of creating a mock GitHub API with a request/response pair; in the deployed virtual machine, requests to the GitHub API can be made to http://localhost:9001.

```nix
services.wiremock-github-api = {
  enable = true;
  port = 9001;
  mappings = [
    {
      request = {
        method = "GET";
        url = "/repos/purescript/package-sets/tags?per_page=100";
      };
      response = {
        status = 200;
        headers."Content-Type" = "application/json";
        jsonBody = [
          {
            name = "psc-0.15.10-20230105";
            commit = {
              sha = "090897c992b2b310b1456506308db789672adac1";
              url = "https://api.github.com/repos/purescript/package-sets/commits/090897c992b2b310b1456506308db789672adac1";
            };
          }
        ];
      };
    }
  ];
};
```

It is also possible to include specific files that should be returned to requests via the `files` key. Here's another short example of setting up an S3 mock, in which we copy files from the fixtures into the wiremock service's working directory given a particular file name, and then write request/response mappings that respond to requests by reading the file at path given by `bodyFileName`.

## Dashboard Development

The `dashboard/` directory contains a Halogen (PureScript) application for monitoring registry jobs. It is deployed to GitHub Pages and calls the registry API cross-origin.

### Building

To build the dashboard for deployment:

```sh
nix build .#dashboard
```

The `result/` directory contains `index.html`, `app.js`, and `static/`. To produce only the JS bundle in your checkout, run `npm run dashboard:build`.

### Local Development

For iterative development with live rebuild and a local dev server:

```sh
npm run dashboard:dev
```

This builds the dashboard and starts esbuild at `http://localhost:8000`. Run `iris watch -p registry-dashboard` in another terminal to recompile PureScript edits. esbuild watches the generated JavaScript and rebuilds `app.js`.

The API base URL is hardcoded in `dashboard/src/Dashboard/API.purs` (`defaultConfig`) to the production registry URL. The server includes CORS headers with `Access-Control-Allow-Origin: *`, so cross-origin requests from the dashboard work without any additional configuration.

### Deployment

The dashboard is deployed automatically by the `.github/workflows/dashboard.yml` workflow. Pushing changes to `dashboard/**` on `master` triggers a GitHub Pages deployment.

## Deployment

The registry is continuously deployed. The [deploy.yml](./.github/workflows/deploy.yml) file defines a GitHub Actions workflow to auto-deploy the server when a new commit is pushed to `master` and test workflows have passed.

However, you can manually deploy a new version of the registry server in one step:

```sh
# Will deploy the server to registry.purescript.org
colmena apply
```

If the deployment fails it will automatically be rolled back. If you have provisioned a new machine or need to update a secret, then you will first need to copy a valid `.env` file to `/var/lib/registry-server/.env` before the server will run. You can test that the server has come up appropriately by SSHing into the server and running `journalctl -u server.service`.
