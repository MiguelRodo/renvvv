
# renvvv

<!-- badges: start -->

[![R-CMD-check](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/MiguelRodo/renvvv/graph/badge.svg)](https://app.codecov.io/gh/MiguelRodo/renvvv)
<!-- badges: end -->

renvvv wraps renv to restore, install and update R packages even when
individual packages fail. It retries failures and reports which packages
are usable, including for shared caches and container builds.

[Documentation website](https://miguelrodo.github.io/renvvv/) ·
[Release notes](NEWS.md) · [GitHub releases](https://github.com/MiguelRodo/renvvv/releases)

## Installation

Choose the [command line](#install-the-renv3-cli) to work on a project
without adding renvvv to its library. To call `renvvv::renv3_restore()`
from R, install the package [outside renv](#install-the-r-package-outside-renv)
or [in the project](#install-the-r-package-in-an-existing-renv-project).
You can use both. The CLI keeps its own copy of the R package.

### Install the renv3 CLI

Install R (4.0 or later) and make sure `Rscript --version` works in your
terminal. Use the [v0.16.0 release](https://github.com/MiguelRodo/renvvv/releases/tag/v0.16.0)
for your system. The prebuilt commands need no Rust compiler.

On **Linux x86-64**, including WSL and Linux devcontainers, run the
following in a shell with `curl` and `tar`. On **Apple silicon macOS**,
change `linux-amd64` to `darwin-arm64`.

```sh
target=linux-amd64
bundle=$(mktemp -d)
curl -fL "https://github.com/MiguelRodo/renvvv/releases/download/v0.16.0/renv3-$target.tar.gz" -o "$bundle/renv3.tar.gz" &&
  tar -xzf "$bundle/renv3.tar.gz" -C "$bundle" &&
  Rscript --vanilla "$bundle/install.R" --prefix "$HOME/.local"
export PATH="$HOME/.local/bin:$PATH"
renv3 --version
renv3 doctor
```

On **Windows x86-64**, use PowerShell with `tar.exe` available.

```powershell
$bundle = New-Item -ItemType Directory -Path (Join-Path $env:TEMP ([guid]::NewGuid().ToString()))
$archive = Join-Path $bundle.FullName "renv3.tar.gz"
Invoke-WebRequest "https://github.com/MiguelRodo/renvvv/releases/download/v0.16.0/renv3-windows-amd64.tar.gz" -OutFile $archive
tar.exe -xzf $archive -C $bundle.FullName
Rscript.exe --vanilla (Join-Path $bundle.FullName "install.R") --prefix "$HOME\.local"
$env:Path = "$HOME\.local\bin;$env:Path"
renv3 --version
renv3 doctor
```

The PATH change above lasts for this terminal. Add the same `bin`
directory to your shell startup file or Windows user PATH for future
sessions. The installer adds both `renv3` and its alias `renvvv`. It
copies `renv`, `cli` and `jsonlite` from libraries visible to Rscript or
downloads missing packages from CRAN. For an offline install, make those
three packages available first and add `--offline` to the installer command.
See the [CLI guide](cli/README.md#install) for upgrades and removal.

### Install the R package outside renv

Start a fresh R session outside an activated project. R 4.0 or later is
required. The release archive needs two CRAN packages, `renv` and `cli`.
Install them first because `repos = NULL` skips dependency resolution.

```r
install.packages(c("renv", "cli"), repos = "https://cloud.r-project.org")
install.packages(
  "https://github.com/MiguelRodo/renvvv/releases/download/v0.16.0/renvvv_0.16.0.tar.gz",
  repos = NULL, type = "source"
)
packageVersion("renvvv")
```

Alternatively, install from [R-universe](https://miguelrodo.r-universe.dev/renvvv)
and CRAN in one step. Check the version as it can differ from the GitHub release.

```r
install.packages("renvvv", repos = c(
  "https://miguelrodo.r-universe.dev", "https://cloud.r-project.org"
))
packageVersion("renvvv")
```

### Install the R package in an existing renv project

Open the trusted project in a fresh R session with its usual profile
active. If startup files were disabled, run `source("renv/activate.R")`
from the project root first. Check that `renv::project()` points to the
intended project. The project's renv installs renvvv and its required
dependencies into the active library.

```r
renv::project()
renv::install("MiguelRodo/renvvv@v0.16.0", prompt = FALSE, lock = FALSE)
packageVersion("renvvv")
find.package("renvvv")
```

This leaves `renv.lock` unchanged. If renvvv is part of the analysis,
declare it in the project and review a separate `renv::snapshot()` when
you are ready to record the change. For a development build, replace
`@v0.16.0` with `@main`.

### Optional prerequisites

- The isolated cache-aware worker needs `callr`, `fs` and `jsonlite`.
  It uses a verified upstream renv and the tested pak 0.11.2 when
  available. Native restoration works without these optional tools.
- For the CLI, install the tools in a library visible to `Rscript --vanilla`
  outside your analysis project. For R code, install them in the library
  where you use renvvv. Use the matching command below.
- Explicit Bioconductor release migration needs `BiocManager`. Git
  checkouts and branch verification need Git on PATH. Building packages
  from source can also require compilers and system libraries.

```r
# Outside renv, including tools for the CLI
install.packages(c("callr", "fs", "jsonlite", "pak"), repos = "https://cloud.r-project.org")

# Or in an active renv project
renv::install(c("callr", "fs", "jsonlite", "pak"), prompt = FALSE, lock = FALSE)
```

For Bioconductor release migration, add `"BiocManager"` to the package
list in the command you use.

## Inspect package policy (development version)

`renvvv::renv3_policy()` resolves package rules without reading or changing
the lockfile or installing packages. This development API is separate from
the v0.16.0 release. A policy preview alone does not enforce constraints.

renv's `ignored.packages` setting concerns dependency discovery. To express
per-operation skips, hard pins and movement limits, put an optional
`renvvv.json` beside the project root's `renv.lock`. Keep credentials out
of source URLs. Only file-based configuration requires jsonlite.

```json
{
  "pins": {
    "surveyData": {
      "commit": "locked",
      "source": {
        "Source": "GitHub", "RemoteHost": "api.github.com",
        "RemoteUsername": "example", "RemoteRepo": "surveyData"
      }
    }
  },
  "limit": "minor",
  "limits": {"model": "major"},
  "operations": {"update": {"skip": ["surveyData"]}},
  "profiles": {
    "analysis": {"limits": {"model": "patch"}},
    "ci": {"operations": {"restore": {"packages": []}}}
  }
}
```

```r
renvvv::renv3_policy(operation = c("setup", "update"), profile = "analysis")
renvvv::renv3_policy(profile = "ci")$packages  # character(0)
```

Root fields apply first, followed by operation, profile and profile-specific
operation fields. Within each level of setup, the phase overrides setup.
The same sequence then applies to the one-off `policy` list, followed by
direct arguments. Inspect `sources` to see which layers contributed.

Omit `packages` to inherit the selection (initially all). An empty array
selects no roots. `exclude` removes roots that may still be dependencies.
`skip` protects a package even as a dependency. An existing compatible copy
can still satisfy a requirement. Later selections and exclusions replace
earlier ones. Hard skips accumulate.

Movement limits are `exact`, `patch`, `minor` and `major`. Defaults are
minor for ordinary setup, population and restoration, major for updates
and explicit project renv upgrades. A skip or identity pin on renv blocks
`renv3_upgrade()` and the upgrade phase of `renv3_setup()`. Use
`renv3_upgrade(limits = c(renv = "patch"))` to allow only patch movement.
Only implicit defaults allow exceptions for required dependencies. A
package limit overrides the global limit, so the example allows major
updates of model outside the analysis profile. A broader global limit
cannot relax an explicit cap. Strict exact restoration takes precedence
and rejects conflicting one-off instructions.

For each of `version`, `source`, `commit` and `sha256`, use `"locked"` to
require the original lockfile value, or supply an explicit replacement.
Use `exact = TRUE` to require the full locked identity. The preview leaves
`"locked"` unresolved. Execution requires evidence for every pinned field.
Neither an update nor a wider movement limit removes a pin. Override a
specific field or package limit in a one-off policy or direct argument.
Other fields remain binding. Contradictory saved rules are errors.

For [projr integration](https://github.com/SATVILab/projr/issues/1529),
pass the package rules from `settings.r.packages` as the one-off `policy`
list after projr merges its settings. Keep tool selection, target library
and failure handling separate. The same rules apply to standalone and
build calls. A backend must support the requested constraints before use.

## Restore from the terminal

With the [renv3 CLI](https://github.com/MiguelRodo/renvvv/tree/main/cli)
installed, run these commands from a trusted project directory.

```sh
renv3 setup                    # Prepare and verify a development project
renv3 restore                  # Exact first, then repair misses and required prerequisites
renv3 restore --exact          # Require the locked versions
renv3 populate                 # Allow alternatives immediately and discover dependencies
renv3 restore --profile work   # Restore renv/profiles/work/renv.lock
renv3 status                   # Inspect installed and locked versions
```

The CLI uses Rscript and a private tool library. Installing the R package
alone does not add a command to PATH. Use `renv3 upgrade` only when you
want to change the project's renv pin and activation files.

The CLI uses the R package's `exact_then_newer` policy for a
plain restore. In v0.14.0 a plain restore was exact-only. Both restore modes
require a lockfile. `renv3 restore --relaxed` is an alias for `renv3 populate`.
It can initialise a new project without taking a snapshot.

Version 0.15.0 and later also provide `renv3 setup` and
`renvvv::renv3_setup()`. Setup initialises a project if necessary, restores
locked packages exact-first, discovers missing dependencies and checks
the final library. Add `--upgrade` to upgrade project renv to the latest
stable release before restoration. Use `--upgrade main` for rstudio/renv
on GitHub or name a release, for example `--upgrade 1.3.1`. Only an explicit
upgrade may change the project pin. Add `--update` to update packages
after population. If an update satisfies the project's minimum version,
the earlier shortfall stays in the population report and final verification
checks the updated version.

The published v0.16.0 bundle skips the final snapshot. The development
version of setup snapshots verified packages by default. With the
development CLI and R package, use
`renv3 setup --no-snapshot` or `renv3_setup(snapshot = FALSE)` to skip
the final write. An explicit renv upgrade can still change the pin.
Setup creates the selected lockfile from verified packages or merges them
into an existing lock, keeping unresolved pins and their source metadata.
Packages with unknown sources appear in `result$phases$snapshot$omitted`.
Use repository URLs without embedded credentials, queries or fragments.
Review the diff even after a partial run. A partial lockfile does not
guarantee a reproducible restore. Check `result$phases$snapshot` for the
write outcome and `result$phases$verify$unresolved` for remaining work.

If renv reports a script it cannot parse,
setup keeps packages found in readable files and reports an incomplete scan
in `result$phases$verify$unresolved`. Fix the script and rerun setup.
An incomplete scan also prevents `renv3_init()` from writing a snapshot.

```r
result <- renvvv::renv3_setup(upgrade = "main", update = TRUE)
result$phases$verify
```

R and the CLI explain the target, version policy, cache and backend choices
as they run. A verified worker reports its renv revision. Check the final
report for the installers that ran and any substitutions or failures.
Set `options(renvvv.quiet = TRUE)` to hide strategy messages in R. For
automation, `renv3 restore --quiet --json` keeps stdout for a single JSON
result and hides progress on stderr. See the [CLI guide](cli/README.md)
for package outcomes and exit codes.

## Usage

Use the `renv3_*` functions in new code. The package name remains
`renvvv`. Existing `renvvv_*` calls work unchanged and open the same help
pages, including `?renv3_init` and `?renvvv_init`.

For development, `renvvv::renv3_populate()` initializes a new project or
restores an existing lockfile and scans for missing dependencies. Use
`renvvv::renv3_restore_relaxed(scan = FALSE)` to skip the scan or
`renvvv::renv3_restore_exact()` to require a lockfile and request its pins.
All three return a report by default and leave lockfiles untouched. They
are available from 0.11.0. See [Getting started](articles/getting-started.qmd)
for version checks and the distinction between population and snapshotting.

Population reports locked versions that miss
the project's DESCRIPTION constraints in `result$scan$stale`. A verified
Git commit can still be too old. An unmet constraint leaves the result
incomplete. If a package imports renv and the target has no project renv,
population can copy or install the verified exact pin. It leaves any
existing project renv alone. Check `result$renv_pin` for the outcome.
Without a lockfile, a discovered Git client can use the unpinned renv
already installed in the project library. Population verifies the build,
dependency versions and loadability there. In this case, `renv_pin` reports
`action = "present"`, `locked = NA` and the installed version. A real lockfile
must still provide a matching renv pin when required.
When DESCRIPTION directly requires renv, a missing or unusable project
copy appears in `result$scan$unresolved`, even without a lockfile.

For tools that manage a separate study library, check the project renv
pin independently. Staged restore excludes renv from its package totals.
An invisible `TRUE` means the operation ran. Request `details = TRUE` and
verify the study library before building. During dependency discovery,
init and population respect the project's `ignored.packages` setting and
ignore references to the package under development by default, including
references in its own tests. Explicit requests and renv's include-self
settings still apply. Setup checks hard DESCRIPTION requirements even if
you manage those packages separately.

### Private dependencies during discovery

Name each private package in DESCRIPTION.
For example, put the package in Imports and supply its source in Remotes.
Replace the example SHA with the full commit ID.

```dcf
Imports: privateTools, cli
Remotes: privateTools=owner/monorepo/packages/privateTools@0123456789abcdef0123456789abcdef01234567
```

For a Git server, use
`privateTools=git::https://git.example.org/team/mono.git:packages/privateTools@<commit>`.
Supply credentials through Git or renv outside DESCRIPTION. The active
profile can override a named source with
`Config/renv/profiles/<profile>/remotes`.

Population, setup and discovery during init use renv's in-memory record
resolution and staged restore (tested with renv 1.3.1). They check the
repository, subdirectory, package name and Git commit before using an
addition. An explicit tag or branch must match the recorded ref. A
declared fork of a recommended package needs its own project installation.
Setup keeps declared remote names out of updates, even when resolution
fails. See `scan$remote_packages` for those names.
If a named source is inaccessible or conflicts with a public
lock record, its package fails and hard dependents are blocked while
independent packages can proceed. See `scan$unresolved` and `packages`.
An unresolved unnamed remote prevents safe discovery of additions.
Name it explicitly or supply a matching Git pin in the lock and select
lock-only restoration. Exact restore continues to follow the lock.

### Keeping development tools out of production

In the development version, `renv3 setup --dev --extra languageserver`
installs and verifies development dependencies and the language server.
The default implicit snapshot records verified project dependencies from
scripts such as `library(pkg)`, DESCRIPTION imports and their required
dependencies. A personal tool and its dependencies stay out of the lock
unless the project also needs them or they were already pinned.

Setup follows the selected profile's renv settings. The explicit snapshot
type uses DESCRIPTION, and `snapshot.dev` controls development dependencies
independently of `--dev`. The `all` type can also record verified personal
tools. A later plain restore requests every saved pin. For separate
libraries and locks, use profiles.

```sh
renv3 --profile prod setup
renv3 --profile dev setup --dev --extra languageserver
renv3 --profile dev restore
```

With the default paths, the second command writes
`renv/profiles/dev/renv.lock` and leaves `renv/profiles/prod/renv.lock`
unchanged. In a fresh R session, select the same development profile with
`Sys.setenv(RENV_PROFILE = "dev")` before calling
`renvvv::renv3_setup(dev = TRUE, extra = "languageserver")`.

When `RENV_PROFILE` is unset, R and the CLI use the saved selection in
`renv/profile` for package policy, the lockfile and the project library.
Use `Sys.setenv(RENV_PROFILE = "default")` in R or `renv3 --profile default status`
to select the root even when another profile is saved. This also works on
Windows, where setting an empty environment variable can unset it.
R operations restore the caller's environment on exit.

`setup --no-snapshot` (`snapshot = FALSE` in R) skips the entire final
write, including new project requirements. Setup still installs and
verifies packages. An explicit renv upgrade can still change the pin.

### Choosing dependencies without a lockfile

Run from the package directory. To limit
discovery to DESCRIPTION, configure the selected profile once. For example,
put production-only imports in
`Config/renv/profiles/prod/dependencies` and run the following in a fresh
R session.

```r
Sys.setenv(RENV_PROFILE = "prod")
renv::settings$snapshot.type("explicit", project = getwd())
result <- renvvv::renv3_setup()
result$phases$populate$scan$selected
```

The default excludes Suggests. Use `dev = TRUE` for development dependencies.
For a packaged app, renv's `Config/renv/snapshot/include-self: true`
includes the package name in discovery. The package must be available
from an installation source. Set `options(renv.snapshot.ignore.self = TRUE)`
to exclude it.

For an analysis, use implicit discovery from the app directory. List any
development directories or sibling apps to exclude in its `.renvignore`.
Include dynamically loaded helpers by name.

```r
result <- renvvv::renv3_populate(extra = c("knitr", "quarto"))
result$scan$selected
```

The report shows each package's source filename, DESCRIPTION field or
`extra` request. A broken script leaves a discovery issue while readable
files still contribute packages. Project exclusions apply to extras.
A malformed version requirement withholds every discovery of that package,
including duplicate references from scripts and extras.
Population never snapshots. With a lock, both still restore all
pins for the selected profile before adding discoveries. Keep a separate
production lock for a lean deployment. Exact restoration uses only the lock.

Population keeps the locked Bioconductor release by default. To try a
newer release compatible with your R, pass its version explicitly, for
example `renv3_populate(bioc = "3.22")`. This needs BiocManager, a lock
with a Bioconductor release and access to the official source indexes.
The migration plan lives in memory. Each migrated package counts as a
substitution, even if its version stayed the same. Check
`result$bioconductor` and each package's `lockfile_match` before use.

``` r
library(renvvv)

# Restore lockfile versions and inspect which packages are usable.
result <- renv3_restore(binary_policy = "exact", details = TRUE)
result$status
result$packages

# Update all lockfile packages to latest versions
renv3_update()

# Restore first, then update
renv3_restore_and_update()
```

All three functions handle CRAN, Bioconductor, and GitHub packages. Use
the `github` and `non_github` arguments to control which sources to
process. For a new project, use `renv3_init(details = TRUE)` to install
its dependencies from cache where possible and write a lockfile.

Starting in 0.9.0, `RENV_PATHS_LOCKFILE` can select package records without
activating an unrelated working directory. Use `args_restore` or
`args_update` to supply an explicit `project` or `lockfile`.

### Preview updates and hold packages

**In renvvv v0.14.0 and v0.15.0, passing `check = TRUE` to an update wrapper can
install updates.** In renv 1.3.1, even `renv::update(check = TRUE)` can
install packages through pak before processing the preview request.
With pak disabled, renv can still install a missing BiocManager while
looking up Bioconductor repositories. To avoid changes to your working
project, inspect updates in a disposable project copy with a separate
library.

Version 0.16.0 offers a read-only metadata preview. Use the
top-level `check` argument or run `renv3 update --check`.

```r
plan <- renvvv::renv3_update(check = TRUE, skip = "pkgA")
plan$packages
```

The preview reads installed versions and source repository indexes. It
can download index files. It skips project activation, workers and package
installation. A candidate can still fail to build or resolve. Git,
Bioconductor and missing index entries appear as `unverified` and make
the review partial. When an isolated worker might use different repositories,
the preview checks the lockfile repositories too. It marks conflicting
candidates as `unverified`. When a mirror or package type setting rules
out that worker, the preview checks only the selected repositories.
A complete preview can include pending updates.
Nested `check = TRUE` requests and previews of a combined restore and
update are refused before installation.

Use `args_update = list(exclude = c("pkgA", "pkgB"))` to omit roots during
update retries. Use `skip` for both phases of a combined restore and update.
Only staged updates protect held packages from transitive changes.
On Windows, renv can report a lost worker connection as an installation
failure. If the only outstanding repository update fails this way and
the staged version is unchanged, renvvv retries it once.

To wait for compiled binaries, set the project's `update.filter` with
`renv::settings$update.filter(c("win.binary", "mac.binary.big-sur-arm64"))`
on a renv version that exposes that setting. Choose the types your team
uses. The shorthand `"binary"` checks the Windows and macOS targets for
the running R series. Missing or unreadable indexes hold updates until
the required versions can be verified. Packages marked
`NeedsCompilation: no` are exempt. Check `held_back` reasons for clients
that need a newer held dependency. Filters require staged updates and
keep automatic selection in the current session. With renv 1.3.1 the
wrapper can read a saved filter using jsonlite.

### Snapshot an ordinary R project

Run this from a package or analysis directory.
You need renv installed, but you can leave the project uninitialised.

```r
result <- renvvv::renv3_snapshot()
result$status
result$packages$cli    # Version, source and other metadata recorded by renv
result$locations$cli   # Installed and loaded versions, paths and attachment
```

Without a project library or renv setup, the snapshot uses `.libPaths()`
in order. A package already loaded in R can differ from the first installation
on that path. Attaching a package alone adds it to the report without making
it a project dependency. Only a complete snapshot replaces `renv.lock`.
Inspect `result$candidate`, `result$omitted` and `result$unresolved` for a
partial snapshot.

In a managed project, snapshot and setup prefer the project installation.
When a required recommended package such as MASS is missing there, they
can record the copy bundled with R from `.Library`. Version requirements
still apply. The `all` strategy selects project packages and their dependencies.
Specify `library` explicitly to restrict snapshot lookup to those paths.

### Inspect a lock without installing

Version 0.16.0 provides `renv3_status(project)` and
`renv3 status`. Both compare R and package versions, available origin
metadata, hard dependencies and DESCRIPTION constraints offline.
`result$status` describes the inspection. `result$comparison` is
`no_lock`, `incomplete` or `unverified`. A clean inventory cannot prove
source availability. For trusted packages use
`renv3_status(project, check_load = TRUE)` to test namespace loading in
separate processes. See the [disposable restore recipe](cli/README.md#check-a-collaborators-environment)
for cold and warm verification without changing the working library.

In the development build a standalone lock reports both the restore target
and the first ordinary installation of each requested package. A missing
target stays visible on a clean checkout. Use
`renv3_status(project, library = .libPaths())` to assess the same search path
as a standalone snapshot.

### Install a binary and record it for later

Use a trusted publisher with a schema 1 `releases.json` on its default
branch. Replace the example names below and install prerequisites first.
The list is sorted newest first and only includes compatible approved builds.

```r
repo <- "example/binaries"
available <- renvvv::renv3_github_release_binaries("examplePkg", repo = repo)
available[c("version", "source", "revision", "url")]

# Select an exact version, or use @latest to request the newest compatible build.
asset <- renvvv::renv3_install_github_release_binary("examplePkg@1.2.3", repo = repo)
```

For a ceiling, select the first matching version before calling the installer.

```r
versions <- available$version
eligible <- versions[numeric_version(versions) <= numeric_version("1.2.3")]
if (!length(eligible)) stop("No compatible binary within the limit")
asset <- renvvv::renv3_install_github_release_binary(
  paste0("examplePkg@", eligible[[1L]]), repo = repo
)
```

The installer checks the target, upstream identity and SHA-256. It leaves
the lockfile alone. Once the project uses the package, run
`renv::snapshot()` and review the diff. The package record should have
`Source` set to `URL` and `RemoteUrl` equal to `asset$url`, even if you
selected `@latest`. Check the recorded version before committing.

Use `renv::restore()` on a compatible machine to fetch that exact asset.
Native renv trusts the URL and skips the catalogue checks. Prefer immutable
assets. A lockfile pointing to a Linux binary is platform-specific. For
a portable project, retain the original source pins and use
`renv3_prewarm_github_release_binaries()` to warm a compatible cache.

### Combine lockfiles for a new environment

```r
unified <- renv3_unify(
  c("analysis-a/renv.lock", "analysis-b/renv.lock"),
  lockfile = "combined.lock",
  update_lockfile = "combined-updated.lock"
)
unified$restore$packages
```

Unification builds a disposable library and snapshots the packages that
can be used together. By default, later lockfiles take precedence. Use
`strategy = "latest-package-version-wins"` to prefer the highest version
requested in the inputs. If a preferred record cannot be restored safely,
the package report shows the retained version or the missing package. Both
snapshots describe the actual packages installed in their respective phases.

### Choose a restore default

Ordinary restores try the lockfile as a set first, with cache-aware pak and
batch splitting where supported. Unresolved packages and the prerequisites
they need can use compatible newer versions from the same repositories. An
exact source install takes priority over a newer cached build. Git commits
and release URLs stay pinned. Use `renv3_restore_exact()` for a strict run.
Verified substitutions allowed by policy count as success. Inspect
`result$packages` to see which versions changed. Setup reports
`environment_status`, `lockfile_fidelity`, `policy_compliance` and
`snapshot_outcome` separately. For example, a successful setup can report
a complete environment, different versions from the original lockfile,
policy compliance and a written snapshot. Writing the lockfile leaves
the original fidelity assessment intact.

When evaluating package rules, resolve `"locked"` against the original
lockfile once. The resolved policy records the evidence for each field in
`sources$evidence`. Replacements change the in-memory request only. Missing
locked fields and conflicts with strict exact restoration are errors.
During population and setup, a required DESCRIPTION minimum may cross
a major version under the implicit minor default. Explicit caps, skips
and pins still apply. Ordinary restores remain scoped to the lockfile.

Check `result$fidelity` for package identity, R version, Bioconductor
release and build compatibility. These comparisons use the original
requests. An R version difference alone does not fail provisioning.
A missing checksum or source required by a pin is unverified. Check each
package's `fidelity` for the evidence behind the summary.

Both newer-version policies evaluate dependencies together. A newer cached
vctrs that requires rlang 1.1.7 can use rlang 1.3.0 selected in the same
pass, even if rlang 1.1.4 was restored successfully. The planner keeps
an already compatible version. The proposed set must pass origin,
dependency and loadability checks together. A change that breaks a working
dependant is rolled back. Check each package's `requested_version`,
`actual_version` and `reason` in the result.

Population, relaxed restore and setup also consider DESCRIPTION minimums
during discovery. Ordinary restore stays within the lock. Use
`renv3 setup --update` for broader updates.

`renv3 restore --exact` and `renv3_restore_exact()` stop after exact
recovery. Like ordinary restores, they can use cache-aware pak for eligible
repository packages. Native renv handles pinned archives and recovery.
Passing an explicit `lockfile` to the strict helper uses native renv.
Check `result$effective_backends` for the installers that ran.

A compatible installed engine is reused first. With installed renvvv, callr,
fs, jsonlite and pak 0.11.2, a missing cache-aware renv can be bootstrapped
from a verified upstream main revision in a temporary directory. Cleanup runs
on return and on error. Set `RENVVV_PROVISION_RENV=false` to prevent automatic
bootstrap or `true` to keep reusable tools in `RENVVV_TOOL_DIR` (by default
the renvvv user cache). Use `backend = "native"` to avoid pak entirely.
If the project masks a site copy of pak, the worker can use the site copy
independently. When pak 0.11.2 is unavailable, interactive sessions ask
before installing a temporary tool from the r-lib stable feed. CI or explicit
provisioning permission allows this without a prompt. Project pins stay intact.
Explicit `backend = NULL` or an explicit `use_pak` preserves legacy behaviour.

Setup, population and relaxed restore check installed packages and the
cache before starting an isolated worker. This also applies to discovery
without a lockfile. Eligible repository requests go to cache-aware pak
before native binary discovery. Native renv handles Git pins, selected
archives and recovery. Discovery plans stay in memory and population
never snapshots. Check the strategy messages for the worker decision and
`effective_backends` for the installers used.

When a project already has a lock, a cold batch of additional packages
from one named repository can go straight to the worker by name.
The worker installs into a temporary library. The caller checks the
proposed versions against DESCRIPTION minimums and verifies repository
origins, dependency constraints and loadability before publishing from
the renv cache. An unrelated project renv pin stays in place.

Local candidates, multiple repositories, Git or Bioconductor constraints,
and upper or exact version bounds need native planning to preserve the
selected sources and versions. Native planning also handles incomplete
worker results and any dependency that overlaps a locked or installed
package. Only a verified project or client minimum can justify a
prerequisite upgrade in this pass. Exact restore skips discovery.

Explicit repository and package type settings, a disabled cache or a
request for private copies keep automatic discovery in the current session.
Standalone `renv3_install(prefer_cache = TRUE)` also stays in the session.

### Select a repository or build from source

Use the repository labels from your lockfile.
For example, to use an internal CRAN mirror for a CRAN-only lock, run

```r
renvvv::renv3_restore(
  args_restore = list(repos = c(CRAN = "https://mirror.example/cran")),
  details = TRUE
)
```

Explicit repositories take precedence over `renv.config.repos.override`
and `RENV_CONFIG_REPOS_OVERRIDE`. A named mirror can replace a label.
A conflicting private URL pin or a different Bioconductor release in the
mirror path stops the restore before download. Setting
`RENV_CONFIG_PPM_ENABLED=FALSE` disables automatic public PPM discovery.
You can still supply an explicit PPM URL.

For direct source builds, set `args_install = list(type = "source")` in
`renv3_install()`. With renv 1.3.1, `include` and `exclude` select roots
by package name. A Git request may need a metadata lookup to identify the
package in a repository or subdirectory. A selected client still needs
its dependencies, including any pinned version or Git commit you excluded
as a root. The temporary dependency lock leaves the project lock untouched.
When publishing a verified direct source build to the cache, renvvv keeps
a copy in the target library. A concurrent writer can publish different
code with the same DESCRIPTION hash.

After a failed source install, a public repository package can have the
same name and version as a pinned Git dependency. Check each requested
package's final `outcome` and `reason` in `packages`, then inspect
`attempt_log` for earlier errors. To verify a Git pin, replace
`owner/repo@ref` with your Git reference and request a source install in R.

```r
result <- renvvv::renv3_install(
  "owner/repo@ref",
  args_install = list(type = "source"),
  details = TRUE
)
result$packages
result$attempt_log
```

The CLI currently uses the default install path. On Linux, the default
`pkgType = "source"` does not enable this verification.

If the Git pin still fails verification after any retries, even through
an already installed intermediate dependency, a newly installed root
reports `failed`. A root whose previous version and source appear unchanged
reports `failed_retained`. Neither outcome confirms the requested commit.

On Windows, a failure to resolve the batch can leave the individual
attempt as a package's first actual installation. For a missing repository
package in one explicit library, renvvv can retry a generic native
installation failure once. This retry excludes Git pins, rebuilds and
interactive requests. Native renv 1.3.1 can report `error reading from connection`
even after retries. Check the final outcomes and retry only unresolved
requests with their original pins. Leave the cache intact and skip snapshotting.

### Moving a project offline

Version 0.16.0 supports source-only projects with native staged
renv (tested with 1.3.1). Keep the lockfile and the following inputs together
when copying the project.

* For a `Local` record use `Path` or `RemoteUrl` pointing to a package
  directory or a source `.tar.gz`. Relative paths start at the selected
  project, even from another working directory. Directories are built with
  `R CMD build` in temporary storage.
* For a `Cellar` record keep the exact `pkg_version.tar.gz` under
  `renv/cellar/` or `renv/cellar/pkg/`. Native renv also checks the
  corresponding legacy `renv/local/` layouts. A repository pin can use a
  project cellar archive when its locked checksum or the source DESCRIPTION
  verifies the repository URL. A package name and version alone cannot
  establish that origin.
* If the lockfile pins a local, cellar or repository archive by `SHA256` or `MD5sum`,
  reuse requires a matching verified checksum in the installed DESCRIPTION.
  Keep the archive available to rebuild older installations that lack this
  record. Repository checksums still apply after a cellar archive is
  removed. Use the default staged restore or select `binary_policy`
  explicitly. A native transaction or the legacy `prefer_cache` and
  `relaxed` switches cannot verify these pins.
* For a Git pin, supply a checkout explicitly. renvvv checks the checkout's
  origin against the recorded Git URL or public GitHub repository, then
  archives the locked 40-character commit and any recorded subdirectory.
  The working tree can be dirty. Neighbouring directories are never searched.
  Linked files and Git submodules in the selected tree are unsupported.

```r
report <- renvvv::renv3_restore_exact(
  project = "analysis",
  git_sources = c(privateTools = "vendor/monorepo"),
  prefer_binaries = FALSE
)
report$packages
```

Use trusted checkouts and archives. Supply sources for all dependencies
that are absent from the installed cache. The mapping keeps that Git
request local. Other repository requests can still use their locked
repositories. The report identifies missing sources and records the
acquisition method. The lockfile stays unchanged.

For a shared development cache, set `RENVVV_RESTORE_POLICY=prefer_cache` in
the environment or choose a default in R. The R option takes precedence.

```r
options(renvvv.restore_policy = "prefer_cache")
report <- renvvv::renv3_restore(details = TRUE)
report$packages
renvvv::renv3_restore(prefer_cache = FALSE, details = TRUE) # exact for this call
```

* `prefer_cache` uses a cached pin first, otherwise the newest cached copy,
  even an older version, then restores misses. Inspect substitutions before
  relying on results. Disabling the installed-package cache globally or
  through the project's `use.cache` setting disables this lookup.
* `exact_or_newer` allows eligible newer binaries or cached versions while
  preserving Git pins. Verified archive policies use native renv.
* `exact_then_newer` is the ordinary default. It tries upgrades only after
  the exact pass leaves unresolved packages.
* `exact` disables the newer-version follow-up.

Explicit restore choices win. These settings leave plain `renv::restore()`,
image prewarming and the lockfile alone.

### Restore selected packages

Specify root names to restore just those packages
and their locked dependencies. Both the exact pass and any retries use this
selection. For example, to prepare a report, run one of these calls.

```r
roots <- c("knitr", "rmarkdown")
result <- renvvv::renv3_restore(args_restore = list(packages = roots), details = TRUE)
result$scope
renvvv::renv3_restore_exact(packages = roots)
```

The selection follows lockfile `Requirements`, `Imports`, `Depends` and
`LinkingTo` recursively. Supply a lockfile with dependency metadata.
Omitting `packages` restores the usual full set, `character()` selects
nothing and an unknown root stops the operation before installation.
Use `skip` or `args_restore$exclude` to drop independent roots from retries.
A package needed by a remaining root is still restored. In a subset report,
`scope$required_exclusions` identifies these dependencies, while
`scope$excluded` lists exclusions that stayed out. A `complete` result
applies only to the selected roots and their dependencies. Restore and
update together still require the full set.

The default R summary names failed
packages and their blocked dependents. Use `details = TRUE` for the full list.

### Use a separate renv for provisioning

For image builds, HPC, or older pinned projects, opt in to a separate
provisioning engine. This requires an installed copy of `renvvv` and the
optional packages `callr` and `fs` (`jsonlite` is needed to resolve and
download upstream renv).

```r
engine <- renvvv::renv3_provisioner("~/.cache/renvvv/tools")
renvvv::renv3_provision(
  engine, "restore", project = "/work/project",
  library = "/work/project-library", cache = "/work/renv-cache"
)
```

Use `"install"` (with `packages = ...`), `"update"`, or
`"restore_and_update"` with the same engine. Supply the **final library
path expected by the pinned renv**, not its library root; versions of
renv can choose different platform prefixes. Set `profile` explicitly
or let the worker use `RENV_PROFILE` or `renv/profile`. Pass repository,
cache and other provisioning options explicitly rather than relying on
project startup code. Explicit `repos` wins, then the lockfile's
repositories, then the caller's repositories. Ambient renv repository
overrides and binary preferences cannot replace those URLs.

The worker stages settings and a lockfile in a scratch project. Local
lockfile sources, project external libraries, forced rebuilds, and custom
activation hooks are not supported. The worker honors the explicit cache
or `RENV_PATHS_CACHE`, standard cache enable/link flags, simple renv
platform prefixes, and `RENV_PATHS_LOCKFILE` within the project. It keeps
staging, downloads, and pak's own caches in scratch space and does not
inherit external libraries. Target and cache paths must not overlap any
protected library. Install or migrate the project's own `renv` separately.
For a linked pin the worker uses a private copy during the operation. It
restores the original link if its cache entry is intact; otherwise it
restores a private package copy and reports the cache change without
repairing the shared cache. Do not provision into a library concurrently
with another writer. Process termination cannot guarantee rollback or
cleanup; an interrupted operation may leave a `.renvvv-pin-*` backup in
the target library.

The first selection resolves the newest suitable **stable GitHub
release** from `rstudio/renv` (minimum renv 1.0.3), checks its declared R
requirements, then installs and probes the exact revision in a
dedicated tool directory. Repeated calls reuse a verified installation.
Use `refresh = TRUE` to look for a newer stable release,
`offline = TRUE` to prohibit bootstrap downloads, or `ref = "1.3.1"`
to pin a release. A failed bootstrap does not silently replace your
selection. Fresh resolution uses the public GitHub API and may be
rate-limited; repeated cached selections do not need the API. `offline`
does not prevent package operations from accessing
their configured repositories.

The low-level `renv3_provisioner()` defaults to native renv. Pak needs released **pak 0.11.2** already
installed in a library visible to the launcher and an upstream renv
revision containing the cache fix from rstudio/renv#2518. No stable
release through renv 1.3.1 has that fix. For the experimental revision
tested by [MiguelRodo/DevContainerFeatures#325](https://github.com/MiguelRodo/DevContainerFeatures/pull/325):

```r
engine <- renvvv::renv3_provisioner(
  "~/.cache/renvvv/tools", ref = "1ca554e79ff7d075de9742ad777ce3f698098f6e",
  backend = "pak", fallback_native = TRUE
)
# Run a caller-selected retry with the same renv, but without pak:
attempt <- renvvv::renv3_provision(
  engine, "restore", project = "/work/project",
  library = "/work/project-library", backend = "native"
)
attempt$engine[c("version", "source", "commit", "requested_backend",
                 "attempt_backend", "backend", "pak_version", "fallback_reason")]
```

An unavailable compatible pak or a project lockfile that pins pak
requires explicit `fallback_native = TRUE` to proceed natively. The
launcher does not choose which packages to retry, run a conflict solver,
or infer completeness from the existing best-effort return value.
Backend selection is separate from conflict recovery
([MiguelRodo/DevContainerFeatures#328](https://github.com/MiguelRodo/DevContainerFeatures/issues/328))
and package-level result reporting ([#64](https://github.com/MiguelRodo/renvvv/issues/64)).
The launcher's `engine` records selection and fallback, and `result` is the
underlying operation's result. Since 0.9.0, the isolated native worker
supports the tested Linux R 4.0.0 and renv 1.0.0 combination. It can load
site-installed tools while keeping the site library out of project package
resolution. The experimental pak combination was tested on Linux R 4.6.2.
To reproduce its cache-switching test, select that exact pak-capable
engine, set `RENVVV_TEST_PAK_ENGINE` to its `tool_dir`, and run
`testthat::test_local(filter = "provision")` with the current checkout
installed in an isolated R library.

### Transaction and build controls

Keep both lockfiles outside the target libraries when calling
`renv3_restore_and_update()`. It checks both paths and the update source
requirements before starting the restore. Updates that require staging,
including GitHub subdirectory packages, need `prefer_cache`,
`biocmanager_install`, `prompt` and `lock` set to `FALSE`.

A best-effort operation can finish with independent packages installed and
other requests outstanding. Inspect the package rows with `details = TRUE`.
For example, `renv3_restore(transactional = TRUE)` uses native transactions
**per restore call** on supported renv versions. An individual retry can
still succeed after a failed batch. For one transaction, use one native
`renv::restore(transactional = TRUE, prompt = FALSE)` with pak disabled
and an explicit target library. Check your renv version's formals first.
Rollback in renv 1.3.1 requires staging. The wrapper rejects a transaction
when `renv.config.install.staged` or `RENV_CONFIG_INSTALL_STAGED` disables it.

The wrappers reject cleanup, explicit retry controls and unsupported
transaction requests before starting work. Use native renv in a dedicated
target for cleanup. For a forced build, use
`renv3_install("pkg", args_install = list(rebuild = TRUE, type = "source"), prefer_binaries = FALSE)`.
This selects native installation and keeps build arguments on retries.
Use native renv directly to rebuild locked versions. An ordinary update
may skip a package already at the latest version.

With `backend = "auto"`, an explicit false value in either
`renv.config.pak.enabled` or `RENV_CONFIG_PAK_ENABLED` vetoes automatic
pak selection. This is deliberate even when the R option would take
precedence in native renv 1.3.1.

### Machine-readable results

For automation such as renv-cache, opt in with `details = TRUE` on any of
the four provisioning functions. For example, with `jsonlite` installed:

```r
result <- renvvv::renv3_restore(prefer_cache = TRUE, details = TRUE)
writeLines(
  jsonlite::toJSON(result, auto_unbox = TRUE, null = "null", na = "null"),
  "provisioning-result.json"
)
```

Use `result$status` to distinguish complete, partial and failed provisioning.
Unknown dependency compatibility does not count as complete. Check each
package's `lockfile_match` before treating a cache substitution as exact.
With the serialization settings above, collections stay JSON arrays even
with zero or one item. See `?renvvv::provisioning_results` for the schema.
When calling `renv3_provision(..., details = TRUE)`, this report is in
`result`; the separate `engine` field records the launcher's selection
and any backend fallback.

### Shared site caches

Put a writable scratch cache first and a read-only build cache second in
`RENV_PATHS_CACHE`. Join the paths with `.Platform$path.sep`. Use
`options(renv.config.cache.symlinks = FALSE)` before provisioning a
fresh runtime library if the cache mount will disappear. On Windows,
the default for staged restores is to copy across drives and link on
the same drive. An explicit setting takes precedence. Existing links
in an already populated library still need their original targets.

With `renv.cache.callback`, `RENV_CACHE_USER`, `RENV_CACHE_MODE` or `RENV_CACHE_ACLS` set,
automatic provisioning avoids a worker that would discard site policy.
Explicit isolated workers reject those settings before project writes.
Use a native in-session installation on managed infrastructure.
See [Reuse a site library or ship an independent R library](articles/site-runtime.qmd)
for deployment examples.

## License

MIT
