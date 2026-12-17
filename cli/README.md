# renv3

Restore a trusted R project from the terminal. The two executable names
`renv3` and `renvvv` run the same Rust code. Rscript runs the R package
in a separate process with project and user startup files disabled. You do not need to open
an R session or add renvvv to the analysis project. Installing packages
can run third-party code, so check unfamiliar projects and sources first.

## Install

For copyable download and install commands, see the [installation guide](../README.md#install-the-renv3-cli).

Install R and put Rscript on PATH. Choose a [release](https://github.com/MiguelRodo/renvvv/releases)
containing a CLI archive for your system. Versions through v0.13.0 have
only the R package. The release targets are Linux x86-64 (including WSL),
Apple silicon macOS and native x86-64 Windows. Extract the archive into
an empty directory and run the installer there. For example, on Linux:

```sh
tar -xzf renv3-linux-amd64.tar.gz
Rscript --vanilla install.R
export PATH="$HOME/.local/bin:$PATH"
renv3 --version
renv3 doctor
```

On Windows use `tar -xzf renv3-windows-amd64.tar.gz` in PowerShell.
The installer accepts `--prefix DIR` on every platform. Put the printed
bin directory on your PATH. No administrator access, Bash, Rust compiler
or symbolic links are needed to install the release.

The installer stages both commands and the bundled renvvv package under
the selected prefix (default `~/.local`). It reuses installed renv, cli and
jsonlite packages and can download missing dependencies from R repositories.
Use `--offline` to require local dependencies. Re-run with the new bundle
to upgrade the CLI or use `--remove` with the same prefix to uninstall it.
Conflicting command names and modified installations are refused.

## Set up a development project

The CLI has a single command for preparing a working library.

```sh
renv3 setup
renv3 setup --update
renv3 setup --upgrade
renv3 setup --upgrade main --update
renv3 setup --upgrade 1.3.1
```

Setup initialises a new project when necessary. If the library already
contains a working renv, setup keeps it and configures activation for that
version. Setup then optionally upgrades the project's renv, tries exact
pins before compatible alternatives, discovers
missing development dependencies, optionally updates packages and verifies
the final library. Discovery reuses the restore result.

The v0.16.0 bundle skips the final snapshot. In the development version,
setup writes verified dependencies, including updates, to the selected
lockfile by default. Even a partial run (exit 2) can change the lockfile.
Setup preserves unresolved records and Git pins. Review the diff before
committing. Use `renv3 setup --no-snapshot` with the development CLI to
skip the final snapshot. An explicit `--upgrade` still changes the renv
pin. Use `renv3 populate` for discovery and installation alone.

In development builds with `--json`, inspect `phases.verify.unresolved`
for remaining problems and `phases.snapshot` for the lockfile, write
status and any reason given.
The top-level `snapshot` flag is true when verified records were written
or already current. Upgrade the CLI and R tool library together. Older
CLI binaries call setup with the installed R package's defaults and
cannot opt out of snapshots.

For example, if the lock has 1.0 and DESCRIPTION requires at least 2.0,
population records the shortfall. If `--update` installs a working 2.0
and all other checks pass, setup exits successfully.

Setup reuses successful load checks from the last staged restore or
population in the same call, including projects without a lock. Only checks
on the published target qualify. Changes to package paths, descriptions or
nested file metadata trigger fresh checks. A different working directory,
environment, isolated worker or update also requires fresh checks. Project version and
Git requirements still apply. JSON reports the number of checks reused in
`phases.verify.reused` and final verification seconds in `phases.verify.elapsed`.
For staged operations, `phases.restore.timings` and `phases.populate.timings`
separate recorded backend
attempt seconds (`backend`) from package state checks (`verification`).
These times exclude planning and do not sum to total elapsed time.

If renv reports that it cannot parse a script, setup and
populate keep packages found in readable files and exit 2. Fix the script
and rerun the command. An incomplete scan prevents `init --snapshot` from
writing a lockfile. Automatic discovery respects the project's
`ignored.packages` setting. Setup still checks hard DESCRIPTION requirements.

Only an explicit upgrade can change the project's renv pin and activation
files. This is separate from downloading a cache-aware provisioning worker.
Bare `--upgrade` selects the latest stable repository release. Use
`--upgrade main` for rstudio/renv on GitHub or supply an exact release.
The standalone commands are `renv3 upgrade`, `renv3 upgrade main` and
`renv3 upgrade 1.3.1`. To move to an older release, supply its version
explicitly. Upgrades stage the installation and project files, then verify
the pin and activation script before discarding the previous versions.
Review the changes and restart active R sessions.

Both upgrade routes honour `renvvv.json`, `--policy`, `--skip`, `--pin` and
`--limit`. A skip or identity pin on renv blocks the upgrade. For example,
`renv3 upgrade stable --limit renv=patch` checks the resolved release
against the original lock or the installed project copy if unlocked.
Setup checks explicit protections from every requested phase before
changing renv. Standalone upgrade always targets renv.

Use the default project library for initialisation and upgrades. With an
existing lock, `setup --library DIR` supports a separate development target.

## Restore a project

```sh
cd my-analysis
renv3 restore
renv3 restore --exact
renv3 populate
renv3 restore --profile work
renv3 --project "../another analysis" restore --profile work --json
```

| Command | Version policy | Scope |
| --- | --- | --- |
| `restore` | Try exact pins first. Retry misses and upgrade prerequisites only as needed. | The selected lockfile is required. |
| `restore --exact` | Require exact pins. Failed pins stay unresolved. | The selected lockfile is required. |
| `populate` or `restore --relaxed` | Accept compatible newer versions immediately. | Also discover missing dependencies. Without a lock, this can create renv startup files. |

In v0.16.0, `renv3 restore knitr rmarkdown` restores the named
roots and their transitive locked dependencies. Add `--exact` to require
the pins. Repeat `--exclude NAME` to omit roots. Dependencies of remaining
roots still take precedence, and `scope.required_exclusions` in JSON lists
those cases. Check `scope.roots` and `scope.dependencies` for coverage.
Exit 0 covers that selection only. An unknown root is an error. Omit all
names for the full lockfile unless project rules select a subset.

### Package rules in the development CLI

With a matching development build of renvvv, `restore` (including
`--relaxed` and `--update`), `setup`, `populate`, `init`, `install`, `update`
and `snapshot` accept the same package controls.

```sh
renv3 restore --packages knitr rmarkdown --skip digest
renv3 setup --exclude testthat --limit minor --limit knitr=patch
renv3 update --check --pin digest=exact
renv3 setup --update --pin surveyData=commit:locked --limit minor --limit model=major
renv3 restore --policy team.json --pin knitr=1.50
```

Use `--packages` or the existing positional names on `restore`, `install`
and `snapshot`. Repeat `--exclude` to omit roots, which can still be
required as dependencies. Repeat `--skip` to protect packages even as
dependencies. All three selection flags accept comma-separated names.

Movement limits are `exact`, `patch`, `minor` and `major`. Supply one
global limit and optional package-specific limits. Use `--pin NAME=exact`
to require the lock record or `--pin NAME=VERSION` for a specific version.
Use `--pin NAME=commit:locked` to retain the original Git commit without
copying it. The fields `version`, `commit`, `sha256` and `source` support
`locked`. Repeat the flag to combine different fields. Supply a replacement
source as an object in the JSON file. A package-specific limit takes
precedence over a general default. A broader limit never removes a pin.
For commit, archive or source constraints, use a JSON object in a local
file. For example, `team.json` could contain

```json
{"limit":"minor","pins":{"digest":{"exact":true}},"skip":["localTools"]}
```

The CLI resolves `--policy` relative to the calling directory. R applies
the project's `renvvv.json`, then the one-off policy file, then direct
flags. Skips accumulate. A deliberate package-specific invocation can
override a saved limit or pin field. Other fields stay binding. An ordinary
update or wider global limit never releases a pin. Strict restore rejects
conflicting requests. JSON `policy_sources` identifies the origin of each
rule and `policy_sources.effective` gives its non-sensitive value. See `?renvvv::renv3_policy` for profiles and operation rules.

### Restore defaults

Plain `restore` was exact-only in v0.14.0.
Plain `restore` honors the R package's `RENVVV_RESTORE_POLICY` setting.
Choose `exact_then_newer` (default), `exact`, `exact_or_newer` or `prefer_cache`.
The `--exact` and `--relaxed` flags take precedence.
The `prefer_cache` policy skips cache lookup when the selected project
disables `use.cache` or you set `RENV_CONFIG_CACHE_ENABLED=false`.

The default policy keeps working packages unless a requested client
needs a higher prerequisite version. Recovery checks the staged group
together and rolls back any change that breaks a working dependant.
Inspect `requested_version`, `actual_version` and `reason` for each upgrade.
Both newer-version modes preserve Git pins and the selected Bioconductor
release by default. None of these commands takes a snapshot.

Population checks DESCRIPTION version requirements, including
`Config/renv/profiles/<profile>/dependencies` for the active profile. A locked dependency
can be an exact match and still be too old for the project. See
`scan.stale` for these conflicts and `scan.unresolved` for unmet requests.
If a dependency needs renv and the project copy is absent, population
tries the exact pin from a verified local copy or a supported source.
It never replaces an existing project renv. Use `upgrade` to change it.
If DESCRIPTION requires renv directly, population verifies that the project
copy loads, even without a lockfile. Check `scan.unresolved` for failures.

To restore a locked Git commit from a checkout in the copied project, run
`renv3 --project analysis restore --exact --git-source privateTools=vendor/mono`.
Repeat `--git-source PACKAGE=PATH` as needed with plain or exact restore.
Relative paths start at the selected project. The checkout must have the
recorded origin and full commit. No working-tree edits are installed.
For source archives see [Moving a project offline](../README.md#moving-a-project-offline).

Use `renv3 setup --dev --extra quarto --extra knitr` for development
dependencies and helpers missed by static discovery. The same flags work
with `populate` and `restore --relaxed`. For deployment use
`renv3 --profile prod populate` with that profile's DESCRIPTION dependencies
and explicit snapshot type. A lockfile still requests every pin. Inspect
`scan.selected` in JSON output (under `phases.populate` for setup) for the
source of each discovery.

In development builds, `--dev` and `--extra` control installation and
verification. By default the implicit snapshot records verified project
dependencies from code and DESCRIPTION plus their required dependencies.
Tools requested only by these flags stay out of the lock. Existing pins
remain eligible for restore. Setup follows the profile's renv snapshot
type and `snapshot.dev` setting. The `all` type can include personal tools.
The `--no-snapshot` flag skips the whole setup snapshot.
See [profile and R examples](../README.md#keeping-development-tools-out-of-production).

Only `populate` and `restore --relaxed` accept `--bioc RELEASE`. For
example, `renv3 populate --bioc 3.22` requests a new release in memory
for a project locked to an earlier release. Install BiocManager for the
selected R first. It checks compatibility with that R version. The planner
checks official indexes and rejects unknown origins and downgrades.
Packages missing from the target index stay unresolved. See
`bioconductor.unavailable` for the list.
The `bioconductor` report records the locked and target releases. Migrated
packages are substitutions and the original lockfile stays unchanged.

For both locked restore modes, `RENV_CONFIG_REPOS_OVERRIDE=CRAN=https://mirror.example/cran`
selects a mirror before any provider checks. The `--repo NAME=URL` option
on `restore` or `restore --exact` takes precedence over this
environment variable. Match the lockfile's repository
names. The operation stays in the calling R process. A conflicting private
URL pin or a different Bioconductor release in a named mirror path stops
the restore before download. Set `RENV_CONFIG_PPM_ENABLED=FALSE` to disable
automatic public PPM discovery while retaining explicitly configured URLs.

The default and strict restore can use cache-aware pak for the exact pass.
With pak 0.11.2, callr, fs and jsonlite
available, it can run a verified, pinned build of upstream renv in a
temporary library. It checks installed packages and the renv cache before
downloading tools. Fully warmed restores need no bootstrap. For repeated
cold runs, set `RENVVV_PROVISION_RENV=true` to keep that build in the user
cache. Set `RENV_CONFIG_PAK_ENABLED=false` to use native renv, for
example on an offline machine.

Setup, population and relaxed restore check installed packages and the
selected project's cache first, even without a lockfile. For eligible
repository requests they can use the isolated pak worker before native
binary discovery. Warm projects can finish without downloading tools.
Disabling cache links with `RENV_CONFIG_CACHE_SYMLINKS=false` requests
private copies and keeps automatic discovery in the CLI's R process.

In mixed lockfiles, pak can install batches of repository packages with
eligible dependencies. Native renv handles pinned Git sources, selected
archives, Bioconductor packages and recovery. Compatible substitutions
use native renv. Discovery keeps its package plan in memory.

R explains its plan before installing. It identifies the project, profile,
target library, version policy, cache settings and backend. If it downloads
or reuses an isolated engine, it reports the upstream renv revision.
Progress goes to stderr. During planning, R reports cache hits, verified
binary archives and source candidates. It updates counts at most every
five seconds between packages and reports stage changes separately.
Archive verification precedes installation and load checks. During a
long download or installation the CLI repeats the last progress message
with total elapsed time every ten seconds until a new update arrives. Use
`renv3 restore --json > restore.json` to save the final report while
watching progress. The summary lists the selected backend separately from
the installers that actually ran. A cache hit can need no installer. The
JSON report includes `effective_backends` and, for an isolated renv build,
`provisioner`. Add `--quiet` to suppress progress and keep the final report.

Each invocation selects one lockfile. Use `renv3 --profile default restore`
to restore the root lock even when another profile is saved, including on
Windows. The CLI uses `--profile` first, then
`RENV_PROFILE`, then the saved selection in `renv/profile`. With
`RENV_PATHS_RENV=custom`, the v0.16.0 CLI reads `custom/profile`
relative to the selected project for commands such as `status` and
`install`. With the v0.14.0 CLI, pass `--profile` explicitly when the
renv directory has moved. If an older renvvv tool
library cannot read a relocated selection, install the matching tool library
or pass `--profile` explicitly. Without a profile, the CLI uses the root
`renv.lock`. Restore requests locked versions and sources, including
Git pins, and leaves the lockfile alone. The project's own renv package
is excluded from both locked restore modes. A reported `renv_pin` with action
`skipped` means the CLI left that pin alone, even in a fresh library.
An unavailable pin required by a package is reported as `blocked`.
Restore creates the target library
when needed. A missing lockfile is an error. Check the result for unresolved
packages before running your analysis.

| Command | Effect |
| --- | --- |
| `install dplyr ggplot2` | Install package references into the selected target. |
| `update --check` | Review source repository candidates, exclusions and binary holds without activation, installation or snapshots. |
| `update` or `restore --update` | Update packages, optionally restoring first. No automatic snapshot. |
| `upgrade [stable\|main\|VERSION]` | Change the selected project's renv installation, lock record and activation script. |
| `init` | Initialise a project. Add `--snapshot` to request a lockfile. |
| `snapshot [PACKAGE ...]` | Write a complete lockfile or report incomplete results separately. Ordinary projects use the Rscript library search path. |
| `status` | Inspect installed versions, lock records and discovered dependencies. This does not test namespace loadability. |
| `prewarm` | Populate the cache using a disposable library. |
| `cache list [PACKAGE ...]` | List installed cache entries. |
| `doctor` | Inspect versions and effective paths in the new Rscript process. |

Use `--rscript PATH` to select R and `--tool-library DIR` or
`RENV3_TOOL_LIBRARY` to select a compatible renvvv installation. By default
the installed commands find `../lib/renv3` beside the bin directory. Tools
must be built for the selected R. A new process cannot inspect packages
attached in another interactive session.

Run `renv3 doctor` to check the effective project library, renv root,
sandbox and cache directories. In JSON, `library` is the project target
and `libraries` lists the R process's ambient libraries. Export
`RENV_PATHS_CACHE` to override the site cache or pass `--cache DIR` to
override both. Compare `renv3 --cache DIR doctor` with the default.
Check each effective path, including renv's R and platform
subdirectories. The access checks use existing directories without
creating files or testing a write. A missing directory might still be
creatable. JSON includes these checks in `cache_access`.

With a lockfile, status inspects the restore target even before it exists.
When the lock is the only evidence of renv, the development build also shows
the first ordinary installation of each requested package. JSON reports
`library_context`, `restore_target`, `ambient_libraries` and per-package
`ambient` evidence. Only the selected library contributes to the comparison.
In managed projects, `snapshot` and `setup` use required recommended
packages from R's system library when absent from the project library.
An explicit `snapshot --library` restricts lookup to the supplied paths.
To compare a standalone snapshot with your ordinary R library instead,
pass that library explicitly. Use `--library DIR` for an explicit target, repeatable in search order for
status and snapshot. Use `--cache DIR` for a cache root. The development command
`update --check` may download repository indexes. If the selected backend
could use a worker, the preview also checks candidates against the lockfile
repositories without starting the worker. A complete review can include
pending updates. Git, Bioconductor, unavailable candidates and conflicting
versions are unverified and cause exit 2.
Staged updates respect the project's `update.filter` binary requirements
during retries, including dependencies. Inspect `held_back` reasons.
The development CLI lets renvvv choose the same isolated worker as an R
call for `install`, `update`, `restore --update` and `prewarm`. The
worker can use private tools without adding them to the project library.
Inspect `provisioner` and `effective_backends` for the selected engine
and installers used. Explicit repository controls keep the operation in
the caller. Set `RENV_CONFIG_PAK_ENABLED=false` to opt out of automatic
pak use. Prewarm verifies the cache in a disposable library.

Install, update and prewarm accept `--backend native|auto|pak`. Install, update, setup, upgrade,
`restore` and `restore --exact` accept repeated `--repo NAME=URL`.
An explicit renv version checks the
repositories in order, including their archives. The main branch uses GitHub. Use repository
URLs without embedded credentials. Restore defaults to the project's locked sources.
Operations that can rewrite renv infrastructure require the standard
project-local renv directory. Linked startup files are refused before
initialisation. Use a dedicated package library outside the tool library.

For disconnected systems, stage the matching bundle and dependencies, install
with `--offline` and use the same writable cache root for prewarm and restore.
A warmed operation needs no tool bootstrap. Missing packages can still cause
network requests. Keep existing container lifecycle and mount commands in
DevContainerFeatures. Use `renv3 restore --exact` for an exact restore and
`renv3 init --snapshot` for explicit initialisation with a snapshot.

### Using the r-packages devcontainer feature

Run `renv3 doctor` before installing. With `r-packages` 1.0.1, check
that the project library uses the feature's storage and that the cache
list includes the writable cache and any available prewarmed cache.
`renv3 setup` uses the same defaults. On ordinary Linux installations
without the feature, the CLI uses renv's normal paths unless configured.

The CLI keeps `Rscript --vanilla`. It skips user and project startup
files and never runs the full site profile. On Unix, it runs the installed
`/usr/local/share/r-packages/profile.R` only when R's `etc/Rprofile.site`
contains the exact registration below. Selecting another site profile with
`R_PROFILE` (including `/dev/null`) skips the script. The CLI never sources
the override.

```r
source("/usr/local/share/r-packages/profile.R", local = TRUE)
```

This trusts the image's dedicated script, which can create the regular R
library on first use, even during `doctor`. The CLI resolves the feature's
`/r-packages/renv` workspace link for the default project library. Export
`R_PACKAGES_MODE=off` to skip the script, or export individual renv paths
to override its defaults. Project renv upgrades require the default
project library and refuse an external library root.

### Site environment defaults

The CLI also supports the older `renv-cache` feature. Before loading
the dedicated script or renv, the CLI reads only `RENV_PATHS_CACHE`,
`RENV_PATHS_ROOT`, `RENV_PATHS_LIBRARY_ROOT` and `RENV_PATHS_SANDBOX`
from R's `Renviron.site` (architecture-specific first). An absolute
`R_ENVIRON` selects a different site file. An empty or relative value
disables this lookup. Exported values take precedence, including empty
values. The CLI accepts literal paths and the feature's defaults, including
its temporary `RENV_CACHE_DEFAULT_*` variables and inherited
`RENV_CACHE_RUNTIME`. It skips assignments that reference unrelated variables.

## Automation

`--json` writes one JSON object with protocol 1, a status and operation-specific
fields. Use `renv3 restore --quiet --json` in jobs that treat any stderr
output as an error. Check the exit status and parse stdout separately.
Restore rows include `restore_outcome` alongside the original R `outcome`.
An `exact` match satisfies the lock. A `substituted` row includes the requested
and actual versions. A `failed` request could not be verified or installed.
A `blocked` request has an unavailable or incompatible dependency. Check
`reason` and `recovery.blocked_by` for details. When the installer provides
a recognizable download or compiler error, `recovery.error` includes a
short diagnostic. Raw logs and URLs are excluded. Population can also report
`added` packages. Explicitly excluded packages can be `skipped`.

Exit 0 means the requested
operation completed, 2 means a partial or failed package result, and 1 means
a fatal input, configuration or execution error. Verified substitutions allowed by policy
can complete with exit 0. A mandatory policy violation exits 2.
Check `environment_status`, `lockfile_fidelity`, `policy_compliance` and
`snapshot_outcome` separately. Setup compares against the original pins,
even after it writes a new snapshot. The `fidelity` object separates
package identity, R version, Bioconductor release and build compatibility.
A difference in R versions alone leaves ordinary provisioning successful.
Package rows show whether available source and checksum evidence matched,
differed or was insufficient. Inventory completion does
not imply the environment matches its lockfile. Avoid concurrent writers
to a project and inspect the project after interruption.

## Development

From the repository root use Rust 1.88 or later, Rscript, renv, cli and
jsonlite. The optional **renv3 CLI** devcontainer uses the shared
[projcli image v1.1.0](https://github.com/MiguelRodo/devcontainers/tree/projcli).
The default R container remains available.

```sh
cargo build --locked --manifest-path cli/Cargo.toml
export RENV3_TEST_TOOL_LIBRARY="$(mktemp -d)"
R CMD INSTALL -l "$RENV3_TEST_TOOL_LIBRARY" .
export RENV3_TOOL_LIBRARY="$RENV3_TEST_TOOL_LIBRARY"
cli/target/debug/renv3 --help
cargo test --locked --manifest-path cli/Cargo.toml
```

See the [CLI workflow](../.github/workflows/cli.yml) for release packaging,
installer tests and the local upgrade fixture.

### Check a collaborator's environment

Run `renv3 status` for an offline comparison.
It shows installed and locked versions, source evidence, missing hard
dependencies, stale DESCRIPTION constraints and the two R versions.
The report lists required packages missing from the lockfile under
`issues`, even when the installed dependency tree is satisfied.
`complete` means the inspection finished. A comparison of `unverified`
still needs a disposable restore before claiming reproducibility.

`renv3 status --load` also probes relevant packages in separate R
processes. Only do this for trusted installations, since package startup
code runs. A version match alone can hide a different Git commit. A
newer or older installation is a difference even when the package loads.
Equivalent version spellings such as `1.0-1` and `1.0.1` are reported as
`equivalent` and still count as an incomplete exact comparison.
The JSON report distinguishes an unchecked source archive from a
failed load. Neither command checks remote availability.

For a stronger test, copy the trusted checkout (including untracked local
sources) to scratch with no existing library, leaving your working tree
alone. From that copy, select fresh, separate cache and library paths.
Do this in an environment without external library or lockfile overrides.

```sh
scratch=$(mktemp -d)
renv3 --cache "$scratch/cache" restore --exact --library "$scratch/first"
renv3 --cache "$scratch/cache" status --load --library "$scratch/first"
renv3 --cache "$scratch/cache" restore --exact --library "$scratch/second"
```

Compare the cold and warm reports. The warm run may succeed entirely
from cache after an upstream archive disappears. Inspect any skipped
project renv pin independently. A substitute or a partial restore cannot
demonstrate an exact reproduction.
