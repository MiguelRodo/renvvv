# renvvv (development version)

* Setup and exact restores check the library and cache, then try eligible
  locked repository packages with cache-aware pak before native binary
  discovery. Native renv still handles opt-outs, unsupported pins and
  recovery. A newer cache entry cannot satisfy an exact request.
* Exact native planning downloads up to eight eligible binaries together,
  retries failed transfers individually and rechecks downloaded archives
  before reuse in the same session.
* Setup reports outstanding causes and flags a different active library
  in interactive sessions. Restore reports blocked dependencies even with
  detailed results. Native attempts retain filtered compiler diagnostics,
  including common GCC quotes and warning flags. Set `RENVVV_LOG_DIR` to
  an existing directory to save those diagnostics.

# renvvv 0.17.0

* **Setup now snapshots by default.** Even a partial run can write verified
  results to the lockfile. Setup retains unresolved records and follows the
  project's snapshot settings. Personal extras stay out of implicit snapshots.
  Use `renv3 setup --no-snapshot` or `renv3_setup(snapshot = FALSE)` to skip
  the final write. Population still leaves the lockfile unchanged (#196).
* **Package selection has changed.** Replace `github` and `non_github` with
  `packages` and `exclude` to select roots by name. Excluded packages may
  still be dependencies. Use `skip` to prevent installation or changes.
  R and the CLI support project and profile rules in `renvvv.json`, including
  identity pins and version limits. Preview rules with `renv3_policy()`
  (#185, #188).
* Ordinary restore tries exact versions first. Recovery can upgrade a
  blocking prerequisite, including across a major version when required
  under implicit defaults. Explicit limits and pins still apply. Strict
  restore requires locked identities (#179).
* Results separate environment usability, fidelity to the original lock,
  policy compliance and snapshot outcome. Permitted substitutions can
  succeed even when versions differ from the lock (#187).
* Managed snapshots can record required recommended packages bundled with
  R when absent from the project library. Explicit snapshot libraries still
  restrict the search. Standalone lock status shows ordinary library copies
  separately from the restore target (#177, #193).
* Automatic discovery can use an isolated worker for missing repository
  packages. The CLI reports cache access and progress during long installs.
  GitHub Enterprise updates verify the repository and ref before publishing
  a staged package (#162).

# renvvv 0.16.0

* Installation instructions cover the CLI on Linux, macOS and Windows,
  the R package inside and outside renv projects, and optional tools.
* Restore verifies pinned archive checksums. Updates check GitHub hosts,
  repositories, subdirectories and refs before accepting staged packages.
* Selective restores with `prefer_cache` skip cached alternatives that
  would replace packages outside the selection and its locked dependencies.
* When `renv3_update()` cannot verify a locked Bioconductor release or
  repository, it holds back that package and any selected packages that
  depend on it in the lockfile.
* Restore checks repository overrides, provider opt-outs and requested
  package types before selecting a backend or downloading packages (#142, #143).
* Shared cache restores respect copy and link settings. The runtime guide
  covers read-only site libraries and self-contained deployments (#149, #153).
* `renv3_status()` and `renv3 status` compare the lockfile, installed packages
  and project requirements offline. An optional load check uses separate
  R processes for trusted packages (#150).
* `renv3_update(check = TRUE)` and `renv3 update --check` preview repository
  candidates without installing packages. Staged updates respect project
  `update.filter` binary requirements through retries and publication (#146).
* Best-effort operations reject unsupported cleanup, retry, rebuild and
  transaction requests before installation. Native transactions apply to
  each restore call. Forced installs keep build options on retries (#152).
* `renv3 restore PACKAGE...`, `renv3_restore(args_restore = list(packages = ...))`
  and `renv3_restore_exact(packages = ...)` restore selected roots and their
  transitive locked dependencies. Detailed results report subset scope (#144).
* Ordinary and exact restore can use portable local paths, a project cellar
  or explicitly mapped Git checkouts at the locked commit (#145).
* Population and setup accept development dependencies and explicit extras.
  Named Git Remotes are checked before considering public packages (#148, #151).

# renvvv 0.15.0

* `renv3 setup` and `renv3_setup()` initialise, restore, populate and
  verify a development project. Optionally upgrade project renv before
  restoration and update packages afterwards without snapshotting.
  Both setup and standalone upgrade accept stable, main or a release version.
* `renv3 restore` now tries exact pins first, then compatible newer versions
  for unresolved requests. Use `--exact` to require pins. `--relaxed` remains
  an alias for development population and dependency discovery.
* Both exact passes can use a verified cache-aware renv worker with pak.
  The two newer-version policies account for upgrades selected together.
* R and CLI operations explain their strategy and report fallbacks.
  Use `options(renvvv.quiet = TRUE)` or the CLI flag `--quiet` to hide
  explanations. CLI progress goes to standard error.
* Population checks DESCRIPTION requirements and can recover a missing
  project renv dependency at its exact pin. `bioc` in R and `--bioc` in the
  CLI opt into a compatible Bioconductor release in memory. Verified
  official source and container builds can satisfy the same release pin.
* Restore reports include package-specific download and compiler diagnostics
  when available, and identify dependents blocked by a failure.

# renvvv 0.14.0

* The standalone Rust commands `renv3` and `renvvv` restore root and profile
  lockfiles from a terminal. Use `restore --relaxed` for development,
  `upgrade` to change the project's renv pin and `--json` for automation.

# renvvv 0.13.0

* `renv3_snapshot()` and `renvvv_snapshot()` record dependencies from an existing
  renv library or an ordinary R project’s library search path. The report
  distinguishes installed versions from packages loaded in the session.
  Partial snapshots report omissions and unresolved dependencies in a
  separate result and leave the project lockfile untouched.

# renvvv 0.12.0

* Update the maintainer name and contact email for R-universe attribution.
  Package functions are unchanged from 0.11.0.

# renvvv 0.11.0

* Use `renv3_populate()` to fill missing dependencies in new or existing
  projects. Use `renv3_restore_exact()` to enforce lockfile pins and
  `renv3_restore_relaxed()` for development. The corresponding `renvvv_*`
  functions remain aliases with searchable help.
* Ordinary restores prefer cache-aware pak where supported. Provisioning
  tools stay separate from pinned project packages. Independent installs
  can continue after a package fails. A failed source install gets one
  retry when newly verified locked packages become available.
* `renv3_update()` can use pak for recorded Bioconductor and GitHub sources
  when it can preserve their identity. Check the update report for
  fallback reasons and branch revisions.
* Discover and install approved GitHub release binaries from a trusted
  catalogue. Explicit snapshots retain the release URL. For image
  prewarming, keep project source pins and use the separate cache helper.

# renvvv 0.10.3

* Reuse successfully published dependencies during native policy recovery.
  A binary that fails its load test now waits for the locked-source retry
  instead of being installed again for each dependent. Verification and
  lockfile requirements are unchanged.

# renvvv 0.10.2

* Verify exact official Bioconductor release archives that retain the
  locked upstream development branch and commit (#99).
* Check imports against the project's verified renv installation, keeping
  the worker's provisioning tools separate (#100).
* Recognize the explicit upstream pak stable repository on matching
  Linux builds and report unavailable historical versions (#101).
* Reuse an exact recommended package supplied by R when its origin,
  build and loadability match the requested package (#102).

# renvvv 0.10.1

* Inspect packages with a blank build platform when their source declares
  compilation. This allows platform-independent tidyselect 1.2.1 builds
  while rejecting mismatched native code (#96).
* Keep verified dependencies and original acquisition counts when retrying
  an unavailable or unusable binary. Respect the locked Bioconductor release
  when inspecting linked prerequisites offline (#97).

# renvvv 0.10.0

* `renvvv_providers()` checks binary indexes against the host platform,
  R series and Bioconductor release. It reports provider choices and
  fallback reasons, and keeps source repositories available (#91).
* `renvvv_restore()` and `renvvv_prewarm()` accept `binary_policy = "exact"`
  or `"exact_or_newer"`, including in isolated provisioning workers.
  Staged restores verify origins, dependencies and loadability, preserve
  Git pins and the lockfile, and report acquisition methods and version
  deviations. Existing calls keep their previous defaults (#92).

# renvvv 0.9.0

* `renvvv_restore()` and `renvvv_update()` can read a lockfile selected by
  `RENV_PATHS_LOCKFILE` without creating startup files in an unrelated
  working directory.
* `renvvv_provision()` runs on R 4.0 with renv 1.0.0. An activated caller
  can use worker tools installed in a site library while the worker resolves
  project packages with that site library excluded.
* Add `renvvv_unify()` to produce a usable lockfile from several ordered
  inputs and optional extra packages. It supports last-lockfile precedence
  and highest requested package versions, reports conflicts and retained
  versions, and can write a separate updated snapshot that covers every
  input and extra package.

# renvvv 0.8.1

* `renvvv_update()` honours an explicit project or lockfile with
  `details = FALSE` and does not activate the working directory's project.
* `renvvv_install()` and `renvvv_update()` expose pak from a tool library to
  renv's pak subprocess when provisioning an explicit target library.

# renvvv 0.8.0

* Add `renvvv_init()` to set up an renv project without downloading renv
  (`renv::init(bare = TRUE)` copies the loaded renv; an existing project and
  its renv pin are used as they are), install the packages it uses into the
  project library preferring cached versions, and snapshot. Dependencies
  that the calling session finds only in its own libraries are also installed
  into the project library. If the lockfile cannot be written, the run is not
  complete: an error by default, or `status` `"partial"`/`"failed"` with
  `snapshot = FALSE` and `snapshot_error` when `details = TRUE`. It replaces the generic part of DevContainerFeatures'
  `renv-cache-init`.
* Add `renvvv_cache_list()` to list the package versions in the renv cache,
  and `renvvv_cache_purge()` to remove cache entries whose package version is
  not recorded in a set of lockfiles (with `keep` and `dry_run`). Nothing is
  removed if a lockfile is missing, unreadable, empty or has a malformed
  record, or if every cache entry would be removed (nothing kept, or nothing
  in the cache matching the lockfiles or `keep`), unless `allow_empty = TRUE`. These replace DevContainerFeatures'
  cache scanning and `purgePostUnification` purge code.
* Behaviour change: `renvvv_restore(prefer_cache = TRUE)` (and the restore
  phase of `renvvv_restore_and_update()`) now restores a locked version that
  is already in the renv cache, with its locked hash, instead of the newest
  cached version; the newest cached version is used only for packages whose
  locked version is not cached. This avoids needless deviations from the
  lockfile and matches DevContainerFeatures' `--force-cache-version`.
  `renvvv_install()` and `renvvv_update()` are unchanged.
* `prefer_cache = TRUE` no longer requires renv >= 1.2.4 or `renv::use()`: the
  newest cached version of each package and of its cached hard dependencies
  is installed with `renv::install("<package>@<version>")`, which renv links
  from the cache without querying repositories. Afterwards hard dependencies
  must be present and compatible in the target library and packages
  published from the cache must load in a fresh R process; otherwise this is
  an error, or with `details = TRUE` they are reported as `dependency_blocked`
  (not complete).
* `renvvv_restore()` uses an explicitly supplied `args_restore$project` or
  `args_restore$lockfile` with `details = FALSE` too, rather than the lockfile
  of the working directory's project, and does not activate that project.
* `renvvv_prewarm()` accepts any lockfile: outside the staged engine's scope
  (for example GitHub or Bioconductor records, or unlocked dependencies) it
  prewarms with the standard best-effort restore in a disposable library. The
  result reports `strategy` (`"staged"` or `"standard"`) and
  `strategy_reason`.
* Staged restores and prewarming use the standard restore when the loaded
  renv's `restore()` lacks `strict` and `retry`, instead of failing.
* With the pak backend, the standard restore and standard prewarming into an
  explicit library also expose the session's pak to renv's pak subprocess, so
  pak installed only in a separate tool library still loads there.
* Package failure messages include the causes of chained errors (such as
  "error in pak subprocess"), not only the outermost message.
* Behaviour change (`details = TRUE`): an update whose installed package
  reaches the candidate version but records a different repository label
  than the lockfile (for example `CRAN` in the lockfile and `RSPM`, P3M or a
  mirror on the installed package) is now `updated`, not `failed` with
  "Installed source differs from the update request". A version below the
  candidate still fails, and a switch to a non-repository source (such as
  GitHub) is still a different source.
* Behaviour change (`details = TRUE`): `update_unavailable` (the repository
  index was read but has no candidate for the package, which is left
  unchanged) now counts as success, so it no longer makes an update
  `partial` or `failed`. If the index could not be read (for example the
  repositories are unreachable), the package is not `update_unavailable` and
  the status is still reduced.
* Fix `prefer_cache = TRUE` and `renvvv_init()` failing on R <= 4.4 with
  "'list' object cannot be coerced to type 'double'" when several versions of
  a package are cached.
* Fix `prefer_cache = TRUE` restores and updates of lockfiles without GitHub
  packages failing with "Incompatible or missing packages after cache
  preference" when `details = FALSE` (an empty GitHub group became `"/"`).

* Add `backend = "auto"`, `"pak"` or `"native"` to `renvvv_install()`,
  `renvvv_restore()`, `renvvv_update()`, `renvvv_restore_and_update()` and
  `renvvv_prewarm()`. The backend is set for the call only; pak need not be
  enabled in `.Renviron`, `.Rprofile` or project settings. Both `"auto"` and
  `"pak"` require pak >= 0.11.2 and a renv whose pak backend keeps the
  installed-package cache (rstudio/renv#2518, currently renv's development
  branch): `"auto"` otherwise uses native renv and `"pak"` is an error, so
  neither bypasses the cache. The default (`backend = NULL`) and `use_pak` are
  unchanged (#65).
* Experimental, opt-in isolated engine: with
  `options(renvvv.provision_renv = TRUE)` (or `RENVVV_PROVISION_RENV=true`,
  or an interactive yes for `backend = "pak"`), an operation whose session
  renv lacks the integration runs in a separate R process with a verified
  cache-aware renv installed once into the tool directory and reused offline
  afterwards. The session renv, project pin and lockfile are untouched.
  `renvvv_provision()` gains `staged` and the `"prewarm"` operation (#65).
* With `backend`, `renvvv_restore()` uses a staged restore consolidated from
  MiguelRodo/DevContainerFeatures#333 for lockfiles of repository records:
  whole pak batch, conflict-informed partitioning from repository metadata
  and bounded bisection (`split_depth`), native fallback, verified
  publication with rollback, and independent checks of version, per-record
  repository origin, dependency compatibility and provenance, and namespace
  loadability. An exact restore replaces installed packages that are not
  exact through staging, verification and rollback (a replacement that would
  break a previously usable package is rolled back);
  `retain_installed = TRUE` keeps them instead. `relaxed = TRUE` accepts
  reported same-repository alternatives and never replaces packages;
  `skip_incompatible = TRUE` limits relaxed publication without reducing
  cache coverage (#65).
* Add `renvvv_prewarm()` to build and verify lockfile packages into the renv
  cache in disposable libraries, including conflicting dependency variants (#65).
* With `backend`, `renvvv_update()` stages updates in a library linked to the
  installed packages: `renv::update()` first, then bounded pak splitting,
  native update and a native install of absent identities from their recorded
  source and ref. Installed GitHub, git and Bioconductor packages are updated
  from their remotes, including same-version commit changes. Before
  publication, changed packages and every previously usable dependent must
  still be usable; changes that would break them are held back (`held_back`).
  Skipped packages and the renv pin are never changed, even transitively.
  Every final change, requested or transitive, is also checked against the
  installed package it replaces: one that would downgrade it or change its
  source (a GitHub, git or Bioconductor package replaced from a repository,
  for example) is held back. Ordinary repositories (CRAN, mirrors, RSPM,
  r-universe) count as one source, since installs record them inconsistently.
  Publication swaps entries with backup and
  rollback; if a rollback itself fails, its backups are moved beside the
  library and named in the error rather than cleaned up. Failed upgrades keep
  the previous installation and the lockfile is not written (#65).
* With `backend`, a restore that cannot use the staged engine runs the
  standard restore exactly: it no longer falls back to installing missing
  packages by name (an unpinned version), and with `details = TRUE` its
  status is `complete` only when every non-skipped locked record is installed
  at its locked version (and commit, where locked) (#65).
* Target libraries are resolved the same way with or without `details`, so
  `details = TRUE` and `FALSE` make the same decisions (#65).
* Declare the `stats` import already used for result reporting.

# renvvv 0.7.0

# renvvv 0.6.0

# renvvv 0.5.1

* Fix stray `lockfile_packages` argument passed to `.renv_install_remaining()`
  during `renvvv_update()` and fallback installs.

# renvvv 0.5.0

* Fix compatibility with older `renv` versions (e.g. `renv 1.0.3`) that do not
  accept the `transactional` argument in `renv::restore()`.
* Add scoped speed options (`prefer_binaries`, `ncpus`, `use_pak`) across
  `renvvv_restore()`, `renvvv_update()`, `renvvv_restore_and_update()`, and
  `renvvv_install()` to prefer Posit Package Manager binaries on Linux, enable
  HPC-safe parallel source compilation, and optionally use `pak`.
* Replace full-library `utils::installed.packages()` scans and namespace loading
  loops with O(1) `find.package()`/`DESCRIPTION` lookups, reuse parsed lockfile
  data, skip redundant install passes after complete restores, and skip
  already-up-to-date CRAN packages during updates.
* Add topological dependency-level batching for fallback restores/installs and
  fix individual GitHub package restoration to pass package names to
  `renv::restore()`.

# renvvv 0.1.1

* Initial CRAN submission.
* `renvvv_restore()`: Restores packages from the lockfile, continuing past
  individual failures and retrying them individually.
* `renvvv_update()`: Updates packages to their latest available versions,
  continuing past individual failures.
* `renvvv_restore_and_update()`: Combines restore and update in sequence.
