# renvvv (development version)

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
