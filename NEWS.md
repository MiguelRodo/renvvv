# renvvv (development version)

* Add `backend = "auto"`, `"pak"` or `"native"` to `renvvv_install()`,
  `renvvv_restore()`, `renvvv_update()` and `renvvv_restore_and_update()`.
  The backend is set for the call only; pak need not be enabled in
  `.Renviron`, `.Rprofile` or project settings. `"auto"` selects pak only with
  pak >= 0.11.2 and a renv whose pak backend keeps the installed-package cache
  (rstudio/renv#2518, currently renv's development branch), and respects an
  explicit opt-out. The default (`backend = NULL`) and `use_pak` are unchanged
  (#65).
* With `backend`, `renvvv_restore()` uses a staged restore consolidated from
  MiguelRodo/DevContainerFeatures#333 for lockfiles of repository records:
  whole pak batch, conflict-informed partitioning from repository metadata
  and bounded bisection (`split_depth`), native fallback, publication of
  verified absent packages only, and independent checks of version,
  per-record repository origin, dependency compatibility and provenance, and
  namespace loadability. `relaxed = TRUE` also accepts reported
  same-repository alternatives; `skip_incompatible = TRUE` limits relaxed
  publication without reducing cache coverage (#65).
* Add `renvvv_prewarm()` to build and verify lockfile packages into the renv
  cache in disposable libraries, including conflicting dependency variants (#65).
* With `backend`, `renvvv_update()` starts with `renv::update()`, then retries
  outstanding requests with bounded pak splitting, native update and a
  targeted native install of absent identities by their recorded source.
  Already-current or newer packages are never requested, failed upgrades keep
  the previous installation, and the lockfile is not written (#65).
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
