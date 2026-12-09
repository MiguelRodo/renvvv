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
