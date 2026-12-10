## Distribution and checks

The public CRAN package, archive and check-result pages returned HTTP 404 on
2026-12-10. The earlier repository issues concern preparation. They do not
contain public CRAN feedback.

This branch checks the R source tarball with released dependencies on Linux,
macOS and native Windows. The ordinary check uses local fixtures. The
experimental cache-aware renv and cold-pak regression run in the coverage
workflow. Live CRAN and GitHub tests use the optional **Exercise the live CRAN
and GitHub repositories** input on that workflow.

The package can be installed and loaded with only renv and cli in addition to
R's standard packages. Loading the package has no provisioning hook. Native
provisioning uses released renv APIs. The optional isolated worker selects and
downloads an engine only when explicitly requested or approved. It checks
whether a selected renv contains the necessary pak cache feature. Project init,
cache purge, and historical implicit project activation are mutable operations.
The ambient-lockfile activation issue remains a submission review item when
the current directory differs from the override's project.

The R package source tarball contains no Go toolchain or CLI binary. The Go
CLI is distributed separately once available.

## Pre-submission checklist

- Run `R CMD build .` and inspect the resulting archive, including the built
  vignette and the absence of backups, check artifacts, CLI files and binaries.
- Run `R CMD check --as-cran <tarball>` with released R and R-devel, recording
  errors, warnings and notes. Use the native Windows and macOS jobs for
  platform checks.
- Verify that the tarball can be installed with only its Imports. Exercise
  tests and examples without GitHub credentials or external network access.
  Keep loopback available for renv's local worker processes.
- Exercise the live repository and development-engine checks separately.
  Verify public package status and reverse dependencies before submission.

[CRAN policy](https://cran.r-project.org/web/packages/policies.html) ·
[CRAN submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html)
