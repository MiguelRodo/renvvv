## Distribution and checks

The public CRAN package, archive and check-result pages returned HTTP 404 on
2026-12-11. The earlier repository issues contain public preparation work.
Local incoming checks report `New submission`.

The [0.11.0 version branch](https://github.com/MiguelRodo/renvvv/actions/runs/49012768227/job/150755753413)
built and passed R-devel `R CMD check --as-cran` on Linux. The only note was
`New submission`. The package is not on CRAN. This result predates the last
NFS and test fixture changes. Repeat on the final submission archive.

The Linux R-devel job builds the source archive, unsets `NOT_CRAN`, runs
`R CMD check --as-cran` and uploads the archive and results. The release
matrix covers Linux, macOS and Windows with released dependencies. Local
fixtures cover native failure, restore, update and combined operations.
[Package checks](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml)

The coverage workflow exercises the verified development engine and cold
pak regression. Its **Exercise the live CRAN and GitHub repositories**
manual input enables live tests. The manual run on the original #83 head
passed 1,002 assertions with 11 fixture warnings and two skips.
[Live integration check](https://github.com/MiguelRodo/renvvv/actions/runs/48567204753)

The package can be installed and loaded with only renv and cli in addition to
R's standard packages. Native provisioning uses released renv APIs. The
optional isolated worker selects and downloads an engine when explicitly
requested or approved. Project init and cache purge are explicit operations
that write to the project or cache the caller selects. Implicit activation
requires a lockfile within the working project, following #87.

The source archive contains the R package only.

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
