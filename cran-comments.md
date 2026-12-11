## Distribution and checks

The public CRAN package, archive and check-result pages returned HTTP 404 on
2026-12-11. The earlier repository issues contain public preparation work.
Local incoming checks report `New submission`.

The 0.9.0 rebase before the worker CPU cap built with its vignette. On Linux
R 4.6.2 with released renv 1.3.1 and `NOT_CRAN` unset, the source archive
completed `R CMD check --as-cran` with zero errors, zero check warnings and
the `New submission` NOTE. Its test phase took 475 seconds wall time and
passed 832 testthat assertions with 49 skips and seven fixture warnings.
The regression for the CPU cap runs on the installed package and checks a
real isolated worker with and without the check-time limit.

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

The R API and source archive are distributed independently of the planned Go
CLI and its binaries.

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
