## Distribution and checks

The public CRAN package, archive and check-result pages returned HTTP 404 on
2026-12-11. The earlier repository issues contain public preparation work.
Local incoming checks report `New submission`.

The final 0.9.0 source archive built with its vignette on Linux R-devel
(2026-12-10 r91052) using released renv 1.3.1 and cli 3.6.6. It completed
`R CMD check --as-cran` with `NOT_CRAN` unset, zero errors, zero check
warnings and two notes. The Docker run had networking disabled and set
`_R_CHECK_CRAN_INCOMING_REMOTE_=false` for the remote incoming metadata
check. The notes reported that the check could not verify the clock or
reach the repository index. The tests took 374 seconds wall time. Testthat
reported 838 passes, 49 skips, seven fixture warnings and zero failures.
The PDF and HTML manuals, examples and vignette checks passed. The same
archive installed and loaded offline using only its Imports and standard R
packages. The CPU regression checks a real isolated worker with and without
the check-time limit.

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
