# Agent instructions for renvvv

## Purpose and boundaries

`renvvv` wraps renv for resilient, best-effort R package provisioning, especially shared-cache devcontainer builds and workspace initialisation. A recoverable package failure should not stop independent packages being attempted. Exact reproducibility remains renv's responsibility; never silently change a project's lockfile or claim a partial environment is a reproducible restore.

- Use public renv APIs and existing helpers before introducing custom cache, dependency or installation logic. Verify behaviour against the installed renv version; do not assume that current upstream APIs exist in older versions.
- Ordinary restores try exact pins first, then compatible newer alternatives only for unresolved requests. Keep verified successes, Git and release pins, explicit policies and the strict restore helper intact. Report substitutions and preserve lock bytes.
- Distinguish recoverable package failures from invalid configuration, bootstrap failures and unsafe filesystem operations. Report missing, failed and skipped packages accurately. Existing functions may return invisible TRUE after attempting a partial operation; do not treat that as proof that all packages were installed.
- Preserve working libraries, project/profile selection and explicit target libraries. Restore temporary options, environment variables, working directory and library paths on exit. Avoid modifying shared cache entries or damaging links/junctions.
- Coordinate container integration with MiguelRodo/DevContainerFeatures (renv-cache). R 4.0.0 is the lower-bound target for that feature's compatibility investigation, not a claim that every current renv/renvvv dependency works on that version. Test and document supported combinations.

## Code and documentation

- Prefer `renv3_*` in new examples. The package is still `renvvv`. Keep `renvvv_*` aliases callable with identical arguments, defaults and behavior. Check both names through installed help and test exports against NAMESPACE. Verify that the target release provides an entry point before recommending it.
- Keep development population and exact restoration distinct. Test new projects, stale locks, missing dependencies, minimum versions and pinned Git origins. Population must not snapshot. An exact restore must require a lock and exclude newly discovered packages.
- Main source: `R/install.R`, `R/restore.R`, `R/explicit_restore.R`, `R/update.R`, `R/restore_and_update.R`, `R/renv_helpers.R`. Use existing lockfile/profile and activation helpers. Respect interactive confirmation before project activation.
- Use 2-space indentation, `<-` for assignment, snake_case, `renv3_` for new public functions, and a leading dot for private helpers. Prefer namespace-qualified calls; guard optional Suggests with `requireNamespace()`. Use cli alerts for user-facing diagnostics.
- Document public API changes with roxygen2 and regenerate NAMESPACE/man pages with `devtools::document()`. Do not hand-edit generated files. Keep examples safe and avoid automatic dependency installation from ordinary package code.

## Development and validation

Run from the package root in an isolated environment. Copilot's setup workflow installs system and R check dependencies. For local setup, follow `.github/workflows/copilot-setup-steps.yml` and `DESCRIPTION`.

```r
devtools::test(filter = "restore") # focused iteration
devtools::test()                   # full package tests
devtools::document()               # when roxygen or exports change
devtools::check()                  # package-level verification
```

For non-trivial behaviour, add a regression that would fail without the fix. Use temporary projects, libraries, cache paths and small deterministic local packages. Test actual installed version/source, dependency availability and package loadability, not just existence or a TRUE return. Test a broken package alongside independent successful ones. Test cold/warm and offline cache paths where relevant; distinguish cache hits from downloads. Run Windows/Linux CI for changes to links, paths, cache or rollback. Avoid real credentials and shared user libraries in tests.

Consult the current R-CMD-check and coverage workflows for the CI matrix. Report actual R/renv/pak versions, commands, failures, warnings and skips. Do not mark a check successful when it was not run or skipped. Instructions-only changes do not require regenerating package docs or running an unrelated full package check; validate any changed workflow.

## Changes and releases

Keep each PR focused and link relevant issues. Do not change DESCRIPTION version or publish a release as part of routine implementation. The separate `r-prepare-release.yml` workflow prepares a version-bump branch; merging its PR triggers `r-version-release.yml`. Preserve existing stable and floating release tags.

## Working style

Read `.agents/skills/ponytail/SKILL.md` for coding, review and implementation design. Apply **full** by default; **ultra** only when explicitly requested. Repository-specific safety, validation, and compatibility requirements take precedence.

## Engineering principles

Optimise for operational simplicity, reliability, reproducibility and
recoverability. Assume capable coding agents will maintain the
implementation. Additional implementation complexity is acceptable when
it demonstrably improves these properties or reduces human intervention.
Prefer the simplest design that achieves those outcomes. Avoid unnecessary
coupling, dependencies and failure modes. Preserve deliberate safeguards
unless they are redundant, obsolete or better addressed by a simpler design.

Keep scientific assumptions, statistical methods, data transformations
and analytical decisions transparent, independently testable and
understandable to human researchers.
