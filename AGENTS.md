# Agent instructions for renvvv

## Purpose and boundaries

`renvvv` wraps renv for resilient, best-effort R package provisioning, especially shared-cache devcontainer builds and workspace initialisation. A recoverable package failure should not stop independent packages being attempted. Exact reproducibility remains renv's responsibility; never silently change a project's lockfile or claim a partial environment is a reproducible restore.

- Use public renv APIs and existing helpers before introducing custom cache, dependency or installation logic. Verify behaviour against the installed renv version; do not assume that current upstream APIs exist in older versions.
- Apply common package controls across R and the CLI. Select roots with `packages` and remove direct requests with `exclude`. Required dependencies may still be included. A hard `skip` prohibits installation and modification even for dependencies, although a compatible existing package may satisfy a requirement. Keep policy separate from lockfile identities.
- Default to minor movement for development population and relaxed restore, and allow major movement for update. A necessary transitive upgrade can cross the implicit default only. Respect explicit global and package bounds, hard pins and skips. Describe why the change was necessary.
- Report environment usability, fidelity to the original lockfile, mandatory policy compliance and snapshot outcome independently. Permitted substitutions may satisfy a request without reproducing the original lock. Never recompute fidelity against a newly written snapshot.
- Strict restore requires the lockfile, installs only exact records and never expands project scope. Ordinary restore attempts exact versions first. During recovery a previously successful prerequisite may move only if a requested package needs a compatible upgrade within the lockfile. Populate, relaxed restore and setup also consider discovered project requirements.
- Prefer available compatible versions and minimise changes. Preserve Git commits, Bioconductor releases, repository restrictions and the project renv pin. Stage affected packages together and verify existing dependants before accepting replacements. Roll back a failed group, keep independent successes and report each substitution and its cause.
- Restore and populate preserve lockfile bytes. Setup snapshots verified results by default, retains unresolved existing records and honours `--no-snapshot`. Only explicit setup `--update` requests broader package updates and only explicit upgrade changes a project's existing renv pin.
- Distinguish recoverable package failures from invalid configuration, bootstrap failures and unsafe filesystem operations. Report missing, failed and skipped packages accurately. Existing functions may return invisible TRUE after attempting a partial operation; do not treat that as proof that all packages were installed.
- Preserve working libraries, project/profile selection and explicit target libraries. Restore temporary options, environment variables, working directory and library paths on exit. Avoid modifying shared cache entries or damaging links/junctions.
- Coordinate container integration with MiguelRodo/DevContainerFeatures (r-packages and legacy renv-cache). R 4.0.0 is the lower-bound target for that feature's compatibility investigation, not a claim that every current renv/renvvv dependency works on that version. Test and document supported combinations.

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

Check setup twice in separate processes for acquisition or verification
changes. For unchanged satisfied pins, assert zero installation attempts,
avoidable downloads and lockfile rewrites. Compare installed identities and
links. Retry unresolved requests and recheck changed inputs and loadability.
Record timings separately from deterministic assertions.

Consult the current R-CMD-check and coverage workflows for the CI matrix. Report actual R/renv/pak versions, commands, failures, warnings and skips. Do not mark a check successful when it was not run or skipped. Instructions-only changes do not require regenerating package docs or running an unrelated full package check; validate any changed workflow.

## Changes and releases

Keep each PR focused and link relevant issues. Do not change DESCRIPTION version or publish a release as part of routine implementation. The separate `r-prepare-release.yml` workflow prepares a version-bump branch; merging its PR triggers `r-version-release.yml`. Preserve existing stable and floating release tags.

## Working style

Read `.agents/skills/ponytail/SKILL.md` for coding, review and implementation design. Apply **full** by default; **ultra** only when explicitly requested. Repository-specific safety, validation, and compatibility requirements take precedence.

## Engineering principles

**Delegate by default. Verify the result. Recover selectively.**

Prefer public renv and pak interfaces. Choose a custom implementation when
evidence shows a worthwhile improvement in performance, reliability,
reproducibility, recoverability, functionality or usability. Weigh these
benefits against maintenance cost, complexity and failure modes. A custom
capability can be a permanent advantage of renvvv.

Keep [the upstream decision record](docs/upstream-decisions.md) current
when changing significant architectural decisions. Describe the supporting
evidence, trade-offs, validation and reasons to reassess the choice. Revisit
decisions when user needs, operating conditions or upstream capabilities
change. Retain, adapt or replace the implementation based on the evidence.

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
