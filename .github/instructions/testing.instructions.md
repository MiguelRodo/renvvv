---
applyTo: "tests/**/*"
---

# Testing standards

Follow root AGENTS.md. Use testthat edition 3 and existing temporary-project helpers in `tests/testthat/helper-renv-project.R`.

- Test user-visible outcomes and actual installed state, not function existence or an invisible TRUE alone.
- Use deterministic local package fixtures where practical; isolate cache, library, project, environment and working directory. Clean up on success and failure.
- Cover independent package successes after failures, dependency/version constraints and fallback, plus preservation of existing libraries and lockfiles. Exercise real cache reuse offline for cache changes; mocks alone cannot verify filesystem links.
- Skip unavailable external resources only with a clear reason; do not interpret skipped tests as successful platform/backend validation.
- Run `devtools::test(filter = "restore")` (substitute the relevant filter) during iteration and `devtools::test()` for the full suite.
