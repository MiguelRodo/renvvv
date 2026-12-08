---
applyTo: "**/*.R"
---

# R coding standards

Follow root AGENTS.md. Use namespace-qualified public renv APIs where possible; version-gate newer functionality if needed. Do not install optional packages silently from package source.

- Use two spaces, `<-`, snake_case, `renvvv_` for new exports and a leading dot for internal helpers. Preserve existing aliases.
- Document public arguments, defaults, error/partial-success semantics and returns in roxygen2. Regenerate docs and NAMESPACE after changes.
- Isolate library, option, environment and project changes. Test error handling and cleanup. Avoid treating a recoverable installation failure as a reason to discard successful independent packages, or treating partial success as exact reproducibility.
