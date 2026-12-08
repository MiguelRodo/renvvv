# Copilot instructions

Read and follow the repository-root `AGENTS.md` before making changes. It is the canonical source for scope, architecture, testing and release policy.

For R-specific guidance see `.github/instructions/r-coding-standards.instructions.md` and `.github/instructions/testing.instructions.md`. The current API is defined by `NAMESPACE`; use the actual source and tests, not obsolete function names. Prioritise safe best-effort provisioning and reuse public renv functionality.

For GitHub Actions agent sessions, `.github/workflows/copilot-setup-steps.yml` prepares the Linux development environment. Check the session setup logs and report unavailable tools, skipped checks and untested platforms. A successful setup is not a successful test suite; never claim checks passed without running them.
