# Copilot topic instructions

The repository-root [AGENTS.md](../../AGENTS.md) is canonical. The [repository-wide Copilot instructions](../copilot-instructions.md) point to it; these files add only path-specific R and test guidance.

| File | Applies to |
| --- | --- |
| r-coding-standards.instructions.md | **/*.R |
| testing.instructions.md | tests/**/* |

Keep instructions concise and aligned with the current source and CI. Preserve valid YAML `applyTo` frontmatter. Do not duplicate root guidance or retain obsolete examples.
