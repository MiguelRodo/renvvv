# renv3

Restore a trusted R project from the terminal. The two executable names
`renv3` and `renvvv` run the same Rust code. Rscript runs the R package
in a separate process with startup files disabled. You do not need to open
an R session or add renvvv to the analysis project. Installing packages
can run third-party code, so check unfamiliar projects and sources first.

## Install

Install R and put Rscript on PATH. Choose a [release](https://github.com/MiguelRodo/renvvv/releases)
containing a CLI archive for your system. Versions through v0.13.0 have
only the R package. The release targets are Linux x86-64 (including WSL),
Apple silicon macOS and native x86-64 Windows. Extract the archive into
an empty directory and run the installer there. For example, on Linux:

```sh
tar -xzf renv3-linux-amd64.tar.gz
Rscript --vanilla install.R
export PATH="$HOME/.local/bin:$PATH"
renv3 --version
renv3 doctor
```

On Windows use `tar -xzf renv3-windows-amd64.tar.gz` in PowerShell.
The installer accepts `--prefix DIR` on every platform. Put the printed
bin directory on your PATH. No administrator access, Bash, Rust compiler
or symbolic links are needed to install the release.

The installer stages both commands and the bundled renvvv package under
the selected prefix (default `~/.local`). It reuses installed renv, cli and
jsonlite packages and can download missing dependencies from R repositories.
Use `--offline` to require local dependencies. Re-run with the new bundle
to upgrade the CLI or use `--remove` with the same prefix to uninstall it.
Conflicting command names and modified installations are refused.

## Restore a project

```sh
cd my-analysis
renv3 restore
renv3 restore --profile work
renv3 --project "../another analysis" restore --profile work --json
```

A plain `renv3 restore` uses the same exact policy as
`renvvv::renv3_restore_exact()`. With pak 0.11.2, callr, fs and jsonlite
available, it can run a verified, pinned build of upstream renv in a
temporary library. It checks installed packages and the renv cache before
downloading tools. Fully warmed restores need no bootstrap. For repeated
cold runs, set `RENVVV_PROVISION_RENV=true` to keep that build in the user
cache. Set `RENV_CONFIG_PAK_ENABLED=false` to use native renv, for
example on an offline machine.

In mixed lockfiles, pak can install batches of repository packages with
eligible dependencies. Native renv handles pinned Git sources, selected
archives, Bioconductor packages and recovery. A failed pin stays unresolved.

Installation progress goes to stderr. You see the current package or batch
size and backend, with an elapsed time update every 15 seconds during
quiet stages. Short attempts can finish between updates. Use
`renv3 restore --json > restore.json` to save the final report while
watching progress. The summary lists the selected backend separately from
the installers that actually ran. A cache hit can need no installer. The
JSON report includes `effective_backends` and, for an isolated renv build,
`provisioner`.

Each invocation selects one lockfile. An explicit profile takes precedence
over RENV_PROFILE and the saved renv/profile selection. Otherwise the root
renv.lock is used. Restore requests locked versions and sources, including
Git pins, and leaves the lockfile alone. The project's own renv package
is excluded from the exact restore. A reported `renv_pin` with action
`skipped` means the CLI left that pin alone, even in a fresh library. It creates the target library
when needed. A missing lockfile is an error. Check the result for unresolved
packages before running your analysis.

| Command | Effect |
| --- | --- |
| `restore --relaxed` or `populate` | Allow compatible upgrades and discover missing dependencies. Without a lock this can initialise renv and write startup files. No snapshot. |
| `install dplyr ggplot2` | Install package references into the selected target. |
| `update` or `restore --update` | Update packages, optionally restoring first. No automatic snapshot. |
| `upgrade` | Explicitly run renv's own upgrade on an existing local project library and lock. This can rewrite the selected lockfile, shared activation script and startup files. Review the diff before committing. |
| `init` | Initialise a project. Add `--snapshot` to request a lockfile. |
| `snapshot [PACKAGE ...]` | Write a complete lockfile or report incomplete results separately. Ordinary projects use the Rscript library search path. |
| `status` | Inspect installed versions, lock records and discovered dependencies. This does not test namespace loadability. |
| `prewarm` | Populate the cache using a disposable library. |
| `cache list [PACKAGE ...]` | List installed cache entries. |
| `doctor` | Inspect versions and effective paths in the new Rscript process. |

Use `--rscript PATH` to select R and `--tool-library DIR` or
`RENV3_TOOL_LIBRARY` to select a compatible renvvv installation. By default
the installed commands find `../lib/renv3` beside the bin directory. Tools
must be built for the selected R. A new process cannot inspect packages
attached in another interactive session.

With a lockfile, status inspects the restore target even before it exists.
To compare a standalone snapshot with your ordinary R library instead,
pass that library explicitly. Use `--library DIR` for an explicit target, repeatable in search order for
status and snapshot. Use `--cache DIR` for a cache root. Install, update and
prewarm accept `--backend native|auto|pak`. Install, update and upgrade
accept repeated `--repo NAME=URL`. Without an explicit repository, upstream
renv upgrade may consult GitHub for a development version. Use repository
URLs without embedded credentials. Restore uses the project's locked sources.
Operations that can rewrite renv infrastructure require the standard
project-local renv directory. Linked startup files are refused before
initialisation. Use a dedicated package library outside the tool library.

For disconnected systems, stage the matching bundle and dependencies, install
with `--offline` and use the same writable cache root for prewarm and restore.
A warmed operation needs no tool bootstrap. Missing packages can still cause
network requests. Keep existing container lifecycle and mount commands in
DevContainerFeatures. Use `renv3 restore` for an exact restore and
`renv3 init --snapshot` for explicit initialisation with a snapshot.

## Automation

`--json` writes one JSON object with protocol 1, a status and operation-specific
fields. Read `packages` for detailed outcomes. Exit 0 means the requested
operation completed, 2 means a partial or failed package result, and 1 means
a fatal input, configuration or execution error. Inventory completion does
not imply the environment matches its lockfile. Avoid concurrent writers
to a project and inspect the project after interruption.

## Development

From the repository root use Rust 1.88 or later, Rscript, renv, cli and
jsonlite. The optional **renv3 CLI** devcontainer uses the shared
[projcli image v1.1.0](https://github.com/MiguelRodo/devcontainers/tree/projcli).
The default R container remains available.

```sh
cargo build --locked --manifest-path cli/Cargo.toml
export RENV3_TEST_TOOL_LIBRARY="$(mktemp -d)"
R CMD INSTALL -l "$RENV3_TEST_TOOL_LIBRARY" .
export RENV3_TOOL_LIBRARY="$RENV3_TEST_TOOL_LIBRARY"
cli/target/debug/renv3 --help
cargo test --locked --manifest-path cli/Cargo.toml
```

See the [CLI workflow](../.github/workflows/cli.yml) for release packaging,
installer tests and the local upgrade fixture.
