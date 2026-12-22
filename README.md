# renvvv

<!-- badges: start -->

[![R-CMD-check](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/MiguelRodo/renvvv/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/MiguelRodo/renvvv/graph/badge.svg)](https://app.codecov.io/gh/MiguelRodo/renvvv)
<!-- badges: end -->

Use **renvvv** to get an R project running when a package fails to install.
It wraps [renv](https://rstudio.github.io/renv/), keeps installing independent
packages, retries failures and reports what still needs attention.

**[Documentation](https://miguelrodo.github.io/renvvv/)** ·
[Getting started](https://miguelrodo.github.io/renvvv/articles/getting-started.html) ·
[Release notes](NEWS.md) · [Downloads](https://github.com/MiguelRodo/renvvv/releases/tag/v0.17.0)

## Choose how to run it

- **From a terminal**, [install the renv3 CLI](#install-the-renv3-cli).
  It includes its own copy of renvvv so you can work on a project without
  adding a dependency to it.
- **From R**, install the renvvv package [outside renv](#install-the-r-package-outside-renv)
  or [inside your project](#install-the-r-package-in-an-existing-renv-project).
  Use this option for scripts or to explore the results in R.

Both options require R 4.0 or later. You only need one to [try setup](#set-up-a-project).

Already installed? Run `renv3 setup` or `renvvv::renv3_setup()` in a trusted
project. **Setup writes a snapshot by default**, even after partial success.

### Install the renv3 CLI

Check that `Rscript --version` works in your terminal. If your image already
provides renv3 0.17.0, [skip to setup](#set-up-a-project). The release includes
an R installer and prebuilt commands for three platforms.

On **Linux x86-64**, including WSL and Linux devcontainers, run the
following in a shell with `curl` and `tar`. On **Apple silicon macOS**,
change `linux-amd64` to `darwin-arm64`.

```sh
target=linux-amd64
bundle=$(mktemp -d)
curl -fL "https://github.com/MiguelRodo/renvvv/releases/download/v0.17.0/renv3-$target.tar.gz" -o "$bundle/renv3.tar.gz" &&
  tar -xzf "$bundle/renv3.tar.gz" -C "$bundle" &&
  Rscript --vanilla "$bundle/install.R" --prefix "$HOME/.local"
export PATH="$HOME/.local/bin:$PATH"
renv3 --version
renv3 doctor
```

On **Windows x86-64**, use PowerShell with `tar.exe` available.

```powershell
$bundle = New-Item -ItemType Directory -Path (Join-Path $env:TEMP ([guid]::NewGuid().ToString()))
$archive = Join-Path $bundle.FullName "renv3.tar.gz"
Invoke-WebRequest "https://github.com/MiguelRodo/renvvv/releases/download/v0.17.0/renv3-windows-amd64.tar.gz" -OutFile $archive
tar.exe -xzf $archive -C $bundle.FullName
Rscript.exe --vanilla (Join-Path $bundle.FullName "install.R") --prefix "$HOME\.local"
$env:Path = "$HOME\.local\bin;$env:Path"
renv3 --version
renv3 doctor
```

The PATH change lasts for this terminal. Add the same `bin` directory to
your shell startup file or Windows user PATH to keep it. The installer
reuses `renv`, `cli` and `jsonlite` or downloads missing packages from CRAN.
See [installation options](https://miguelrodo.github.io/renvvv/articles/getting-started.html)
for offline use, upgrades and optional pak support.

### Install the R package outside renv

Start a fresh R session outside an activated project. The release
archive needs two CRAN packages, `renv` and `cli`.
Install them first because `repos = NULL` skips dependency resolution.

```r
install.packages(c("renv", "cli"), repos = "https://cloud.r-project.org")
install.packages(
  "https://github.com/MiguelRodo/renvvv/releases/download/v0.17.0/renvvv_0.17.0.tar.gz",
  repos = NULL, type = "source"
)
packageVersion("renvvv")
```

### Install the R package in an existing renv project

Open the trusted project in a fresh R session with its usual profile
active. If startup files were disabled, run `source("renv/activate.R")`
from the project root first. Check that `renv::project()` points to the
intended project. The project's renv installs renvvv and its required
dependencies into the active library.

```r
renv::project()
renv::install("MiguelRodo/renvvv@v0.17.0", prompt = FALSE, lock = FALSE)
packageVersion("renvvv")
find.package("renvvv")
```

With renv's default settings this leaves `renv.lock` unchanged.
If you have enabled `renv.config.auto.snapshot`, interactive renv sessions
can still snapshot automatically. Check the diff. If renvvv is part of the analysis,
declare it in the project and review a separate `renv::snapshot()` when
you are ready to record the change.

## Set up a project

Open a trusted project directory, such as a freshly cloned analysis.
Setup initialises renv if needed, tries locked versions first,
scans for missing dependencies and checks the resulting library.

**In v0.17.0, setup writes a snapshot by default. Even a partial run can
change `renv.lock`.** To install packages and skip the snapshot, use the
following command in a terminal.

```sh
renv3 setup --no-snapshot
```

In R, the equivalent call also gives you a report to inspect.

```r
result <- renvvv::renv3_setup(snapshot = FALSE)
result$status
result$phases$verify$unresolved
```

If a package failed, check the reported cause, fix it and rerun setup.
When you want to record verified dependencies, run `renv3 setup` or
`result <- renvvv::renv3_setup()`. Setup keeps unresolved existing records.
Review the lockfile diff before committing.

### Investigate a partial restore

Start with `result$phases$verify$unresolved`. It lists the remaining
requirements and their causes. A package blocked by a dependency may
recover once you fix that dependency. To see earlier failures, including
ones that recovered, inspect the attempts in order.

```r
restore <- result$phases$restore
lapply(restore$attempt_log, function(x) {
  x[c("id", "backend", "strategy", "state", "elapsed", "diagnostics")]
})
```

For a standalone restore, use `restore <- renvvv::renv3_restore(details = TRUE)`.
Look in each entry of `restore$packages` for `recovery$planned_source`,
`recovery$error`, `recovery$blocked_by` and `attempt_ids`. A planned
source describes the candidate chosen before installation. Check
`acquisition` and `outcome` for the result.

To keep filtered native failure messages after R exits, set
`RENVVV_LOG_DIR` to an existing private directory before running setup or
restore. Each failed native batch with recognized diagnostics writes a
separate file. Raw installer output can contain credentials and is discarded.

Compare `result$library` with `.libPaths()[1]` before interpreting
`renv::status()`. Setup preserves the calling session's library paths.

## Choose a different task

Run one command from the project root. The R examples use `library(renvvv)`.

| Goal | Terminal | R |
| --- | --- | --- |
| Compare the library with the lockfile | `renv3 status` | `renv3_status()` |
| Restore locked packages, trying exact versions first | `renv3 restore` | `renv3_restore(details = TRUE)` |
| Require exact records, leaving failures unresolved | `renv3 restore --exact` | `renv3_restore_exact()` |
| Discover dependencies and allow compatible versions immediately | `renv3 populate` | `renv3_populate()` |
| Set up, update packages and snapshot | `renv3 setup --update` | `renv3_setup(update = TRUE)` |

Both restore modes require a lockfile and stay within it. Restore and
populate leave the lockfile unchanged. A successful run can include
permitted substitutions. Check `result$lockfile_fidelity` in R or
`lockfile_fidelity` in the output of `renv3 setup --no-snapshot --json`
before assuming the library matches the original lockfile.

## Learn more

- [Choose a workflow](https://miguelrodo.github.io/renvvv/articles/workflows.html) or [set package pins and limits](https://miguelrodo.github.io/renvvv/articles/policy.html).
- [Use shared caches](https://miguelrodo.github.io/renvvv/articles/provisioning.html) and [configure package sources](https://miguelrodo.github.io/renvvv/articles/providers.html).
- [Look up functions](https://miguelrodo.github.io/renvvv/articles/reference.html) or [check compatibility](https://miguelrodo.github.io/renvvv/articles/compatibility.html).
- [Reuse a site library or build a self-contained image](https://miguelrodo.github.io/renvvv/articles/site-runtime.html).
