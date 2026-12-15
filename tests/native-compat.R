library(renvvv)
# R CMD check's startup file has already run. It is relative to tests/ and
# cannot be read by child R processes building fixtures in temp directories.
Sys.unsetenv("R_TESTS")
source("testthat/helper-recovery-fixture.R")
cat(R.version.string, "| renv", as.character(packageVersion("renv")), "\n")
local({
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  old <- c(CRAN = fx$old)
  new <- c(CRAN = fx$new)
  options(repos = old, renv.config.repos.override = old, pkgType = "source", Ncpus = 2L)
  # The fixture describes a CRAN-only project even when BiocManager is installed
  # in the runner library. Avoid carrying the runner's Bioconductor setting.
  if (is.function(renv::settings$bioconductor.enabled)) {
    renv::settings$bioconductor.enabled(FALSE, project = sb$project)
  }
  pkgs <- c("dcUp", "dcFail", "dcStay")
  version <- function(package) .recovery_run_fixture(sb$library, package)
  record <- function(package) {
    list(Package = package, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  }
  lockfile <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = old),
    Packages = stats::setNames(lapply(pkgs, record), pkgs)
  ), lockfile)
  tooling <- .libPaths()
  prior <- setwd(sb$project)
  on.exit(setwd(prior), add = TRUE, after = FALSE)
  options(renv.config.sandbox.enabled = FALSE, renv.config.auto.snapshot = FALSE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  sb$library <- renv::paths$library(project = sb$project)
  dir.create(sb$library, recursive = TRUE, showWarnings = FALSE)
  target <- list(project = sb$project, library = sb$library)
  renv::load(project = sb$project, quiet = TRUE)
  .libPaths(c(.libPaths(), tooling))
  before_paths <- .libPaths()
  before_pak <- getOption("renv.config.pak.enabled")
  before_pak_env <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  elapsed <- function(label, expr) {
    time <- system.time(result <- force(expr))[["elapsed"]]
    cat(label, time, "seconds, status", result$status, "\n")
    result
  }
  # Cold install guarantees a source acquisition. Repeat with a fresh project
  # library and a missing repository to measure an offline cache restore.
  cold <- elapsed("Cold install:", renvvv_install(
    pkgs, args_install = target, backend = "native", details = TRUE, prefer_binaries = FALSE
  ))
  stopifnot(cold$status == "complete", version("dcUp") == "1.0.0")
  lock <- renv::lockfile_read(lockfile)
  lock$Bioconductor <- NULL
  cached <- renvvv_cache_list(pkgs)
  for (pkg in pkgs) {
    lock$Packages[[pkg]]$Hash <- cached$hash[match(pkg, cached$package)]
    desc <- packageDescription(pkg, lib.loc = sb$library)
    # A source build may record only RemoteRepos. Keep the fixture's
    # original label when no Repository field is installed.
    stopifnot(old[[1L]] %in% c(desc$RemoteRepos, desc$Repository) ||
              identical(desc$Repository, "CRAN"))
    if (!is.null(desc$Repository)) lock$Packages[[pkg]]$Repository <- desc$Repository
    lock$Packages[[pkg]]$Requirements <- "R"
  }
  renv::lockfile_write(lock, lockfile)
  lock_md5 <- tools::md5sum(lockfile)
  unlink(file.path(sb$library, pkgs), recursive = TRUE)
  file_scheme <- if (.Platform$OS.type == "windows") "^file:///" else "^file://"
  old_path <- sub(file_scheme, "", fx$old)
  stopifnot(file.rename(old_path, paste0(old_path, "-offline")))
  offline <- fx$old
  options(repos = c(CRAN = offline), renv.config.repos.override = offline)
  warm <- elapsed("Warm restore:", renvvv_restore(
    backend = "native", details = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE
  ))
  if (warm$status != "complete") str(warm$packages, max.level = 3)
  stopifnot(warm$status == "complete", version("dcUp") == "1.0.0")
  options(repos = new, renv.config.repos.override = new)
  update <- elapsed("Update with failed sibling:", renvvv_update(
    args_update = target, backend = "native", details = TRUE, prefer_binaries = FALSE
  ))
  stopifnot(update$status == "partial", version("dcUp") == "2.0.0", version("dcFail") == "1.0.0",
            version("dcStay") == "1.0.0")
  repeat_update <- elapsed("Repeat update:", renvvv_update(
    args_update = target, backend = "native", details = TRUE, prefer_binaries = FALSE
  ))
  stopifnot(repeat_update$status == "partial", version("dcUp") == "2.0.0")
  unlink(file.path(sb$library, "dcUp"), recursive = TRUE)
  combined <- elapsed("Combined restore and update:", renvvv_restore_and_update(
    args_restore = list(repos = old), args_update = target,
    backend = "native", details = TRUE, prefer_binaries = FALSE
  ))
  stopifnot(combined$phases$restore$status == "complete", combined$phases$update$status == "partial",
            version("dcUp") == "2.0.0", version("dcFail") == "1.0.0",
            identical(tools::md5sum(lockfile), lock_md5), identical(.libPaths(), before_paths),
            identical(getOption("renv.config.pak.enabled"), before_pak),
            identical(Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA), before_pak_env))
})
