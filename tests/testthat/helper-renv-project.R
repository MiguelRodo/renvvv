# Shared helpers for renv project testing
# This file is automatically loaded before tests run

# An empty local repository, so that no test queries the network.
.empty_repo <- local({
  repo <- NULL
  function() {
    if (is.null(repo)) {
      repo <<- tempfile("renvvv-empty-repo-")
      dir.create(file.path(repo, "src", "contrib"), recursive = TRUE)
      file.create(file.path(repo, "src", "contrib", "PACKAGES"))
    }
    paste0("file:///", sub("^/", "", normalizePath(repo, winslash = "/")))
  }
})

.remote_tests_enabled <- function() {
  identical(Sys.getenv("RENVVV_TEST_REMOTE"), "true")
}

.skip_unless_remote_tests <- function() {
  testthat::skip_if_not(.remote_tests_enabled(), "Set RENVVV_TEST_REMOTE=true to test live repositories")
}

# Helper to set up a temporary renv project with cache isolation
.setup_renv_project <- function(pkgs = NULL) {
  tmp <- tempfile("renvvv_test_")
  dir.create(tmp)
  old_wd <- setwd(tmp)
  old_libpaths <- .libPaths()
  vars <- c("RENV_CONFIG_PAK_ENABLED", "RENV_PATHS_LOCKFILE", "RENV_PATHS_ROOT",
            "RENV_PATHS_CACHE", "RENV_PATHS_SANDBOX", "RENV_PROJECT", "RENV_PROFILE",
            "R_PROFILE", "R_PROFILE_USER", "R_ENVIRON", "R_ENVIRON_USER",
            "R_LIBS", "R_LIBS_USER", "R_LIBS_SITE")
  old_env <- Sys.getenv(vars, unset = NA)
  # renv's sandbox replaces .Library in the session. The test has a private
  # project and cache already, so keep base R available across fixtures.
  old_options <- options(renv.config.ppm.enabled = FALSE, renv.config.sandbox.enabled = FALSE,
                         renv.config.auto.snapshot = FALSE)
  Sys.setenv(RENV_CONFIG_PAK_ENABLED = "FALSE",
             RENV_PATHS_LOCKFILE = file.path(tmp, "renv.lock"),
             RENV_PATHS_ROOT = file.path(tmp, "root"),
             RENV_PATHS_CACHE = file.path(tmp, "cache"),
             RENV_PATHS_SANDBOX = file.path(tmp, "sandbox"))
  if (!.remote_tests_enabled()) {
    repo <- c(CRAN = .empty_repo())
    old_options <- c(old_options, options(repos = repo, renv.config.repos.override = repo))
  }
  ctx <- list(dir = tmp, old_wd = old_wd, old_libpaths = old_libpaths,
              old_env = old_env, old_options = old_options, pkgs = pkgs)
  initialized <- FALSE
  on.exit(if (!initialized) .teardown_renv_project(ctx), add = TRUE)
  renv::init(bare = TRUE, restart = FALSE)
  .libPaths(c(.libPaths(), old_libpaths))
  initialized <- TRUE
  ctx
}

.teardown_renv_project <- function(ctx) {
  for (pkg in ctx$pkgs) {
    try(unloadNamespace(pkg), silent = TRUE)
  }
  on.exit({
    setwd(ctx$old_wd)
    .libPaths(ctx$old_libpaths)
    Sys.unsetenv(names(ctx$old_env)[is.na(ctx$old_env)])
    if (any(!is.na(ctx$old_env))) do.call(Sys.setenv, as.list(ctx$old_env[!is.na(ctx$old_env)]))
    options(ctx$old_options)
    unlink(ctx$dir, recursive = TRUE)
  })
  # Changing directories and restoring RENV_PROJECT leave renv's active project cached.
  active <- renv::project(default = NULL)
  if (!is.null(active) && dir.exists(active) && dir.exists(ctx$dir) &&
      identical(normalizePath(active), normalizePath(ctx$dir))) {
    # deactivate() can ask RStudio to reopen the disposable project.
    unload <- if (interactive()) get0("unload", asNamespace("renv"), inherits = FALSE)
    if (is.function(unload)) unload(project = ctx$dir) else renv::deactivate(project = ctx$dir)
  }
}

# Helper to remove a package from the renv project library
.remove_pkg <- function(pkg) {
  try(unloadNamespace(pkg), silent = TRUE)
  lib <- .libPaths()[1]
  if (dir.exists(file.path(lib, pkg))) {
    remove.packages(pkg, lib = lib)
  }
}

# Helper to check if GitHub API is accessible for renv operations
# Tests access to the GitHub API endpoint that renv uses for package installation
.github_api_available <- function() {
  tryCatch({
    # Test if we can access the GitHub repos API which renv needs
    # for resolving and installing GitHub packages
    con <- url("https://api.github.com/repos/rladies/praise", open = "r")
    on.exit(close(con), add = TRUE)
    TRUE
  }, error = function(e) FALSE,
  warning = function(w) FALSE)
}
