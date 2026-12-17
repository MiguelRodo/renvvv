# Run from the repository root. Supply an installed tool library and a
# writable directory on another drive. Only new, temporary trees are used.
stopifnot(.Platform$OS.type == "windows")
.libPaths(c(Sys.getenv("RENV3_TEST_TOOL_LIBRARY"), .libPaths()))
library(renvvv)

exercise <- function(other) {
  fixture <- normalizePath("cli/tests/fixture.R", winslash = "/")
  stopifnot(dir.exists(other))
  root <- tempfile("cache-test-", tmpdir = getwd())
  cache <- tempfile("installed-", tmpdir = other)
  stopifnot(substr(tolower(root), 1, 2) != substr(tolower(cache), 1, 2))
  dir.create(root)
  dir.create(cache)
  old <- setwd(root)
  on.exit({
    setwd(old)
    unlink(root, recursive = TRUE)
    unlink(cache, recursive = TRUE)
  })
  Sys.unsetenv(c("RENV_CONFIG_CACHE_SYMLINKS", "RENV_PROFILE", "RENV_PATHS_LIBRARY_ROOT",
                 "RENV_CONFIG_REPOS_OVERRIDE", "RENV_PATHS_LOCKFILE"))
  Sys.setenv(RENV_PATHS_CACHE = cache, RENV_PATHS_ROOT = file.path(root, "root"),
             RENV_CONFIG_CONSENT = "TRUE", RENV_CONFIG_PAK_ENABLED = "FALSE")
  options(renv.config.ppm.enabled = FALSE, renv.config.cache.enabled = TRUE,
          renv.config.sysreqs.check = FALSE, pkgType = "source")
  dir.create("project")
  source(fixture, local = TRUE)
  # A short user or temp directory can be followed by a long project name.
  parent <- normalizePath(root, winslash = "/")
  short <- chartr("\\", "/", utils::shortPathName(parent))
  child <- "long repository name"
  dir.create(child)
  long_url <- paste0("file:///", file.path(parent, child))
  mixed_url <- paste0("file:///", file.path(short, child))
  same_origin <- function(actual, expected) {
    desc <- c(Package = "cliFixture", RemoteRepos = actual)
    renvvv:::.recovery_same_origin(desc, "cliFixture", expected)
  }
  stopifnot(same_origin(mixed_url, long_url), same_origin(long_url, mixed_url),
            !same_origin(mixed_url, url), !same_origin("file://host/share/ABC~1", long_url),
            !same_origin("https://host/ABC~1", long_url))

  Sys.unsetenv("RENV_PATHS_LIBRARY")
  project <- normalizePath("project", winslash = "/")
  bytes <- tools::md5sum("project/renv.lock")
  same <- identical(tolower(substr(root, 1, 2)), tolower(substr(renv::paths$cache(), 1, 2)))
  cat("Project", substr(root, 1, 2), "cache", substr(cache, 1, 2),
      "resolved cache", substr(renv::paths$cache(), 1, 2), "\n")
  if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) stopifnot(!same)
  check <- function(parent, setting = NULL, expected = setting, cold = FALSE) {
    options(renv.config.cache.symlinks = setting)
    library <- tempfile("target-", tmpdir = parent)
    result <- renv3_restore_exact(project, library, prefer_binaries = FALSE)
    path <- file.path(library, "cliFixture")
    stopifnot(result$status == "complete", identical(tools::md5sum("project/renv.lock"), bytes))
    links <- renvvv:::.recovery_is_link(path)
    cat("target", substr(parent, 1, 2), "cache.symlinks", if (is.null(setting)) "default" else setting,
        "link", links, "attempts", result$attempts, "\n")
    stopifnot(identical(links, expected), identical(getOption("renv.config.cache.symlinks"), setting),
              if (cold) result$attempts > 0 else result$attempts == 0)
    ok <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
      shQuote("a <- commandArgs(TRUE); .libPaths(a[1]); stopifnot(cliFixture::probe() == 42L)"),
      shQuote(library)))
    stopifnot(ok == 0L)
    stopifnot(isTRUE(renvvv:::.recovery_cleanup(library)))
  }
  check(root, expected = same, cold = TRUE)
  stopifnot(file.rename("repo", "offline"))
  check(root, setting = FALSE)
  check(root, setting = TRUE)

  # Only the project lives on the other drive. Start with a fresh cache.
  stopifnot(file.rename("offline", "repo"))
  Sys.setenv(RENV_PATHS_CACHE = file.path(cache, "fresh"))
  check(cache, expected = TRUE, cold = TRUE)
  stopifnot(file.rename("repo", "offline"))
  check(cache, expected = TRUE)
}

exercise(commandArgs(TRUE)[1L])
