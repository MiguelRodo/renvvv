.result_fixture <- function(library, package, version, ...) {
  path <- file.path(library, package)
  dir.create(file.path(path, "Meta"), recursive = TRUE, showWarnings = FALSE)
  desc <- c(Package = package, Version = version, ...)
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  saveRDS(
    list(DESCRIPTION = desc, Built = list(R = getRversion())),
    file.path(path, "Meta", "package.rds")
  )
}

.result_rows <- function(result) {
  setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
}

.result_tempdir <- function() {
  path <- tempfile("renvvv-result-")
  dir.create(path)
  path
}

test_that("install records each attempt but verifies only the target library", {
  skip_if_not_installed("testthat", "3.1.7")
  target <- .result_tempdir()
  ambient <- .result_tempdir()
  old_libpaths <- .libPaths()
  old_options <- options(renv.config.pak.enabled = FALSE)
  on.exit({
    options(old_options)
    .libPaths(old_libpaths)
    unlink(c(target, ambient), recursive = TRUE)
  }, add = TRUE)
  .libPaths(c(ambient, old_libpaths))
  .result_fixture(ambient, "resultbad", "1.0")
  testthat::local_mocked_bindings(
    install = function(packages, library, ...) {
      if ("resultbad" %in% packages) stop("fixture failed to build")
      .result_fixture(library, "resultgood", "1.0")
    },
    .package = "renv"
  )

  args <- list(library = target)
  result <- suppressMessages(renv3_install(
    c("resultbad", "resultgood@1.0"), args_install = args,
    details = TRUE, prefer_binaries = FALSE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultbad$outcome, "missing")
  expect_null(rows$resultbad$after)
  expect_match(rows$resultbad$reason, "fixture failed")
  expect_identical(rows$resultbad$attempt_ids, c("install:1", "install:2"))
  expect_identical(rows$resultgood$after$version, "1.0")
  expect_identical(rows$resultgood$outcome, "installed")
  expect_identical(rows$resultgood$usability$dependencies, "compatible")
  expect_equal(rows$resultgood$library, normalizePath(target, winslash = "/"))
  expect_identical(result$attempts, 3L)
  expect_identical(result$effective_backends, "renv")
  expect_identical(result$attempt_log[[1]]$state, "error")
  expect_identical(result$attempt_log[[1]]$error$category, "unclassified")
  expect_identical(result$attempt_log[[3]]$state, "completed")
  expect_identical(
    suppressMessages(withVisible(renvvv_install(
      "resultbad", args_install = args, prefer_binaries = FALSE
    ))),
    list(value = TRUE, visible = FALSE)
  )
})

test_that("restore reports skips and blocked dependencies without changing the lockfile", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  fallback <- .result_tempdir()
  on.exit(unlink(c(project, target, fallback), recursive = TRUE), add = TRUE)
  lock <- file.path(project, "renv.lock")
  packages <- c("resultbad", "resultblocked", "resultgood", "resultskip")
  records <- lapply(setNames(packages, packages), function(pkg) list(
    Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))
  records$resultblocked$Requirements <- "resultbad"
  renv::lockfile_write(list(Packages = records), file = lock)
  original <- tools::md5sum(lock)
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    restore = function(packages, library, ...) {
      if (!identical(unname(packages), "resultgood")) stop("unavailable archive")
      .result_fixture(library, "resultgood", "1.0", Repository = "CRAN")
    },
    install = function(packages, library, ...) {
      if ("resultbad" %in% packages) {
        .result_fixture(library, "resultbad", "1.0", Repository = "CRAN")
      }
      if ("resultblocked" %in% packages) stop("unavailable archive")
    },
    .package = "renv"
  )

  result <- suppressMessages(renvvv_restore(
    args_restore = list(project = project, library = target, lockfile = lock),
    args_install = list(library = fallback), prefer_binaries = FALSE,
    skip = "resultskip", details = TRUE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$resultgood$lockfile_match, "match")
  expect_null(rows$resultbad$after)
  expect_identical(rows$resultbad$fallback$after$version, "1.0")
  expect_identical(rows$resultblocked$outcome, "dependency_blocked")
  expect_match(rows$resultblocked$reason, "resultbad")
  expect_identical(rows$resultskip$outcome, "skipped")
  expect_identical(rows$resultskip$attempts, 0L)
  expect_identical(tools::md5sum(lock), original)
  expect_error(renvvv_restore(
    args_restore = list(lockfile = paste0(lock, ".missing")), details = TRUE
  ), "Cannot read the requested renv lockfile")
})

test_that("combined results retain both phases, git changes, and failed updates", {
  skip_if_not_installed("testthat", "3.1.7")
  project <- .result_tempdir()
  target <- .result_tempdir()
  lock <- file.path(project, "renv.lock")
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)
  on.exit({
    if (is.na(old_lockfile)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    unlink(c(project, target), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = lock)
  old <- paste(rep("a", 40), collapse = "")
  new <- paste(rep("b", 40), collapse = "")
  packages <- c("resultbroken", "resultcurrent", "resultgone", "resultgit")
  records <- lapply(setNames(packages, packages), function(pkg) list(
    Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN"
  ))
  records$resultgit <- list(Package = "resultgit", Version = "1.0",
                            Source = "GitHub", RemoteUsername = "example",
                            RemoteRepo = "resultgit", RemoteSha = old)
  renv::lockfile_write(list(Packages = records), file = lock)
  original <- tools::md5sum(lock)
  testthat::local_mocked_bindings(.check_renv_activation = function() NULL)
  testthat::local_mocked_bindings(
    available.packages = function(...) matrix(
      c("2.0", "1.0"), ncol = 1,
      dimnames = list(c("resultbroken", "resultcurrent"), "Version")
    ),
    .package = "utils"
  )
  testthat::local_mocked_bindings(
    restore = function(packages, library, ...) {
      for (package in packages) {
        if (package == "resultgit") {
          .result_fixture(library, package, "1.0", RemoteType = "github",
                          RemoteUsername = "example", RemoteRepo = package,
                          RemoteSha = old)
        } else {
          .result_fixture(library, package, "1.0", Repository = "CRAN")
        }
      }
    },
    install = function(packages, library, ...) {
      if (!identical(packages, "example/resultgit")) stop("update failed")
      .result_fixture(library, "resultgit", "1.0", RemoteType = "github",
                      RemoteUsername = "example", RemoteRepo = "resultgit",
                      RemoteSha = new)
    },
    .package = "renv"
  )
  result <- suppressMessages(renvvv_restore_and_update(
    args_restore = list(library = target), args_update = list(library = target),
    prefer_binaries = FALSE, details = TRUE
  ))
  rows <- .result_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(result$phases$restore$status, "complete")
  expect_identical(.result_rows(result$phases$restore)$resultgit$after$commit, old)
  expect_identical(rows$resultgit$outcome, "updated")
  expect_identical(rows$resultgit$before$version, rows$resultgit$after$version)
  expect_identical(rows$resultgit$after$commit, new)
  expect_identical(rows$resultgit$lockfile_match, "different")
  expect_identical(rows$resultgone$outcome, "update_unavailable")
  expect_identical(rows$resultcurrent$outcome, "already_current")
  expect_identical(rows$resultbroken$outcome, "failed_retained")
  expect_identical(rows$resultbroken$after, rows$resultbroken$before)
  expect_identical(rows$resultbroken$usability$dependencies, "compatible")
  expect_length(unique(vapply(result$attempt_log, `[[`, "", "id")), result$attempts)
  expect_identical(tools::md5sum(lock), original)
})
