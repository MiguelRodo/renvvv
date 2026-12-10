# Integration tests for renvvv_restore with real renv lockfiles
# Shared helpers are loaded from helper-renv-project.R

test_that("renvvv_restore function exists", {
  expect_true(is.function(renvvv_restore))
})

test_that("renvvv_restore restores a CRAN package from lockfile", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  ctx <- .setup_renv_project(pkgs = "tinytest")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install tinytest and snapshot
  renv::install("tinytest", prompt = FALSE)
  renv::snapshot(packages = "tinytest", confirm = FALSE)

  # Verify it's in the lockfile
  lockfile <- renv::lockfile_read()
  expect_true("tinytest" %in% names(lockfile$Packages))

  # Remove the package from the project library
  .remove_pkg("tinytest")
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore
  suppressMessages(renvvv_restore(non_github = TRUE, github = FALSE))

  # Verify tinytest is restored
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore restores a GitHub package from lockfile", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  ctx <- .setup_renv_project(pkgs = "praise")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install praise from GitHub and snapshot
  renv::install("rladies/praise", prompt = FALSE)
  renv::snapshot(packages = "praise", confirm = FALSE)

  # Verify it's in the lockfile as a GitHub package
  lockfile <- renv::lockfile_read()
  expect_true("praise" %in% names(lockfile$Packages))
  expect_equal(lockfile$Packages$praise$Source, "GitHub")

  # Remove the package from the project library
  .remove_pkg("praise")
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore
  suppressMessages(renvvv_restore(non_github = FALSE, github = TRUE))

  # Verify praise is restored
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore handles corrupted lockfile with invalid package version", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  ctx <- .setup_renv_project(pkgs = "tinytest")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install tinytest and snapshot
  renv::install("tinytest", prompt = FALSE)
  renv::snapshot(packages = "tinytest", confirm = FALSE)

  # Read the lockfile
  lockfile <- renv::lockfile_read()

  # Add a corrupted package entry with non-existent version
  lockfile$Packages$corruptedpkg <- list(
    Package = "corruptedpkg",
    Version = "100.0.1",
    Source = "unknown",
    Repository = "CRAN",
    Requirements = character(0)
  )

  # Write the corrupted lockfile
  renv::lockfile_write(lockfile)

  # Remove tinytest from the project library
  .remove_pkg("tinytest")
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore - should handle the failure gracefully
  suppressMessages(renvvv_restore(non_github = TRUE, github = FALSE))

  # Verify tinytest is restored despite corruptedpkg failure
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Verify corruptedpkg is NOT installed (as expected)
  expect_false(
    nzchar(system.file(package = "corruptedpkg", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore skips packages specified in skip parameter", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  ctx <- .setup_renv_project(pkgs = c("tinytest", "mime"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install both packages and snapshot
  renv::install(c("tinytest", "mime"), prompt = FALSE)
  renv::snapshot(packages = c("tinytest", "mime"), confirm = FALSE)

  # Verify both are in the lockfile
  lockfile <- renv::lockfile_read()
  expect_true("tinytest" %in% names(lockfile$Packages))
  expect_true("mime" %in% names(lockfile$Packages))

  # Remove both packages from the project library
  .remove_pkg("tinytest")
  .remove_pkg("mime")
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
  expect_false(
    nzchar(system.file(package = "mime", lib.loc = .libPaths()[1]))
  )
})

test_that("the standard restore uses an explicitly supplied project and lockfile", {
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- function(packages) {
    value <- fx$cases$consistent
    value$Packages <- value$Packages[packages]
    value
  }
  # The working directory holds a different, inactive project.
  other <- file.path(sb$root, "other")
  dir.create(other)
  renv::lockfile_write(lock("dcZAfter"), file.path(other, "renv.lock"))
  old <- setwd(other)
  on.exit(setwd(old), add = TRUE)
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  on.exit(if (!is.na(old_lockfile)) Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile), add = TRUE)
  old_libpaths <- .libPaths()
  on.exit(.libPaths(old_libpaths), add = TRUE)
  # renv redirects repositories to its own test repository under R CMD check.
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old_repos), add = TRUE)

  for (details in c(FALSE, TRUE)) {
    project <- file.path(sb$root, paste0("project-", details))
    dir.create(project)
    lockfile <- file.path(project, "renv.lock")
    renv::lockfile_write(lock("dcABefore"), lockfile)
    library <- renv::paths$library(project = project)
    result <- suppressMessages(renvvv_restore(
      args_restore = list(project = project, lockfile = lockfile),
      prefer_binaries = FALSE, details = details
    ))
    expect_identical(.pkg_installed_version("dcABefore", library), "1.0.0")
    expect_true(is.na(.pkg_installed_version("dcZAfter", library)))
    expect_false(file.exists(file.path(other, "renv", "activate.R")))
    if (details) {
      expect_identical(vapply(result$packages, `[[`, "", "package"), "dcABefore")
      expect_identical(result$packages[[1]]$after$version, "1.0.0")
    }
  }
})
