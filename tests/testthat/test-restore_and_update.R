# Integration tests for renvvv_restore_and_update with real renv lockfiles
# Shared helpers are loaded from helper-renv-project.R

test_that("renvvv_restore_and_update accepts skip_if_dep_unavailable parameter", {
  expect_true(is.function(renvvv_restore_and_update))
  params <- formals(renvvv_restore_and_update)
  expect_true("skip_if_dep_unavailable" %in% names(params))
  expect_true(isTRUE(params$skip_if_dep_unavailable))
})

test_that("renvvv_restore_and_update restores then updates a CRAN package", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  ctx <- .setup_renv_project(pkgs = "tinytest")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install an old version of tinytest
  old_version <- "1.3.1"
  renv::install(paste0("tinytest@", old_version), prompt = FALSE)
  expect_equal(as.character(packageVersion("tinytest")), old_version)

  # Snapshot to create a lockfile with the old version
  renv::snapshot(packages = "tinytest", confirm = FALSE)

  # Verify the lockfile records the old version
  lockfile <- renv::lockfile_read()
  expect_equal(lockfile$Packages$tinytest$Version, old_version)

  # Remove the package
  .remove_pkg("tinytest")
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore_and_update
  # This should first restore (install old version), then update (to latest)
  suppressMessages(
    renvvv_restore_and_update(non_github = TRUE, github = FALSE)
  )

  # Verify the package is installed and updated to a newer version
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
  updated_version <- as.character(packageVersion("tinytest"))
  expect_true(
    numeric_version(updated_version) >= numeric_version(old_version)
  )
})

test_that("renvvv_restore_and_update works with a GitHub package", {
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

  # Remove the package
  .remove_pkg("praise")
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore_and_update
  suppressMessages(
    renvvv_restore_and_update(non_github = FALSE, github = TRUE)
  )

  # Verify praise is installed
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore_and_update handles corrupted lockfile with invalid package version", {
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

  # Run renvvv_restore_and_update - should handle the failure gracefully
  suppressMessages(
    renvvv_restore_and_update(non_github = TRUE, github = FALSE)
  )

  # Verify tinytest is restored and updated despite corruptedpkg failure
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Verify corruptedpkg is NOT installed (as expected)
  expect_false(
    nzchar(system.file(package = "corruptedpkg", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore_and_update skips packages specified in skip parameter", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  ctx <- .setup_renv_project(pkgs = c("tinytest", "mime"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Install old versions of both packages
  old_tinytest_version <- "1.3.1"
  old_mime_version <- "0.12"

  renv::install(paste0("tinytest@", old_tinytest_version), prompt = FALSE)
  renv::install(paste0("mime@", old_mime_version), prompt = FALSE)

  # Snapshot to create a lockfile
  renv::snapshot(packages = c("tinytest", "mime"), confirm = FALSE)

  # Remove both packages
  .remove_pkg("tinytest")
  .remove_pkg("mime")
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
  expect_false(
    nzchar(system.file(package = "mime", lib.loc = .libPaths()[1]))
  )

  # Run renvvv_restore_and_update with skip parameter for tinytest
  suppressMessages(
    renvvv_restore_and_update(
      non_github = TRUE,
      github = FALSE,
      skip = "tinytest"
    )
  )

  # Verify tinytest was NOT restored (was skipped)
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # Verify mime was restored and updated
  expect_true(
    nzchar(system.file(package = "mime", lib.loc = .libPaths()[1]))
  )
  mime_after <- as.character(packageVersion("mime"))
  expect_true(
    numeric_version(mime_after) >= numeric_version(old_mime_version)
  )
})
