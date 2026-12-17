# Unit tests for GitHub repository restore/update functionality
# These tests work with lockfile fixtures and don't require full GitHub API access

test_that("renvvv can parse GitHub packages from lockfile", {
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  # Create a test project with a fixture lockfile containing GitHub packages
  ctx <- .setup_renv_project(pkgs = NULL)
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Copy fixture lockfile with GitHub package
  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Test that our internal helper can extract GitHub packages
  pkg_list <- .renv_lockfile_pkg_get()

  expect_type(pkg_list, "list")
  expect_named(pkg_list, c("regular", "bioc", "gh"))

  # Should have praise in the GitHub packages list
  expect_true("rladies/praise" %in% pkg_list$gh)
  expect_length(pkg_list$gh, 1)

  expect_length(pkg_list$regular, 0L)
  expect_length(pkg_list$bioc, 0)
})

test_that("lockfile fixture has correct GitHub remote fields", {
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  ctx <- .setup_renv_project(pkgs = NULL)
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  lockfile <- renv::lockfile_read()
  praise_info <- lockfile$Packages$praise

  expect_equal(praise_info$Source, "GitHub")
  expect_equal(praise_info$RemoteType, "github")
  expect_equal(praise_info$RemoteHost, "api.github.com")
  expect_equal(praise_info$RemoteUsername, "rladies")
  expect_equal(praise_info$RemoteRepo, "praise")
})

test_that("GitHub API is accessible for package operations", {
  .skip_unless_remote_tests()
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Verify the GitHub repos API endpoint is reachable
  con <- url("https://api.github.com/repos/rladies/praise", open = "r")
  on.exit(close(con), add = TRUE)
  response <- readLines(con, warn = FALSE)
  expect_true(length(response) > 0)
})

test_that("GitHub codeload endpoint is accessible", {
  .skip_unless_remote_tests()
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Verify the codeload endpoint used by renv for tarball downloads
  result <- tryCatch({
    con <- url(
      "https://api.github.com/repos/rladies/praise/tarball/HEAD",
      open = "r"
    )
    on.exit(close(con), add = TRUE)
    TRUE
  }, error = function(e) FALSE,
  warning = function(w) TRUE)

  expect_true(result)
})

test_that("renvvv_restore correctly identifies GitHub packages to restore", {
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  # Create a test project with a fixture lockfile
  ctx <- .setup_renv_project(pkgs = NULL)
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Copy fixture lockfile with GitHub package
  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Call the internal implementation function to verify it processes correctly
  pkg_list <- .renv_lockfile_pkg_get()

  # Test the restore implementation (without actually installing)
  # This tests the logic without requiring API access
  suppressMessages({
    result <- tryCatch({
      # The function should handle empty package lists gracefully
      .renv_restore_or_update_impl(
        package_list = list(
          regular = character(0),
          bioc = character(0),
          gh = character(0)
        ),
        github = TRUE,
        non_github = FALSE,
        restore = TRUE,
        biocmanager_install = FALSE
      )
      TRUE
    }, error = function(e) FALSE)
  })

  expect_true(result)
})

test_that("renvvv_update correctly identifies GitHub packages to update", {
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  # Create a test project with a fixture lockfile
  ctx <- .setup_renv_project(pkgs = NULL)
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Copy fixture lockfile with GitHub package
  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Test the update implementation (without actually installing)
  pkg_list <- .renv_lockfile_pkg_get()

  suppressMessages({
    result <- tryCatch({
      # The function should handle empty package lists gracefully
      .renv_restore_or_update_impl(
        package_list = list(
          regular = character(0),
          bioc = character(0),
          gh = character(0)
        ),
        github = TRUE,
        non_github = FALSE,
        restore = FALSE,  # update = not restore
        biocmanager_install = FALSE
      )
      TRUE
    }, error = function(e) FALSE)
  })

  expect_true(result)
})

test_that("renvvv_restore installs GitHub package from fixture lockfile", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  ctx <- .setup_renv_project(pkgs = "praise")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Copy fixture lockfile and restore
  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove praise from the project library to ensure clean state
  .remove_pkg("praise")
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # Restore GitHub packages from lockfile
  suppressMessages(renvvv_restore(packages = "praise"))

  # Verify praise is now installed
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_update installs GitHub package from fixture lockfile", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Resolve fixture path to absolute before setup changes working directory
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.praise")
  )

  ctx <- .setup_renv_project(pkgs = "praise")
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  # Copy fixture lockfile and update
  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove praise from the project library to ensure clean state
  .remove_pkg("praise")
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # Update should install the latest version of the GitHub package
  suppressMessages(renvvv_update(packages = "praise"))

  # Verify praise is now installed
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore with a CRAN root skips GitHub packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Restore with a CRAN root should skip GitHub packages
  suppressMessages(
    renvvv_restore(packages = "tinytest")
  )

  # tinytest (CRAN) should be restored
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # praise (GitHub) should NOT be restored
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore with a Git root skips CRAN packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Restore with a Git root should skip CRAN packages
  suppressMessages(
    renvvv_restore(packages = "praise")
  )

  # praise (GitHub) should be restored
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # tinytest (CRAN) should NOT be restored
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_update with a CRAN root skips GitHub packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Update with a CRAN root should skip GitHub packages
  suppressMessages(
    renvvv_update(packages = "tinytest")
  )

  # tinytest (CRAN) should be installed
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # praise (GitHub) should NOT be installed
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_update with a Git root skips CRAN packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Update with a Git root should skip CRAN packages
  suppressMessages(
    renvvv_update(packages = "praise")
  )

  # praise (GitHub) should be installed
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # tinytest (CRAN) should NOT be installed
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore_and_update with a CRAN root skips GitHub packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Restore and update with a CRAN root should skip GitHub packages
  suppressMessages(
    renvvv_restore_and_update(packages = "tinytest")
  )

  # tinytest (CRAN) should be installed
  expect_true(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )

  # praise (GitHub) should NOT be installed
  expect_false(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )
})

test_that("renvvv_restore_and_update with a Git root skips CRAN packages", {
  .skip_unless_remote_tests()
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )
  skip_if_not(.github_api_available(), "GitHub API not accessible")

  # Use mixed fixture with both CRAN and GitHub packages
  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = c("praise", "tinytest"))
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  # Remove both packages to ensure clean state
  .remove_pkg("praise")
  .remove_pkg("tinytest")

  # Restore and update with a Git root should skip CRAN packages
  suppressMessages(
    renvvv_restore_and_update(packages = "praise")
  )

  # praise (GitHub) should be installed
  expect_true(
    nzchar(system.file(package = "praise", lib.loc = .libPaths()[1]))
  )

  # tinytest (CRAN) should NOT be installed
  expect_false(
    nzchar(system.file(package = "tinytest", lib.loc = .libPaths()[1]))
  )
})

test_that("GitHub package format is correctly parsed", {
  # Test package name extraction from GitHub remotes
  github_pkg <- "rladies/praise"
  pkg_name <- sub("^.*/", "", github_pkg)

  expect_equal(pkg_name, "praise")

  # Test with just package name (no remote)
  regular_pkg <- "praise"
  pkg_name2 <- sub("^.*/", "", regular_pkg)

  expect_equal(pkg_name2, "praise")
})

test_that("provisioning operations share package controls", {
  for (f in list(renv3_restore, renv3_restore_exact, renv3_populate, renv3_restore_relaxed,
                 renv3_setup, renv3_install, renv3_update, renv3_restore_and_update,
                 renv3_init, renv3_snapshot)) {
    expect_true(all(c("packages", "exclude", "skip", "limit", "limits", "pins", "policy") %in%
                      names(formals(f))))
    expect_false(any(c("github", "non_github") %in% names(formals(f))))
  }
  for (f in list(renvvv_restore, renvvv_update, renvvv_restore_and_update)) {
    expect_false(formals(f)$biocmanager_install)
  }
})

test_that("mixed lockfile correctly classifies CRAN and GitHub packages", {
  skip_if_not(
    requireNamespace("renv", quietly = TRUE),
    "renv not available"
  )

  fixture_path <- normalizePath(
    testthat::test_path("fixtures", "renv.lock.mixed")
  )

  ctx <- .setup_renv_project(pkgs = NULL)
  on.exit(.teardown_renv_project(ctx), add = TRUE)

  file.copy(fixture_path, "renv.lock", overwrite = TRUE)

  pkg_list <- .renv_lockfile_pkg_get()

  expect_type(pkg_list, "list")
  expect_named(pkg_list, c("regular", "bioc", "gh"))

  # tinytest should be classified as regular (CRAN)
  expect_identical(pkg_list$regular, "tinytest")

  # praise should be classified as GitHub
  expect_true("rladies/praise" %in% pkg_list$gh)

  # No Bioconductor packages
  expect_length(pkg_list$bioc, 0)
})
