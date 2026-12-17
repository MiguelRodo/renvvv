test_that("setup rejects private repository URLs even for unused repositories", {
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .empty_repo(), private = "https://packages.invalid/r?token=fake-secret")
  lib <- renv::paths$library(project = sb$project)
  dir.create(lib, recursive = TRUE)
  stopifnot(file.copy(find.package("renv"), lib, recursive = TRUE))
  writeLines("# existing project", file.path(sb$project, "renv/activate.R"))
  run <- renv3_setup(sb$project, repos = repos, prefer_binaries = FALSE)
  expect_identical(run$status, "failed")
  expect_match(run$phases$snapshot$reason, "repository URLs")
  expect_false(grepl("fake-secret", run$phases$snapshot$reason))
  expect_false(file.exists(run$lockfile))
})

test_that("setup records known sources and omits untraceable local installations", {
  sb <- .recovery_sandbox()
  lib <- renv::paths$library(project = sb$project)
  dir.create(lib, recursive = TRUE)
  # Keep installed packages on the retention path. An activated project without
  # renv stages discovery and rejects unknown sources before snapshot selection.
  stopifnot(all(file.copy(find.package(c("renv", "cli")), lib, recursive = TRUE)))
  writeLines("# existing project", file.path(sb$project, "renv/activate.R"))
  src <- file.path(sb$root, "localOnly")
  dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(c("Package: localOnly", "Version: 1.0", "Title: Local Fixture",
               "Description: No repository.", "Author: Fixture", "License: CC0",
               "Maintainer: Fixture <fixture@example.invalid>"), file.path(src, "DESCRIPTION"))
  writeLines("export(fixture)", file.path(src, "NAMESPACE"))
  writeLines('fixture <- function() "1.0"', file.path(src, "R/fixture.R"))
  utils::install.packages(src, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  expect_identical(.recovery_run_fixture(lib, "localOnly"), "1.0")
  writeLines(c("library(cli)", "library(localOnly)"), file.path(sb$project, "analysis.R"))
  previous <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
    Sys.setenv(RENV_PATHS_LOCKFILE = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = "./other.lock")
  run <- renv3_setup(sb$project, repos = c(CRAN = .empty_repo()), prefer_binaries = FALSE)
  expect_identical(run$environment_status, "complete")
  expect_true(all(c("cli", "localOnly") %in% run$phases$verify$packages_verified))
  expect_identical(run$status, "partial", info = run$phases$snapshot$reason)
  expect_identical(run$snapshot_outcome, "partial")
  expect_identical(as.character(run$phases$snapshot$omitted), "localOnly")
  expect_true(run$phases$snapshot$written)
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
  records <- renv::lockfile_read(file.path(sb$project, "other.lock"))$Packages
  expect_true("cli" %in% names(records))
  expect_false("localOnly" %in% names(records))
})

test_that("dot components do not hide linked lockfile parents", {
  sb <- .recovery_sandbox()
  linked <- file.path(sb$project, "linked")
  skip_if_not(.recovery_link(sb$library, linked))
  expect_error(.setup_lock_state(file.path(sb$project, ".", "linked", ".", "other.lock")),
               "Unsafe linked")
})
