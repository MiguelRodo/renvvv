test_that("constrained installation validates backend arguments before planning", {
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library)
  install <- function(...) renv3_install("dcMirror", limit = "patch", args_install = args, ...)
  expect_error(install(backend = "invalid"), "backend must be")
  expect_error(install(backend = "native", use_pak = FALSE), "either backend or use_pak")
  expect_error(install(use_pak = NA), "use_pak must be")
  expect_length(list.files(sb$library), 0L)
})

test_that("explicit install roots and repositories override saved selections but preserve pins", {
  skip_if_not_installed("jsonlite")
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  previous <- setwd(sb$root)
  on.exit(setwd(previous), add = TRUE, after = FALSE)
  pkg <- "dcMirror"
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: dcMirror", "Version: 1.0.0", "Title: Test", "Description: Test.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: CC0"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("export(fixture)", file.path(pkg, "NAMESPACE"))
  repo <- function(marker) {
    dir <- file.path(marker, "src", "contrib")
    dir.create(dir, recursive = TRUE)
    writeLines(sprintf('fixture <- function() "%s"', marker), file.path(pkg, "R", "fixture.R"))
    utils::tar(file.path(dir, "dcMirror_1.0.0.tar.gz"), pkg, compression = "gzip", tar = "internal")
    tools::write_PACKAGES(dir, type = "source")
    c(CRAN = .recovery_file_url(marker))
  }
  locked <- repo("locked")
  selected <- repo("selected")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(locked)),
               Packages = list(dcMirror = list(Package = pkg, Version = "1.0.0",
                                                Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  writeLines('{"operations":{"install":{"packages":["different"],"skip":["dcHeld"]}}}',
             file.path(sb$project, "renvvv.json"))
  opts <- options(renv.config.repos.override = locked)
  on.exit(options(opts), add = TRUE)
  args <- list(project = sb$project, library = sb$library, repos = selected)
  pins <- list(dcMirror = list(source = "locked"))
  expect_error(renv3_install(pkg, args_install = args, pins = pins), "source pin")
  preview <- renv3_update(args_update = args, pins = pins, backend = "native", check = TRUE)
  expect_identical(preview$packages[[1L]]$outcome, "held_back")
  expect_match(preview$packages[[1L]]$reason, "source pin")
  update <- renv3_update(args_update = args, pins = pins, backend = "native", details = TRUE)
  expect_identical(update$attempts, 0L)
  expect_identical(update$policy_compliance, "violated")
  unavailable <- testthat::with_mocked_bindings(
    renv3_update(args_update = args, pins = pins, backend = "native", details = TRUE),
    .update_index = function(...) NULL
  )
  expect_identical(unavailable$attempts, 0L)
  expect_length(list.files(sb$library), 0L)
  allowed <- args
  allowed$repos <- locked
  preview <- renv3_update(args_update = allowed, pins = pins, backend = "native", check = TRUE)
  expect_identical(preview$packages[[1L]]$outcome, "would_install")
  downloads <- 0L
  expect_error(testthat::with_mocked_bindings(
    renv3_restore(args_restore = args, pins = pins, backend = "native", prefer_binaries = FALSE),
    .policy_archive_download = function(...) {
      downloads <<- downloads + 1L
      stop("unexpected download")
    }
  ), "source pin")
  expect_identical(downloads, 0L)
  expect_true(renv3_restore(packages = character(), args_restore = args, pins = pins,
                            backend = "native"))
  expect_length(list.files(sb$library), 0L)
  result <- renv3_install(c(pkg, "dcHeld"), args_install = args, details = TRUE,
                          prefer_binaries = FALSE, backend = "native")
  expect_identical(result$policy_sources$packages, "argument")
  expect_identical(vapply(result$packages, `[[`, "", "package", USE.NAMES = FALSE), pkg)
  expect_identical(.recovery_run_fixture(sb$library, pkg), "selected")
  expect_identical(renv::config$repos.override(), locked)
  expect_identical(tools::md5sum(path), before)
})

test_that("root exclusions preserve forced backend checks and package references", {
  skip_if_not_installed("fs")
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library)
  previous <- Sys.getenv("RENV_CACHE_VERSION", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_CACHE_VERSION") else
    Sys.setenv(RENV_CACHE_VERSION = previous), add = TRUE)
  Sys.setenv(RENV_CACHE_VERSION = "v99")
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .populate_locked = function(...) stop("unexpected population"),
    .renv_install_robust_impl = function(packages, ...) {
      expect_identical(packages, "owner/dcKeep@main")
      TRUE
    }
  )
  install <- function(...) renv3_install("dcKeep", args_install = args, backend = "pak", ...)
  expect_error(install(exclude = "unrelated"), "cache version")
  expect_error(install(skip = "dcHeld"), "Forced pak")
  expect_error(install(pins = list(dcKeep = list(version = "1.0"))), "Forced pak")
  expect_error(install(limit = "patch"), "Forced pak")
  empty <- install(exclude = "dcKeep", details = TRUE)
  expect_identical(empty$status, "complete")
  expect_length(empty$packages, 0L)
  result <- renv3_install(c("owner/dcKeep@main", "dcDrop@1.0"), args_install = args,
                          exclude = "dcDrop", backend = "native", details = TRUE)
  expect_identical(result$policy_sources$packages, "argument")
  expect_identical(as.character(result$policy_sources$effective$packages), "dcKeep")
  expect_identical(vapply(result$packages, `[[`, "", "package", USE.NAMES = FALSE), "dcKeep")
  expect_length(list.files(sb$library), 0L)
})
