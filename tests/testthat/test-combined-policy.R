test_that("combined preflight validates the update pin against its own lock before restore", {
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library)
  update <- list(Packages = list(demo = list(Package = "demo", Version = "1.0",
                                             Source = "Repository", Repository = "CRAN")))
  restore <- update
  restore$Packages$demo$Source <- "git"
  restore$Packages$demo$RemoteSha <- strrep("a", 40)
  restore$Packages$demo$RemoteUrl <- "https://example.invalid/demo.git"
  renv::lockfile_write(restore, file.path(sb$project, "renv.lock"))
  writeLines('{"operations":{"update":{"pins":{"demo":{"commit":"locked"}}}}}',
             file.path(sb$project, "renvvv.json"))
  calls <- 0L
  testthat::local_mocked_bindings(renvvv_restore = function(...) {
    calls <<- calls + 1L
    stop("unexpected restore")
  })
  expect_error(renv3_restore_and_update(args_restore = args,
    args_update = c(args, list(lockfile = update)), backend = "native", details = TRUE),
    "commit evidence for package pin demo")
  expect_identical(calls, 0L)
})

test_that("update-only skips preserve successful and failed restore requests", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  args <- list(project = sb$project, library = sb$library)
  lock <- fx$cases$failures
  lock$Packages <- lock$Packages[c("dcMissing", "dcZAfter", "dcABefore")]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  run <- function(packages) {
    jsonlite::write_json(list(operations = list(
      restore = list(packages = packages),
      update = list(skip = names(lock$Packages))
    )), file.path(sb$project, "renvvv.json"))
    renv3_restore_and_update(args_restore = args, args_update = args,
                             prefer_binaries = FALSE, backend = "native", details = TRUE)
  }
  failed <- run("dcMissing")
  expect_identical(failed$phases$update$status, "complete")
  expect_identical(failed$status, "failed")
  expect_identical(failed$environment_status, "failed")
  expect_false(dir.exists(file.path(sb$library, "dcMissing")))
  mixed <- run(c("dcMissing", "dcZAfter"))
  expect_identical(mixed$status, "partial")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcABefore")))
  expect_identical(tools::md5sum(path), before)
})

test_that("only a repair in the restore target clears an outstanding request", {
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library, lockfile = list(Packages = list()))
  phase <- function(outcome, library = sb$library) {
    rows <- list(list(package = "demo", library = library, outcome = outcome,
                      usability = list(dependencies = "compatible")))
    list(packages = rows, status = .provision_status(rows), attempts = 0L, elapsed = 0)
  }
  testthat::local_mocked_bindings(
    renvvv_restore = function(...) phase("failed_retained"),
    renvvv_update = function(...) update
  )
  run <- function() renv3_restore_and_update(args_restore = args, args_update = args,
                                             backend = "native", details = TRUE)
  update <- phase("already_current")
  expect_identical(run()$status, "failed")
  update <- phase("updated", file.path(sb$root, "other"))
  expect_identical(run()$status, "partial")
  update <- phase("updated")
  expect_identical(run()$status, "complete")
})

test_that("combined preflight and execution respect each project's saved profile", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renvvv.provision_renv = FALSE, renv.config.pak.enabled = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  previous <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    options(old)
    if (is.na(previous)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = previous)
  })
  other <- file.path(sb$root, "update")
  dir.create(other)
  write_lock <- function(project, packages) {
    path <- renv::paths$lockfile(project = project)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    lock <- fx$cases$consistent
    lock$Packages <- lock$Packages[packages]
    renv::lockfile_write(lock, path)
    path
  }
  Sys.setenv(RENV_PROFILE = "default")
  restore <- write_lock(sb$project, "dcABefore")
  main <- write_lock(other, "dcZAfter")
  first <- renv::paths$library(project = sb$project)
  root <- renv::paths$library(project = other)
  Sys.setenv(RENV_PROFILE = "dev")
  dev <- write_lock(other, c("dcABefore", "dcZAfter"))
  library <- renv::paths$library(project = other)
  writeLines("dev", file.path(other, "renv/profile"))
  writeLines('{"profiles":{"dev":{"skip":["dcZAfter"]}}}', file.path(other, "renvvv.json"))
  before <- tools::md5sum(c(restore, main, dev))
  Sys.unsetenv("RENV_PROFILE")
  run <- function(...) {
    renv3_restore_and_update(args_restore = list(project = sb$project, ...),
                             args_update = list(project = other), backend = "native",
                             prefer_binaries = FALSE, details = TRUE)
  }
  expect_error(run(library = dirname(dev)), "target library must not contain")
  dir.create(library, recursive = TRUE)
  unsafe <- file.path(library, "restore.lock")
  file.copy(restore, unsafe)
  expect_error(run(lockfile = unsafe), "target library must not contain")
  unlink(unsafe)
  expect_false(dir.exists(first))
  expect_true(is.na(Sys.getenv("RENV_PROFILE", unset = NA)))

  result <- run()
  expect_true(is.na(Sys.getenv("RENV_PROFILE", unset = NA)))
  expect_identical(.recovery_run_fixture(first, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
  rows <- result$phases$update$packages
  expect_identical(Filter(function(x) x$package == "dcZAfter", rows)[[1]]$outcome, "skipped")
  expect_false(dir.exists(file.path(library, "dcZAfter")))
  expect_false(dir.exists(root))

  Sys.setenv(RENV_PROFILE = "default")
  run()
  expect_identical(Sys.getenv("RENV_PROFILE"), "default")
  expect_identical(.recovery_run_fixture(root, "dcZAfter"), "1.0.0")
  expect_identical(tools::md5sum(c(restore, main, dev)), before)
})
