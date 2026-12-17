test_that("development scans exclude only the project target library and respect user exclusions", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$left
  target <- file.path(sb$project, ".", "target")
  sibling <- file.path(sb$project, "analysis", "target")
  dir.create(target)
  dir.create(sibling, recursive = TRUE)
  writeLines("library(", file.path(target, "template.R"))
  writeLines("library(dcABefore)", file.path(sibling, "script.R"))
  writeLines("library(dcMissing)", file.path(sibling, "ignored.R"))

  old <- options("renv.renvignore.exclude")
  on.exit(options(old), add = TRUE)
  for (exclude in list(structure("/ignored.R", root = sibling),
                       structure("/ignored[.]R$", asis = TRUE))) {
    options(renv.renvignore.exclude = exclude)
    extra <- .restore_scan(sb$project, lock, target)
    expect_identical(extra$requested, "dcABefore")
    expect_identical(getOption("renv.renvignore.exclude"), exclude)
  }
})

test_that("population reports stale DESCRIPTION minimums without replacing exact pins", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  lock <- .recovery_fixture()$cases$left
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  desc <- file.path(sb$project, "DESCRIPTION")
  writeLines(c("Package: Example", "Version: 1.0", "Imports: dcDep (>= 2.0), dcLeft"), desc)
  exact <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(exact$status, "complete")
  run <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(run$status, "partial")
  expect_identical(names(run$scan$stale), "dcDep")
  expect_identical(run$scan$stale$dcDep$installed, "1.0.0")
  expect_match(run$scan$unresolved[["dcDep"]], "requires dcDep >= 2.0", fixed = TRUE)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(tools::md5sum(path), before)
  writeLines("Imports: projr (>= 0.27.0)", desc)
  git <- list(Packages = list(projr = list(Source = "GitHub", Version = "0.5.2-10")))
  expect_identical(.populate_requirements(sb$project, git)$stale$projr$locked, "0.5.2-10")
})

test_that("development scan extends only the in-memory request and reuses cached additions", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fixture <- .recovery_fixture()
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  lock <- fixture$cases$left
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  script <- file.path(sb$project, "analysis.R")
  writeLines(c("library(dcLeft)", "library(dcProbeUser)", "library(dcABefore)"), script)

  exact <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(exact$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcABefore")))
  renvvv_restore_relaxed(sb$project, sb$library, prefer_binaries = FALSE, scan = FALSE)
  expect_false(dir.exists(file.path(sb$library, "dcABefore")))

  run <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_setequal(run$scan$planned, c("dcProbeUser", "dcProbe", "dcABefore"))
  expect_false(anyDuplicated(vapply(run$attempt_log, `[[`, "", "id")) > 0L)
  fresh_rows <- Filter(function(row) row$package %in% run$scan$planned, run$packages)
  expect_length(fresh_rows, 3L)
  expect_true(all(vapply(fresh_rows, function(row) is.null(row$lockfile_match), FALSE)))
  expect_identical(.recovery_run_fixture(sb$library, "dcProbeUser"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(tools::md5sum(path), before)

  # Check the cache-first path without a usable source index or library.
  index <- file.path(fixture$workspace, "repo", "src", "contrib")
  offline <- paste0(index, "-offline")
  stopifnot(file.rename(index, offline))
  on.exit(file.rename(offline, index), add = TRUE)
  fresh <- file.path(sb$root, "fresh")
  warm <- renvvv_restore_relaxed(sb$project, fresh, prefer_binaries = FALSE)
  expect_setequal(warm$scan$planned, run$scan$planned)
  expect_identical(.recovery_run_fixture(fresh, "dcProbeUser"), "1.0.0")
  expect_identical(tools::md5sum(path), before)

  unlink(script)
  lock$Packages <- list()
  for (bad in list(character(), "malformed DCF")) {
    target <- tempfile(tmpdir = sb$root)
    dir.create(file.path(target, "dcInvalid"), recursive = TRUE)
    file <- file.path(target, "dcInvalid", "DESCRIPTION")
    writeLines(bad, file)
    result <- suppressWarnings(renv3_populate(sb$project, target, lockfile = lock,
      prefer_binaries = FALSE, extra = c("dcInvalid", "dcABefore")))
    expect_identical(result$status, "partial")
    expect_true("dcInvalid" %in% names(result$scan$unresolved))
    expect_identical(readLines(file), bad)
    expect_identical(.recovery_run_fixture(target, "dcABefore"), "1.0.0")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("a scan cannot replace Git records, alter pinned dependencies or mask missing records", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fixture <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- fixture$cases$left
  lock$Packages$dcABefore <- list(Package = "dcABefore", Source = "GitHub",
                                 RemoteSha = strrep("a", 40L), Version = "1.0.0")
  writeLines(c("library(dcABefore)", "library(dcRight)", "library(dcMissing)"),
             file.path(sb$project, "analysis.R"))
  extra <- .restore_scan(sb$project, lock, sb$library)
  expect_length(extra$records, 0L)
  expect_setequal(names(extra$unresolved), c("dcRight", "dcMissing"))
  lock$Packages$dcABefore <- NULL
  writeLines(c("Package: Example", "Version: 1.0", "Imports: dcMissing (>= 1.0)"),
             file.path(sb$project, "DESCRIPTION"))
  run <- renvvv_restore_relaxed(sb$project, sb$library, lock, prefer_binaries = FALSE)
  expect_identical(run$status, "partial")
  expect_setequal(names(run$scan$unresolved), c("dcRight", "dcMissing"))
  expect_match(run$scan$unresolved[["dcMissing"]], "requires dcMissing >= 1.0.*No verified local candidate")
  expect_length(run$scan$stale, 0L)
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcRight")))
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("only implicit no-lock relaxed requests initialise a project", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  path <- renv::paths$lockfile(project = sb$project)
  expect_error(renvvv_restore_exact(sb$project), "lockfile")
  expect_error(renvvv_restore_relaxed(sb$project, lockfile = path), "lockfile")
  expect_error(renvvv_restore_relaxed(sb$project, sb$library), "default project library")
  expect_identical(renv3_populate, renv3_restore_relaxed)
  expect_identical(renvvv_populate, renv3_populate)
  expect_identical(renvvv_restore_relaxed, renv3_restore_relaxed)
  expect_identical(renvvv_restore_exact, renv3_restore_exact)
  result <- renvvv_populate(sb$project, scan = FALSE)
  expect_identical(result$operation, "init")
  expect_false(result$snapshot)
  expect_false(file.exists(path))
})


test_that("relaxed restoration repairs an older library and never downgrades a newer one", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$left
  lock$Packages$dcLeft <- NULL
  restore <- function(version, limit = NULL) {
    lock$Packages$dcDep$Version <- version
    renvvv_restore_relaxed(sb$project, sb$library, lock, prefer_binaries = FALSE, scan = FALSE,
                           limit = limit)
  }
  expect_identical(restore("1.0.0")$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(restore("2.0.0")$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  # An existing major difference remains installed. Count it as a permitted
  # substitution only when the operation allows a major change.
  expect_false(identical(restore("1.0.0")$status, "complete"))
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(restore("1.0.0", "major")$packages[[1L]]$outcome, "substituted")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")

  writeLines(c("Package: Example", "Version: 1.0", "Imports: dcDep (== 1.0.0)"),
             file.path(sb$project, "DESCRIPTION"))
  run <- renv3_populate(sb$project, sb$library, lock, prefer_binaries = FALSE, limit = "major")
  expect_identical(run$status, "partial")
  expect_length(run$scan$stale, 0L)
  expect_match(run$scan$unresolved[["dcDep"]], "requires dcDep == 1.0.0.*installed.*2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
})

test_that("scanned population checks R and base constraints outside the lock", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(Packages = list()), path)
  before <- tools::md5sum(path)
  writeLines(c("Package: Example", "Version: 1.0", "Depends: R (>= 99.0)",
               "Imports: stats (>= 99.0), utils (>= 3.0)"), file.path(sb$project, "DESCRIPTION"))
  run <- renv3_populate(sb$project, sb$library)
  expect_identical(run$status, "partial")
  expect_setequal(names(run$scan$unresolved), c("R", "stats"))
  expect_length(run$scan$stale, 0L)
  expect_identical(renv3_populate(sb$project, sb$library, scan = FALSE)$status, "complete")
  expect_identical(tools::md5sum(path), before)
})

test_that("scanned population checks the project renv version after bare init", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  writeLines(c("Package: Example", "Version: 1.0", "Imports: renv (>= 99.0)"),
             file.path(sb$project, "DESCRIPTION"))
  run <- renv3_populate(sb$project)
  expect_identical(run$status, "partial")
  expect_match(run$scan$unresolved[["renv"]], "requires renv >= 99.0", fixed = TRUE)
  expect_length(run$scan$stale, 0L)
  expect_null(renv3_populate(sb$project, scan = FALSE)$scan)
  expect_identical(withVisible(renv3_populate(sb$project, details = FALSE)),
                   list(value = TRUE, visible = FALSE))
  expect_false(file.exists(run$lockfile))
})

test_that("unresolved mandatory pins fail population and setup within selected scope", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$left
  lock$Packages <- list()
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  pin <- list(version = "1.0")
  pins <- list(dcGhost = pin, dcOtherGhost = pin, dcSkipped = pin)
  for (operation in c("populate", "setup")) {
    run <- if (operation == "populate") {
      renv3_populate(sb$project, sb$library, packages = c("dcGhost", "dcSkipped"),
                     skip = "dcSkipped", pins = pins)
    } else {
      renv3_setup(sb$project, sb$library, packages = c("dcGhost", "dcSkipped"),
                  skip = "dcSkipped", pins = pins, snapshot = FALSE)
    }
    expect_identical(run$policy_compliance, "violated")
    expect_identical(run$status, "failed")
    phase <- if (operation == "populate") run else run$phases$populate
    expect_identical(names(phase$policy_failures), "dcGhost")
    expect_match(phase$policy_failures$dcGhost, "identity")
  }
  other <- renv3_populate(sb$project, sb$library, packages = "dcMissing", pins = pins)
  expect_identical(other$policy_compliance, "compliant")
})
