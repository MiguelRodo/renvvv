test_that("restore distinguishes missing pins and skipped prerequisites", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  record <- function(pkg) {
    list(Package = pkg, Version = "2.0.0", Source = "Repository", Repository = "CRAN")
  }
  records <- list(dcMissing = record("dcMissing"), dcSkipped = record("dcSkipped"),
                  dcWant = record("dcWant"))
  records$dcWant$Requirements <- "dcSkipped"
  lock <- list(R = list(Repositories = list(CRAN = fx$new)), Packages = records)
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  result <- renv3_restore(args_restore = list(project = sb$project, library = sb$library),
                          skip = "dcSkipped", pins = list(dcMissing = list(version = "locked")),
                          details = TRUE, prefer_binaries = FALSE, backend = "native")
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(result$policy_compliance, "violated")
  expect_identical(rows$dcMissing$outcome, "missing")
  expect_match(rows$dcMissing$policy_failure, "identity")
  expect_identical(rows$dcSkipped$outcome, "skipped")
  expect_null(rows$dcSkipped$policy_failure)
  expect_identical(rows$dcWant$outcome, "dependency_blocked")
  expect_match(rows$dcWant$policy_failure, "dcSkipped")
  expect_identical(rows$dcWant$recovery$blocked_by, "dcSkipped")
})

test_that("update checks replacement and unchanged pins against separate baselines", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  repos <- c(CRAN = fx$new)
  old <- options(repos = repos, renv.config.repos.override = repos)
  on.exit(options(old))
  rec <- list(Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = fx$new)), Packages = list(dcUp = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  update <- function(version, check = FALSE) {
    renv3_update(args_update = list(project = sb$project, library = sb$library),
                 backend = "native", prefer_binaries = FALSE, details = TRUE,
                 check = check, pins = list(dcUp = list(version = version)))
  }
  replacement <- update("2.0.0")
  row <- replacement$packages[[1L]]
  expect_identical(replacement$status, "complete")
  expect_identical(replacement$policy_compliance, "compliant")
  expect_identical(replacement$lockfile_fidelity, "different")
  expect_identical(row$lockfile$version, "1.0.0")
  expect_identical(row$lockfile_match, "different")
  expect_identical(row$outcome, "updated")

  preview <- update("locked", check = TRUE)
  expect_identical(preview$packages[[1L]]$outcome, "held_back")
  expect_match(preview$packages[[1L]]$reason, "pinned version")
  expect_identical(preview$attempts, 0L)

  mismatch <- update("locked")
  expect_identical(mismatch$status, "failed")
  expect_identical(mismatch$environment_status, "complete")
  expect_identical(mismatch$policy_compliance, "violated")
  expect_identical(mismatch$packages[[1L]]$outcome, "failed_retained")
  expect_match(mismatch$packages[[1L]]$policy_failure, "identity")
  expect_identical(mismatch$attempts, 0L)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")

  matching <- update("2.0.0")
  expect_identical(matching$policy_compliance, "compliant")
  expect_identical(matching$packages[[1L]]$outcome, "already_current")
  expect_identical(matching$attempts, 0L)
  expect_identical(tools::md5sum(path), before)
})

test_that("a retained client respects pins on dependencies added after the lock", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  .recovery_update_project(sb, fx)
  repos <- c(CRAN = fx$new)
  old <- options(repos = repos, renv.config.repos.override = repos)
  on.exit(options(old))
  utils::install.packages("dcSkipped", lib = sb$library, repos = repos,
                          type = "source", quiet = TRUE)
  update <- function(version = NULL, skip = character(), limits = NULL) {
    pins <- if (!is.null(version)) list(dcSkipped = list(version = version))
    renv3_update(args_update = list(project = sb$project, library = sb$library),
                 backend = "native", prefer_binaries = FALSE, details = TRUE,
                 packages = "dcWant", skip = skip, pins = pins, limits = limits)
  }
  path <- file.path(sb$library, "dcSkipped", "DESCRIPTION")
  before <- tools::md5sum(path)
  # A stale preview may omit a dependency present in the actual package.
  stale_update <- function(...) {
    index <- .update_index
    testthat::local_mocked_bindings(.update_index = function(repos, type) {
      db <- index(repos, type)
      db["dcWant", "Imports"] <- NA_character_
      db
    })
    update(...)
  }
  for (rules in list(list(version = "locked", skip = "dcSkipped"),
                     list(limits = c(dcSkipped = "minor")))) {
    held <- do.call(update, rules)
    expect_identical(held$attempts, 0L)
    expect_identical(held$packages[[1L]]$outcome, "held_back")
    expect_match(held$packages[[1L]]$reason, "dcSkipped")
    expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")

    staged <- do.call(stale_update, rules)
    expect_gt(staged$attempts, 0L)
    expect_identical(staged$packages[[1L]]$outcome, "held_back")
    expect_match(staged$packages[[1L]]$reason, "dcSkipped")
    expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")
  }

  allowed <- update("2.0.0", "dcSkipped")
  expect_identical(allowed$packages[[1L]]$outcome, "updated")
  expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "2.0.0")
  for (skip in list(character(), "dcSkipped")) {
    result <- update("locked", skip)
    expect_identical(result$attempts, 0L)
    expect_identical(result$policy_compliance, "violated")
    expect_identical(result$packages[[1L]]$package, "dcWant")
    expect_match(result$packages[[1L]]$policy_failure, "dcSkipped")
  }
  matching <- update("2.0.0", "dcSkipped")
  expect_identical(matching$attempts, 0L)
  expect_identical(matching$policy_compliance, "compliant")
  expect_identical(tools::md5sum(path), before)
  expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "2.0.0")
})

test_that("missing update requests violate mandatory pins but not movement caps", {
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .empty_repo())
  old <- options(repos = repos, renv.config.repos.override = repos)
  on.exit(options(old))
  rec <- list(Package = "dcMissing", Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = as.list(repos)), Packages = list(dcMissing = rec))
  args <- list(project = sb$project, library = sb$library, lockfile = lock)
  testthat::local_mocked_bindings(.recovery_update = function(...) "dcMissing")
  update <- function(...) {
    renv3_update(args_update = args, backend = "native", details = TRUE, prefer_binaries = FALSE, ...)
  }
  for (limit in list(NULL, "major", "patch")) {
    expect_no_warning(result <- update(limit = limit))
    expect_identical(result$status, "failed")
    expect_identical(result$packages[[1L]]$outcome, "missing")
    expect_identical(result$policy_compliance, "compliant")
    expect_null(result$packages[[1L]]$policy_failure)
  }
  expect_no_warning(result <- update(pins = list(dcMissing = list(version = "locked"))))
  expect_identical(result$packages[[1L]]$outcome, "missing")
  expect_identical(result$policy_compliance, "violated")
  expect_match(result$packages[[1L]]$policy_failure, "identity")
})

test_that("a missing update pin preserves a more specific blocked-client reason", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .recovery_update_fixture()$new)
  old <- options(repos = repos, renv.config.repos.override = repos)
  on.exit(options(old))
  rec <- list(Package = "dcWant", Version = "2.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = as.list(repos)), Packages = list(dcWant = rec))
  result <- renv3_update(args_update = list(project = sb$project, library = sb$library, lockfile = lock),
                         backend = "native", details = TRUE, prefer_binaries = FALSE,
                         skip = "dcSkipped", pins = list(dcWant = list(version = "locked")))
  expect_identical(result$policy_compliance, "violated")
  expect_match(result$packages[[1L]]$policy_failure, "dcSkipped")
})
