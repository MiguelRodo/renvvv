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
  update <- function(version) {
    renv3_update(args_update = list(project = sb$project, library = sb$library),
                 backend = "native", prefer_binaries = FALSE, details = TRUE,
                 pins = list(dcUp = list(version = version)))
  }
  replacement <- update("2.0.0")
  row <- replacement$packages[[1L]]
  expect_identical(replacement$status, "complete")
  expect_identical(replacement$policy_compliance, "compliant")
  expect_identical(replacement$lockfile_fidelity, "different")
  expect_identical(row$lockfile$version, "1.0.0")
  expect_identical(row$lockfile_match, "different")
  expect_identical(row$outcome, "updated")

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
