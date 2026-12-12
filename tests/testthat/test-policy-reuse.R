test_that("native policy retries reuse only successful publications from this library", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fixture <- .recovery_fixture()
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(fixture$cases$incompatible, path)
  before <- tools::md5sum(path)
  # dcLeft requires dcDep 1.0.0 but the lock and dcRight require 2.0.0.
  result <- renvvv_restore(
    args_restore = list(lockfile = path, project = sb$project, library = sb$library),
    binary_policy = "exact", prefer_binaries = FALSE, details = TRUE
  )
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(result$status, "partial")
  expect_true(any(vapply(result$attempt_log, function(event) {
    event$strategy == "native_fallback" && "dcLeft" %in% event$packages
  }, FALSE)))
  expect_identical(rows$dcDep$attempts, 1L)
  expect_identical(rows$dcDep$acquisition, "source")
  expect_identical(rows$dcDep$recovery$publication, "installed")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
  expect_identical(rows$dcLeft$outcome, "missing")
  expect_false(file.exists(file.path(sb$library, "dcLeft")))
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
  expect_identical(tools::md5sum(path), before)
})
