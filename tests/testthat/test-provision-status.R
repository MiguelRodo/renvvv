test_that("a usable substitution succeeds unless a mandatory policy fails", {
  row <- list(package = "demo", lockfile = list(version = "1.0"), lockfile_match = "different",
              outcome = "substituted", usability = list(dependencies = "compatible",
                                                        loadability = "loadable"))
  rows <- list(row)
  result <- .provision_assess(list(status = .provision_status(rows), packages = rows))
  expect_identical(result$status, "complete")
  expect_identical(result$environment_status, "complete")
  expect_identical(result$lockfile_fidelity, "different")
  expect_identical(result$policy_compliance, "compliant")
  expect_identical(result$snapshot_outcome, "skipped")
  result$packages[[1L]]$policy_failure <- "A release pin is required."
  violation <- .provision_assess(result)
  expect_identical(violation$status, "failed")
  expect_identical(violation$environment_status, "complete")
  expect_identical(violation$policy_compliance, "violated")
  setup <- .provision_assess(list(status = "complete", phases = list(restore = violation)),
                             fidelity = "different", snapshot = "partial")
  expect_identical(setup$status, "failed")
  expect_identical(setup$policy_compliance, "violated")
  expect_identical(setup$snapshot_outcome, "partial")
})
