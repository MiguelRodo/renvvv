test_that("a Windows singleton native update retries only a failed, unchanged install", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")

  failure <- "package installation failed\n- dcUp"
  attempt <- 0L
  testthat::local_mocked_bindings(
    update = function(packages, library, prompt, lock, exclude) {
      attempt <<- attempt + 1L
      stopifnot(identical(packages, "dcUp"), !prompt, !lock, "dcStay" %in% exclude)
      if (attempt <= failures) stop(message)
      stopifnot(.recovery_cleanup(file.path(library, "dcUp")))
      utils::install.packages("dcUp", lib = library, repos = c(CRAN = fx$new),
                              type = "source", quiet = TRUE)
    }, .package = "renv"
  )
  run <- function(windows = TRUE) {
    attempt <<- 0L
    .recovery_update(c(dcUp = "dcUp"), list(selected = "native"), 3L, sb$library,
                     list(repos = c(CRAN = fx$new), lock = FALSE, type = "source"),
                     NULL, list(dcUp = list(Source = "Repository")),
                     skip = "dcStay", windows = windows)
  }

  failures <- 3L
  message <- "permission denied"
  expect_error(run(), "permission denied")
  expect_identical(attempt, 1L)
  message <- "invalid configuration"
  expect_identical(run(), "dcUp")
  expect_identical(attempt, 1L)
  message <- failure
  expect_identical(run(windows = FALSE), "dcUp")
  expect_identical(attempt, 1L)
  expect_identical(run(), "dcUp")
  expect_identical(attempt, 2L)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")

  failures <- 1L
  expect_length(run(), 0L)
  expect_identical(attempt, 2L)
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_length(run(), 0L)
  expect_identical(attempt, 0L)
})
