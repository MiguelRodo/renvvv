test_that("native staged restore leaves optional Remotes outside the library and cache", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  lock <- fx$cases$right
  lock$Packages$dcSuggests <- list(Package = "dcSuggests", Version = "1.0.0",
                                   Source = "Repository", Repository = "CRAN", Requirements = "R")
  old <- options(renv.config.install.remotes = TRUE, renv.config.pak.enabled = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  result <- renv3_restore_exact(sb$project, sb$library, lock, packages = "dcSuggests",
                                prefer_binaries = FALSE)
  expect_true(getOption("renv.config.install.remotes"))
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcSuggests"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcProbe")))
  expect_equal(nrow(renv3_cache_list("dcProbe")), 0L)
})

test_that("failed native restore restores the caller's Remotes setting", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- options(renv.config.install.remotes = TRUE)
  on.exit(options(old), add = TRUE)
  fail <- function(..., strict, retry) {
    stopifnot(identical(getOption("renv.config.install.remotes"), FALSE))
    stop("permission denied")
  }
  local_mocked_bindings(restore = fail, .package = "renv")
  expect_error(.recovery_run(.recovery_fixture()$cases$right, sb$library, project = sb$project),
               "permission denied")
  expect_true(getOption("renv.config.install.remotes"))
})
