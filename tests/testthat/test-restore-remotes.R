test_that("selected native restores leave optional dependencies outside the library and cache", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  lock <- fx$cases$build_policy
  lock$Packages$dcSuggests <- list(Package = "dcSuggests", Version = "1.0.0",
                                   Source = "Repository", Repository = "CRAN", Requirements = "R")
  old <- options(renv.config.install.remotes = TRUE, renv.config.pak.enabled = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  check <- function(route) {
    sb <- .recovery_sandbox()
    path <- file.path(sb$project, "renv.lock")
    renv::lockfile_write(lock, path)
    fields <- c(.strong_fields, if (route != "transactional") "Suggests")
    renv::settings$package.dependency.fields(fields, project = sb$project)
    args <- list(project = sb$project, library = sb$library, packages = "dcSuggests")
    result <- if (route == "staged") {
      do.call(renv3_restore_exact, c(args, list(prefer_binaries = FALSE)))
    } else {
      renv3_restore(args_restore = args, backend = "native", details = TRUE,
                    transactional = route == "transactional", prefer_cache = route == "cache",
                    prefer_binaries = FALSE)
    }
    expect_true(getOption("renv.config.install.remotes"))
    expect_identical(renv::settings$package.dependency.fields(project = sb$project), fields)
    expect_identical(result$status, "complete")
    expect_identical(.recovery_run_fixture(sb$library, "dcSuggests"), "1.0.0")
    expect_false(dir.exists(file.path(sb$library, "dcProbe")), info = route)
    expect_equal(nrow(renv3_cache_list("dcProbe")), 0L, info = route)
  }
  check("staged")
  check("transactional")
  check("cache")

  sb <- .recovery_sandbox()
  lock$Packages$dcSuggests$Requirements <- "dcProbe"
  result <- renv3_restore_exact(sb$project, sb$library, lock, packages = "dcSuggests",
                                prefer_binaries = FALSE)
  expect_identical(as.character(result$scope$dependencies), "dcProbe")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "1.0.0")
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
