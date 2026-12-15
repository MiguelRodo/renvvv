test_that("Windows retries one missing native source install after failed batch resolution", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv") &&
                "destdir" %in% names(formals(renv::retrieve)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renvvv.provider.type = "source", repos = c(CRAN = fx$repo))
  on.exit(options(old))
  resolved <- FALSE
  local_mocked_bindings(.source_requests = function(args, ...) {
    if (resolved && length(args$packages) > 1L) {
      return(list(records = args$packages, dependencies = list(dcDep = list(Version = "1.0"))))
    }
    if ("dcMissing" %in% args$packages) stop("Missing source archive.")
    list(records = args$packages)
  })
  attempts <- 0L
  failure <- "package installation failed\n- dcZAfter"
  local_mocked_bindings(record = function(...) stop("Offline fixture"), .package = "renv")
  local_mocked_bindings(install = function(packages, library, ...) {
    attempts <<- attempts + 1L
    if (attempts <= failures) stop(failure)
    utils::install.packages("dcZAfter", lib = library, repos = c(CRAN = fx$repo),
                            type = "source", quiet = TRUE)
  }, .package = "renv")
  run <- function(..., windows = TRUE, prompt = FALSE, library = sb$library,
                  refs = c("dcMissing", "dcZAfter")) {
    attempts <<- 0L
    args <- list(project = sb$project, library = library, type = "source", ...)
    report <- .provision_begin("install", refs, library = sb$library, fallback = sb$library,
                               use_pak = FALSE)
    suppressMessages(.renv_install_robust_impl(refs, prompt, args, report,
                                               list(selected = "native"), windows = windows))
    .provision_result(report)
  }
  failures <- 3L
  expect_identical(run()$status, "failed")
  expect_identical(attempts, 2L)
  expect_identical(run(windows = FALSE)$attempts, 3L)
  expect_identical(run(library = NULL)$attempts, 3L)
  expect_identical(run(library = c(sb$library, .Library))$attempts, 3L)
  expect_identical(run(refs = c("dcMissing", "dcZAfter", "dcZAfter"))$attempts, 4L)
  expect_identical(run(rebuild = TRUE)$attempts, 3L)
  expect_identical(run(prompt = TRUE)$attempts, 3L)
  expect_identical(run(transactional = TRUE)$attempts, 3L)
  expect_identical(run(refs = c("dcMissing", "team/dcZAfter@v1"))$attempts, 3L)
  expect_identical(run(refs = "dcZAfter")$attempts, 2L)
  failure <- "permission denied"
  expect_identical(run()$attempts, 3L)

  failure <- "package installation failed\n- dcZAfter"
  # A batch that reached installation already tried the worker once.
  resolved <- TRUE
  expect_identical(run()$attempts, 3L)
  resolved <- FALSE
  failures <- 1L
  result <- run()
  expect_identical(result$status, "partial")
  expect_identical(result$packages[[2L]]$outcome, "installed")
  expect_identical(vapply(result$attempt_log, `[[`, "", "state"),
                   c("error", "error", "error", "completed"))
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  expect_identical(run()$attempts, 3L)
})
