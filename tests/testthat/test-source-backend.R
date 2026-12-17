test_that("source installs report the native backend observed inside renv", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = TRUE)
  on.exit(options(old), add = TRUE)
  Sys.setenv(RENV_CONFIG_PAK_ENABLED = "TRUE")
  args <- list(project = sb$project, type = "source", repos = c(CRAN = fx$repo))
  observed <- logical()
  install <- renv::install
  local_mocked_bindings(install = function(...) {
    observed <<- c(observed, renv::config$pak.enabled())
    install(...)
  }, .package = "renv")

  # An explicit pak backend is mandatory, whereas legacy use_pak is a preference.
  args$library <- tempfile(tmpdir = sb$root)
  expect_error(renv3_install("dcZAfter", args_install = args, backend = "pak"),
               "pak.*verified source")
  expect_false(dir.exists(args$library))
  expect_length(observed, 0L)
  expect_true(renv::config$pak.enabled())

  for (request in list(list(use_pak = TRUE), list(use_pak = FALSE), list(backend = "auto"))) {
    args$library <- tempfile(tmpdir = sb$root)
    observed <- logical()
    result <- do.call(renv3_install, c(list("dcZAfter", args_install = args, details = TRUE), request))
    expect_identical(result$status, "complete")
    expect_identical(.recovery_run_fixture(args$library, "dcZAfter"), "1.0.0")
    expect_gt(result$attempts, 0L)
    expect_identical(observed, rep(FALSE, result$attempts))
    expect_identical(result$requested_backend, if (!is.null(request$backend)) "auto" else
      if (request$use_pak) "pak" else "renv")
    expect_identical(result$selected_backend, "native")
    expect_match(result$backend_reason, "source")
    expect_identical(vapply(result$attempt_log, `[[`, "", "backend"), rep("renv", result$attempts))
    expect_identical(as.character(result$effective_backends), "renv")
    expect_true(getOption("renv.config.pak.enabled"))
    expect_identical(Sys.getenv("RENV_CONFIG_PAK_ENABLED"), "TRUE")
  }
})
