test_that("unsafe controls fail before either phase or worker starts", {
  started <- FALSE
  unexpected <- function(...) {
    started <<- TRUE
    stop("unexpected project work")
  }
  testthat::local_mocked_bindings(
    .check_renv_activation = unexpected, .backend_delegate = unexpected,
    renvvv_restore = function(transactional, ...) unexpected()
  )
  for (arg in list(list(clean = TRUE), list(clea = TRUE), list(retry = FALSE),
                   list(transactional = TRUE), list(rebuild = "dcProbe"),
                   list(clean = FALSE, clean = TRUE))) {
    expect_error(renv3_restore(args_restore = arg), "cannot be combined")
    expect_error(renv3_restore_and_update(args_restore = arg), "cannot be combined")
  }
  expect_error(renv3_update(transactional = TRUE), "transactional")
  expect_error(renv3_restore_and_update(transactional = TRUE), "transactional")
  expect_error(renv3_restore_and_update(args_update = list(rebuild = TRUE)), "rebuild")
  expect_error(renv3_install("abc", args_install = list(rebuild = TRUE),
                             backend = "pak"), "pak")
  expect_error(.provision_check_args("restore", list(transactional = TRUE)), "transactional")
  expect_false(started)
})

test_that("an automatic backend veto survives conflicting pak configuration", {
  old <- options(renv.config.pak.enabled = TRUE)
  env <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  on.exit({
    options(old)
    if (is.na(env)) Sys.unsetenv("RENV_CONFIG_PAK_ENABLED") else Sys.setenv(RENV_CONFIG_PAK_ENABLED = env)
  }, add = TRUE)
  for (opt in c(TRUE, FALSE)) {
    options(renv.config.pak.enabled = opt)
    Sys.setenv(RENV_CONFIG_PAK_ENABLED = as.character(!opt))
    expect_identical(.backend_select("auto")$selected, "native")
    expect_false(.with_backend("native", renv::config$pak.enabled()))
    expect_identical(getOption("renv.config.pak.enabled"), opt)
    expect_identical(Sys.getenv("RENV_CONFIG_PAK_ENABLED"), as.character(!opt))
  }
})

test_that("rebuild goes to the native installer on the batch and retry", {
  seen <- list()
  target <- tempfile()
  dir.create(target)
  capture <- function(packages, ..., rebuild, library) {
    seen[[length(seen) + 1L]] <<- list(rebuild, library, renv::config$pak.enabled())
    if (length(packages) > 1) stop("local build failure")
    invisible(TRUE)
  }
  testthat::local_mocked_bindings(install = capture, .package = "renv")
  suppressWarnings(suppressMessages(renv3_install(
    c("dcProbe", "dcMissing"), prefer_binaries = FALSE,
    args_install = list(rebuild = TRUE, library = target)
  )))
  expect_length(seen, 3L)
  for (call in seen) expect_identical(call, list(TRUE, target, FALSE))
})
