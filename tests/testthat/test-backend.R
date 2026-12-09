test_that("backend and use_pak are mutually exclusive and validated", {
  expect_null(.backend_args(NULL, TRUE, TRUE))
  expect_identical(.backend_args("auto", FALSE, FALSE), "auto")
  expect_error(.backend_args("pak", TRUE, TRUE), "not both")
  expect_error(.backend_args("fast", FALSE, FALSE), "must be one of")
  expect_error(
    renvvv_install("x", backend = "native", use_pak = FALSE),
    "not both"
  )
})

test_that("auto respects an explicit opt-out and reports the reason", {
  old <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  old_option <- options(renv.config.pak.enabled = NULL)
  on.exit({
    options(old_option)
    if (is.na(old)) Sys.unsetenv("RENV_CONFIG_PAK_ENABLED") else
      Sys.setenv(RENV_CONFIG_PAK_ENABLED = old)
  }, add = TRUE)
  Sys.setenv(RENV_CONFIG_PAK_ENABLED = "false")
  selection <- suppressMessages(.backend_select("auto"))
  expect_identical(selection$selected, "native")
  expect_match(selection$reason, "disabled")

  # An unset setting does not itself prevent automatic selection.
  Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
  selection <- suppressMessages(.backend_select("auto"))
  expect_identical(selection$selected == "pak", is.null(.backend_pak_problem(TRUE)))
  if (selection$selected == "native") expect_true(nzchar(selection$reason))

  expect_identical(.backend_select("native")$selected, "native")
  expect_null(.backend_select("native")$reason)
})

test_that("auto needs a cache-aware renv; an explicit pak request does not", {
  skip_if_not_installed("pak")
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(automatic) {
      if (automatic) "renv lacks the pak installed-package cache integration"
    }
  )
  old_option <- options(renv.config.pak.enabled = NULL)
  on.exit(options(old_option), add = TRUE)
  withr_env <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
  on.exit(if (!is.na(withr_env)) Sys.setenv(RENV_CONFIG_PAK_ENABLED = withr_env), add = TRUE)
  expect_identical(suppressMessages(.backend_select("auto"))$selected, "native")
  expect_identical(.backend_select("pak")$selected, "pak")
})

test_that("the scoped backend is restored after success and error", {
  old <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  old_option <- options(renv.config.pak.enabled = "sentinel")
  on.exit({
    options(old_option)
    if (is.na(old)) Sys.unsetenv("RENV_CONFIG_PAK_ENABLED") else
      Sys.setenv(RENV_CONFIG_PAK_ENABLED = old)
  }, add = TRUE)
  Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
  seen <- .with_backend("pak", list(getOption("renv.config.pak.enabled"),
                                    Sys.getenv("RENV_CONFIG_PAK_ENABLED")))
  expect_identical(seen, list(TRUE, "TRUE"))
  expect_error(.with_backend("native", stop("boom")), "boom")
  expect_identical(getOption("renv.config.pak.enabled"), "sentinel")
  expect_identical(Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA), NA_character_)
  # NULL keeps the legacy inherited configuration untouched.
  expect_identical(.with_backend(NULL, getOption("renv.config.pak.enabled")), "sentinel")
})

test_that("without consent nothing is installed and the session continues", {
  skip_if_not_installed("pak")
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(automatic) if (automatic) "renv lacks it",
    renvvv_provisioner = function(...) stop("must not be called")
  )
  tool_dir <- tempfile("renvvv-tools-")
  old <- options(renvvv.tool_dir = tool_dir, renvvv.provision_renv = FALSE,
                 renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  args_restore <- list(project = tempdir())
  env <- environment()
  backend <- "auto"
  for (name in setdiff(names(formals(renvvv_restore)), names(env))) {
    assign(name, eval(formals(renvvv_restore)[[name]]), envir = env)
  }
  if (length(find.package("renvvv", quiet = TRUE))) {
    expect_message(expect_null(.backend_delegate("restore", "auto", env)), "not approved")
  }
  expect_false(dir.exists(tool_dir))
  # Unapproved in a non-interactive session unless explicitly allowed.
  options(renvvv.provision_renv = NULL)
  expect_false(.backend_consent("ref", tool_dir))
  options(renvvv.provision_renv = TRUE)
  expect_true(.backend_consent("ref", tool_dir))
})
