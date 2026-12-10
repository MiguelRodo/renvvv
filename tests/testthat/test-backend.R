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

test_that("auto and pak both require a cache-aware renv; pak errors without one", {
  skip_if_not_installed("pak")
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(renv_only = FALSE) {
      "renv lacks the pak installed-package cache integration"
    }
  )
  old_option <- options(renv.config.pak.enabled = NULL)
  on.exit(options(old_option), add = TRUE)
  withr_env <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
  on.exit(if (!is.na(withr_env)) Sys.setenv(RENV_CONFIG_PAK_ENABLED = withr_env), add = TRUE)
  expect_identical(suppressMessages(.backend_select("auto"))$selected, "native")
  expect_error(.backend_select("pak"), "unavailable: renv lacks")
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

.backend_test_env <- function(backend, args_restore) {
  env <- new.env()
  for (name in names(formals(renvvv_restore))) {
    assign(name, eval(formals(renvvv_restore)[[name]]), envir = env)
  }
  assign("backend", backend, envir = env)
  assign("args_restore", args_restore, envir = env)
  env
}

test_that("without the opt-in nothing is installed; auto continues, pak stops", {
  skip_if_not_installed("pak")
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(renv_only = FALSE) "renv lacks it",
    renvvv_provisioner = function(...) stop("must not be called")
  )
  tool_dir <- tempfile("renvvv-tools-")
  old <- options(renvvv.tool_dir = tool_dir, renvvv.provision_renv = NULL,
                 renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  old_env <- Sys.getenv("RENVVV_PROVISION_RENV", unset = NA)
  Sys.unsetenv("RENVVV_PROVISION_RENV")
  on.exit(if (!is.na(old_env)) Sys.setenv(RENVVV_PROVISION_RENV = old_env), add = TRUE)
  args_restore <- list(project = tempdir())
  # auto stays in the session (native) unless the experimental engine is opted in.
  expect_null(.backend_delegate("restore", "auto", .backend_test_env("auto", args_restore)))
  if (length(find.package("renvvv", quiet = TRUE))) {
    expect_error(
      .backend_delegate("restore", "pak", .backend_test_env("pak", args_restore)),
      "not approved"
    )
    options(renvvv.provision_renv = FALSE)
    expect_null(.backend_delegate("restore", "auto", .backend_test_env("auto", args_restore)))
  }
  expect_false(dir.exists(tool_dir))
  # Unapproved in a non-interactive session unless explicitly allowed.
  options(renvvv.provision_renv = NULL)
  expect_false(.backend_consent("ref", tool_dir, ask = TRUE))
  options(renvvv.provision_renv = TRUE)
  expect_true(.backend_consent("ref", tool_dir))
})

# End to end with the network: opt in, install the pinned cache-aware renv into
# a fresh tool directory, restore in the isolated worker, then prewarm with the
# installed engine reused offline. Set RENVVV_TEST_ENGINE_INSTALL=true to run.
test_that("an opted-in engine is installed once, used, then reused offline", {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("RENVVV_TEST_ENGINE_INSTALL"), "true"),
              "Set RENVVV_TEST_ENGINE_INSTALL=true to install the cache-aware renv")
  skip_if_not_installed("pak")
  skip_if_not_installed("callr")
  skip_if(!length(find.package("renvvv", quiet = TRUE)), "The worker requires an installed renvvv")
  skip_if(is.null(.backend_pak_problem(renv_only = TRUE)),
          "The loaded renv already has the pak cache integration")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  renv::lockfile_write(fx$cases$consistent, file.path(sb$project, "renv.lock"))
  tool_dir <- file.path(sb$root, "tools")
  old <- options(renvvv.tool_dir = tool_dir, renvvv.provision_renv = TRUE,
                 renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)

  result <- suppressMessages(renvvv_restore(
    args_restore = list(project = sb$project, library = sb$library),
    backend = "pak", details = TRUE, prefer_binaries = FALSE
  ))
  expect_identical(result$requested_backend, "pak")
  expect_identical(result$provisioner$commit, .renvvv_pak_renv_ref)
  expect_identical(result$provisioner$backend, "pak")
  expect_identical(result$selected_backend, "pak")
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  engines <- Sys.glob(file.path(tool_dir, "*", "engine-*"))
  expect_length(engines, 1L)
  # The session's renv is untouched.
  expect_false(exists("renv_pak_cache_synchronize", envir = asNamespace("renv"), inherits = FALSE))

  # Offline reuse: no consent, no network; prewarm runs in the same engine.
  options(renvvv.provision_renv = FALSE)
  proxies <- c("http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY")
  old_proxy <- Sys.getenv(proxies, unset = NA)
  on.exit({
    Sys.unsetenv(proxies[is.na(old_proxy)])
    if (any(!is.na(old_proxy))) do.call(Sys.setenv, as.list(old_proxy[!is.na(old_proxy)]))
  }, add = TRUE)
  do.call(Sys.setenv, as.list(stats::setNames(rep("http://127.0.0.1:9", 4L), proxies)))
  cache <- file.path(sb$root, "cache-prewarm")
  dir.create(cache)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  warmed <- suppressMessages(renvvv_prewarm(project = sb$project, backend = "pak"))
  expect_identical(warmed$operation, "prewarm")
  expect_identical(warmed$status, "complete")
  expect_identical(warmed$provisioner$commit, .renvvv_pak_renv_ref)
  expect_identical(warmed$selected_backend, "pak")
  expect_setequal(vapply(warmed$packages, `[[`, "", "state"), "exact")
  expect_true(all(c("dcDep", "dcRight") %in% list.files(Sys.glob(file.path(cache, "*", "*", "*", "*")))))
  expect_identical(Sys.glob(file.path(tool_dir, "*", "engine-*")), engines)
})

test_that("the standard pak path exposes pak from a separate tool library", {
  skip_if_not_installed("pak")
  skip_if_not_installed("callr")
  root <- tempfile("renvvv-paktools-")
  dir.create(root)
  on.exit(.recovery_cleanup(root), add = TRUE)
  # renv's pak subprocess only sees the target libraries (here: an empty one).
  loads_pak <- function(libraries) {
    callr::r(function(libs) {
      .libPaths(libs)
      requireNamespace("pak", quietly = TRUE)
    }, list(libs = libraries), libpath = libraries, user_profile = FALSE,
    env = c(callr::rcmd_safe_env(), R_LIBS = "", R_LIBS_USER = tempfile(),
            R_LIBS_SITE = tempfile()))
  }
  target <- file.path(root, "library")
  dir.create(target)
  skip_if(loads_pak(target), "pak is in the system library")
  expect_identical(.backend_pak_libraries(target, FALSE, root), target)
  libraries <- .backend_pak_libraries(target, TRUE, root)
  expect_identical(libraries[1L], target)
  expect_length(libraries, 2L)
  expect_true(loads_pak(libraries))
  expect_identical(list.files(target), character())

  # A lockfile outside the staged scope prewarms through the standard restore
  # with pak, passing the tool library to renv.
  seen <- list()
  testthat::local_mocked_bindings(
    restore = function(...) {
      seen$restore <<- list(...)$library
      stop(structure(class = c("rlang_error", "error", "condition"), list(
        message = "error in pak subprocess", call = NULL,
        parent = simpleError("there is no package called 'pak'")
      )))
    },
    install = function(...) {
      seen$install <<- list(...)$library
      invisible(list())
    },
    .package = "renv"
  )
  testthat::local_mocked_bindings(.backend_pak_problem = function(renv_only = FALSE) NULL)
  lock <- list(
    R = list(Version = as.character(getRversion()),
             Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(remoteOnly = list(Package = "remoteOnly", Version = "1.0.0",
                                      Source = "GitHub", RemoteType = "github",
                                      RemoteUsername = "owner", RemoteRepo = "remoteOnly",
                                      RemoteSha = "abc"))
  )
  old <- Sys.getenv("RENV_PATHS_CACHE", unset = NA)
  Sys.setenv(RENV_PATHS_CACHE = file.path(root, "cache"))
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PATHS_CACHE") else
    Sys.setenv(RENV_PATHS_CACHE = old), add = TRUE)
  output <- capture.output(result <- renvvv_prewarm(lock, backend = "pak",
                                                    project = file.path(root)),
                           type = "message")
  expect_identical(result$strategy, "standard")
  expect_identical(result$selected_backend, "pak")
  expect_length(seen$restore, 2L)
  expect_identical(basename(seen$restore[2L]), "pak-tools")
  expect_identical(seen$install, seen$restore)
  expect_true(any(grepl("Caused by: there is no package called 'pak'", output, fixed = TRUE)))
})

test_that("condition messages include their parents", {
  parent <- simpleError("root cause")
  child <- structure(class = c("rlang_error", "error", "condition"),
                     list(message = "outer", call = NULL, parent = parent))
  expect_identical(.condition_message(child), "outer\nCaused by: root cause")
  expect_identical(.condition_message(parent), "root cause")
})
