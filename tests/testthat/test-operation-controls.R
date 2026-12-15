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
    if (utils::packageVersion("renv") == "1.3.1") {
      expect_identical(renv::config$pak.enabled(), opt)
    }
    expect_identical(.backend_select("auto")$selected, "native")
    expect_false(.with_backend("native", renv::config$pak.enabled()))
    expect_identical(getOption("renv.config.pak.enabled"), opt)
    expect_identical(Sys.getenv("RENV_CONFIG_PAK_ENABLED"), as.character(!opt))
  }
})

test_that("rebuild goes to the native installer on the batch and retry", {
  seen <- list()
  build <- c(dcProbe = "--enable-local")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  old <- options(configure.args = build, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  target <- sb$library
  capture <- function(packages, ..., rebuild, library, type) {
    seen[[length(seen) + 1L]] <<- list(
      rebuild, library, type, getOption("configure.args"), renv::config$pak.enabled()
    )
    if (length(packages) > 1) stop("local build failure")
    invisible(TRUE)
  }
  testthat::local_mocked_bindings(install = capture, .package = "renv")
  result <- suppressWarnings(suppressMessages(renv3_install(
    c("dcProbe", "dcZAfter"), prefer_binaries = FALSE, backend = "auto", details = TRUE,
    args_install = list(rebuild = TRUE, library = target, type = "source")
  )))
  expect_identical(result$requested_backend, "auto")
  expect_identical(result$selected_backend, "native")
  expect_match(result$backend_reason, "rebuild")
  expect_length(seen, 3L)
  for (call in seen) expect_identical(call, list(TRUE, target, "source", build, FALSE))
})

test_that("a later failure keeps the cached success and leaves other libraries alone", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new,
                 renv.config.pak.enabled = FALSE)
  staged <- options(renv.config.install.staged = NULL)
  stage_env <- Sys.getenv("RENV_CONFIG_INSTALL_STAGED", unset = NA)
  wd <- setwd(sb$project)
  on.exit({
    options(staged)
    if (is.na(stage_env)) Sys.unsetenv("RENV_CONFIG_INSTALL_STAGED") else
      Sys.setenv(RENV_CONFIG_INSTALL_STAGED = stage_env)
    options(old)
    setwd(wd)
  }, add = TRUE, after = FALSE)
  project_lib <- renv::paths$library(project = sb$project)
  dir.create(project_lib, recursive = TRUE)
  utils::install.packages(c("dcUp", "dcFail", "dcStay"), lib = project_lib,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  seed <- file.path(sb$root, "seed")
  dir.create(seed)
  renv::install("dcUp", project = sb$project, library = seed,
                repos = c(CRAN = fx$new), type = "source", prompt = FALSE)
  packages <- c("dcUp", "dcFail")
  records <- lapply(packages, function(pkg) {
    list(Package = pkg, Version = "2.0.0", Source = "Repository", Repository = "CRAN",
         Requirements = "R")
  })
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
    Packages = stats::setNames(records, packages)
  ), path)
  before <- tools::md5sum(path)
  activated <- FALSE
  testthat::local_mocked_bindings(.check_renv_activation = function() activated <<- TRUE)
  for (mode in c("cache", "transaction")) {
    target <- file.path(sb$root, paste0("target-", mode))
    dir.create(target)
    expect_true(all(file.copy(list.files(project_lib, full.names = TRUE), target, recursive = TRUE)))
    args <- list(library = target)
    expect_error(renv3_update(transactional = TRUE, args_update = args), "transactional")
    expect_error(renv3_restore(args_restore = c(args, list(clean = TRUE))), "clean")
    expect_identical(.recovery_run_fixture(target, "dcUp"), "1.0.0")
    result <- if (mode == "cache") {
      renv3_update(prefer_cache = TRUE, backend = "native", prefer_binaries = FALSE,
                   args_update = c(args, list(project = sb$project)), details = TRUE)
    } else {
      if (!"transactional" %in% names(formals(renv::restore))) next
      if (is.function(renv::config$install.staged)) {
        activated <- FALSE
        for (option in list(FALSE, NULL)) {
          options(renv.config.install.staged = option)
          if (is.null(option)) Sys.setenv(RENV_CONFIG_INSTALL_STAGED = "false")
          expect_error(renv3_restore(transactional = TRUE, args_restore = args), "install.staged")
          expect_false(activated)
          expect_identical(.recovery_run_fixture(target, "dcUp"), "1.0.0")
          expect_identical(tools::md5sum(path), before)
        }
        Sys.unsetenv("RENV_CONFIG_INSTALL_STAGED")
      }
      renv3_restore(transactional = TRUE, args_restore = c(args, list(project = sb$project)),
                    prefer_binaries = FALSE, details = TRUE)
    }
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    expect_identical(result$status, "partial")
    expect_identical(rows$dcFail$outcome, "failed_retained")
    if (mode == "cache") {
      expect_identical(result$attempt_log[[1L]]$backend, "renv-cache")
      expect_match(rows$dcUp$cache, "^cache_hit_")
    } else {
      expect_identical(result$requested_backend, "auto")
      expect_identical(result$selected_backend, "native")
      expect_match(result$backend_reason, "transactional")
      expect_gt(result$attempts, 1L)
      expect_identical(rows$dcUp$outcome, "updated")
    }
    expect_identical(.recovery_run_fixture(target, "dcUp"), "2.0.0")
    expect_identical(.recovery_run_fixture(project_lib, "dcUp"), "1.0.0")
    for (lib in c(project_lib, target)) {
      expect_identical(.recovery_run_fixture(lib, "dcFail"), "1.0.0")
      expect_identical(.recovery_run_fixture(lib, "dcStay"), "1.0.0")
    }
    expect_identical(tools::md5sum(path), before)
  }
})
