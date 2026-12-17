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

test_that("automatic tools are scoped to the operation, including errors", {
  skip_if_not_installed("callr")
  skip_if_not_installed("fs")
  skip_if_not_installed("jsonlite")
  sb <- .recovery_sandbox()
  ambient <- .libPaths()
  old <- options(renvvv.provision_renv = NULL, renv.config.pak.enabled = NULL, renv.consent = NULL,
                 renvvv.cli.tools = sb$library)
  on.exit(options(old), add = TRUE)
  previous <- Sys.getenv("RENVVV_PROVISION_RENV", unset = NA)
  Sys.unsetenv("RENVVV_PROVISION_RENV")
  on.exit(if (!is.na(previous)) Sys.setenv(RENVVV_PROVISION_RENV = previous), add = TRUE)
  path <- NULL
  fail <- FALSE
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(renv_only = FALSE) "no cache support",
    .backend_engine = function(scratch) {
      expect_identical(.libPaths()[1L], sb$library)
      path <<- scratch
      dir.create(path)
      list(library = path, version = "1.3.1.9000", commit = "fixture", backend = "pak")
    },
    renvvv_provision = function(engine, ...) {
      expect_true(dir.exists(engine$library))
      if (fail) stop("worker interrupted")
      list(engine = engine, result = list(status = "complete"))
    }
  )
  run <- function() renvvv_install("fixture", args_install = list(project = sb$project),
                                    details = TRUE)
  expect_identical(run()$requested_backend, "auto")
  expect_identical(.libPaths(), ambient)
  expect_false(dir.exists(path))
  fail <- TRUE
  expect_error(run(), "worker interrupted")
  expect_identical(.libPaths(), ambient)
  expect_false(dir.exists(path))
  options(renvvv.provision_renv = FALSE)
  expect_null(.backend_delegate("restore", "auto", .backend_test_env("auto", list())))
  options(renvvv.provision_renv = TRUE, renv.consent = FALSE)
  expect_error(run(), "withdrawn")
})

test_that("default restore separates the provisioner's pak from a project pin", {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  skip_if(!nzchar(store), "No verified upstream pak engine was supplied")
  sb <- .recovery_sandbox()
  old <- options(renvvv.tool_dir = store, renvvv.provision_renv = NULL,
                 renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(.recovery_fixture()$cases$project_pak, path)
  cat("  \n", file = path, append = TRUE)
  before <- tools::md5sum(path)
  result <- renvvv_restore(args_restore = list(project = sb$project, library = sb$library),
                            details = TRUE)
  expect_identical(result$status, "complete")
  expect_identical(result$versions$pak, "0.11.2")
  expect_setequal(as.character(result$effective_backends), c("pak", "renv"))
  for (pkg in c("pak", "dcPakClient", "dcPakIndependent")) {
    expect_identical(.recovery_run_fixture(sb$library, pkg), "1.0.0")
  }
  expect_identical(tools::md5sum(path), before)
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
  expect_null(seen$install) # Never install an unpinned substitute after a locked failure.
  expect_true(any(grepl("Caused by: there is no package called 'pak'", output, fixed = TRUE)))
})

test_that("condition messages include their parents", {
  parent <- simpleError("root cause")
  child <- structure(class = c("rlang_error", "error", "condition"),
                     list(message = "outer", call = NULL, parent = parent))
  expect_identical(.condition_message(child), "outer\nCaused by: root cause")
  expect_identical(.condition_message(parent), "root cause")
})

test_that("restore defaults apply only when no explicit policy is supplied", {
  old <- options(renvvv.restore_policy = NULL)
  on.exit(options(old), add = TRUE)
  previous <- Sys.getenv("RENVVV_RESTORE_POLICY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENVVV_RESTORE_POLICY") else
    Sys.setenv(RENVVV_RESTORE_POLICY = previous), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_delegate = function(operation, backend, env) {
      list(binary = env$binary_policy, cache = env$prefer_cache, backend = backend)
    }
  )
  Sys.unsetenv("RENVVV_RESTORE_POLICY")
  expect_identical(renvvv_restore()$binary, "exact_then_newer")
  Sys.setenv(RENVVV_RESTORE_POLICY = "exact_or_newer")
  expect_identical(renvvv_restore()$binary, "exact_or_newer")
  expect_null(renvvv_restore(prefer_cache = TRUE)$binary)
  options(renvvv.restore_policy = "prefer_cache")
  expect_true(renvvv_restore()$cache)
  expect_false(renvvv_restore(prefer_cache = FALSE)$cache)
  expect_false(renvvv_restore(binary_policy = "exact")$cache)
  options(renvvv.restore_policy = "exact")
  expect_identical(renvvv_restore(), list(binary = NULL, cache = FALSE, backend = "auto"))
  options(renvvv.restore_policy = "unexpected")
  expect_error(renvvv_restore(), "RENVVV_RESTORE_POLICY")
})

test_that("CI bootstraps a missing pak only in scratch, respecting opt-out", {
  previous <- Sys.getenv("CI", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("CI") else Sys.setenv(CI = previous), add = TRUE)
  Sys.setenv(CI = "true")
  testthat::local_mocked_bindings(.provision_r = function(fun, args) {
    if (identical(fun, .provision_load_pak)) return(NULL)
    expect_identical(fun, .backend_install_pak)
    args[[1L]]
  })
  scratch <- tempfile()
  expect_error(.backend_tool_pak(scratch, FALSE), "unavailable")
  expect_identical(.backend_tool_pak(scratch, NA), file.path(scratch, "tools"))
})

test_that("exact restore delegates only the locked pass to cache-aware pak", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .recovery_file_url(sb$root))),
    Packages = list(gap = list(Package = "gap", Version = "1.0.0", Imports = "stats",
                               Source = "Repository", Repository = "CRAN"))
  )
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  worker <- FALSE
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) if (!worker) "no cache integration",
    .backend_engine = function(scratch) {
      list(library = scratch, version = "1.3.1.9000", commit = "fixture", backend = "pak")
    },
    renvvv_provision = function(engine, operation, project, library, staged, binary_policy, ...) {
      expect_identical(operation, "restore")
      expect_true(staged)
      expect_identical(binary_policy, "exact")
      worker <<- TRUE
      on.exit(worker <<- FALSE)
      result <- renv3_restore(args_restore = list(project = project, library = library),
                              binary_policy = binary_policy, backend = engine$backend, details = TRUE)
      list(engine = engine, result = result)
    },
    .policy_run = function(lock, library, project, binary_policy, ..., backend) {
      expect_identical(binary_policy, "exact")
      expect_identical(library, sb$library)
      expect_identical(backend, if (worker) "pak" else "native")
      list(states = c(gap = "missing"), rows = list())
    }
  )
  run <- function() renv3_restore_exact(sb$project, sb$library)
  result <- run()
  expect_identical(result$provisioner$commit, "fixture")
  expect_identical(result$selected_backend, "pak")
  expect_identical(result$recovery$mode, "exact")
  expect_identical(result$status, "failed")
  options(renv.config.pak.enabled = FALSE)
  expect_identical(run()$selected_backend, "native")
  options(renv.config.pak.enabled = NULL)
  expect_identical(renv3_restore_exact(sb$project, sb$library, path)$selected_backend, "native")
  lock$Packages$pinned <- list(Package = "pinned", Version = "1.0", Source = "GitHub",
                               RemoteSha = strrep("a", 40L))
  renv::lockfile_write(lock, path)
  expect_identical(run()$selected_backend, "pak")
  lock$Packages$renv <- list(Package = "renv", Version = "0.0.1", Source = "Repository",
                             Repository = "CRAN")
  renv::lockfile_write(lock, path)
  dir.create(file.path(sb$library, "renv"))
  expect_identical(run()$selected_backend, "native")
  lock$Packages$gap <- NULL
  lock$Packages$renv <- NULL
  renv::lockfile_write(lock, path)
  expect_identical(run()$selected_backend, "native")
  testthat::local_mocked_bindings(.policy_run = function(...) list(states = c(pinned = "exact")))
  args <- list(project = sb$project, library = sb$library)
  expect_identical(renv3_restore(args_restore = args, details = TRUE)$selected_backend, "native")
  lock$Packages <- list()
  renv::lockfile_write(lock, path)
  expect_identical(run()$selected_backend, "native")
})

test_that("mixed exact restores keep pins and their dependents out of pak", {
  skip_if_not_installed("pak")
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  record <- function(pkg) list(Package = pkg, Version = "1.0.0",
                               Source = "Repository", Repository = "CRAN")
  lock <- list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
    Bioconductor = list(Version = "3.20"),
    Packages = list(
      plain = record("plain"),
      dependent = c(record("dependent"), list(Imports = "pinned")),
      pinned = list(Package = "pinned", Version = "1.0.0", Source = "GitHub",
                    RemoteUsername = "owner", RemoteRepo = "pinned", RemoteSha = strrep("a", 40))
    )
  )
  lock$R$Repositories <- c(lock$R$Repositories, as.list(.policy_bioc_repos("3.20")[c("BioCsoft", "BioCann")]))
  lock$Packages$annotation <- utils::modifyList(record("annotation"), list(Repository = "BioCann"))
  lock$Packages$software <- utils::modifyList(record("software"), list(Repository = "BioCsoft"))
  lock$Packages$marker <- list(Package = "marker", Version = "1.0.0", Source = "Bioconductor")
  lock$Packages$client <- c(record("client"), list(Imports = "annotation, software"))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  testthat::local_mocked_bindings(.backend_pak_problem = function(...) NULL)
  attempts <- list()
  testthat::local_mocked_bindings(
    restore = function(lockfile, packages, strict, retry, ...) {
      expect_true(strict)
      expect_false(retry)
      pak <- isTRUE(getOption("renv.config.pak.enabled"))
      if (pak) expect_identical(names(lockfile$Packages), "plain")
      attempts[[length(attempts) + 1L]] <<- list(pak = pak, packages = packages)
      # Nothing installed. The same exact pin must still get a native retry.
    }, .package = "renv"
  )
  result <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(attempts[[1L]], list(pak = TRUE, packages = "plain"))
  expect_false(any(vapply(attempts[-1L], `[[`, FALSE, "pak")))
  expect_setequal(attempts[[2L]]$packages, names(lock$Packages))
  expect_identical(result$status, "failed")
  expect_identical(tools::md5sum(path), before)
})

test_that("automatic exact restore uses warm cache and installed packages without bootstrap", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  cold <- renv3_restore_exact(sb$project, sb$library, lockfile = path, prefer_binaries = FALSE)
  expect_identical(cold$status, "complete")
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renvvv.providers = function() stop("unexpected download"),
                 renvvv.restore_policy = "exact")
  on.exit(options(old), add = TRUE)
  bootstraps <- 0L
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(scratch) {
      bootstraps <<- bootstraps + 1L
      list(library = scratch, backend = "pak")
    },
    renvvv_provision = function(...) stop("unexpected worker restore")
  )
  target <- file.path(sb$root, "fresh")
  for (source in c("cache", "installed")) {
    warm <- renv3_restore_exact(sb$project, target)
    expect_identical(warm$packages[[1L]]$acquisition, source)
    expect_identical(warm$status, "complete")
    expect_identical(.recovery_run_fixture(target, "dcABefore"), "1.0.0")
  }

  restore_plain <- function() {
    before <- tools::md5sum(path)
    for (policy in c("exact", "prefer_cache")) {
      options(renvvv.restore_policy = policy)
      library <- tempfile(tmpdir = sb$root)
      dir.create(library)
      if (!is.null(lock$Packages$renv)) {
        expect_true(file.copy(find.package("renv"), library, recursive = TRUE))
      }
      installed <- .pkg_installed_version("renv", library)
      args <- list(project = sb$project, library = library)
      result <- renv3_restore(args_restore = args, skip = "renv", details = TRUE,
                              prefer_binaries = FALSE)
      expect_identical(result$selected_backend, "native")
      expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
      expect_identical(tools::md5sum(path), before)
      expect_identical(.pkg_installed_version("renv", library), installed)
    }
  }
  restore_plain()
  expect_error(renv3_restore(args_restore = list(project = sb$project, library = target),
                             prefer_cache = TRUE, skip = c("renv", "dcABefore")),
               "constraints require staged restoration")

  # A warm cache must not conceal a missing project pin check.
  testthat::local_mocked_bindings(.policy_plan = function(...) stop("unexpected cache probe"))
  lock$Packages$renv <- list(Package = "renv", Version = "0.0.1", Source = "Repository",
                             Repository = "CRAN")
  renv::lockfile_write(lock, path)
  restore_plain()
  expect_identical(bootstraps, 0L)
})

test_that("plain pak restores enforce allowed origins and verify staged builds", {
  skip_if_not_installed("pak")
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  version <- as.character(utils::packageVersion("cli"))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(cli = list(Package = "cli", Version = version, Imports = "utils",
                                          Source = "Repository", Repository = "CRAN")))
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  old <- options(renvvv.provision.allowed_repos = "file:///excluded", renv.config.pak.enabled = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(.backend_pak_problem = function(...) NULL)
  attempted <- logical()
  testthat::local_mocked_bindings(
    restore = function(lockfile, library, strict, retry, ...) {
      expect_true(strict)
      expect_false(retry)
      expect_identical(lockfile$Packages$cli$Requirements, "utils")
      attempted <<- c(attempted, isTRUE(getOption("renv.config.pak.enabled")))
      stopifnot(file.copy(find.package("cli"), library[[1L]], recursive = TRUE))
      path <- file.path(library[[1L]], "cli", "DESCRIPTION")
      d <- read.dcf(path)
      d <- d[, !startsWith(colnames(d), "Remote"), drop = FALSE]
      d[1L, "Built"] <- sub("^R [^;]+", "R 0.0.0", d[1L, "Built"])
      write.dcf(cbind(d, RemoteRepos = repo), path)
    }, .package = "renv"
  )
  run <- function() renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_error(run(), "Explicit repos exclude")
  expect_error(renv3_restore(args_restore = list(project = sb$project, library = sb$library),
                             binary_policy = "exact_then_newer"), "Explicit repos exclude")
  expect_length(attempted, 0L)
  options(renvvv.provision.allowed_repos = repo)
  result <- run()
  expect_identical(attempted, c(TRUE, FALSE))
  expect_identical(result$status, "failed")
  expect_false(dir.exists(file.path(sb$library, "cli")))
})

test_that("the worker uses the caller's profile and protects search path libraries", {
  skip_if_not_installed("fs")
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL)
  paths <- .libPaths()
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    .libPaths(paths)
    options(old)
    if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = profile)
  }, add = TRUE)
  # The portable default profile selects the root despite the saved dev profile.
  Sys.setenv(RENV_PROFILE = "default")
  dir.create(file.path(sb$project, "renv/profiles/dev"), recursive = TRUE)
  writeLines("dev", file.path(sb$project, "renv/profile"))
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(sb$root))),
               Packages = list(rootOnly = list(Package = "rootOnly", Version = "1.0",
                                                Source = "Repository", Repository = "CRAN")))
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  lock$Packages <- list()
  renv::lockfile_write(lock, file.path(sb$project, "renv/profiles/dev/renv.lock"))
  target <- renv::paths$library(project = sb$project)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(scratch) list(library = scratch, backend = "pak",
                                             version = "1.3.1.9000", commit = "fixture"),
    renvvv_provision = function(engine, project, library, profile = NULL, ...) {
      expect_identical(.provision_profile(project, profile), "")
      expect_identical(library, target)
      list(engine = engine, result = list(selected_backend = "pak"))
    },
    .policy_run = function(...) list(states = c(rootOnly = "missing"), rows = list()),
    .renv_update_recover = function(lock_packages, selection, ...) list(selected_backend = selection$selected)
  )
  update <- function(backend = "auto") {
    renv3_update(args_update = list(project = sb$project), skip = "renv", backend = backend)
  }
  expect_identical(renv3_restore_exact(sb$project)$selected_backend, "pak")
  for (backend in c("auto", "pak")) {
    expect_identical(update(backend)$selected_backend, "pak")
    args <- list(project = sb$project)
    expect_true(renv3_restore_and_update(args_restore = args, args_update = args,
                                        backend = backend)$selected_backend == "pak")
  }
  dir.create(target, recursive = TRUE)
  .libPaths(c(target, paths))
  expect_identical(renv3_restore_exact(sb$project)$selected_backend, "native")
  expect_identical(update()$selected_backend, "native")
  .libPaths(c(sb$library, paths))
  args <- list(project = sb$project, library = sb$library)
  expect_identical(renv3_restore(args_restore = args, details = TRUE)$selected_backend, "native")

  .libPaths(c(target, paths))
  testthat::local_mocked_bindings(project = function(...) sb$project, .package = "renv")
  expect_identical(renv3_restore_exact(sb$project)$selected_backend, "pak")
  expect_identical(update()$selected_backend, "pak")
  dir.create(file.path(target, "renvvv"))
  expect_identical(update()$selected_backend, "native")
  expect_identical(renv3_restore_exact(sb$project)$selected_backend, "native")
})

test_that("automatic restores keep custom profile locks and cache opt-outs", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.config.cache.enabled = FALSE)
  vars <- Sys.getenv(c("RENV_PROFILE", "RENV_PATHS_RENV"), unset = NA)
  on.exit({
    options(old)
    Sys.unsetenv(names(vars))
    if (any(!is.na(vars))) do.call(Sys.setenv, as.list(vars[!is.na(vars)]))
  }, add = TRUE)
  Sys.unsetenv(names(vars))
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  result <- renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_length(list.files(sb$cache, recursive = TRUE), 0L)

  options(renv.config.cache.enabled = TRUE)
  Sys.setenv(RENV_PROFILE = "dev", RENV_PATHS_RENV = "custom")
  for (dir in c("custom", "renv")) {
    profile <- file.path(sb$project, dir, "profiles", "dev")
    dir.create(profile, recursive = TRUE)
    if (dir == "renv") lock$Packages <- list()
    renv::lockfile_write(lock, file.path(profile, "renv.lock"))
  }
  result <- renv3_restore_exact(sb$project, prefer_binaries = FALSE)
  expect_identical(result$status, "complete")
  expect_error(renv3_prewarm(project = sb$project, backend = "pak"), "default renv directory")
  warm <- renv3_prewarm(project = sb$project, prefer_binaries = FALSE)
  expect_identical(vapply(warm$packages, `[[`, "", "package", USE.NAMES = FALSE), "dcABefore")
  target <- renv::paths$library(project = sb$project)
  expect_identical(.recovery_run_fixture(target, "dcABefore"), "1.0.0")
})

test_that("automatic exact restores respect project cache and symlink settings cold and warm", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.settings.use.cache = FALSE, renv.config.cache.symlinks = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  restore <- function(acquisition) {
    library <- tempfile(tmpdir = sb$root)
    result <- renv3_restore_exact(sb$project, library, prefer_binaries = FALSE)
    expect_identical(result$status, "complete")
    expect_identical(result$selected_backend, "native")
    expect_identical(result$packages[[1L]]$acquisition, acquisition)
    expect_false(.recovery_is_link(file.path(library, "dcABefore")))
    expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
  }
  restore("source")
  expect_length(list.files(sb$cache, recursive = TRUE), 0L)
  options(renv.settings.use.cache = TRUE, renv.config.cache.symlinks = FALSE)
  restore("source")
  restore("cache")
  options(renv.settings.use.cache = NULL, renv.config.cache.symlinks = NULL)
  renv::settings$use.cache(FALSE, project = sb$project)
  restore("source")
  expect_true(renv::config$cache.enabled())
})

test_that("automatic installs keep project Remotes for indirect dependencies", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  remote <- .recovery_git_fixture()
  commit <- remote$advance("dcProbe")
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbeUser",
               paste0("Remotes: dcProbe=git::", remote$url, "@", commit)),
             file.path(sb$project, "DESCRIPTION"))
  target <- list(project = sb$project, library = sb$library)
  result <- renv3_install("dcProbeUser", args_install = target, details = TRUE)
  expect_identical(result$selected_backend, "native")
  expect_identical(.provision_installed("dcProbe", sb$library)$commit, commit)
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "B")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbeUser"), "1.0.0")
})

test_that("automatic installs can use a project cellar as their only source", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 repos = c(CRAN = .empty_repo()), renv.config.repos.override = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  wd <- setwd(sb$project)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  dir.create("renv/cellar", recursive = TRUE)
  archive <- file.path(.recovery_fixture()$workspace, "repo/src/contrib/dcABefore_1.0.0.tar.gz")
  expect_true(file.copy(archive, "renv/cellar"))
  target <- list(project = sb$project, library = sb$library)
  result <- renv3_install("dcABefore", args_install = target, details = TRUE)
  expect_identical(result$selected_backend, "native")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
})

test_that("automatic installs respect cache opt-out and copy settings before bootstrap", {
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renvvv.provision.keep_repos = FALSE, renv.config.cache.enabled = TRUE,
                 renv.settings.use.cache = FALSE, renv.config.cache.symlinks = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap"),
    .renv_install_robust_impl = function(selection, ...) selection$selected
  )
  target <- list(project = sb$project, library = sb$library)
  install <- function() renv3_install("fixture", args_install = target, prefer_binaries = FALSE)
  expect_identical(install(), "native")
  options(renv.settings.use.cache = TRUE, renv.config.cache.symlinks = FALSE)
  expect_identical(install(), "native")
})

test_that("automatic unlocked setup uses a warm cache without bootstrap", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .recovery_fixture()$repo)
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = FALSE,
                 renvvv.provision.keep_repos = FALSE, renv.config.cache.enabled = TRUE,
                 renv.settings.use.cache = TRUE, renv.config.cache.symlinks = NULL,
                 repos = repos, renv.config.repos.override = NULL, renv.cache.linkable = TRUE)
  on.exit(options(old), add = TRUE)
  # Seed the real cache with repository metadata so setup can verify the snapshot.
  renv::install("dcABefore", project = sb$project, library = sb$library, repos = repos, prompt = FALSE)
  options(renv.config.pak.enabled = NULL)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  writeLines("library(dcABefore)", file.path(sb$project, "analysis.R"))
  run <- renv3_setup(sb$project, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(.recovery_run_fixture(run$library, "dcABefore"), "1.0.0")
  expect_true("renv-cache" %in% run$effective_backends)
  expect_identical(renv::lockfile_read(run$lockfile)$Packages$dcABefore$Version, "1.0.0")
})

test_that("automatic installs and updates recheck the target renv pin and cache settings", {
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.config.cache.enabled = TRUE, renv.config.cache.symlinks = NULL)
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(scratch) list(library = scratch, backend = "pak"),
    renvvv_provision = function(engine, ...) list(engine = engine, result = list(selected_backend = "pak")),
    .renv_update_recover = function(lock_packages, selection, ...) list(selected_backend = selection$selected)
  )
  expect_true(file.copy(find.package("renv"), sb$library, recursive = TRUE))
  installed <- .pkg_installed_version("renv", sb$library)
  expect_identical(installed, as.character(utils::packageVersion("renv")))
  lock <- list(Packages = list(
    renv = list(Package = "renv", Version = "0.0.1", Source = "Repository", Repository = "CRAN"),
    example = list(Package = "example", Version = "1.0", Source = "Repository", Repository = "CRAN")
  ))
  path <- file.path(sb$project, "renv.lock")
  target <- list(project = sb$project, library = sb$library)
  update <- function() renv3_update(args_update = target, args_install = target, skip = "renv")
  check_worker <- function(expected) {
    for (operation in c("install", "restore_and_update")) {
      args <- list(args_install = target)
      if (operation == "install") args$packages <- "example" else {
        args$args_restore <- args$args_update <- target
      }
      delegated <- .backend_delegate(operation, "auto", list(), args)
      expect_identical(delegated$selected_backend, expected, info = operation)
    }
  }
  renv::lockfile_write(lock, path)
  expect_identical(update()$selected_backend, "native")
  check_worker(NULL)
  lock$Packages$renv$Version <- installed
  renv::lockfile_write(lock, path)
  expect_identical(update()$selected_backend, "pak")
  check_worker("pak")
  cellar <- lock
  cellar$Packages$example$Source <- "Cellar"
  renv::lockfile_write(cellar, path)
  args <- list(args_install = target, args_restore = target, args_update = target)
  expect_null(.backend_delegate("restore_and_update", "auto", list(), args))
  renv::lockfile_write(lock, path)
  override <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(override)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
            Sys.setenv(RENV_PATHS_LOCKFILE = override), add = TRUE)
  outside <- file.path(sb$root, "outside.lock")
  expect_true(file.copy(path, outside))
  Sys.setenv(RENV_PATHS_LOCKFILE = outside)
  expect_identical(update()$selected_backend, "native")
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  options(renv.config.cache.enabled = FALSE)
  expect_identical(update()$selected_backend, "native")
  options(renv.config.cache.enabled = TRUE, renv.config.cache.symlinks = FALSE)
  expect_identical(update()$selected_backend, "native")
})
