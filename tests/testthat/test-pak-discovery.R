test_that("discovery delegates the in-memory plan before looking for binaries", {
  skip_if_not_installed("pak")
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renvvv.cli.progress = progress, renv.config.repos.override = NULL)
  on.exit(options(old))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list())
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  calls <- character()
  worker <- FALSE
  testthat::local_mocked_bindings(
    .restore_scan = function(...) list(records = list(
      plain = list(Package = "plain", Version = "1.0", Source = "Repository", Repository = "CRAN"),
      pinned = list(Package = "pinned", Version = "1.0", Source = "GitHub",
                    RemoteUsername = "owner", RemoteRepo = "pinned", RemoteSha = strrep("a", 40))
    )),
    .backend_pak_problem = function(...) if (!worker) "no cache integration",
    .backend_engine = function(...) list(library = sb$root, backend = "pak", commit = "fixture"),
    renvvv_provision = function(engine, operation, project, library, staged, args_restore, profile, ...) {
      expect_identical(operation, "restore")
      expect_true(staged)
      expect_null(args_restore$lockfile)
      expect_named(engine$population$Packages, c("plain", "pinned"))
      worker <<- TRUE
      on.exit(worker <<- FALSE)
      args_restore <- list(project = project, library = library, lockfile = engine$population)
      list(engine = engine, result = renv3_restore(args_restore = args_restore,
                                                   backend = engine$backend, ...))
    },
    .binary_providers = function(...) {
      calls <<- c(calls, "binaries")
      list(providers = data.frame())
    },
    .policy_binary = function(...) NULL,
    .policy_archive_retry = function(...) NULL
  )
  testthat::local_mocked_bindings(restore = function(packages, strict, retry, ...) {
    if (isTRUE(getOption("renv.config.pak.enabled"))) {
      expect_identical(packages, "plain")
      calls <<- c(calls, "pak")
    } else calls <<- c(calls, "native")
  }, .package = "renv")
  result <- renv3_restore_relaxed(sb$project, sb$library)
  expect_identical(calls[1:3], c("pak", "binaries", "native"))
  expect_identical(result$provisioner$commit, "fixture")
  expect_identical(result$selected_backend, "pak")
  expect_identical(as.character(result$effective_backends), c("pak", "renv"))
  expect_true(any(grepl("Checking the isolated", readLines(progress))))
  options(renv.config.pak.enabled = FALSE)
  calls <- character()
  expect_identical(renv3_populate(sb$project, sb$library)$selected_backend, "native")
  expect_false("pak" %in% calls)
  expect_true(any(grepl("Skipping isolated renv because pak is disabled", readLines(progress))))
  expect_identical(tools::md5sum(path), before)
})

.discovery_setup <- function(project) {
  args <- list(project = project)
  if ("snapshot" %in% names(formals(renv3_setup))) args$snapshot <- FALSE
  do.call(renv3_setup, args)
}

test_that("ordinary lockless setup delegates only cache misses", {
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.config.repos.override = NULL, repos = c(CRAN = .empty_repo()))
  on.exit(options(old))
  writeLines(c("library(cached)", "library(plain)"), file.path(sb$project, "analysis.R"))
  testthat::local_mocked_bindings(
    .renv_install_cached = function(...) "cached",
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) list(library = sb$root, backend = "pak", commit = "fixture"),
    renvvv_provision = function(engine, operation, project, library, staged, packages,
                                prefer_cache, repos, ...) {
      expect_identical(operation, "install")
      expect_identical(packages, "plain")
      expect_false(prefer_cache)
      expect_identical(repos, getOption("repos"))
      list(engine = engine, result = list(selected_backend = "pak"))
    }
  )
  result <- .discovery_setup(sb$project)
  expect_identical(result$phases$populate$provisioner$commit, "fixture")
  expect_false(file.exists(result$lockfile))

  previous <- Sys.getenv("RENV_CACHE_VERSION", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_CACHE_VERSION") else
    Sys.setenv(RENV_CACHE_VERSION = previous), add = TRUE)
  Sys.setenv(RENV_CACHE_VERSION = "v99")
  native <- FALSE
  testthat::local_mocked_bindings(
    .backend_engine = function(...) stop("unexpected bootstrap"),
    .renv_install_robust_impl = function(packages, selection, ...) {
      expect_identical(packages, "plain")
      expect_identical(selection$selected, "native")
      expect_true(any(grepl("/v99/", renv::paths$cache(), fixed = TRUE)))
      native <<- TRUE
    }
  )
  .discovery_setup(sb$project)
  expect_true(native)
})

test_that("a verified worker populates lockless and stale projects and reuses its cache offline", {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  skip_if(!nzchar(store), "No verified upstream pak engine was supplied")
  skip_if(is.null(.backend_pak_problem(renv_only = TRUE)), "Session already supports cache-aware pak")
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  remote <- .recovery_git_fixture()
  old <- options(renvvv.tool_dir = store, renvvv.provision_renv = NULL,
                 renv.config.pak.enabled = NULL, renv.config.repos.override = NULL,
                 repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  protocol <- Sys.getenv("GIT_ALLOW_PROTOCOL", unset = NA)
  on.exit(if (is.na(protocol)) Sys.unsetenv("GIT_ALLOW_PROTOCOL") else
    Sys.setenv(GIT_ALLOW_PROTOCOL = protocol), add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file")
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote, dcABefore",
               paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
             file.path(sb$project, "DESCRIPTION"))
  result <- .discovery_setup(sb$project)
  expect_identical(result$status, "complete")
  expect_identical(result$phases$populate$provisioner$backend, "pak")
  rows_by_name <- function(x) stats::setNames(x$packages, vapply(x$packages, `[[`, "", "package"))
  rows <- rows_by_name(result$phases$populate)
  expect_identical(as.character(rows$dcABefore$backends), "pak")
  expect_identical(as.character(rows$dcRemote$backends), "renv")
  expect_identical(.recovery_run_fixture(result$library, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(result$library, "dcRemote"), "A")
  expect_false(file.exists(result$lockfile))
  project <- file.path(sb$root, "stale")
  dir.create(project)
  writeLines("library(dcZAfter)", file.path(project, "analysis.R"))
  path <- file.path(project, "renv.lock")
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- renv3_restore_relaxed(project, sb$library)
  expect_identical(result$status, "complete")
  expect_identical(result$provisioner$backend, "pak")
  expect_identical(as.character(rows_by_name(result)$dcZAfter$backends), "pak")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")

  testthat::local_mocked_bindings(.backend_engine = function(...) stop("unexpected bootstrap"))
  testthat::local_mocked_bindings(available.packages = function(...) stop("offline"), .package = "utils")
  target <- file.path(sb$root, "offline")
  warm <- renv3_populate(project, target)
  expect_identical(warm$status, "complete")
  expect_length(warm$effective_backends, 0L)
  expect_identical(.recovery_run_fixture(target, "dcZAfter"), "1.0.0")
  expect_identical(tools::md5sum(path), before)
})

test_that("an otherwise empty project discovers multiple extras from an empty lock", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list())
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  requested <- c("benchRodoB", "benchRodoC")
  result <- renv3_populate(sb$project, file.path(sb$project, "lib-test"), extra = requested,
                           ncpus = 1L)
  expect_identical(result$scan$requested, requested)
  expect_setequal(names(result$scan$unresolved), requested)
})
