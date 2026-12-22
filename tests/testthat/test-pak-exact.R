test_that("exact passes try pak before native binary discovery and honour opt-out", {
  skip_if_not_installed("pak")
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  repo <- .empty_repo()
  record <- list(Package = "dcGap", Version = "1.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(dcGap = record))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  # A compatible newer cache entry must not satisfy the initial exact pass.
  cached <- file.path(renv::paths$cache()[1L], "dcGap", "1.1", strrep("a", 32), "dcGap")
  dir.create(cached, recursive = TRUE)
  writeLines(c("Package: dcGap", "Version: 1.1", paste("RemoteRepos:", repo),
               sprintf("Built: R %s; %s; today; %s", getRversion(), R.version$platform,
                       .Platform$OS.type)), file.path(cached, "DESCRIPTION"))
  progress <- file.path(sb$root, "progress")
  old <- options(renv.config.pak.enabled = NULL, renv.config.repos.override = NULL,
                 renvvv.cli.progress = progress)
  on.exit(options(old), add = TRUE)
  calls <- character()
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) NULL,
    .binary_providers = function(...) {
      calls <<- c(calls, "binaries")
      list(providers = data.frame(name = character(), selected = logical(), origin = character()))
    },
    .policy_archive_retry = function(...) NULL
  )
  testthat::local_mocked_bindings(restore = function(lockfile, packages, strict, retry, ...) {
    expect_identical(packages, "dcGap")
    expect_identical(lockfile$Packages$dcGap$Version, "1.0")
    calls <<- c(calls, if (isTRUE(getOption("renv.config.pak.enabled"))) "pak" else "native")
    # Leave the package missing so native recovery must get the same pin.
  }, .package = "renv")
  exact <- function() renv3_restore_exact(sb$project, sb$library)
  result <- exact()
  expect_identical(calls, c("pak", "binaries", "native"))
  expect_true(any(grepl("Using native renv for remaining pins", readLines(progress))))
  expect_identical(as.character(result$effective_backends), c("pak", "renv"))
  expect_identical(result$status, "failed")
  Sys.setenv(RENV_CONFIG_PAK_ENABLED = "false")
  calls <- character()
  expect_identical(exact()$selected_backend, "native")
  expect_identical(calls, c("binaries", "native"))
  expect_identical(tools::md5sum(path), before)
})

test_that("a successful pak setup skips native binary discovery for locked packages", {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  skip_if(!nzchar(store), "No verified upstream pak engine was supplied")
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renvvv.tool_dir = store, renvvv.provision_renv = NULL,
                 renv.config.pak.enabled = NULL, renv.config.repos.override = NULL,
                 repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- renv3_setup(sb$project, sb$library, snapshot = FALSE)
  restore <- result$phases$restore
  expect_identical(result$status, "complete")
  expect_identical(as.character(restore$effective_backends), "pak")
  expect_identical(restore$packages[[1L]]$recovery$publication, "installed")
  expect_null(restore$providers)
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(tools::md5sum(path), before)
})
