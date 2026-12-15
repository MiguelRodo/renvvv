test_that("the cache uses explicit settings or the target drive on Windows", {
  env <- Sys.getenv("RENV_CONFIG_CACHE_SYMLINKS", unset = NA)
  Sys.unsetenv("RENV_CONFIG_CACHE_SYMLINKS")
  old <- options(renv.config.cache.symlinks = NULL)
  on.exit({
    options(old)
    if (!is.na(env)) Sys.setenv(RENV_CONFIG_CACHE_SYMLINKS = env)
  })
  expect_false(.recovery_copy_cache("C:/project", TRUE, c("c:/one", "C:/two")))
  expect_true(.recovery_copy_cache("D:/project", TRUE, c("C:/one", "D:/two")))
  expect_true(.recovery_copy_cache("C:/project", TRUE, "//share/cache"))
  options(renv.config.cache.symlinks = TRUE)
  expect_false(.recovery_copy_cache("D:/project", TRUE, "C:/cache"))
  options(renv.config.cache.symlinks = FALSE)
  expect_true(.recovery_copy_cache("C:/project", TRUE, "C:/cache"))
})

test_that("provisioning workers inherit explicit cache link options", {
  skip_if_not_installed("callr")
  env <- Sys.getenv("RENV_CONFIG_CACHE_SYMLINKS", unset = NA)
  old <- options("renv.config.cache.symlinks")
  on.exit({
    options(old)
    if (is.na(env)) Sys.unsetenv("RENV_CONFIG_CACHE_SYMLINKS")
    else Sys.setenv(RENV_CONFIG_CACHE_SYMLINKS = env)
  })
  Sys.unsetenv("RENV_CONFIG_CACHE_SYMLINKS")
  worker <- function() .provision_r(function() renv::config$cache.symlinks(default = NULL))
  for (links in c(TRUE, FALSE)) {
    options(renv.config.cache.symlinks = links)
    expect_identical(worker(), links)
  }
  Sys.setenv(RENV_CONFIG_CACHE_SYMLINKS = "TRUE")
  expect_false(worker())
})

test_that("automatic provisioning stays in session for site-managed caches", {
  vars <- c("RENV_CACHE_ACLS", "RENV_CACHE_MODE", "RENV_CACHE_USER")
  env <- Sys.getenv(vars, unset = NA)
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = TRUE)
  on.exit({
    options(old)
    Sys.unsetenv(vars)
    if (any(!is.na(env))) do.call(Sys.setenv, as.list(env[!is.na(env)]))
  })
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "unavailable",
    .backend_engine = function(...) stop("unexpected worker bootstrap")
  )
  for (key in vars) {
    Sys.unsetenv(vars)
    do.call(Sys.setenv, stats::setNames(list("configured"), key))
    expect_true(.cache_site_policy())
    expect_null(.backend_delegate("install", "auto", new.env()))
    expect_error(.backend_delegate("install", "pak", new.env()), "site cache")
    expect_error(renv3_provision(NULL, "install", tempdir(), tempfile()), "site cache")
  }
})

test_that("a shared read-only cache can supply detached and linked targets", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  old <- options(renv.config.cache.symlinks = TRUE, renv.config.repos.override = NULL,
                 renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  restore <- function(lib) renv3_restore_exact(sb$project, lib, path, prefer_binaries = FALSE)
  expect_identical(restore(sb$library)$status, "complete")
  file <- file.path(sb$library, "dcABefore", "DESCRIPTION")
  digest <- tools::md5sum(file)
  scratch <- file.path(sb$root, "scratch")
  dir.create(scratch)
  Sys.setenv(RENV_PATHS_CACHE = paste(scratch, sb$cache, sep = .Platform$path.sep))
  if (.Platform$OS.type == "unix") {
    paths <- list.dirs(sb$cache)
    Sys.chmod(paths, "0555", use_umask = FALSE)
    on.exit(Sys.chmod(paths, "0755"), add = TRUE, after = FALSE)
  }
  again <- file.path(sb$root, "again")
  expect_equal(restore(again)$attempts, 0L)
  expect_identical(.recovery_run_fixture(again, "dcABefore"), "1.0.0")
  if (.Platform$OS.type == "unix") {
    link <- file.path(again, "dcABefore")
    expect_true(.recovery_is_link(link))
    expect_true(.recovery_cleanup(link))
    expect_true(file.symlink(file.path(sb$root, "missing-entry"), link))
    expect_equal(restore(again)$attempts, 0L)
    expect_identical(.recovery_run_fixture(again, "dcABefore"), "1.0.0")
  }
  expect_identical(tools::md5sum(file), digest)
  separate <- file.path(sb$root, "detached")
  options(renv.config.cache.symlinks = FALSE)
  expect_equal(restore(separate)$attempts, 0L)
  expect_false(.recovery_is_link(file.path(separate, "dcABefore")))
  native <- file.path(sb$root, "native")
  result <- renv3_restore(backend = "native", binary_policy = NULL, details = TRUE,
                          args_restore = list(project = sb$project, library = native, lockfile = path))
  expect_identical(result$status, "complete")
  expect_false(.recovery_is_link(file.path(native, "dcABefore")))
  if (.Platform$OS.type == "unix") expect_true(all(file.mode(paths) == as.octmode("0555")))
  # Publish a cold addition into scratch and keep the lower-priority cache intact.
  lock$Packages$dcZAfter <- fx$cases$consistent$Packages$dcZAfter
  both <- file.path(sb$root, "two.lock")
  renv::lockfile_write(lock, both)
  expect_identical(renv3_restore_exact(sb$project, separate, both,
                                       prefer_binaries = FALSE)$status, "complete")
  expect_true(any(basename(list.dirs(scratch)) == "dcZAfter"))
  expect_false(any(basename(list.dirs(sb$cache)) == "dcZAfter"))
  expect_identical(tools::md5sum(file), digest)
  expect_true(dir.create(file.path(again, ".renvvv-recovery")))
  expect_error(restore(again), "Cannot lock")
  expect_identical(tools::md5sum(path), before)
  expect_true(file.rename(sb$cache, paste0(sb$cache, "-unmounted")))
  on.exit(file.rename(paste0(sb$cache, "-unmounted"), sb$cache), add = TRUE, after = FALSE)
  expect_identical(.recovery_run_fixture(native, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(separate, "dcABefore"), "1.0.0")
  expect_identical(.recovery_run_fixture(separate, "dcZAfter"), "1.0.0")
})

test_that("a cold relaxed restore verifies alternatives and publishes detached copies", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(fx$cases$unavailable, path)
  before <- tools::md5sum(path)
  old <- options(renv.config.cache.symlinks = FALSE)
  on.exit(options(old), add = TRUE)
  result <- .fixture_diagnostics(
    renv3_restore(backend = "native", relaxed = TRUE, details = TRUE,
                  args_restore = list(project = sb$project, library = sb$library, lockfile = path)),
    "could not resolve dependencies for dcABefore 9.0.0; using dependencies from the latest version (1.0.0)"
  )
  expect_false(getOption("renv.config.cache.symlinks"))
  expect_identical(result$status, "partial")
  expect_identical(result$packages[[1L]]$outcome, "substituted")
  expect_identical(tools::md5sum(path), before)
  expect_false(.recovery_is_link(file.path(sb$library, "dcABefore")))
  expect_true(file.rename(sb$cache, paste0(sb$cache, "-unmounted")))
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
})
