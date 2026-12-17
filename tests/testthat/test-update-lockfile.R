test_that("preview and update protect an explicit lockfile in the merged target", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$library, "dcUp", "other.lock")
  renv::lockfile_write(list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), path)
  bytes <- readBin(path, "raw", file.size(path))
  for (check in c(TRUE, FALSE)) {
    expect_error(
      renv3_update(check = check, backend = "native", prefer_binaries = FALSE,
                   args_update = list(project = sb$project, lockfile = path),
                   args_install = list(library = sb$library)),
      "target library must not contain project metadata or a lockfile"
    )
    expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
    expect_identical(readBin(path, "raw", file.size(path)), bytes)
  }
})

test_that("combined restore and update protect both locks before replacing packages", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)
  utils::install.packages("dcUp", lib = sb$library, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$library, "dcUp", "other.lock")
  lock <- list(Packages = list(dcUp = list(
    Package = "dcUp", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  )))
  renv::lockfile_write(lock, path)
  bytes <- readBin(path, "raw", file.size(path))
  lock$Packages$dcUp$Version <- "2.0.0"
  project_lock <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, project_lock)
  project_bytes <- readBin(project_lock, "raw", file.size(project_lock))

  target <- list(project = sb$project, library = sb$library)
  separate <- list(project = sb$project, library = file.path(sb$root, "other"), lockfile = path)
  dir.create(separate$library)
  combined <- function(restore, update, install = list()) {
    expect_error(
      renv3_restore_and_update(backend = "native", prefer_binaries = FALSE,
                               args_restore = restore, args_update = update,
                               args_install = install),
      "target library must not contain project metadata or a lockfile"
    )
    expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
    expect_identical(readBin(path, "raw", file.size(path)), bytes)
    expect_identical(readBin(project_lock, "raw", file.size(project_lock)), project_bytes)
  }
  combined(target, c(target, list(lockfile = path)))
  combined(target, separate)
  combined(separate, target)
  combined(separate, list(project = sb$project), list(library = sb$library))
  combined(separate, separate, list(library = sb$library))

  local_lock <- list(Packages = list(dcLocal = list(
    Package = "dcLocal", Version = "1.0.0", Source = "Local", Path = "vendor/dcLocal"
  )))
  expect_error(
    renv3_restore_and_update(backend = "native", biocmanager_install = TRUE,
                             prefer_binaries = FALSE, args_restore = target,
                             args_update = c(target, list(lockfile = local_lock))),
    "Protecting locked sources"
  )
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
  expect_identical(readBin(project_lock, "raw", file.size(project_lock)), project_bytes)

  override <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(override)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
            Sys.setenv(RENV_PATHS_LOCKFILE = override), add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = path)
  testthat::local_mocked_bindings(.backend_delegate = function(...) stop("worker selected"))
  combined(c(target, list(lockfile = project_lock)),
           list(project = sb$project, library = separate$library))
})

test_that("combined cache update inherits the restore library before checking locks", {
  sb <- .recovery_sandbox()
  path <- file.path(sb$library, "renv.lock")
  writeLines("{}", path)
  override <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(override)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
            Sys.setenv(RENV_PATHS_LOCKFILE = override), add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = path)
  paths <- .libPaths()
  on.exit(.libPaths(paths), add = TRUE, after = FALSE)
  .libPaths(c(sb$library, paths))
  testthat::local_mocked_bindings(project = function(...) file.path(sb$root, "gone"),
                                  .package = "renv")
  target <- file.path(sb$root, "private")
  testthat::local_mocked_bindings(
    renvvv_restore = function(...) TRUE,
    renvvv_update = function(args_install, ...) expect_identical(args_install$library, target)
  )
  expect_true(renv3_restore_and_update(backend = "native", prefer_cache = TRUE,
                                      args_restore = list(library = target)))
})

test_that("combined updates reject incompatible source controls before restore or delegation", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(dcLocal = list(
    Package = "dcLocal", Version = "1.0.0", Source = "Local", Path = "vendor/dcLocal"
  )))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  testthat::local_mocked_bindings(
    .backend_delegate = function(...) stop("worker selected"),
    renvvv_restore = function(...) stop("restore started")
  )
  missing_lock <- list(lockfile = paste0(path, ".missing"))
  expect_error(renv3_restore_and_update(args_update = missing_lock),
               "Cannot read the requested renv lockfile")
  expect_error(renv3_restore_and_update(args_update = missing_lock, backend = NULL),
               "Cannot read the requested renv lockfile")
  expect_error(renv3_restore_and_update(args_update = list(lockfile = lock),
                                       backend = NULL), "restore started")
  expect_error(renv3_restore_and_update(args_update = list(lockfile = path),
                                       biocmanager_install = TRUE), "Protecting locked sources")
  expect_error(renv3_restore_and_update(args_update = list(lockfile = lock),
                                       backend = NULL, prompt = TRUE), "Protecting locked sources")
  expect_error(renv3_restore_and_update(args_update = list(project = sb$project, lock = TRUE),
                                       use_pak = FALSE), "lock = TRUE")
  expect_error(renv3_restore_and_update(args_update = list(lockfile = lock),
                                       args_install = list(lock = TRUE),
                                       backend = NULL), "lock = TRUE")
  override <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(override)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
            Sys.setenv(RENV_PATHS_LOCKFILE = override), add = TRUE)
  Sys.setenv(RENV_PATHS_LOCKFILE = path)
  expect_error(renv3_restore_and_update(prefer_cache = TRUE), "Protecting locked sources")
})
