test_that("lockless setup verifies project renv for a discovered Git client", {
  skip_on_cran()
  skip_if_not("enrich" %in% names(formals(renv::record)))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  dir.create(file.path(sb$root, "src/contrib"), recursive = TRUE)
  writeLines(c("Package: unrelated", "Version: 1.0", "NeedsCompilation: no"),
             file.path(sb$root, "src/contrib/PACKAGES"))
  repos <- c(CRAN = .recovery_file_url(sb$root))
  version <- paste0(utils::packageVersion("renv"), ".9000")
  remote <- .recovery_git_fixture(imports = paste0("renv (>= ", version, ")"),
                                  namespace = "importFrom(renv, project)")
  old <- Sys.getenv(c("GIT_ALLOW_PROTOCOL", "RENV_PATHS_LIBRARY"), unset = NA)
  on.exit({
    Sys.unsetenv(names(old))
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file", RENV_PATHS_LIBRARY = sb$library)
  library <- renv::paths$library(project = sb$project)
  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  expect_true(file.copy(normalizePath(find.package("renv")), library, recursive = TRUE))
  desc <- file.path(library, "renv", "DESCRIPTION")
  writeLines(sub("^Version: .*", paste("Version:", version), readLines(desc)), desc)
  metadata <- file.path(library, "renv", "Meta", "package.rds")
  info <- readRDS(metadata)
  info$DESCRIPTION["Version"] <- version
  saveRDS(info, metadata)
  setup <- function(project) {
    args <- list(project = project, repos = repos, prefer_binaries = FALSE)
    if ("snapshot" %in% names(formals(renv3_setup))) args$snapshot <- FALSE
    do.call(renv3_setup, args)
  }
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote",
               paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
             file.path(sb$project, "DESCRIPTION"))
  run <- setup(sb$project)
  pin <- run$phases$populate$renv_pin
  expect_identical(run$status, "complete", info = paste(unlist(run$phases$verify$unresolved)))
  expect_identical(run$phases$verify$status, "complete")
  expect_identical(pin$action, "present")
  expect_true(is.na(pin$locked))
  expect_match(pin$reason, "unpinned")
  expect_identical(pin$installed, version)
  expect_identical(pin$installed, .pkg_installed_version("renv", run$library))
  expect_identical(pin$dependents, "dcRemote")
  expect_identical(.recovery_run_fixture(run$library, "dcRemote"), "A")
  expect_identical(.provision_installed("dcRemote", run$library)$commit, remote$first)
  path <- renv::paths$lockfile(project = sb$project)
  expect_false(file.exists(path))

  desc <- file.path(sb$project, "DESCRIPTION")
  writeLines(sub("Imports: dcRemote", "Imports: dcRemote, renv (>= 999.0)", readLines(desc)), desc)
  failed <- setup(sb$project)
  expect_false(failed$status == "complete")
  expect_match(failed$phases$verify$unresolved$renv, "999.0")
  expect_false(file.exists(path))
  expect_error(renv3_restore_exact(sb$project), "lockfile")

  # A different client can fail its own bound even with no project-level bound.
  bad <- .recovery_git_fixture(imports = "renv (>= 999.0)")
  project <- file.path(sb$root, "incompatible")
  dir.create(project)
  Sys.setenv(RENV_PATHS_LIBRARY = file.path(sb$root, "other-library"))
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote",
               paste0("Remotes: dcRemote=git::", bad$url, "@", bad$first)),
             file.path(project, "DESCRIPTION"))
  blocked <- setup(project)
  expect_false(blocked$status == "complete")
  expect_true("dcRemote" %in% names(blocked$phases$verify$unresolved))
  expect_false(dir.exists(file.path(blocked$library, "dcRemote")))
  expect_false(file.exists(renv::paths$lockfile(project = project)))
})

test_that("an unpinned runtime must be installed and loadable in the target itself", {
  sb <- .recovery_sandbox()
  lock <- list(Packages = list(client = list(Requirements = "renv")))
  attr(lock, "renvvv.lockless") <- TRUE
  check <- function() .populate_renv(lock, sb$library, sb$project)
  expect_identical(check()$action, "blocked")
  path <- file.path(sb$library, "renv")
  expect_false(file.exists(path))
  expect_true(file.copy(normalizePath(find.package("renv")), sb$library, recursive = TRUE))
  expect_identical(check()$action, "present")
  expect_identical(.populate_renv(lock, sb$library, sb$project, recover = FALSE)$action, "blocked")
  attr(lock, "renvvv.lockless") <- NULL
  expect_identical(check()$action, "blocked")
  lock$Packages$renv <- list(Package = "renv", Version = "invalid")
  expect_identical(check()$action, "blocked")
  lock$Packages$renv <- NULL
  attr(lock, "renvvv.lockless") <- TRUE
  desc <- file.path(path, "DESCRIPTION")
  original <- readLines(desc)
  writeLines(sub("^Version: .*", "Version: 999.0", original), desc)
  expect_identical(check()$action, "blocked")
  writeLines(original, desc)
  unlink(file.path(path, "Meta", "nsInfo.rds"))
  writeLines("import(renvvvNonexistentDependency)", file.path(path, "NAMESPACE"))
  expect_identical(check()$action, "blocked")
})

test_that("a worker rechecks its private copy of a linked project runtime", {
  skip_if_not_installed("fs")
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  expect_true(file.copy(normalizePath(find.package("renv")), sb$cache, recursive = TRUE))
  target <- file.path(sb$library, "renv")
  if (!.recovery_link(file.path(sb$cache, "renv"), target)) skip("Cannot link renv")
  lock <- list(Packages = list(client = list(Requirements = "renv")))
  attr(lock, "renvvv.lockless") <- TRUE
  pin <- .populate_renv(lock, sb$library, sb$project)
  attr(lock, "renvvv.population") <- list(pin = pin)
  testthat::local_mocked_bindings(.policy_run = function(lock, ...) {
    expect_identical(attr(lock, "renvvv.bootstrap")$path, normalizePath(target, winslash = "/"))
    stop("reached planner")
  })
  .provision_keep_renv(sb$library, pin$installed, {
    expect_false(.recovery_is_link(target))
    expect_error(.recovery_restore(
      list(selected = "native"), FALSE, FALSE, 1L, character(), TRUE, FALSE, FALSE,
      list(library = sb$library, project = sb$project), 1L, FALSE,
      binary_policy = "exact_or_newer", lock = lock
    ), "reached planner")
  })
  expect_true(.recovery_is_link(target))
})

test_that("repeated lockless setup checks the retained project renv pin", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()), renv.config.pak.enabled = FALSE,
                 renv.config.cache.enabled = FALSE, renv.tests.running = FALSE)
  on.exit(options(old), add = TRUE)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: renv"),
             file.path(sb$project, "DESCRIPTION"))
  first <- renv3_setup(sb$project, snapshot = FALSE)
  expect_identical(first$status, "complete")
  files <- c(file.path(first$library, "renv/DESCRIPTION"), file.path(sb$project, "renv/activate.R"))
  before <- tools::md5sum(files)
  for (snapshot in c(FALSE, TRUE)) {
    run <- renv3_setup(sb$project, snapshot = snapshot, pins = list(renv = list(version = "99.0.0")))
    expect_identical(run$status, "failed")
    expect_identical(run$policy_compliance, "violated")
    expect_true("renv" %in% names(run$phases$populate$policy_failures))
    expect_true("renv" %in% names(run$phases$verify$unresolved))
    expect_false(file.exists(run$lockfile))
    expect_identical(tools::md5sum(files), before)
  }
  expect_true(.populate_renv_usable(first$library))
})

test_that("setup enforces a retained renv pin without an importing package", {
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .empty_repo())
  old <- options(repos = repos, renv.config.pak.enabled = FALSE,
                 renv.config.cache.enabled = FALSE, renv.tests.running = FALSE)
  on.exit(options(old), add = TRUE)
  renv3_init(sb$project, packages = character(), snapshot = FALSE)
  lib <- renv::paths$library(project = sb$project)
  path <- renv::paths$lockfile(project = sb$project)
  version <- .pkg_installed_version("renv", lib)
  record <- list(Package = "renv", Version = version, Source = "Repository", Repository = "CRAN")
  before <- tools::md5sum(file.path(lib, "renv/DESCRIPTION"))
  setup <- function(version, snapshot) renv3_setup(sb$project, snapshot = snapshot,
    prefer_binaries = FALSE, pins = list(renv = list(version = version)))
  for (locked in c(FALSE, TRUE)) {
    if (locked) {
      renv::lockfile_write(list(R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
                                Packages = list(renv = record)), path)
      baseline <- tools::md5sum(path)
    }
    expect_identical(setup(version, FALSE)$status, "complete")
    for (snapshot in c(FALSE, TRUE)) {
      run <- setup("99.0.0", snapshot)
      expect_identical(run$status, "failed")
      expect_identical(run$policy_compliance, "violated")
      expect_true("renv" %in% names(run$phases$populate$policy_failures))
      expect_identical(tools::md5sum(file.path(lib, "renv/DESCRIPTION")), before)
      if (locked) expect_identical(tools::md5sum(path), baseline) else expect_false(file.exists(path))
    }
  }
})
