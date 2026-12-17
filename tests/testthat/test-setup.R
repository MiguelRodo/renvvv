test_that("setup, failed upgrade and cache restore preserve the working project renv", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  src <- file.path(sb$root, "renv")
  dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(c("Package: renv", "Version: 9.8.7", "Title: Project Fixture",
               "Description: Test an existing installation.", "Author: Fixture",
               "Maintainer: Fixture <fixture@example.invalid>", "License: CC0"),
             file.path(src, "DESCRIPTION"))
  writeLines("export(fixture)", file.path(src, "NAMESPACE"))
  writeLines('fixture <- function() "9.8.7"', file.path(src, "R/fixture.R"))
  utils::install.packages(src, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  cache <- renv::paths$cache()
  other <- file.path(cache, "renv", as.character(utils::packageVersion("renv")), "testhash")
  dir.create(other, recursive = TRUE)
  stopifnot(file.copy(normalizePath(find.package("renv")), other, recursive = TRUE))
  client <- file.path(sb$root, "setupClient")
  dir.create(file.path(client, "R"), recursive = TRUE)
  writeLines(c("Package: setupClient", "Version: 1.0.0", "Title: Cached Client",
               "Description: Import the project renv.", "Imports: renv", "Author: Fixture",
               "Maintainer: Fixture <fixture@example.invalid>", "License: CC0"),
             file.path(client, "DESCRIPTION"))
  writeLines(c("import(renv)", "export(fixture)"), file.path(client, "NAMESPACE"))
  writeLines('fixture <- function() as.character(utils::packageVersion("renv"))',
             file.path(client, "R/fixture.R"))
  cached <- file.path(cache, "setupClient", "1.0.0", "testhash")
  dir.create(cached, recursive = TRUE)
  utils::install.packages(client, lib = cached, repos = NULL, type = "source", quiet = TRUE)
  repos <- c(local = .empty_repo())
  checksums <- function(library) {
    files <- list.files(file.path(library, "renv"), recursive = TRUE,
                        full.names = TRUE, all.files = TRUE)
    tools::md5sum(sort(files, method = "radix"))
  }
  for (upgrade in c(FALSE, TRUE)) {
    project <- file.path(sb$project, if (upgrade) "upgrade" else "plain")
    dir.create(project)
    library <- renv::paths$library(project = project)
    stopifnot(startsWith(library, paste0(project, "/")))
    dir.create(library, recursive = TRUE)
    stopifnot(file.copy(file.path(sb$library, "renv"), library, recursive = TRUE))
    before <- checksums(library)
    expect_identical(.recovery_run_fixture(library, "renv"), "9.8.7")
    if (upgrade) {
      dir.create(file.path(library, "existingClient"))
      writeLines(c("Package: existingClient", "Version: 1.0.0", "Imports: setupClient"),
                 file.path(library, "existingClient", "DESCRIPTION"))
      expect_error(renv3_setup(project, upgrade = "9.9.9", repos = repos),
                   "9[.]9[.]9|requested renv release")
      expect_false(dir.exists(file.path(library, "setupClient")))
    } else {
      writeLines("library(setupClient)", file.path(project, "analysis.R"))
      expect_identical(renv3_setup(project, repos = repos, snapshot = FALSE)$status, "complete")
    }
    expect_true('version <- "9.8.7"' %in% trimws(readLines(file.path(project, "renv/activate.R"))))
    expect_false(file.exists(renv::paths$lockfile(project = project)))
    expect_identical(checksums(library), before)
    if (upgrade) {
      renv3_init(project, packages = "setupClient", snapshot = FALSE)
      expect_identical(checksums(library), before)
    }
    expect_identical(.recovery_run_fixture(library, "setupClient"), "9.8.7")
    expect_identical(.recovery_run_fixture(library, "renv"), "9.8.7")
  }
  # The cached client imports renv even though the lock omits it.
  prev <- options(repos = repos, renv.config.repos.override = repos)
  on.exit(options(prev), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
    Packages = list(setupClient = list(Package = "setupClient", Version = "0.9.0",
                                       Source = "Repository", Repository = "local"))
  ), path)
  lock_before <- tools::md5sum(path)
  before <- checksums(sb$library)
  renv3_restore(backend = "native", prefer_cache = TRUE,
                args_restore = list(project = sb$project, library = sb$library))
  expect_identical(tools::md5sum(path), lock_before)
  expect_identical(checksums(sb$library), before)
  expect_identical(as.character(utils::packageVersion("setupClient", lib.loc = sb$library)), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "setupClient"), "9.8.7")
})

# Remove the directory symlink before recursive sandbox cleanup on Windows.
.setup_alias <- function(sb, target, env = parent.frame()) {
  alias <- file.path(sb$root, "alias")
  if (!suppressWarnings(file.symlink(target, alias))) return(NULL)
  cleanup <- function() {
    stopifnot(.recovery_is_link(alias), .recovery_unlink_link(alias), dir.exists(target))
  }
  do.call(on.exit, list(as.call(list(cleanup)), add = TRUE, after = FALSE), envir = env)
  alias
}

test_that("native setup and population reject libraries that contain the project", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  project <- file.path(sb$project, "dcABefore")
  marker <- file.path(project, "dcABefore", "keep")
  dir.create(dirname(marker), recursive = TRUE)
  writeLines("project data", marker)
  path <- file.path(project, "renv.lock")
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(c(marker, path))

  targets <- c(project, sb$project, .setup_alias(sb, project))
  for (target in targets) {
    expect_error(renv3_setup(project, target), "project directory or its ancestor")
    expect_error(renv3_populate(project, target), "project directory or its ancestor")
    expect_identical(tools::md5sum(c(marker, path)), before)
  }

  library <- file.path(project, "library")
  renv3_setup(project, library, prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(library, "dcABefore"), "1.0.0")
  expect_identical(tools::md5sum(c(marker, path)), before)
})

test_that("native setup protects profile directories and lockfile overrides", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  vars <- Sys.getenv(c("RENV_PROFILE", "RENV_PATHS_LOCKFILE"), unset = NA)
  on.exit({
    options(old)
    Sys.unsetenv(names(vars)[is.na(vars)])
    if (any(!is.na(vars))) do.call(Sys.setenv, as.list(vars[!is.na(vars)]))
  }, add = TRUE)
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  Sys.setenv(RENV_PROFILE = "dcABefore")
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- renv::paths$lockfile(project = sb$project)
  profiles <- file.path(sb$project, "renv", "profiles")
  profile <- file.path(profiles, "dcABefore")
  dir.create(profile, recursive = TRUE)
  marker <- file.path(profile, "keep")
  writeLines("profile data", marker)
  renv::lockfile_write(lock, path)
  root <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, root)
  override <- file.path(sb$library, "dcABefore", "custom.lock")
  dir.create(dirname(override))
  renv::lockfile_write(lock, override)
  before <- tools::md5sum(c(path, marker, root, override))

  targets <- c(dirname(profiles), profiles, profile, .setup_alias(sb, profiles))
  for (target in targets) {
    expect_error(renv3_setup(sb$project, target), "project metadata")
    expect_error(renv3_populate(sb$project, target), "project metadata")
  }
  Sys.unsetenv("RENV_PROFILE")
  expect_error(renv3_setup(sb$project, profiles), "project metadata")
  expect_error(renv3_populate(sb$project, sb$library, lockfile = override), "project metadata")
  Sys.setenv(RENV_PATHS_LOCKFILE = override)
  expect_error(renv3_setup(sb$project, sb$library), "project metadata")

  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  Sys.setenv(RENV_PROFILE = "dcABefore")
  result <- renv3_setup(sb$project, prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(result$library, "dcABefore"), "1.0.0")
  expect_identical(tools::md5sum(names(before)), before)
})

test_that("native provisioning rejects cache targets even when cache reuse is disabled", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE, renv.config.cache.symlinks = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  cache <- renv::paths$cache()[1L]
  for (version in c("1.0.0", "2.0.0")) {
    entry <- file.path(cache, "dcABefore", version, "testhash", "dcABefore")
    dir.create(entry, recursive = TRUE)
    writeLines(c("Package: dcABefore", paste("Version:", version)), file.path(entry, "DESCRIPTION"))
  }
  checksums <- function() {
    tools::md5sum(c(path, list.files(cache, recursive = TRUE, full.names = TRUE, all.files = TRUE)))
  }
  before <- checksums()
  targets <- c(cache, dirname(cache), file.path(cache, "new-library"), .setup_alias(sb, cache))
  for (target in targets) {
    expect_error(renv3_setup(sb$project, target), "overlap the renv cache")
    expect_error(renv3_populate(sb$project, target), "overlap the renv cache")
  }
  Sys.setenv(RENV_CONFIG_CACHE_ENABLED = "FALSE")
  expect_error(renv3_restore(args_restore = list(library = cache, lockfile = lock),
                             backend = "native"), "overlap the renv cache")
  expect_false(dir.exists(file.path(cache, "new-library")))
  expect_identical(checksums(), before)
})

test_that("bare setup refuses an unidentified renv directory before writing", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  target <- file.path(renv::paths$library(project = sb$project), "renv")
  stopifnot(startsWith(target, paste0(sb$project, "/")))
  dir.create(target, recursive = TRUE)
  marker <- file.path(target, "keep")
  writeLines("original", marker)
  before <- tools::md5sum(marker)
  expect_error(renv3_setup(sb$project, repos = c(local = .empty_repo())),
               "existing project renv")
  expect_identical(tools::md5sum(marker), before)
  expect_identical(list.files(target), "keep")
  expect_false(file.exists(file.path(sb$project, ".Rprofile")))
  expect_false(file.exists(file.path(sb$project, "renv/activate.R")))
})

test_that("bare setup rejects a linked startup file before initialising", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  outside <- file.path(sb$root, "outside.R")
  writeLines("# Existing startup code", outside)
  before <- tools::md5sum(outside)
  startup <- file.path(sb$project, ".Rprofile")
  if (!suppressWarnings(file.symlink(outside, startup))) skip("Symlinks unavailable")

  expect_error(renv3_setup(sb$project), "Unsafe linked project infrastructure")
  expect_identical(tools::md5sum(outside), before)
  expect_true(.recovery_is_link(startup))
  expect_false(file.exists(file.path(sb$project, "renv/activate.R")))
})

test_that("dependency discovery excludes the package under development unless requested", {
  project <- .recovery_sandbox()$project
  old <- options(renv.snapshot.ignore.self = NULL)
  on.exit(options(old), add = TRUE)
  desc <- file.path(project, "DESCRIPTION")
  writeLines(c("Package: OwnPackage", "Version: 0.1.0", "Imports: jsonlite"), desc)
  dir.create(file.path(project, "tests"))
  writeLines(c("library(testthat)", "library(OwnPackage)"), file.path(project, "tests/testthat.R"))

  packages <- .project_dependencies(project)$Package
  expect_false("OwnPackage" %in% packages)
  expect_true(all(c("testthat", "jsonlite") %in% packages))

  options(renv.snapshot.ignore.self = FALSE)
  expect_true("OwnPackage" %in% .project_dependencies(project)$Package)
  options(renv.snapshot.ignore.self = NULL)
  cat("Config/renv/snapshot/include-self: true\n", file = desc, append = TRUE)
  expect_true("OwnPackage" %in% .project_dependencies(project)$Package)
})

test_that("bare initialisation preserves a custom renv directory's profile", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  previous <- Sys.getenv("RENV_PATHS_RENV", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_RENV") else
    Sys.setenv(RENV_PATHS_RENV = previous), add = TRUE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else
    Sys.setenv(RENV_PROFILE = profile), add = TRUE)
  Sys.unsetenv("RENV_PROFILE")
  Sys.setenv(RENV_PATHS_RENV = "custom")
  selector <- file.path(sb$project, "custom/profile")
  dir.create(dirname(selector))
  writeLines("dev", selector)
  before <- tools::md5sum(selector)
  run <- renv3_setup(sb$project, snapshot = FALSE)
  expect_identical(tools::md5sum(selector), before)
  expect_true(file.exists(file.path(sb$project, "custom/activate.R")))
  expect_identical(run$profile, "dev")
  expect_identical(as.character(run$phases$verify$packages_verified), "renv")
  expect_identical(run$phases$verify$checked, 1L)
  writeLines("library(jsonlite)", file.path(sb$project, "analysis.R"))
  expect_true("jsonlite" %in% .project_dependencies(sb$project)$Package)
})

test_that("bare setup keeps a saved profile on subsequent runs", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else
    Sys.setenv(RENV_PROFILE = profile), add = TRUE)
  Sys.unsetenv("RENV_PROFILE")
  selector <- file.path(sb$project, "renv/profile")
  dir.create(dirname(selector))
  writeLines("dev", selector)
  before <- tools::md5sum(selector)
  first <- renv3_setup(sb$project)
  expect_identical(tools::md5sum(selector), before)
  second <- renv3_setup(sb$project)
  expect_identical(second$profile, "dev")
  expect_identical(second$library, first$library)
  expect_identical(tools::md5sum(selector), before)
})

test_that("setup restores from the lock and updates from explicit repositories", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  writeLines(c("Package: demo", "Version: 0.1", "Imports: dcUp (>= 2.0)"),
             file.path(sb$project, "DESCRIPTION"))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$old)),
               Packages = list(dcUp = list(Package = "dcUp", Version = "1.0.0",
                                            Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  old <- options(renv.config.pak.enabled = FALSE, renv.config.repos.override = c(CRAN = fx$old),
                 renvvv.provision.keep_repos = FALSE)
  on.exit(options(old), add = TRUE)
  run <- renv3_setup(sb$project, sb$library, update = TRUE, repos = c(CRAN = fx$new),
                     prefer_binaries = FALSE)
  expect_identical(run$phases$restore$packages[[1L]]$after$version, "1.0.0")
  expect_identical(run$phases$populate$status, "partial")
  expect_match(run$phases$populate$scan$unresolved[["dcUp"]], "1.0.0", fixed = TRUE)
  expect_identical(run$phases$update$packages[[1L]]$outcome, "updated")
  expect_identical(run$lockfile_fidelity, "different")
  expect_identical(run$fidelity$package_identity, "different")
  expect_identical(run$snapshot_outcome, "written")
  expect_identical(run$environment_status, "complete")
  expect_identical(run$policy_compliance, "compliant")
  expect_identical(run$phases$verify$status, "complete")
  expect_identical(run$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_identical(getOption("renv.config.repos.override"), c(CRAN = fx$old))
  expect_false(getOption("renvvv.provision.keep_repos"))
  expect_identical(renv::lockfile_read(path)$Packages$dcUp$Version, "2.0.0")
})

test_that("setup refuses to replace an unrelated directory with a new update dependency", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$old)),
               Packages = list(dcPull = list(Package = "dcPull", Version = "1.0.0",
                                              Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  marker <- file.path(sb$library, "dcNew", "keep")
  dir.create(dirname(marker))
  writeLines("unrelated data", marker)
  before <- tools::md5sum(c(path, marker))

  expect_error(
    renv3_setup(sb$project, sb$library, update = TRUE, repos = c(CRAN = fx$new),
                prefer_binaries = FALSE),
    "Refusing to replace an unrecognized library entry: .*dcNew"
  )
  expect_identical(tools::md5sum(c(path, marker)), before)
  expect_identical(.recovery_run_fixture(sb$library, "dcPull"), "1.0.0")
})

test_that("a cold native setup keeps the root activation script across profiles", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    options(old)
    if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = profile)
  }, add = TRUE)
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  lock$Packages$renv <- list(Package = "renv", Version = "1.3.1", Source = "Repository",
                             Repository = "CRAN")
  root <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, root)
  Sys.setenv(RENV_PROFILE = "dev")
  dev <- renv::paths$lockfile(project = sb$project)
  dir.create(dirname(dev), recursive = TRUE)
  lock$Packages$renv$Version <- "1.0.0"
  renv::lockfile_write(lock, dev)
  activate <- file.path(sb$project, "renv/activate.R")
  writeLines(c("# shared bootstrap", 'version <- "1.3.1"'), activate)
  before <- tools::md5sum(c(root, dev, activate))
  result <- renv3_setup(sb$project, prefer_binaries = FALSE)
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(result$library, "dcABefore"), "1.0.0")
  expect_identical(tools::md5sum(c(root, dev, activate)), before)
})

test_that("setup verifies only the selected profile's DESCRIPTION constraints", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit({
    options(old)
    if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = profile)
  }, add = TRUE)
  writeLines(c("Package: demo", "Version: 0.1", "Imports: dcDep",
               "Config/renv/profiles/dev/dependencies: dcDep (>= 2.0)"),
             file.path(sb$project, "DESCRIPTION"))
  lock <- .recovery_fixture()$cases$left
  Sys.unsetenv("RENV_PROFILE")
  expect_length(.populate_requirements(sb$project, lock)$stale, 0L)

  Sys.setenv(RENV_PROFILE = "dev")
  library <- renv::paths$library(project = sb$project)
  path <- renv::paths$lockfile(project = sb$project)
  dir.create(dirname(path), recursive = TRUE)
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  run <- renv3_setup(sb$project, prefer_binaries = FALSE)
  expect_identical(run$library, library)
  expect_identical(.recovery_run_fixture(library, "dcDep"), "1.0.0")
  expect_identical(run$phases$populate$scan$stale$dcDep$installed, "1.0.0")
  expect_match(run$phases$verify$unresolved$dcDep, ">= 2.0")
  expect_identical(run$status, "partial")
  expect_identical(tools::md5sum(path), before)
})

test_that("setup restores once, adds discoveries and verifies actual project requirements", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE, renvvv.restore_policy = "prefer_cache")
  on.exit(options(old), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  lock <- .recovery_fixture()$cases$left
  renv::lockfile_write(lock, path)
  writeLines("library(dcABefore)", file.path(sb$project, "analysis.R"))
  writeLines(c("Package: demo", "Version: 0.1", "Imports: dcDep (>= 2.0)"),
             file.path(sb$project, "DESCRIPTION"))
  run <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(names(run$phases), c("restore", "populate", "verify", "snapshot"))
  expect_identical(run$phases$restore$recovery$mode, "exact_then_newer")
  expect_identical(run$phases$restore$status, "complete")
  expect_identical(run$phases$populate$scan$planned, "dcABefore")
  expect_identical(run$phases$verify$checked, 3L)
  expect_match(run$phases$verify$unresolved$dcDep, ">= 2.0")
  expect_identical(run$status, "partial")
  expect_true(run$snapshot)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(renv::lockfile_read(path)$Packages$dcDep, lock$Packages$dcDep)
  expect_identical(renv::lockfile_read(path)$Packages$dcABefore$Version, "1.0.0")
  expect_identical(getOption("renvvv.restore_policy"), "prefer_cache")
})

test_that("setup initialises bare projects without snapshotting and rejects invalid upgrades early", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- .libPaths()
  expect_error(renv3_setup(sb$project, upgrade = "other/fork"), "exact renv version")
  expect_error(renv3_setup(sb$project, sb$library, upgrade = TRUE), "default project library")
  expect_error(renv3_setup(sb$project, snapshot = NA), "snapshot must be")
  expect_error(renv3_setup(sb$project, update = NA), "update must be")
  expect_false(dir.exists(file.path(sb$project, "renv")))
  result <- withVisible(renvvv_setup(sb$project, snapshot = FALSE))
  expect_false(result$visible)
  expect_identical(result$value$status, "complete")
  expect_identical(names(result$value$phases), c("init", "populate", "verify"))
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
  expect_identical(.libPaths(), old)
})

test_that("setup runs the requested upgrade before restoration and keeps updates out of the lock", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  lock <- .recovery_fixture()$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, path)
  original <- tools::md5sum(path)
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  versions <- character()
  local_mocked_bindings(
    renv3_upgrade = function(project, version, repos) {
      versions <<- c(versions, version)
      library <- renv::paths$library(project = project)
      dir.create(library, recursive = TRUE)
      expect_true(file.copy(find.package("renv"), library, recursive = TRUE))
      list(operation = "upgrade", status = "complete")
    },
    renv3_update = function(args_update, skip, ...) {
      expect_true("renv" %in% skip)
      expect_false(getOption("renv.config.auto.snapshot"))
      expect_identical(.pkg_installed_version("dcABefore", args_update$library), "1.0.0")
      list(operation = "update", status = "complete")
    }
  )
  result <- renv3_setup(sb$project, snapshot = FALSE, upgrade = TRUE, update = TRUE, prefer_binaries = FALSE)
  expect_identical(versions, "stable")
  expect_identical(names(result$phases), c("upgrade", "restore", "populate", "update", "verify"))
  expect_identical(result$status, "complete")
  expect_identical(tools::md5sum(path), original)
})

test_that("setup verifies DESCRIPTION requirements without a lock", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  writeLines(c("Package: demo", "Version: 0.1", "Depends: R (>= 99.0)",
               "Imports: renv (>= 99.1.1), stats (>= 3.0), utils (>= 99.0)"),
             file.path(sb$project, "DESCRIPTION"))
  run <- renv3_setup(sb$project)
  expect_false(file.exists(run$lockfile))
  expect_false(run$status == "complete")
  expect_setequal(names(run$phases$verify$unresolved), c("renv", "R", "utils"))
  expect_match(run$phases$verify$unresolved$renv, ">= 99.1.1")
})

test_that("setup leaves a failed restore unresolved when the retained version loads", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  repos <- c(CRAN = fx$repo)
  old <- options(renv.config.pak.enabled = FALSE, repos = repos, renv.config.repos.override = repos)
  on.exit(options(old), add = TRUE)
  writeLines("library(dcABefore)", file.path(sb$project, "analysis.R"))
  path <- file.path(sb$project, "renv.lock")
  # Keep the retained installation within the default movement limit so
  # verification can distinguish the failed restore from a prohibited version.
  lock <- fx$cases$unavailable
  lock$Packages$dcABefore$Version <- "1.0.1"
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  renv::install("dcABefore", project = sb$project, library = sb$library, repos = repos, prompt = FALSE)

  for (update in c(FALSE, TRUE)) {
    run <- .fixture_diagnostics(
      renv3_setup(sb$project, sb$library, update = update, prefer_binaries = FALSE),
      "could not resolve dependencies for dcABefore 1.0.1; using dependencies from the latest version (1.0.0)"
    )
    expect_identical(run$phases$restore$packages[[1L]]$outcome, "failed_retained")
    if (update) expect_identical(run$phases$update$packages[[1L]]$outcome, "already_current")
    expect_identical(run$phases$verify$status, "failed")
    expect_identical(run$phases$verify$verified, 0L)
    expect_identical(names(run$phases$verify$unresolved), "dcABefore")
    expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("verification checks direct dependencies absent from a stale lock and ignores skipped updates", {
  sb <- .recovery_sandbox()
  skipped <- list(package = "renv", outcome = "skipped")
  phases <- list(update = list(packages = list(skipped)))
  requirements <- .populate_requirements(sb$project, NULL)
  expect_identical(.setup_verify(phases, sb$library, requirements)$status, "complete")

  phases$populate <- list(renv_pin = list(action = "blocked", reason = "Missing pin"))
  writeLines(c("Package: demo", "Version: 0.1", "Imports: cli, dcDep (>= 2.0)"),
             file.path(sb$project, "DESCRIPTION"))
  requirements <- .populate_requirements(sb$project, list(Packages = list()))
  result <- .setup_verify(phases, sb$library, requirements)
  expect_identical(result$checked, 3L)
  expect_identical(result$unresolved$renv, "Missing pin")
  expect_match(result$unresolved$cli, "Missing or unusable")
  expect_match(result$unresolved$dcDep, ">= 2.0")
})

test_that("rechecking a version keeps discovery failures for the same package", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: demo", "Version: 0.1", "Imports: stats (>= 3.0)"),
             file.path(sb$project, "DESCRIPTION"))
  requirements <- .populate_requirements(sb$project, NULL)
  extra <- list(unresolved = c(stats = "Discovery failed"))
  populate <- .populate_finish(list(status = "complete"), TRUE, requirements, sb$library, extra)
  expect_false(isTRUE(populate$scan$version_only))
  verify <- .setup_verify(list(populate = populate), sb$library, requirements)
  expect_identical(verify$unresolved$stats, "Discovery failed")
})

test_that("locked setup retains readable discoveries and respects ignored packages", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = list(dcStay = list(Package = "dcStay", Version = "1.0.0",
                                              Source = "Repository", Repository = "CRAN")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  renv::settings$ignored.packages(c("dcSkipped", "dcAbsent"), project = sb$project)
  writeLines(c("Package: demo", "Version: 0.1", "Imports: dcAbsent (>= 1.0)"),
             file.path(sb$project, "DESCRIPTION"))
  writeLines("private_source <-", file.path(sb$project, "broken.R"))
  script <- file.path(sb$project, "analysis.R")
  writeLines(c("library(dcUp)", "library(dcSkipped)"), script)

  output <- capture.output(messages <- capture.output(
    run <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE),
    type = "message"
  ))
  scan <- run$phases$populate$scan
  expect_identical(scan$requested, "dcUp")
  expect_identical(scan$planned, "dcUp")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcStay"), "1.0.0")
  expect_false(any(dir.exists(file.path(sb$library, c("dcSkipped", "dcAbsent")))))
  expect_identical(run$status, "partial")
  verify <- run$phases$verify
  expect_identical(verify$status, "partial")
  expect_identical(verify$checked, 3L)
  expect_identical(verify$verified, 2L)
  expect_match(verify$unresolved$dcAbsent, "missing")
  expect_identical(verify$unresolved$scan, scan$discovery_issues$scan)
  expect_match(verify$unresolved$scan, "discovery")
  expect_false(any(grepl("private_source", c(verify$unresolved$scan, messages, output))))
  expect_identical(renv::lockfile_read(path)$Packages$dcUp$Version, "2.0.0")

  writeLines("library(dcSkipped)", script)
  empty <- .restore_scan(sb$project, lock, sb$library)
  expect_length(empty$requested, 0L)
  expect_identical(empty$unresolved[["scan"]], verify$unresolved$scan)
})

test_that("unlocked setup reports incomplete discovery and installs readable scripts' dependencies", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  writeLines(c("library(unknownpkg) # https://user:fake-secret@example.invalid", "x <-"),
             file.path(sb$project, "broken.R"))
  writeLines("library(dcUp)", file.path(sb$project, "analysis.R"))

  output <- capture.output(messages <- capture.output(
    run <- renv3_setup(sb$project, repos = c(CRAN = fx$new), prefer_binaries = FALSE),
    type = "message"
  ))
  expect_identical(run$status, "partial")
  issue <- run$phases$populate$scan$discovery_issues[["scan"]]
  expect_match(issue, ".+")
  expect_identical(run$phases$verify$unresolved[["scan"]], issue)
  expect_false(any(grepl("unknownpkg|fake-secret|x <-", c(issue, messages, output))))
  expect_identical(.recovery_run_fixture(run$library, "dcUp"), "2.0.0")
  expect_identical(renv::lockfile_read(run$lockfile)$Packages$dcUp$Version, "2.0.0")

  renv::lockfile_write(list(R = list(Version = as.character(getRversion()),
                                     Repositories = list(CRAN = fx$new)),
                            Packages = list()), run$lockfile)
  before <- tools::md5sum(run$lockfile)
  init <- renv3_init(sb$project, details = TRUE)
  expect_identical(init$status, "partial")
  expect_false(init$snapshot)
  expect_match(init$snapshot_error, "discovery")
  expect_identical(tools::md5sum(run$lockfile), before)
})

test_that("unlocked setup upgrades a cached dependency to meet the active profile minimum", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE, renv.config.cache.enabled = TRUE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  root <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit({
    options(old)
    if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = profile)
    if (is.na(root)) Sys.unsetenv("RENV_PATHS_LIBRARY") else Sys.setenv(RENV_PATHS_LIBRARY = root)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  Sys.unsetenv("RENV_PROFILE")
  default <- renv::paths$library(project = sb$project)
  Sys.setenv(RENV_PROFILE = "dev")
  dev <- renv::paths$library(project = sb$project)
  writeLines(c("Package: demo", "Version: 0.1",
               "Config/renv/profiles/dev/dependencies: dcNew (>= 3.0.0)"),
             file.path(sb$project, "DESCRIPTION"))
  if (utils::packageVersion("renv") < "1.3.1") {
    skip_if_not("dcNew" %in% renv::dependencies(sb$project, progress = FALSE)$Package,
                "This renv version does not discover profile dependencies")
  }

  fx <- .recovery_update_fixture()
  for (lib in c(default, dev)) {
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    utils::install.packages("dcNew", lib = lib, repos = c(CRAN = fx$old),
                            type = "source", quiet = TRUE)
  }
  expect_identical(.recovery_run_fixture(dev, "dcNew"), "1.0.0")
  cached <- renv::paths$cache("dcNew", "3.0.0", "testhash")
  dir.create(cached, recursive = TRUE)
  utils::install.packages(fx$newer, lib = cached, repos = NULL, type = "source", quiet = TRUE)

  run <- renv3_setup(sb$project, repos = c(CRAN = .empty_repo()), prefer_binaries = FALSE)
  # The cached local archive meets the version requirement but has no source.
  expect_identical(run$phases$verify$status, "complete")
  expect_identical(run$status, "partial")
  expect_identical(as.character(run$phases$snapshot$omitted), "dcNew")
  expect_identical(run$library, dev)
  expect_identical(.recovery_run_fixture(dev, "dcNew"), "3.0.0")
  expect_identical(.recovery_run_fixture(default, "dcNew"), "1.0.0")
  expect_null(renv::lockfile_read(run$lockfile)$Packages$dcNew)
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("unlocked setup uses the target project's cache when the active project disables it", {
  skip_on_cran()
  skip_if_not_installed("callr")
  sb <- .recovery_sandbox()
  cached <- renv::paths$cache("dcNew", "3.0.0", "testhash")
  dir.create(cached, recursive = TRUE)
  utils::install.packages(.recovery_update_fixture()$newer, lib = cached,
                          repos = NULL, type = "source", quiet = TRUE)
  active <- file.path(sb$root, "active")
  dir.create(active)
  renv::settings$use.cache(FALSE, project = active)
  renv::settings$use.cache(TRUE, project = sb$project)
  active_files <- function() tools::md5sum(list.files(
    active, recursive = TRUE, all.files = TRUE, full.names = TRUE
  ))
  before <- active_files()
  writeLines("library(dcNew)", file.path(sb$project, "analysis.R"))

  # renv remembers a previously loaded project even after setwd() and RENV_PROJECT change.
  root <- getNamespaceInfo(asNamespace("renvvv"), "path")
  result <- callr::r(function(root, project, repo) {
    if (length(list.files(file.path(root, "R"), pattern = "[.]R$"))) {
      pkgload::load_all(root, quiet = TRUE, helpers = FALSE)
    } else {
      loadNamespace("renvvv", lib.loc = dirname(root))
    }
    options(renv.config.pak.enabled = FALSE, renv.config.cache.enabled = TRUE)
    cache_enabled <- get(".recovery_cache_enabled", asNamespace("renvvv"))
    caller_cache <- cache_enabled(NULL)
    run <- renvvv::renv3_setup(project, repos = c(CRAN = repo), prefer_binaries = FALSE)
    list(caller_cache = caller_cache, run = run, active = Sys.getenv("RENV_PROJECT"))
  }, list(root, sb$project, .empty_repo()), wd = active, user_profile = FALSE,
  env = c(callr::rcmd_safe_env(), RENV_PROJECT = active))
  expect_false(result$caller_cache)
  expect_identical(result$run$phases$verify$status, "complete")
  expect_identical(result$run$status, "partial")
  expect_identical(as.character(result$run$phases$snapshot$omitted), "dcNew")
  expect_identical(.recovery_run_fixture(renv::paths$library(project = sb$project), "dcNew"), "3.0.0")
  expect_true(file.exists(result$run$lockfile))
  expect_identical(result$active, active)
  expect_identical(active_files(), before)
})

test_that("unlocked setup updates installed packages when the branch lockfile is missing", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  previous <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
    Sys.setenv(RENV_PATHS_LOCKFILE = previous), add = TRUE)
  branch <- file.path(sb$project, "branch.lock")
  Sys.setenv(RENV_PATHS_LOCKFILE = branch)
  root <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(R = list(Version = as.character(getRversion()),
                                    Repositories = list(CRAN = fx$old)), Packages = list()), root)
  before <- tools::md5sum(root)
  library <- renv::paths$library(project = sb$project)
  dir.create(library, recursive = TRUE)
  writeLines("# existing project", file.path(sb$project, "renv/activate.R"))
  writeLines("library(dcUp)", file.path(sb$project, "analysis.R"))
  utils::install.packages("dcUp", lib = library, repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  expect_identical(.recovery_run_fixture(library, "dcUp"), "1.0.0")

  run <- renv3_setup(sb$project, repos = c(CRAN = fx$new), update = TRUE, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$phases$update$packages[[1L]]$outcome, "updated")
  expect_identical(run$phases$populate$status, "failed")
  expect_true("dcUp" %in% run$phases$verify$packages_verified)
  expect_identical(.recovery_run_fixture(library, "dcUp"), "2.0.0")
  expect_identical(tools::md5sum(root), before)
  expect_identical(renv::lockfile_read(branch)$Packages$dcUp$Version, "2.0.0")
})

test_that("unlocked setup uses explicit repositories before any update and restores caller options", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  ambient <- c(CRAN = fx$old)
  old <- options(renv.config.pak.enabled = FALSE, repos = ambient,
                 renv.config.repos.override = ambient, renvvv.provision.keep_repos = FALSE)
  on.exit(options(old), add = TRUE)
  writeLines("library(dcUp)", file.path(sb$project, "analysis.R"))

  run <- renv3_setup(sb$project, repos = c(CRAN = fx$new), update = TRUE, prefer_binaries = FALSE)
  expect_identical(run$phases$populate$packages[[1L]]$after$version, "2.0.0")
  expect_identical(.recovery_run_fixture(run$library, "dcUp"), "2.0.0")
  expect_true(file.exists(run$lockfile))
  expect_identical(getOption("repos"), ambient)
  expect_identical(getOption("renv.config.repos.override"), ambient)
  expect_false(getOption("renvvv.provision.keep_repos"))
})

test_that("setup preserves malformed DESCRIPTION issues through final verification", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  old <- options(renv.config.pak.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  repos <- c(CRAN = .empty_repo())
  path <- file.path(sb$project, "renv.lock")
  writeLines("DESCRIPTION", file.path(sb$project, ".renvignore"))
  writeLines(c("Package: demo", "Imports: dcMissing (>= 2..0)"), file.path(sb$project, "DESCRIPTION"))
  expect_match(.populate_requirements(sb$project, NULL)$description_issue, "DESCRIPTION")
  for (locked in c(FALSE, TRUE)) {
    if (locked) {
      renv::lockfile_write(list(R = list(Version = as.character(getRversion()),
                                        Repositories = as.list(repos)), Packages = list()), path)
      before <- tools::md5sum(path)
    }
    bad <- if (locked) "fake-secret invalid line" else c("", "Depends: R (>= 999.0)")
    for (fields in list(bad, c("Imports: dcMissing (=> 2.0)", "Depends: R (>= 999.0)"))) {
      writeLines(c("Package: demo", "Version: 0.1", fields), file.path(sb$project, "DESCRIPTION"))
      output <- capture.output(messages <- capture.output(
        run <- renv3_setup(sb$project, snapshot = FALSE, repos = repos, prefer_binaries = FALSE),
        type = "message"
      ))
      expect_false(identical(run$status, "complete"))
      expect_identical(run$phases$populate$status, "partial")
      issue <- run$phases$populate$scan$discovery_issues$DESCRIPTION
      expect_match(issue, "DESCRIPTION")
      expect_identical(run$phases$verify$unresolved$DESCRIPTION, issue)
      expect_false(any(grepl("fake-secret", c(issue, messages, output))))
      if (!identical(fields, bad)) expect_match(run$phases$verify$unresolved$R, "999.0")
    }
    if (locked) expect_identical(tools::md5sum(path), before) else expect_false(file.exists(path))
  }
})

test_that("setup publishes only verified records and detects competing lockfile writes", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  repos <- c(CRAN = fx$new)
  old <- options(renv.config.pak.enabled = FALSE, repos = repos)
  on.exit(options(old), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  writeLines(c("library(dcUp)", "library(dcMissing)"), file.path(sb$project, "analysis.R"))
  lib <- renv::paths$library(project = sb$project)
  dir.create(lib, recursive = TRUE)
  utils::install.packages("dcStay", lib = lib, repos = repos, type = "source", quiet = TRUE)
  run <- renv3_setup(sb$project, repos = repos, prefer_binaries = FALSE)
  expect_identical(run$status, "partial", info = run$phases$snapshot$reason)
  expect_true(run$phases$snapshot$written)
  expect_true("dcMissing" %in% names(run$phases$verify$unresolved))
  expect_identical(.recovery_run_fixture(lib, "dcUp"), "2.0.0")
  lock <- renv::lockfile_read(path)
  expect_identical(lock$Packages$dcUp$Version, "2.0.0")
  expect_false(any(c("dcStay", "dcMissing") %in% names(lock$Packages)))

  lock$Packages$dcUp <- NULL
  lock$Packages$dcMissing <- list(Package = "dcMissing", Version = "0.1",
    Source = "GitHub", RemoteType = "github", RemoteHost = "api.github.com",
    RemoteUsername = "user", RemoteRepo = "private", RemoteSha = strrep("a", 40),
    Hash = strrep("b", 32))
  lock$Packages$dcStay <- lock$Packages$dcMissing
  lock$Packages$dcStay$Package <- "dcStay"
  renv::lockfile_write(lock, path)
  original <- renv::lockfile_read(path)
  verify <- run$phases$verify
  # A loadable namesake must not replace an existing Git pin.
  expect_identical(.recovery_run_fixture(lib, "dcStay"), "1.0.0")
  verify$packages_verified <- c(verify$packages_verified, "dcStay")
  publish <- function(baseline) .setup_snapshot(sb$project, lib, path, baseline, original, verify, repos)
  baseline <- .setup_lock_state(path)
  stage <- paste0(path, ".renvvv-stage")
  writeLines("unrelated content", stage)
  expect_identical(publish(baseline)$status, "failed")
  expect_identical(readLines(stage), "unrelated content")
  expect_identical(.setup_lock_state(path), baseline)
  unlink(stage)
  result <- publish(baseline)
  expect_true(result$written, info = result$reason)
  records <- renv::lockfile_read(path)$Packages
  expect_identical(records$dcMissing, original$Packages$dcMissing)
  expect_identical(records$dcStay, original$Packages$dcStay)
  expect_identical(as.character(result$omitted), "dcStay")
  expect_identical(records$dcUp$Version, "2.0.0")
  after <- tools::md5sum(path)
  expect_identical(publish(baseline)$status, "failed")
  expect_identical(tools::md5sum(path), after)
})
