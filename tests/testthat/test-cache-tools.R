testthat::skip_if_not_installed("testthat", "3.1.7")

# A temporary renv cache with fake installed-package entries; restored on exit.
.local_fake_cache <- function(entries, env = parent.frame()) {
  cache <- tempfile("renvvv-cache-")
  old <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  withr_restore <- function() {
    if (is.na(old)) Sys.unsetenv("RENV_PATHS_CACHE") else Sys.setenv(RENV_PATHS_CACHE = old)
    unlink(cache, recursive = TRUE)
  }
  do.call(on.exit, list(substitute(withr_restore()), add = TRUE), envir = env)
  for (i in seq_len(nrow(entries))) {
    .fake_cache_entry(entries$package[i], entries$version[i], entries$hash[i])
  }
  cache
}

.fake_cache_entry <- function(package, version, hash = "testhash", imports = NULL) {
  path <- file.path(renv::paths$cache(), package, version, hash, package)
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  desc <- c(Package = package, Version = version, Repository = "CRAN",
            Built = paste0("R ", getRversion(), "; ; 2026-01-01; unix"))
  if (!is.null(imports)) desc <- c(desc, Imports = imports)
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  file.create(file.path(path, "NAMESPACE"))
  saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())),
          file.path(path, "Meta", "package.rds"))
  path
}

.write_lock <- function(path, records) {
  lock <- list(
    R = list(Version = as.character(getRversion()),
             Repositories = list(CRAN = .empty_repo())),
    Packages = records
  )
  renv::lockfile_write(lock, file = path)
  path
}

.lock_record <- function(package, version, hash = NULL) {
  record <- list(Package = package, Version = version, Source = "Repository",
                 Repository = "CRAN")
  if (!is.null(hash)) record$Hash <- hash
  record
}

test_that("renvvv_cache_list reports valid cache entries only", {
  .local_fake_cache(data.frame(
    package = c("cachelistA", "cachelistA", "cachelistB"),
    version = c("1.10.0", "1.9.0", "0.1"),
    hash = c("h2", "h1", "h3")
  ))
  # An entry whose DESCRIPTION does not match its cache location is omitted.
  bad <- .fake_cache_entry("cachelistC", "1.0")
  write.dcf(list(Package = "cachelistC", Version = "2.0"), file.path(bad, "DESCRIPTION"))
  dir.create(file.path(renv::paths$cache(), "cachelistD", "1.0", "h4", "cachelistD"),
             recursive = TRUE)

  all <- renvvv_cache_list()
  expect_named(all, c("package", "version", "hash", "source", "path"))
  expect_equal(all$package, c("cachelistA", "cachelistA", "cachelistB"))
  expect_equal(all$version, c("1.9.0", "1.10.0", "0.1"))
  expect_equal(all$hash, c("h1", "h2", "h3"))
  expect_equal(all$source, rep("CRAN", 3L))
  expect_true(all(file.exists(file.path(all$path, "DESCRIPTION"))))

  one <- renvvv_cache_list("cachelistB")
  expect_equal(one$package, "cachelistB")
  expect_equal(nrow(renvvv_cache_list("renvvvAbsentPackage")), 0L)
  expect_named(renvvv_cache_list("renvvvAbsentPackage"), names(all))
  expect_error(renvvv_cache_list(1), "character")
})

test_that("renvvv_cache_purge keeps lockfile versions and listed packages", {
  .local_fake_cache(data.frame(
    package = c("purgeA", "purgeA", "purgeA", "purgeB", "purgeTool"),
    version = c("1.0", "1.0", "2.0", "1.0", "1.0"),
    hash = c("h1", "h1b", "h2", "h3", "h4")
  ))
  dir <- tempfile("renvvv-locks-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  lock_a <- .write_lock(file.path(dir, "a.lock"), list(purgeA = .lock_record("purgeA", "1.0")))
  lock_b <- .write_lock(file.path(dir, "b.lock"), list(purgeB = .lock_record("purgeB", "2.0")))

  expect_error(renvvv_cache_purge(c(lock_a, file.path(dir, "missing.lock")), prompt = FALSE),
               "Lockfile not found")
  expect_equal(nrow(renvvv_cache_list()), 5L)

  planned <- suppressMessages(renvvv_cache_purge(c(lock_a, lock_b), keep = "purgeTool",
                                                 dry_run = TRUE))
  expect_equal(nrow(renvvv_cache_list()), 5L)
  status <- stats::setNames(planned$status, paste(planned$package, planned$hash))
  expect_equal(status[["purgeA h1"]], "kept")
  expect_equal(status[["purgeA h1b"]], "kept")
  expect_equal(status[["purgeA h2"]], "would_purge")
  expect_equal(status[["purgeB h3"]], "would_purge")
  expect_equal(status[["purgeTool h4"]], "kept")
  expect_equal(planned$reason[planned$package == "purgeTool"], "keep")

  result <- suppressMessages(renvvv_cache_purge(c(lock_a, lock_b), keep = "purgeTool",
                                                prompt = FALSE))
  expect_setequal(result$status, c("kept", "purged"))
  expect_true(all(is.na(result$error)))
  remaining <- renvvv_cache_list()
  expect_setequal(paste(remaining$package, remaining$hash),
                  c("purgeA h1", "purgeA h1b", "purgeTool h4"))
})

test_that("renvvv_cache_purge validates keep-lockfiles before removing anything", {
  .local_fake_cache(data.frame(
    package = c("validA", "validB"), version = c("1.0", "1.0"), hash = c("h1", "h2")
  ))
  dir <- tempfile("renvvv-locks-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  good <- .write_lock(file.path(dir, "good.lock"), list(validA = .lock_record("validA", "1.0")))
  raw <- function(name, packages) {
    path <- file.path(dir, name)
    writeLines(c('{"R": {"Version": "4.4.0", "Repositories": []},',
                 paste0('"Packages": ', packages, '}')), path)
    path
  }
  bad <- list(
    no_version = raw("no-version.lock", '{"validA": {"Package": "validA", "Source": "Repository"}}'),
    empty_version = raw("empty-version.lock", '{"validA": {"Package": "validA", "Version": ""}}'),
    no_package = raw("no-package.lock", '{"validA": {"Version": "1.0"}}'),
    numeric = raw("numeric.lock", '{"validA": {"Package": "validA", "Version": 1}}'),
    not_list = raw("not-list.lock", '"validA"'),
    empty = raw("empty.lock", '{}')
  )
  for (name in names(bad)) {
    expect_error(renvvv_cache_purge(c(good, bad[[name]]), prompt = FALSE),
                 "Malformed record|no Packages|records no packages|Cannot read lockfile", info = name)
    expect_equal(nrow(renvvv_cache_list()), 2L, info = name)
  }
  expect_error(renvvv_cache_purge(character(), prompt = FALSE), "Nothing would be kept")
  expect_equal(nrow(renvvv_cache_list()), 2L)
  kept <- suppressMessages(renvvv_cache_purge(character(), keep = "validB", prompt = FALSE))
  expect_equal(renvvv_cache_list()$package, "validB")
  expect_equal(kept$status[kept$package == "validA"], "purged")
  suppressMessages(renvvv_cache_purge(character(), allow_empty = TRUE, prompt = FALSE))
  expect_equal(nrow(renvvv_cache_list()), 0L)
})

test_that("prefer_cache restores cached locked versions and substitutes the rest", {
  skip_if_not_installed("renv", "1.2.4")
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx), add = TRUE)
  .local_fake_cache(data.frame(
    package = c("lockedA", "lockedA", "lockedB", "lockedB"),
    version = c("1.0.0", "2.0.0", "0.8.0", "0.9.0"),
    hash = c("aaaa", "bbbb", "cccc", "dddd")
  ))
  .write_lock("renv.lock", list(
    lockedA = .lock_record("lockedA", "1.0.0", "aaaa"),
    lockedB = .lock_record("lockedB", "1.0.0", "eeee")
  ))
  library <- renv::paths$library(project = ctx$dir)
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download"),
    .renv_install_remaining = function(...) stop("Unexpected download")
  )

  for (details in c(TRUE, FALSE)) {
    unlink(file.path(library, c("lockedA", "lockedB")), recursive = TRUE)
    result <- suppressMessages(renvvv_restore(
      prefer_cache = TRUE, prefer_binaries = FALSE, details = details,
      args_restore = list(library = library)
    ))
    expect_equal(as.character(utils::packageVersion("lockedA", lib.loc = library)), "1.0.0")
    expect_equal(as.character(utils::packageVersion("lockedB", lib.loc = library)), "0.9.0")
  }
  result <- suppressMessages(renvvv_restore(
    prefer_cache = TRUE, prefer_binaries = FALSE, details = TRUE,
    args_restore = list(library = library)
  ))
  expect_equal(renv::lockfile_read("renv.lock")$Packages$lockedB$Version, "1.0.0")

  # With a different locked hash, the locked version is not a cache hit.
  .write_lock("renv.lock", list(lockedA = .lock_record("lockedA", "1.0.0", "ffff")))
  unlink(file.path(library, "lockedA"), recursive = TRUE)
  suppressMessages(renvvv_restore(prefer_cache = TRUE, prefer_binaries = FALSE,
                                  args_restore = list(library = library)))
  expect_equal(as.character(utils::packageVersion("lockedA", lib.loc = library)), "2.0.0")
})

test_that("cache preference does not need renv::use(), as with renv < 1.2.4", {
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx), add = TRUE)
  .local_fake_cache(data.frame(
    package = c("oldA", "oldA", "oldDep"), version = c("1.0.0", "2.0.0", "3.0"),
    hash = c("aaaa", "bbbb", "eeee")
  ))
  .fake_cache_entry("oldB", "0.9.0", "cccc", imports = "oldDep")
  .write_lock("renv.lock", list(
    oldA = .lock_record("oldA", "1.0.0", "aaaa"),
    oldB = .lock_record("oldB", "1.0.0", "dddd")
  ))
  library <- renv::paths$library(project = ctx$dir)
  testthat::local_mocked_bindings(
    use = function(...) stop("renv::use() is unavailable"), .package = "renv"
  )
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download"),
    .renv_install_remaining = function(...) stop("Unexpected download")
  )
  old_options <- options(repos = c(CRAN = .empty_repo()), renv.config.ppm.enabled = FALSE)
  on.exit(options(old_options), add = TRUE)
  suppressMessages(renvvv_restore(prefer_cache = TRUE, prefer_binaries = FALSE,
                                  args_restore = list(library = library)))
  expect_equal(as.character(utils::packageVersion("oldA", lib.loc = library)), "1.0.0")
  expect_equal(as.character(utils::packageVersion("oldB", lib.loc = library)), "0.9.0")
  expect_equal(as.character(utils::packageVersion("oldDep", lib.loc = library)), "3.0")
})

test_that("cache preference works offline with a real older renv", {
  old_renv <- Sys.getenv("RENVVV_TEST_OLD_RENV_LIB")
  skip_if(!nzchar(old_renv), "Set RENVVV_TEST_OLD_RENV_LIB to a library with renv < 1.2.4")
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  cache <- tempfile("renvvv-cache-")
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  result <- callr::r(function(old_renv, cache, package_root, repo) {
    library(renv, lib.loc = old_renv)
    stopifnot(utils::packageVersion("renv") < "1.2.4")
    Sys.setenv(RENV_PATHS_CACHE = cache)
    options(repos = c(CRAN = repo), renv.config.ppm.enabled = FALSE)
    pkgload::load_all(package_root, quiet = TRUE, helpers = FALSE)
    path <- file.path(renv::paths$cache(), "oldPkg", "1.8.8", "hash", "oldPkg")
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = "oldPkg", Version = "1.8.8", Repository = "CRAN",
              Built = paste0("R ", getRversion(), "; ; 2026-01-01; unix"))
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    file.create(file.path(path, "NAMESPACE"))
    saveRDS(list(DESCRIPTION = desc, Built = list(R = getRversion())),
            file.path(path, "Meta", "package.rds"))
    project <- tempfile("old-renv-init-")
    dir.create(project)
    writeLines("library(oldPkg)", file.path(project, "analysis.R"))
    init <- suppressMessages(renvvv_init(project, details = TRUE, prefer_binaries = FALSE))
    list(status = init$status, snapshot = init$snapshot,
         version = renv::lockfile_read(file.path(project, "renv.lock"))$Packages$oldPkg$Version)
  }, list(old_renv = old_renv, cache = cache, package_root = testthat::test_path("..", ".."),
          repo = .empty_repo()))
  expect_identical(result$status, "complete")
  expect_true(result$snapshot)
  expect_identical(result$version, "1.8.8")
})

test_that("renvvv_init sets up a bare project, installs from the cache and snapshots", {
  skip_if_not_installed("renv", "1.2.4")
  .local_fake_cache(data.frame(
    package = c("initcached", "initcached"), version = c("1.0.0", "2.0.0"),
    hash = c("aaaa", "bbbb")
  ))
  project <- tempfile("renvvv-init-")
  dir.create(project)
  on.exit(unlink(project, recursive = TRUE), add = TRUE)
  writeLines(c("library(initcached)", "library(stats)"), file.path(project, "analysis.R"))
  old_libpaths <- .libPaths()
  old_wd <- getwd()
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download")
  )

  result <- suppressMessages(suppressWarnings(renvvv_init(project, details = TRUE,
                                                          prefer_binaries = FALSE)))
  expect_identical(.libPaths(), old_libpaths)
  expect_identical(getwd(), old_wd)
  expect_true(file.exists(file.path(project, "renv", "activate.R")))
  library <- renv::paths$library(project = project)
  expect_equal(as.character(utils::packageVersion("initcached", lib.loc = library)), "2.0.0")
  expect_equal(result$operation, "init")
  expect_true(result$snapshot)
  expect_equal(normalizePath(result$lockfile), normalizePath(file.path(project, "renv.lock")))
  lock <- renv::lockfile_read(file.path(project, "renv.lock"))
  expect_equal(lock$Packages$initcached$Version, "2.0.0")
  expect_false(is.null(lock$Packages$renv))

  # An existing project and its lockfile are used as they are.
  pinned <- lock$Packages$renv$Version
  expect_true(suppressMessages(renvvv_init(project, packages = character(0), snapshot = FALSE)))
  expect_equal(renv::lockfile_read(file.path(project, "renv.lock"))$Packages$renv$Version, pinned)
  expect_error(renvvv_init(project, args_install = list()), "Unsupported arguments")
})

test_that("renvvv_init can only set up the project", {
  project <- tempfile("renvvv-init-")
  dir.create(project)
  on.exit(unlink(project, recursive = TRUE), add = TRUE)
  result <- suppressMessages(renvvv_init(project, packages = character(0), snapshot = FALSE,
                                         details = TRUE))
  expect_true(file.exists(file.path(project, "renv", "activate.R")))
  expect_false(file.exists(file.path(project, "renv.lock")))
  expect_equal(result$status, "complete")
  expect_false(result$snapshot)
})

test_that("renvvv_init installs dependencies found only in the caller's libraries", {
  skip_if_not_installed("renv", "1.2.4")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  # dcABefore is visible to the caller from another library, but not cached.
  caller <- file.path(sb$root, "caller")
  dir.create(caller)
  utils::install.packages("dcABefore", lib = caller, repos = fx$repo, type = "source",
                          quiet = TRUE)
  .fake_cache_entry("initcachedUser", "1.0.0", "aaaa", imports = "dcABefore")
  old_libpaths <- .libPaths()
  on.exit(.libPaths(old_libpaths), add = TRUE)
  .libPaths(c(caller, old_libpaths))
  # renv redirects repositories to its own test repository under R CMD check.
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old_repos), add = TRUE)
  project <- sb$project
  writeLines("library(initcachedUser)", file.path(project, "analysis.R"))

  result <- suppressMessages(renvvv_init(project, details = TRUE, prefer_binaries = FALSE))
  library <- renv::paths$library(project = project)
  expect_true(file.exists(file.path(library, "dcABefore", "DESCRIPTION")))
  expect_true(result$snapshot)
  expect_setequal(vapply(result$packages, `[[`, "", "package"),
                  c("initcachedUser", "dcABefore"))
  lock <- renv::lockfile_read(file.path(project, "renv.lock"))
  expect_true(all(c("initcachedUser", "dcABefore") %in% names(lock$Packages)))
})

test_that("renvvv_init does not report completion when the lockfile is not written", {
  .local_fake_cache(data.frame(package = "initsnap", version = "1.0.0", hash = "aaaa"))
  project <- tempfile("renvvv-init-")
  dir.create(project)
  on.exit(unlink(project, recursive = TRUE), add = TRUE)
  writeLines("library(initsnap)", file.path(project, "analysis.R"))
  testthat::local_mocked_bindings(
    snapshot = function(...) stop("aborting snapshot due to pre-flight validation failure"),
    .package = "renv"
  )
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download")
  )
  result <- suppressMessages(renvvv_init(project, details = TRUE, prefer_binaries = FALSE))
  expect_identical(result$status, "partial")
  expect_false(result$snapshot)
  expect_match(result$snapshot_error, "pre-flight validation")
  expect_true(file.exists(file.path(renv::paths$library(project = project), "initsnap")))
  expect_error(suppressMessages(renvvv_init(project, prefer_binaries = FALSE)),
               "did not complete: the lockfile was not written")
  expect_true(suppressMessages(renvvv_init(project, snapshot = FALSE,
                                           prefer_binaries = FALSE)))
})

test_that("cache preference does not report unloadable published packages as complete", {
  .local_fake_cache(data.frame(package = "loadgood", version = "1.0.0", hash = "aaaa"))
  broken <- .fake_cache_entry("loadbroken", "1.0.0", "bbbb")
  # Valid DESCRIPTION metadata, but the namespace cannot load.
  writeLines("import(renvvvNoSuchPackage)", file.path(broken, "NAMESPACE"))
  library <- tempfile("renvvv-library-")
  dir.create(library)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download")
  )
  result <- suppressMessages(renvvv_install(
    c("loadgood", "loadbroken"), prefer_cache = TRUE, details = TRUE,
    args_install = list(library = library)
  ))
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(result$status, "partial")
  expect_identical(rows$loadgood$usability$loadability, "loadable")
  expect_identical(rows$loadbroken$usability$loadability, "unloadable")
  expect_identical(rows$loadbroken$outcome, "dependency_blocked")

  unlink(file.path(library, c("loadgood", "loadbroken")), recursive = TRUE)
  expect_error(suppressMessages(renvvv_install(
    c("loadgood", "loadbroken"), prefer_cache = TRUE, args_install = list(library = library)
  )), "Incompatible or missing packages after cache preference: loadbroken")
  expect_true(suppressMessages(renvvv_install(
    "loadgood", prefer_cache = TRUE, args_install = list(library = library)
  )))
})

test_that("renvvv_cache_purge needs allow_empty to remove every actual cache entry", {
  .local_fake_cache(data.frame(
    package = c("allA", "allB"), version = c("1.0", "1.0"), hash = c("h1", "h2")
  ))
  dir <- tempfile("renvvv-locks-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  # A non-empty retention set that matches nothing in the cache.
  other <- .write_lock(file.path(dir, "other.lock"), list(allA = .lock_record("allA", "9.0")))
  expect_error(renvvv_cache_purge(other, keep = "notCached", prompt = FALSE),
               "Every cache entry would be removed")
  expect_equal(nrow(renvvv_cache_list()), 2L)
  planned <- suppressMessages(renvvv_cache_purge(other, dry_run = TRUE))
  expect_equal(planned$status, c("would_purge", "would_purge"))
  expect_equal(nrow(renvvv_cache_list()), 2L)
  result <- suppressMessages(renvvv_cache_purge(other, prompt = FALSE, allow_empty = TRUE))
  expect_equal(result$status, c("purged", "purged"))
  expect_equal(nrow(renvvv_cache_list()), 0L)
})

test_that("the newest cached version is chosen among several (order, not which.max)", {
  .local_fake_cache(data.frame(
    package = c("multiA", "multiA", "multiA", "multiDep", "multiDep"),
    version = c("1.9.0", "1.10.0", "1.2", "2.0", "10.0"),
    hash = c("h1", "h2", "h3", "h4", "h5")
  ))
  .fake_cache_entry("multiA", "1.11.0", "h6", imports = "multiDep")
  .fake_cache_entry("unrelated", "1.0")
  read <- character()
  label <- .cache_source_label
  testthat::local_mocked_bindings(.cache_source_label = function(desc) {
    read <<- c(read, desc$Package)
    label(desc)
  })
  expect_identical(.cache_closure("multiA"), c(multiA = "1.11.0", multiDep = "10.0"))
  expect_identical(.cache_closure(c("multiAbsent", "*", "", "../*", NA)), character())
  expect_setequal(read, c("multiA", "multiDep"))
})

test_that("init repairs a partial project without downgrading or writing its lock", {
  skip_if_not_installed("renv", "1.2.4")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo,
                 renv.config.auto.snapshot = TRUE)
  on.exit(options(old), add = TRUE)
  project <- sb$project
  run <- function() suppressWarnings(suppressMessages(
    renvvv_init(project, snapshot = FALSE, details = TRUE, prefer_binaries = FALSE)
  ))
  desc <- file.path(project, "DESCRIPTION")
  writeLines(c("Package: initExample", "Version: 1.0.0",
               "Imports: dcABefore (>= 0.9.0), dcZAfter (>= 0.7.0)"), desc)
  .fake_cache_entry("dcABefore", "0.8.0")
  .fake_cache_entry("dcZAfter", "0.8.0")
  first <- run()
  lib <- renv::paths$library(project = project)
  expect_identical(first$status, "complete")
  expect_identical(.pkg_installed_version("dcABefore", lib), "1.0.0")
  expect_identical(.pkg_installed_version("dcZAfter", lib), "0.8.0")
  expect_false(file.exists(first$lockfile))
  expect_true(getOption("renv.config.auto.snapshot"))

  .fake_cache_entry("dcZAfter", "0.9.0")
  writeLines(c("Package: initExample", "Version: 1.0.0",
               "Imports: dcABefore, dcZAfter (>= 0.7.0), dcPakIndependent"), desc)
  partial <- run()
  expect_identical(partial$status, "complete")
  expect_identical(.pkg_installed_version("dcZAfter", lib), "0.8.0")
  expect_identical(.pkg_installed_version("dcPakIndependent", lib), "1.0.0")
  expect_false(file.exists(first$lockfile))

  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcZAfter"]
  renv::lockfile_write(lock, file = first$lockfile)
  hash <- tools::md5sum(first$lockfile)
  locked <- run()
  expect_identical(locked$status, "complete")
  expect_identical(.pkg_installed_version("dcZAfter", lib), "1.0.0")
  expect_identical(tools::md5sum(first$lockfile), hash)

  writeLines(c("Package: initExample", "Version: 1.0.0",
               "Imports: dcABefore (>= 9.0.0), dcZAfter"), desc)
  unmet <- run()
  expect_identical(unmet$status, "partial")
  failed <- Filter(function(row) row$package == "dcABefore", unmet$packages)
  expect_identical(failed[[1L]]$outcome, "failed")
  expect_match(failed[[1L]]$reason, ">= 9.0.0")
  expect_identical(tools::md5sum(first$lockfile), hash)
})
