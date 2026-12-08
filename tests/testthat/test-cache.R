testthat::skip_if_not_installed("testthat", "3.1.7")

test_that("cache preference installs the newest cached version offline", {
  skip_if_not_installed("renv", "1.2.4")
  cache <- tempfile("renvvv-cache-")
  library <- tempfile("renvvv-library-")
  dir.create(library)
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  old_libpaths <- .libPaths()
  on.exit({
    .libPaths(old_libpaths)
    if (is.na(old_cache)) {
      Sys.unsetenv("RENV_PATHS_CACHE")
    } else {
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    }
    unlink(c(cache, library), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)

  entries <- data.frame(
    package = c("cachetest", "cachetest", "cachedep"),
    version = c("0.9.0", "0.10.0", "1.0.0")
  )
  for (i in seq_len(nrow(entries))) {
    package <- entries$package[i]
    version <- entries$version[i]
    path <- file.path(
      renv::paths$cache(), package, version, "testhash", package
    )
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = package, Version = version)
    if (package == "cachetest") desc <- c(desc, Imports = "cachedep")
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
  }

  result <- suppressMessages(.renv_install_cached(
    c("cachetest@99.0.0", "bioc::cachetest", "renvvvMissingCachePackage"),
    library = library
  ))
  expect_equal(result, "cachetest")
  expect_equal(
    as.character(utils::packageVersion("cachetest", lib.loc = library)),
    "0.10.0"
  )
  expect_equal(
    as.character(utils::packageVersion("cachedep", lib.loc = library)),
    "1.0.0"
  )
  expect_identical(.libPaths(), old_libpaths)

  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("Unexpected download")
  )
  expect_true(suppressMessages(renvvv_install(
    "cachetest@99.0.0", prefer_cache = TRUE,
    args_install = list(library = library)
  )))

  unlink(file.path(library, "cachetest"), recursive = TRUE)
  cached_path <- file.path(
    renv::paths$cache(), "cachetest", "0.10.0", "testhash", "cachetest"
  )
  desc <- c(
    Package = "cachetest", Version = "0.10.0",
    Imports = "cachedep (>= 2.0.0)"
  )
  write.dcf(as.list(desc), file.path(cached_path, "DESCRIPTION"))
  saveRDS(list(DESCRIPTION = desc),
          file.path(cached_path, "Meta", "package.rds"))
  expect_equal(
    suppressMessages(.renv_install_cached("cachetest", library)),
    character()
  )
  expect_false(dir.exists(file.path(library, "cachetest")))

  unlink(file.path(library, "cachedep"), recursive = TRUE)
  unlink(file.path(renv::paths$cache(), "cachedep"), recursive = TRUE)
  expect_equal(
    suppressMessages(.renv_install_cached("cachetest", library)),
    character()
  )
  expect_false(dir.exists(file.path(library, "cachetest")))
  expect_true(file.exists(file.path(
    renv::paths$cache(), "cachetest", "0.10.0", "testhash",
    "cachetest", "DESCRIPTION"
  )))
})

test_that("cache errors restore library paths and permit fallback", {
  skip_if_not_installed("renv", "1.2.4")
  library <- tempfile("renvvv-library-")
  dir.create(library)
  old_libpaths <- .libPaths()
  on.exit({
    .libPaths(old_libpaths)
    unlink(library, recursive = TRUE)
  }, add = TRUE)
  testthat::local_mocked_bindings(
    use = function(...) {
      .libPaths(c(library, .libPaths()))
      stop("Simulated cache error")
    },
    .package = "renv"
  )
  result <- suppressMessages(.renv_install_cached(
    "renvvvMissingCachePackage", library
  ))
  expect_equal(result, character())
  expect_identical(.libPaths(), old_libpaths)
})

test_that("cache misses retain normal installation and arguments", {
  calls <- list()
  cache_prompt <- NULL
  testthat::local_mocked_bindings(
    .renv_install_cached = function(packages, library, prompt) {
      cache_prompt <<- prompt
      "cachedpkg"
    },
    .renv_install_robust_impl = function(packages, prompt, args_install) {
      calls <<- list(packages, prompt, args_install)
    }
  )
  suppressMessages(renvvv_install(
    c("cachedpkg", "missingpkg"),
    prefer_cache = TRUE,
    prefer_binaries = FALSE,
    prompt = TRUE,
    args_install = list(library = tempdir())
  ))
  expect_equal(calls, list(
    "missingpkg", TRUE, list(library = tempdir())
  ))
  expect_true(cache_prompt)
})

test_that("default installation does not consult the cache", {
  installed <- NULL
  testthat::local_mocked_bindings(
    .renv_install_cached = function(...) stop("Unexpected cache lookup"),
    .renv_install_robust_impl = function(packages, ...) {
      installed <<- packages
    }
  )
  renvvv_install("somepkg", prefer_binaries = FALSE)
  expect_equal(installed, "somepkg")
})

test_that("restore and update filter skips before cache lookup", {
  for (restore in c(TRUE, FALSE)) {
    cached <- NULL
    remaining <- NULL
    testthat::local_mocked_bindings(
      .renv_install_cached = function(packages, library, prompt) {
        cached <<- packages
        "cachedpkg"
      },
      .renv_restore_update_actual = function(pkg, ...) {
        remaining <<- pkg
      }
    )
    suppressMessages(.renv_restore_or_update_actual_wrapper(
      pkg = c("cachedpkg", "missingpkg", "skippedpkg"),
      act = TRUE,
      restore = restore,
      source = "CRAN",
      biocmanager_install = FALSE,
      skip = "skippedpkg",
      prefer_cache = TRUE
    ))
    expect_equal(cached, c("cachedpkg", "missingpkg"))
    expect_equal(remaining, "missingpkg")
  }
})

test_that("disabled sources never consult the cache", {
  testthat::local_mocked_bindings(
    .renv_install_cached = function(...) stop("Unexpected cache lookup")
  )
  expect_error(suppressMessages(.renv_restore_or_update_actual_wrapper(
    pkg = "somepkg", act = FALSE, restore = TRUE, source = "CRAN",
    biocmanager_install = FALSE, prefer_cache = TRUE
  )), NA)
})

test_that("cache restore uses the requested project's library", {
  target <- NULL
  project <- tempdir()
  testthat::local_mocked_bindings(
    .renv_install_cached = function(packages, library, prompt) {
      target <<- library
      "somepkg"
    }
  )
  suppressMessages(.renv_restore_or_update_actual_wrapper(
    pkg = "somepkg", act = TRUE, restore = TRUE, source = "CRAN",
    biocmanager_install = FALSE, prefer_cache = TRUE,
    args_restore = list(project = project)
  ))
  expect_equal(target, renv::paths$library(project = project))
})

test_that("public restore and update forward cache preference", {
  preferences <- logical()
  testthat::local_mocked_bindings(
    .check_renv_activation = function() NULL,
    .renv_lockfile_read_pkgs = function() list(),
    .renv_lockfile_pkg_get = function(...) list(),
    .renv_restore_or_update_impl = function(..., prefer_cache) {
      preferences <<- c(preferences, prefer_cache)
    }
  )
  suppressMessages(renvvv_restore_and_update(
    prefer_cache = TRUE, prefer_binaries = FALSE
  ))
  expect_equal(preferences, c(TRUE, TRUE))
})
