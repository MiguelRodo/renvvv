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
  installed_path <- file.path(library, "cachetest")
  dir.create(file.path(installed_path, "Meta"), recursive = TRUE)
  installed_desc <- c(Package = "cachetest", Version = "0.11.0")
  write.dcf(as.list(installed_desc), file.path(installed_path, "DESCRIPTION"))
  saveRDS(list(DESCRIPTION = installed_desc),
          file.path(installed_path, "Meta", "package.rds"))
  expect_equal(
    suppressMessages(.renv_install_cached("cachetest", library)), "cachetest"
  )
  expect_equal(
    as.character(packageVersion("cachetest", lib.loc = library)), "0.10.0"
  )
  unlink(installed_path, recursive = TRUE)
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
  dir.create(file.path(library, "existingpkg"))
  writeLines("original", file.path(library, "existingpkg", "marker"))
  old_libpaths <- .libPaths()
  on.exit({
    .libPaths(old_libpaths)
    unlink(library, recursive = TRUE)
  }, add = TRUE)
  testthat::local_mocked_bindings(
    use = function(..., library) {
      .libPaths(c(library, .libPaths()))
      dir.create(file.path(library, "partiallywritten"))
      stop("Simulated cache error")
    },
    .package = "renv"
  )
  result <- suppressMessages(.renv_install_cached(
    "renvvvMissingCachePackage", library
  ))
  expect_equal(result, character())
  expect_identical(.libPaths(), old_libpaths)
  expect_false(dir.exists(file.path(library, "partiallywritten")))
  expect_equal(readLines(file.path(library, "existingpkg", "marker")),
               "original")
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
    },
    .check_cache_final = function(...) NULL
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
  result <- withVisible(renvvv_install("somepkg", prefer_binaries = FALSE))
  expect_equal(installed, "somepkg")
  expect_false(result$visible)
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

test_that("restore uses its explicit library for fallback installations", {
  target <- tempfile("target-")
  dir.create(target)
  on.exit(unlink(target, recursive = TRUE), add = TRUE)
  fallback_library <- NULL
  testthat::local_mocked_bindings(
    .check_renv_activation = function() NULL,
    .renv_lockfile_read_pkgs = function() list(),
    .renv_lockfile_pkg_get = function(...) list(),
    .renv_restore_or_update_impl = function(..., args_install) {
      fallback_library <<- args_install$library
    }
  )
  suppressMessages(renvvv_restore(
    prefer_cache = TRUE, prefer_binaries = FALSE,
    args_restore = list(library = target)
  ))
  expect_equal(fallback_library, target)
})

test_that("combined cache preference checks target libraries before restore", {
  target <- tempfile("target-")
  restored <- FALSE
  testthat::local_mocked_bindings(
    renvvv_restore = function(...) restored <<- TRUE
  )
  expect_error(renvvv_restore_and_update(
    prefer_cache = TRUE, args_update = list(library = target)
  ), "args_restore\\$library")
  expect_false(restored)
})

test_that("Bioconductor cache misses use the explicit target library", {
  skip_if_not_installed("renv", "1.2.4")
  skip_if_not_installed("BiocManager")
  root <- tempfile("renvvv-bioc-")
  default <- file.path(root, "default")
  target <- file.path(root, "target")
  dir.create(default, recursive = TRUE)
  dir.create(target, recursive = TRUE)
  old_libpaths <- .libPaths()
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    .libPaths(old_libpaths)
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  .libPaths(c(default, target, old_libpaths))
  Sys.setenv(RENV_PATHS_CACHE = file.path(root, "empty-cache"))
  pkg <- "renvvvbiocmissing"
  calls <- list()
  testthat::local_mocked_bindings(
    install = function(pkgs, update, ask, lib) {
      calls[[length(calls) + 1L]] <<- list(pkgs, update, ask, lib)
      path <- file.path(lib, pkgs)
      dir.create(file.path(path, "Meta"), recursive = TRUE)
      desc <- c(Package = pkgs, Version = "1.0")
      write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
      saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
    },
    .package = "BiocManager"
  )
  testthat::local_mocked_bindings(
    .check_renv_activation = function() NULL,
    .renv_lockfile_read_pkgs = function() {
      setNames(list(list(Package = pkg, Version = "1.0",
                         Source = "Bioconductor")), pkg)
    },
    .renv_restore_remaining = function(...) TRUE
  )
  testthat::local_mocked_bindings(
    restore = function(...) stop("Simulated restore failure"),
    .package = "renv"
  )

  suppressMessages(renvvv_update(
    github = FALSE, biocmanager_install = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE, args_update = list(library = target)
  ))
  unlink(file.path(target, pkg), recursive = TRUE)
  suppressMessages(renvvv_update(
    github = FALSE, biocmanager_install = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE, args_install = list(library = target)
  ))
  unlink(file.path(target, pkg), recursive = TRUE)
  suppressMessages(renvvv_restore(
    github = FALSE, biocmanager_install = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE, args_restore = list(library = target)
  ))

  expect_length(calls, 3L)
  expect_true(all(vapply(calls, function(call) identical(call[[4L]], target),
                         logical(1))))
  expect_true(file.exists(file.path(target, pkg, "DESCRIPTION")))
  expect_equal(list.files(default, all.files = TRUE, no.. = TRUE), character())
})

test_that("BiocManager library selection preserves precedence and default", {
  skip_if_not_installed("BiocManager")
  libraries <- list()
  testthat::local_mocked_bindings(
    install = function(pkgs, update, ask, lib) {
      libraries[[length(libraries) + 1L]] <<- if (missing(lib)) {
        "default"
      } else {
        lib
      }
    },
    .package = "BiocManager"
  )
  suppressMessages(.renv_install("testpkg", TRUE, TRUE))
  suppressMessages(.renv_install(
    "testpkg", TRUE, TRUE, args_install = list(library = "install"),
    args_update = list(library = "update")
  ))
  expect_equal(libraries, list("default", "update"))
})

test_that("failed cache replacement and fallback preserve installed packages", {
  skip_if_not_installed("renv", "1.2.4")
  cache <- tempfile("renvvv-cache-")
  library <- tempfile("renvvv-library-")
  dir.create(library)
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(c(cache, library), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  make_package <- function(path, package, version, imports = NULL) {
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = package, Version = version)
    if (!is.null(imports)) desc <- c(desc, Imports = imports)
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
  }
  make_package(file.path(library, "cachetop"), "cachetop", "1.0", "cachedep")
  make_package(file.path(library, "cachedep"), "cachedep", "1.0")
  make_package(
    file.path(renv::paths$cache(), "cachetop", "2.0", "hash", "cachetop"),
    "cachetop", "2.0", "cachedep (>= 3.0)"
  )
  make_package(
    file.path(renv::paths$cache(), "cachedep", "2.0", "hash", "cachedep"),
    "cachedep", "2.0"
  )
  testthat::local_mocked_bindings(
    .renv_install_robust_impl = function(...) stop("fallback failed")
  )
  expect_error(suppressMessages(renvvv_install(
    "cachetop", prefer_cache = TRUE, args_install = list(library = library)
  )), "fallback failed")
  expect_equal(as.character(packageVersion("cachetop", lib.loc = library)), "1.0")
  expect_equal(as.character(packageVersion("cachedep", lib.loc = library)), "1.0")
})

test_that("cached dependencies do not break an existing package", {
  skip_if_not_installed("renv", "1.2.4")
  cache <- tempfile("renvvv-cache-")
  library <- tempfile("renvvv-library-")
  dir.create(library)
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(c(cache, library), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  make_package <- function(path, package, version, imports = NULL) {
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = package, Version = version)
    if (!is.null(imports)) desc <- c(desc, Imports = imports)
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
  }
  make_package(
    file.path(library, "existingapp"), "existingapp", "1.0",
    "cachedep (>= 2.0)"
  )
  make_package(file.path(library, "cachedep"), "cachedep", "2.0")
  make_package(
    file.path(renv::paths$cache(), "newapp", "1.0", "hash", "newapp"),
    "newapp", "1.0", "cachedep"
  )
  make_package(
    file.path(renv::paths$cache(), "cachedep", "1.0", "hash", "cachedep"),
    "cachedep", "1.0"
  )
  expect_equal(
    suppressMessages(.renv_install_cached("newapp", library)), character()
  )
  expect_equal(as.character(packageVersion("cachedep", lib.loc = library)), "2.0")
  expect_false(dir.exists(file.path(library, "newapp")))
})

test_that("empty cache uses fallback despite an installed package", {
  skip_if_not_installed("renv", "1.2.4")
  cache <- tempfile("empty-cache-")
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(cache, recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  library <- tempfile("target-")
  dir.create(library)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)
  path <- file.path(library, "installedpkg")
  dir.create(path)
  write.dcf(list(Package = "installedpkg", Version = "1.0"),
            file.path(path, "DESCRIPTION"))
  expect_equal(suppressMessages(.renv_install_cached("installedpkg", library)),
               character())
  expect_true(file.exists(file.path(path, "DESCRIPTION")))
})

test_that("cache preference rejects incompatible options before any changes", {
  expect_error(renvvv_restore(prefer_cache = TRUE, transactional = TRUE),
               "cannot be combined")
  expect_error(renvvv_update(prefer_cache = TRUE, transactional = TRUE),
               "cannot be combined")
  expect_error(renvvv_install("x", prefer_cache = TRUE,
                             args_install = list(rebuild = TRUE)),
               "cannot be combined")
  expect_error(renvvv_install("x", prefer_cache = TRUE,
                             args_install = list(project = tempdir())),
               "cannot be combined")
  expect_error(renvvv_install("x", prefer_cache = TRUE,
                             args_install = list(lock = TRUE)),
               "cannot be combined")
  expect_error(renvvv_restore_and_update(
    prefer_cache = TRUE, args_update = list(rebuild = TRUE)
  ), "cannot be combined")
  expect_error(renvvv_restore(
    prefer_cache = TRUE, args_restore = list(clean = TRUE)
  ), "cannot be combined")
  expect_error(renvvv_restore(
    prefer_cache = TRUE, args_restore = list(transactional = TRUE)
  ), "cannot be combined")
  expect_error(renvvv_update(
    prefer_cache = TRUE, args_update = list(transactional = TRUE)
  ), "cannot be combined")
})

test_that("final validation detects dependency changes across source groups", {
  skip_if_not_installed("renv", "1.2.4")
  cache <- tempfile("renvvv-cache-")
  library <- tempfile("target-")
  dir.create(library)
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(c(cache, library), recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  make_package <- function(package, version, imports = NULL) {
    path <- file.path(library, package)
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = package, Version = version)
    if (!is.null(imports)) desc <- c(desc, Imports = imports)
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
  }
  make_package("githubdep", "2.0")
  path <- file.path(
    renv::paths$cache(), "cachedcran", "1.0", "hash", "cachedcran"
  )
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  desc <- c(Package = "cachedcran", Version = "1.0",
            Imports = "githubdep (>= 2.0)")
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  saveRDS(list(DESCRIPTION = desc), file.path(path, "Meta", "package.rds"))
  fallback <- character()
  testthat::local_mocked_bindings(
    .renv_restore_update_actual = function(pkg, ...) {
      fallback <<- c(fallback, pkg)
      write.dcf(list(Package = "githubdep", Version = "1.0"),
                file.path(library, "githubdep", "DESCRIPTION"))
      saveRDS(
        list(DESCRIPTION = c(Package = "githubdep", Version = "1.0")),
        file.path(library, "githubdep", "Meta", "package.rds")
      )
    }
  )
  expect_error(suppressMessages(.renv_restore_or_update_impl(
    package_list = list(
      regular = "cachedcran", bioc = character(), gh = "owner/githubdep"
    ),
    github = TRUE, non_github = TRUE, restore = FALSE,
    biocmanager_install = FALSE, lockfile_list_pkg = list(),
    args_update = list(library = library), prefer_cache = TRUE
  )), "Incompatible or missing packages.*cachedcran")
  expect_equal(fallback, "owner/githubdep")
  expect_true(file.exists(file.path(library, "cachedcran", "DESCRIPTION")))
})

test_that("final install validation catches a conflicting cache miss", {
  library <- tempfile("target-")
  dir.create(library)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)
  for (pkg in c("cachedtop", "fallbackdep")) {
    dir.create(file.path(library, pkg))
  }
  write.dcf(list(Package = "cachedtop", Version = "1.0",
                 Imports = "fallbackdep (>= 2.0)"),
            file.path(library, "cachedtop", "DESCRIPTION"))
  write.dcf(list(Package = "fallbackdep", Version = "2.0"),
            file.path(library, "fallbackdep", "DESCRIPTION"))
  testthat::local_mocked_bindings(
    .renv_install_cached = function(...) "cachedtop",
    .renv_install_robust_impl = function(...) {
      write.dcf(list(Package = "fallbackdep", Version = "1.0"),
                file.path(library, "fallbackdep", "DESCRIPTION"))
    }
  )
  expect_error(suppressMessages(renvvv_install(
    c("cachedtop", "fallbackdep"), prefer_cache = TRUE,
    args_install = list(library = library)
  )), "Incompatible or missing packages.*cachedtop")
})

test_that("final install validation checks cache-miss packages", {
  library <- tempfile("target-")
  dir.create(library)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(
    .renv_install_cached = function(...) character(),
    .renv_install_robust_impl = function(...) {
      path <- file.path(library, "fallbacktop")
      dir.create(path)
      write.dcf(list(Package = "fallbacktop", Version = "1.0",
                     Imports = "renvvvMissingDependency"),
                file.path(path, "DESCRIPTION"))
    }
  )
  expect_error(suppressMessages(renvvv_install(
    "fallbacktop", prefer_cache = TRUE, args_install = list(library = library)
  )), "Incompatible or missing packages.*fallbacktop")
})

test_that("real renv cache installs over an older target package", {
  if (identical(Sys.getenv("RENVVV_REQUIRE_CACHE_TESTS"), "true")) {
    expect_gte(utils::packageVersion("renv"), numeric_version("1.2.4"))
  } else {
    skip_if_not_installed("renv", "1.2.4")
  }
  root <- tempfile("renvvv-integration-")
  cache <- file.path(root, "cache")
  project <- file.path(root, "project")
  source <- file.path(root, "cacheintegration")
  seed <- file.path(root, "seed")
  target <- file.path(root, "target")
  for (dir in c(project, source, seed, target)) {
    dir.create(dir, recursive = TRUE)
  }
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  old_libpaths <- .libPaths()
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    .libPaths(old_libpaths)
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  dir.create(file.path(source, "R"))
  writeLines("value <- function() 1", file.path(source, "R", "value.R"))
  writeLines("export(value)", file.path(source, "NAMESPACE"))
  desc <- list(
    Package = "cacheintegration", Version = "2.0.0", Title = "Cache Test",
    Description = "A package for testing cache reuse.",
    `Authors@R` = 'person("Test", "Author", email="test@example.org", role=c("aut", "cre"))',
    License = "MIT"
  )
  write.dcf(desc, file.path(source, "DESCRIPTION"))
  repo <- file.path(root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  setwd(repo)
  r <- file.path(
    R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R"
  )
  build <- system2(
    r, c("CMD", "build", shQuote(source)),
    stdout = TRUE, stderr = TRUE
  )
  expect_null(attr(build, "status"))
  tools::write_PACKAGES(repo, type = "source")
  setwd(project)
  repo_url <- paste0(
    "file:///", sub("^/", "", normalizePath(file.path(root, "repo"),
                                              winslash = "/"))
  )
  renv::install(
    "cacheintegration", library = seed, project = project, prompt = FALSE,
    repos = c(CRAN = repo_url), type = "source"
  )
  expect_true(dir.exists(renv::paths$cache("cacheintegration", "2.0.0")))

  desc$Version <- "1.0.0"
  write.dcf(desc, file.path(source, "DESCRIPTION"))
  status <- system2(
    r,
    c("CMD", "INSTALL", "-l", shQuote(target), shQuote(source)),
    stdout = TRUE, stderr = TRUE
  )
  expect_null(attr(status, "status"))
  expect_equal(
    as.character(packageVersion("cacheintegration", lib.loc = target)), "1.0.0"
  )
  expect_equal(suppressMessages(.renv_install_cached(
    "cacheintegration", library = target
  )), "cacheintegration")
  expect_equal(
    as.character(packageVersion("cacheintegration", lib.loc = target)), "2.0.0"
  )
  expect_identical(.libPaths(), old_libpaths)
})
