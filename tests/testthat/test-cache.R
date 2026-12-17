testthat::skip_if_not_installed("testthat", "3.1.7")

# A minimal installed package that also loads (an empty NAMESPACE).
.write_cache_metadata <- function(path, desc) {
  file.create(file.path(path, "NAMESPACE"))
  desc <- c(desc, Built = as.character(getRversion()))
  saveRDS(
    list(DESCRIPTION = desc, Built = list(R = getRversion())),
    file.path(path, "Meta", "package.rds")
  )
}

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
    .write_cache_metadata(path, desc)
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
  .write_cache_metadata(installed_path, installed_desc)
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
  .write_cache_metadata(cached_path, desc)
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

test_that("cache substitutions report lockfile version and source changes", {
  library <- tempfile("renvvv-library-")
  package_path <- file.path(library, "cachetest")
  dir.create(file.path(package_path, "Meta"), recursive = TRUE)
  on.exit(unlink(library, recursive = TRUE), add = TRUE)

  installed <- c(
    Package = "cachetest",
    Version = "2.0.0",
    RemoteType = "github",
    RemoteUsername = "newowner",
    RemoteRepo = "cachetest"
  )
  write.dcf(as.list(installed), file.path(package_path, "DESCRIPTION"))
  .write_cache_metadata(package_path, installed)

  lockfile_packages <- list(cachetest = list(
    Version = "1.0.0",
    Source = "GitHub",
    RemoteUsername = "oldowner",
    RemoteRepo = "cachetest"
  ))
  output <- paste(capture.output(
    .cache_substitution_summary("cachetest", lockfile_packages, library),
    type = "message"
  ), collapse = "\n")

  expect_true(grepl("cachetest: version 1.0.0 -> 2.0.0", output, fixed = TRUE))
  expect_true(grepl(
    "source github oldowner/cachetest -> github newowner/cachetest",
    output,
    fixed = TRUE
  ))
  expect_true(grepl("was not changed", output, fixed = TRUE))
})

test_that("independent real cache hits survive an invalid batch offline", {
  skip_if_not_installed("renv", "1.2.4")
  root <- tempfile("renvvv-independent-")
  project <- file.path(root, "project")
  seed <- file.path(root, "seed")
  target <- file.path(root, "target")
  contrib <- file.path(root, "repo", "src", "contrib")
  for (dir in c(project, seed, target, contrib)) {
    dir.create(dir, recursive = TRUE)
  }
  old_wd <- getwd()
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  old_override <- Sys.getenv("RENV_CONFIG_REPOS_OVERRIDE", unset = NA_character_)
  old_r_libs <- Sys.getenv("R_LIBS", unset = NA_character_)
  old_lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)
  old_repos <- getOption("repos")
  old_libpaths <- .libPaths()
  on.exit({
    setwd(old_wd)
    .libPaths(old_libpaths)
    options(repos = old_repos)
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    if (is.na(old_override)) Sys.unsetenv("RENV_CONFIG_REPOS_OVERRIDE") else
      Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = old_override)
    if (is.na(old_r_libs)) Sys.unsetenv("R_LIBS") else
      Sys.setenv(R_LIBS = old_r_libs)
    if (is.na(old_lockfile)) Sys.unsetenv("RENV_PATHS_LOCKFILE") else
      Sys.setenv(RENV_PATHS_LOCKFILE = old_lockfile)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = file.path(root, "cache"))
  Sys.unsetenv("RENV_CONFIG_REPOS_OVERRIDE")
  r <- file.path(
    R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R"
  )
  setwd(contrib)
  for (pkg in c("cacheaadd", "cachegooda", "cachegoodb", "cachezzfail",
                "cachebad", "cachemissingdep")) {
    source <- file.path(root, pkg)
    dir.create(file.path(source, "R"), recursive = TRUE)
    writeLines("value <- function() 1", file.path(source, "R", "value.R"))
    writeLines("export(value)", file.path(source, "NAMESPACE"))
    desc <- list(
      Package = pkg, Version = "1.0.0", Title = "Cache Test",
      Description = "A package for testing cache reuse.",
      `Authors@R` = 'person("Test", "Author", email="test@example.org", role=c("aut", "cre"))',
      License = "MIT"
    )
    if (pkg == "cachebad") desc$Imports <- "cachemissingdep (>= 2.0.0)"
    if (pkg == "cachegoodb") desc$Imports <- "cachegooda (>= 1.0.0)"
    if (pkg == "cachemissingdep") desc$Version <- "2.0.0"
    write.dcf(desc, file.path(source, "DESCRIPTION"))
    output <- system2(
      r, c("CMD", "build", shQuote(source)), stdout = TRUE, stderr = TRUE
    )
    expect_null(attr(output, "status"))
  }
  tools::write_PACKAGES(contrib, type = "source")
  repo <- paste0(
    "file:///", sub("^/", "", normalizePath(file.path(root, "repo"),
                                              winslash = "/"))
  )
  setwd(project)
  renv::install(
    c("cacheaadd", "cachegooda", "cachebad", "cachegoodb", "cachezzfail"),
    library = seed,
    project = project, repos = c(CRAN = repo), type = "source", prompt = FALSE
  )
  explicit_project <- file.path(root, "explicit-project")
  dir.create(explicit_project)
  explicit_library <- renv::paths$library(project = explicit_project)
  installed <- suppressMessages(renvvv_install(
    "cachegooda", args_install = list(project = explicit_project,
                                      repos = c(CRAN = repo), type = "source"),
    details = TRUE, prefer_binaries = FALSE
  ))
  expect_identical(installed$status, "complete")
  expect_identical(installed$packages[[1L]]$library,
                   normalizePath(explicit_library, winslash = "/"))
  expect_equal(as.character(packageVersion("cachegooda", lib.loc = explicit_library)),
               "1.0.0")
  unlink(renv::paths$cache("cachemissingdep"), recursive = TRUE)
  Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = paste0(repo, "/absent"))
  options(repos = c(CRAN = paste0(repo, "/absent")))
  expect_error(suppressMessages(renvvv_install(
    c("cachegooda@99.0.0", "cachebad@99.0.0", "cachegoodb@99.0.0"),
    prefer_cache = TRUE, prefer_binaries = FALSE,
    args_install = list(library = target)
  )), "Incompatible or missing packages.*cachebad")
  expect_equal(as.character(packageVersion("cachegooda", lib.loc = target)),
               "1.0.0")
  expect_equal(as.character(packageVersion("cachegoodb", lib.loc = target)),
               "1.0.0")
  expect_false(dir.exists(file.path(target, "cachebad")))

  result <- suppressMessages(renvvv_install(
    c("cachegooda@1.0.0", "cachegoodb@99.0.0", "cachebad@99.0.0"),
    prefer_cache = TRUE, prefer_binaries = FALSE, details = TRUE,
    args_install = list(library = target)
  ))
  expect_identical(result$status, "partial")
  expect_identical(vapply(result$packages, `[[`, "", "outcome"),
                   c("cache_hit_exact", "cache_hit_alternative", "missing"))
  expect_identical(result$packages[[3L]]$cache, "not_reused")
  expect_setequal(result$effective_backends, c("renv-cache", "renv"))
  fixture <- "cachegoodb"
  ns <- loadNamespace(fixture, lib.loc = target)
  expect_equal(get("value", envir = ns)(), 1)
  unloadNamespace(fixture)
  if (isNamespaceLoaded("cachegooda")) unloadNamespace("cachegooda")

  lockfile <- file.path(project, "renv.lock")
  Sys.setenv(RENV_PATHS_LOCKFILE = lockfile)
  renv::lockfile_write(list(Packages = list(cacheaadd = list(
    Package = "cacheaadd", Version = "99.0.0",
    RemoteType = "standard", RemoteSha = "99.0.0",
    Source = "Repository", Repository = "CRAN"
  ))), file = lockfile)
  original_lockfile <- tools::md5sum(lockfile)
  output <- capture.output(
    testthat::with_mocked_bindings(
      recovered <- renvvv_restore(
        prefer_cache = TRUE, prefer_binaries = FALSE, details = TRUE,
        args_restore = list(library = target)
      ),
      .check_renv_activation = function() NULL
    ),
    type = "message"
  )
  expect_identical(recovered$status, "complete")
  expect_match(paste(output, collapse = "\n"),
               "cacheaadd: version 99.0.0 -> 1.0.0", fixed = TRUE)
  expect_identical(tools::md5sum(lockfile), original_lockfile)
  expect_equal(as.character(packageVersion("cacheaadd", lib.loc = target)),
               "1.0.0")
  expect_identical(.libPaths(), old_libpaths)

  rollback_target <- file.path(root, "rollback")
  recovery_target <- file.path(root, "recovery")
  dir.create(rollback_target)
  dir.create(recovery_target)
  Sys.setenv(R_LIBS = rollback_target)
  for (pkg in c("cachegooda", "cachegoodb")) {
    source <- file.path(root, pkg)
    desc <- read.dcf(file.path(source, "DESCRIPTION"))[1, ]
    desc["Version"] <- "0.5.0"
    if (pkg == "cachegoodb") desc["Imports"] <- "cachegooda (>= 0.5.0)"
    write.dcf(as.list(desc), file.path(source, "DESCRIPTION"))
    output <- system2(
      r, c("CMD", "INSTALL", "-l", shQuote(rollback_target), shQuote(source)),
      stdout = TRUE, stderr = TRUE
    )
    expect_null(attr(output, "status"))
  }
  expect_true(all(file.copy(
    list.files(rollback_target, full.names = TRUE),
    recovery_target, recursive = TRUE
  )))
  cache_files <- unlist(lapply(
    c("cacheaadd", "cachegooda", "cachegoodb", "cachezzfail"), function(pkg) {
      list.files(renv::paths$cache(pkg), recursive = TRUE, all.files = TRUE,
                 full.names = TRUE)
    }
  ))
  original_cache <- tools::md5sum(cache_files)
  expect_gt(length(original_cache), 0L)
  expect_false(anyNA(original_cache))
  original_rename <- .renv_cache_rename
  original_use <- renv::use
  testthat::local_mocked_bindings(
    use = function(...) {
      result <- original_use(...)
      result[order(names(result))]
    },
    .package = "renv"
  )
  moves <- 0L
  stage_links <- logical()
  fail_restore <- FALSE
  same_path <- function(path1, path2) {
    path1 <- normalizePath(path1, winslash = "/", mustWork = FALSE)
    path2 <- normalizePath(path2, winslash = "/", mustWork = FALSE)
    if (.Platform$OS.type == "windows") {
      path1 <- tolower(path1)
      path2 <- tolower(path2)
    }
    identical(path1, path2)
  }
  check_links <- TRUE
  if (.Platform$OS.type == "windows") {
    junction <- file.path(root, "junction-probe")
    check_links <- isTRUE(suppressWarnings(Sys.junction(seed, junction)))
    if (check_links) {
      expect_true(unname(fs::is_link(junction)))
      unlink(junction, recursive = TRUE)
    }
  }
  testthat::local_mocked_bindings(
    .renv_cache_rename = function(from, to) {
      if (fail_restore && basename(dirname(from)) == ".backup") {
        if (basename(from) == "cachegoodb") stop("Injected rollback error")
        return(FALSE)
      }
      if (same_path(dirname(to), rollback_target) &&
          startsWith(basename(dirname(from)), ".renvvv-stage-")) {
        moves <<- moves + 1L
        stage_links <<- c(stage_links, fs::is_link(from))
        if (moves == 4L) return(FALSE)
      }
      original_rename(from, to)
    }
  )
  expect_error(suppressMessages(.renv_install_cached(
    c("cacheaadd", "cachegooda", "cachegoodb", "cachezzfail"), rollback_target
  )), "Unable to install staged cache package")
  expect_equal(moves, 4L)
  expect_false(dir.exists(file.path(rollback_target, "cacheaadd")))
  expect_equal(as.character(packageVersion("cachegooda",
                                           lib.loc = rollback_target)), "0.5.0")
  expect_equal(as.character(packageVersion("cachegoodb",
                                           lib.loc = rollback_target)), "0.5.0")
  expect_identical(tools::md5sum(cache_files), original_cache)
  if (check_links) expect_true(all(stage_links))

  moves <- 0L
  stage_links <- logical()
  rollback_target <- recovery_target
  fail_restore <- TRUE
  error <- tryCatch(suppressMessages(.renv_install_cached(
    c("cacheaadd", "cachegooda", "cachegoodb", "cachezzfail"), rollback_target
  )), error = identity)
  expect_equal(moves, 4L)
  if (check_links) expect_true(all(stage_links))
  expect_s3_class(error, "error")
  if (inherits(error, "error")) {
    expect_match(conditionMessage(error),
                 "Cache rollback failed; recovery paths:.*\\.backup")
  }
  stage <- list.files(rollback_target, pattern = "^\\.renvvv-stage-",
                      full.names = TRUE, all.files = TRUE)
  expect_length(stage, 1L)
  expect_true(file.exists(file.path(stage, ".backup", "cachegooda",
                                    "DESCRIPTION")))
  expect_true(file.exists(file.path(stage, ".backup", "cachegoodb",
                                    "DESCRIPTION")))
  expect_identical(tools::md5sum(cache_files), original_cache)
})

test_that("native cache restore refuses unrelated entries before moving packages", {
  skip_if_not_installed("renv", "1.2.4")
  box <- .recovery_sandbox()
  repo <- c(CRAN = .empty_repo())
  old <- options(repos = repo, renv.config.repos.override = repo)
  on.exit(options(old), add = TRUE)
  lockfile <- file.path(box$project, "renv.lock")
  renv::lockfile_write(list(Packages = list(cacheFirst = list(
    Package = "cacheFirst", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), file = lockfile)
  original <- tools::md5sum(lockfile)
  for (pkg in c("cacheFirst", "cliFixture")) {
    path <- renv::paths$cache(pkg, "2.0.0", "testhash", pkg)
    dir.create(file.path(path, "Meta"), recursive = TRUE)
    desc <- c(Package = pkg, Version = "2.0.0")
    if (pkg == "cacheFirst") desc <- c(desc, Imports = "cliFixture")
    write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
    .write_cache_metadata(path, desc)
  }
  marker <- file.path(box$library, "cliFixture", "keep")
  dir.create(dirname(marker))
  writeLines("original", marker)
  testthat::local_mocked_bindings(
    .renv_cache_rename = function(...) stop("Unexpected move"),
    .renv_restore_update_actual = function(...) stop("Unexpected fallback")
  )
  expect_error(suppressMessages(renv3_restore(
    backend = "native", prefer_cache = TRUE, prefer_binaries = FALSE,
    args_restore = list(project = box$project, library = box$library)
  )), "Refusing to replace an unrecognized library entry: .*cliFixture")
  expect_identical(readLines(marker), "original")
  expect_identical(tools::md5sum(lockfile), original)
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
  library <- tempfile("renvvv-library-")
  dir.create(library)
  on.exit(unlink(library, recursive = TRUE))
  calls <- list()
  cache_prompt <- NULL
  testthat::local_mocked_bindings(
    .renv_install_cached = function(packages, library, prompt, ...) {
      cache_prompt <<- prompt
      "cachedpkg"
    },
    .renv_install_robust_impl = function(packages, prompt, args_install, ...) {
      calls <<- list(packages, prompt, args_install)
    },
    .check_cache_final = function(...) NULL
  )
  suppressMessages(renvvv_install(
    c("cachedpkg", "missingpkg"),
    prefer_cache = TRUE,
    prefer_binaries = FALSE,
    prompt = TRUE,
    args_install = list(library = library)
  ))
  expect_equal(calls, list(
    "missingpkg", TRUE, list(library = library)
  ))
  expect_true(cache_prompt)
})

test_that("explicit target misses are retried despite ambient installations", {
  root <- tempfile("renvvv-target-")
  default <- file.path(root, "default")
  target <- file.path(root, "target")
  dir.create(file.path(default, "targetprobe", "Meta"), recursive = TRUE)
  dir.create(target, recursive = TRUE)
  path <- file.path(default, "targetprobe")
  desc <- c(Package = "targetprobe", Version = "1.0")
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  .write_cache_metadata(path, desc)
  old_libpaths <- .libPaths()
  old_cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit({
    .libPaths(old_libpaths)
    if (is.na(old_cache)) Sys.unsetenv("RENV_PATHS_CACHE") else
      Sys.setenv(RENV_PATHS_CACHE = old_cache)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  .libPaths(c(default, old_libpaths))
  Sys.setenv(RENV_PATHS_CACHE = file.path(root, "empty"))
  calls <- character()
  testthat::local_mocked_bindings(
    install = function(packages, ...) {
      calls <<- c(calls, packages)
      stop("offline")
    },
    .package = "renv"
  )
  expect_error(suppressMessages(renvvv_install(
    "targetprobe@99.0", prefer_cache = TRUE, prefer_binaries = FALSE,
    args_install = list(library = target)
  )), "Incompatible or missing packages.*targetprobe")
  expect_equal(calls, rep("targetprobe@99.0", 2))
  expect_true(file.exists(file.path(path, "DESCRIPTION")))
  expect_false(dir.exists(file.path(target, "targetprobe")))
  expect_equal(.get_missing_pkgs("targetprobe", library = target), "targetprobe")
  avail <- matrix("1.0", nrow = 1L,
                  dimnames = list("targetprobe", "Version"))
  expect_equal(.filter_outdated_cran_pkgs("targetprobe", avail, target),
               "targetprobe")
  expect_equal(.get_missing_pkgs("targetprobe"), character())
})

test_that("restore and update retries inspect the explicit target", {
  root <- tempfile("renvvv-target-retries-")
  default <- file.path(root, "default")
  target <- file.path(root, "target")
  path <- file.path(default, "targetprobe")
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  dir.create(target, recursive = TRUE)
  desc <- c(Package = "targetprobe", Version = "1.0")
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  .write_cache_metadata(path, desc)
  old_libpaths <- .libPaths()
  on.exit({
    .libPaths(old_libpaths)
    unlink(root, recursive = TRUE)
  }, add = TRUE)
  .libPaths(c(default, old_libpaths))
  restores <- character()
  installs <- character()
  testthat::local_mocked_bindings(
    restore = function(packages, ...) {
      restores <<- c(restores, packages)
      stop("offline")
    },
    .package = "renv"
  )
  testthat::local_mocked_bindings(
    .renv_install = function(pkg, ...) installs <<- c(installs, pkg)
  )
  expect_true(suppressMessages(.renv_restore_remaining(
    "targetprobe", lockfile_packages = list(),
    args_restore = list(library = target)
  )))
  suppressMessages(.renv_install_remaining(
    "targetprobe", biocmanager_install = FALSE, is_bioc = FALSE,
    args_update = list(library = target)
  ))
  expect_equal(unname(restores), "targetprobe")
  expect_equal(installs, c("targetprobe", "targetprobe"))
  expect_error(.check_cache_final("targetprobe", target),
               "Incompatible or missing packages.*targetprobe")
})

test_that("default installation does not consult the cache", {
  paths <- .libPaths()
  .libPaths(c(.recovery_sandbox()$library, paths))
  on.exit(.libPaths(paths), add = TRUE, after = FALSE)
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
      .renv_install_cached = function(packages, library, prompt, ...) {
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
    expect_equal(as.character(cached), c("cachedpkg", "missingpkg"))
    expect_identical(attr(cached, "init_constraints")$retained,
                     if (restore) c("skippedpkg", "renv"))
    expect_equal(remaining, "missingpkg")
  }
})

test_that("cache preference leaves direct and transitive Git pins to locked restore", {
  records <- list(client = list(Package = "client", Source = "Repository"),
                  pinned = list(Package = "pinned", Source = "GitHub", RemoteSha = strrep("a", 40)))
  restored <- NULL
  testthat::local_mocked_bindings(
    .cache_locked_hits = function(records) character(),
    .renv_install_cached = function(packages, ...) {
      expect_identical(as.character(packages), "client")
      expect_identical(attr(packages, "init_constraints")$retained, c("pinned", "renv"))
      "client"
    },
    .renv_restore_update_actual = function(pkg, ...) restored <<- pkg
  )
  .renv_restore_or_update_actual_wrapper(
    pkg = c("client", "owner/pinned"), act = TRUE, restore = TRUE, source = "CRAN",
    biocmanager_install = FALSE, prefer_cache = TRUE, lockfile_packages = records
  )
  expect_identical(restored, "owner/pinned")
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
    .renv_install_cached = function(packages, library, prompt, ...) {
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

test_that("project cache opt-out skips exact and substitute lookups in restore and init", {
  sb <- .recovery_sandbox()
  old <- options(renv.config.cache.enabled = TRUE, renv.settings.use.cache = NULL)
  on.exit(options(old), add = TRUE)
  renv::settings$use.cache(FALSE, project = sb$project)
  lock <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(list(Packages = list(cacheFirst = list(
    Package = "cacheFirst", Version = "1.0.0", Source = "Repository", Repository = "CRAN"
  ))), file = lock)
  original <- tools::md5sum(lock)
  restored <- installed <- NULL
  testthat::local_mocked_bindings(
    .cache_locked_hits = function(...) stop("Unexpected lock lookup"),
    .renv_install_cached = function(...) stop("Unexpected substitute lookup"),
    .renv_restore_update_actual = function(pkg, ..., args_restore, args_install) {
      restored <<- list(pkg, args_restore$library, args_install$library)
    },
    .renv_install_robust_impl = function(packages, ..., args_install) {
      installed <<- list(packages, args_install$project, args_install$library)
    }
  )
  suppressMessages(renv3_restore(
    prefer_cache = TRUE, prefer_binaries = FALSE,
    args_restore = list(project = sb$project, library = sb$library)
  ))
  expect_identical(restored, list("cacheFirst", sb$library, sb$library))
  expect_identical(tools::md5sum(lock), original)

  unlink(lock)
  dir.create(file.path(sb$project, "renv"), showWarnings = FALSE)
  file.create(file.path(sb$project, "renv", "activate.R"))
  suppressMessages(renv3_init(sb$project, "cacheFirst", snapshot = FALSE,
                               backend = "native", prefer_binaries = FALSE))
  expect_identical(installed, list("cacheFirst", sb$project, renv::paths$library(project = sb$project)))
  expect_false(file.exists(lock))
})

test_that("global cache opt-out reaches install, update and isolated workers", {
  skip_if_not_installed("callr")
  sb <- .recovery_sandbox()
  old <- options(renv.config.cache.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  expect_identical(.provision_r(function() Sys.getenv("RENV_CONFIG_CACHE_ENABLED")), "FALSE")
  targets <- character()
  testthat::local_mocked_bindings(
    .check_renv_activation = function() NULL,
    .renv_lockfile_read_pkgs = function() list(cacheFirst = list(Source = "Repository")),
    .renv_install_cached = function(...) stop("Unexpected cache lookup"),
    .renv_install_robust_impl = function(..., args_install) {
      targets <<- c(targets, args_install$library)
    },
    .renv_restore_update_actual = function(..., args_update) {
      targets <<- c(targets, args_update$library)
    }
  )
  target <- list(library = sb$library)
  suppressMessages(renv3_install("cacheFirst", args_install = target, backend = NULL,
                                  prefer_cache = TRUE, prefer_binaries = FALSE))
  suppressMessages(renv3_update(args_update = target, backend = NULL,
                                 prefer_cache = TRUE, prefer_binaries = FALSE))
  expect_identical(targets, rep(sb$library, 2L))
})

test_that("public restore and update forward cache preference", {
  paths <- .libPaths()
  .libPaths(c(.recovery_sandbox()$library, paths))
  on.exit(.libPaths(paths), add = TRUE, after = FALSE)
  preferences <- logical()
  testthat::local_mocked_bindings(
    .check_renv_activation = function() NULL,
    .renv_lockfile_read_pkgs = function() list(),
    .renv_lockfile_pkg_get = function(...) list(),
    .renv_restore_or_update_impl = function(..., prefer_cache) {
      preferences <<- c(preferences, prefer_cache)
    }
  )
  suppressMessages(renvvv_restore_and_update(backend = NULL,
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
  suppressMessages(renvvv_restore(backend = NULL,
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
      .write_cache_metadata(path, desc)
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

  suppressMessages(renvvv_update(backend = NULL,
    biocmanager_install = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE, args_update = list(library = target)
  ))
  unlink(file.path(target, pkg), recursive = TRUE)
  suppressMessages(renvvv_update(backend = NULL,
    biocmanager_install = TRUE, prefer_cache = TRUE,
    prefer_binaries = FALSE, args_install = list(library = target)
  ))
  unlink(file.path(target, pkg), recursive = TRUE)
  suppressMessages(renvvv_restore(backend = NULL,
    biocmanager_install = TRUE, prefer_cache = TRUE,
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
  sb <- .recovery_sandbox()
  target <- file.path(sb$root, "update")
  other <- file.path(sb$root, "install")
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
    "testpkg", TRUE, TRUE, args_install = list(library = other),
    args_update = list(library = target)
  ))
  expect_equal(libraries, list("default", target))
  expect_true(dir.exists(target))
  expect_false(dir.exists(other))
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
    .write_cache_metadata(path, desc)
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
    .write_cache_metadata(path, desc)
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
  paths <- .libPaths()
  .libPaths(c(.recovery_sandbox()$library, paths))
  on.exit(.libPaths(paths), add = TRUE, after = FALSE)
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
    .write_cache_metadata(path, desc)
  }
  make_package("githubdep", "2.0")
  path <- file.path(
    renv::paths$cache(), "cachedcran", "1.0", "hash", "cachedcran"
  )
  dir.create(file.path(path, "Meta"), recursive = TRUE)
  desc <- c(Package = "cachedcran", Version = "1.0",
            Imports = "githubdep (>= 2.0)")
  write.dcf(as.list(desc), file.path(path, "DESCRIPTION"))
  .write_cache_metadata(path, desc)
  fallback <- character()
  testthat::local_mocked_bindings(
    .renv_restore_update_actual = function(pkg, ...) {
      fallback <<- c(fallback, pkg)
      write.dcf(list(Package = "githubdep", Version = "1.0"),
                file.path(library, "githubdep", "DESCRIPTION"))
      .write_cache_metadata(
        file.path(library, "githubdep"), c(Package = "githubdep", Version = "1.0")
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

test_that("explicit init follows only required dependencies of selected roots", {
  sb <- .recovery_sandbox()
  write <- function(pkg, fields) {
    path <- file.path(sb$library, pkg)
    dir.create(path)
    writeLines(fields, file.path(path, "DESCRIPTION"))
  }
  write("good", c("Package: good", "Imports: needed"))
  write("unrelated", "not a DCF line")
  scope <- list(packages = "good", exclude = "needed")
  expect_identical(.init_missing_deps(sb$library, scope), "needed")
  write("needed", c("Package: needed", "Imports: deeper"))
  expect_identical(.init_missing_deps(sb$library, scope), "deeper")
})
