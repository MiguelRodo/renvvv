test_that("a label-only cache prompts one verified archive retry without cache replacement", {
  sb <- .recovery_sandbox()
  origin <- "https://cloud.r-project.org"
  record <- list(Package = "dcArchive", Version = "1.0.0", Source = "Repository",
                 Repository = "RSPM")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = origin)),
               Packages = list(dcArchive = record))
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("dcArchive/R", recursive = TRUE)
  writeLines(c("Package: dcArchive", "Version: 1.0.0", "Repository: CRAN",
               "Title: Archive Fixture", "Description: Synthetic archive fixture.",
               "Author: Fixture Author", "Maintainer: Fixture Author <f@example.invalid>",
               "License: CC0"), "dcArchive/DESCRIPTION")
  writeLines("export(fixture)", "dcArchive/NAMESPACE")
  writeLines('fixture <- function() "verified"', "dcArchive/R/fixture.R")
  archive <- file.path(sb$root, "dcArchive_1.0.0.tar.gz")
  utils::tar(archive, "dcArchive", compression = "gzip", tar = "internal")
  cache <- file.path(renv::paths$cache(), "dcArchive", "1.0.0", strrep("a", 32), "dcArchive")
  dir.create(cache, recursive = TRUE)
  stale <- file.path(cache, "DESCRIPTION")
  file.copy("dcArchive/DESCRIPTION", stale)
  hash <- tools::md5sum(stale)
  requests <- character()
  native <- .recovery_run
  first <- TRUE
  testthat::local_mocked_bindings(
    .policy_archive_download = function(url, path) {
      requests <<- c(requests, url)
      stopifnot(file.copy(archive, path))
      0L
    },
    .recovery_run = function(...) {
      # Simulate renv leaving a CRAN build without RemoteRepos after a
      # successful install. Run the retry and subsequent warm restore for real.
      if (!first) return(native(...))
      first <<- FALSE
      list(states = c(dcArchive = "missing"), rows = list(), source_failures = character())
    }
  )
  expect_null(.policy_archive_retry(record, "https://example.org", sb$root))
  expect_null(.policy_archive_retry(c(record, list(RemoteUrl = "other")), origin, sb$root))
  restore <- function() .policy_run(lock, sb$library, sb$project, "exact_or_newer", FALSE,
                                     new.env(parent = emptyenv()))
  expect_equal(restore()$states[["dcArchive"]], "exact")
  expect_identical(.recovery_run_fixture(sb$library, "dcArchive"), "verified")
  desc <- read.dcf(file.path(sb$library, "dcArchive", "DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteRepos"]), origin)
  expect_identical(restore()$acquisition[["dcArchive"]], "installed")
  expect_identical(requests, paste0(origin, "/src/contrib/Archive/dcArchive/dcArchive_1.0.0.tar.gz"))
  expect_identical(tools::md5sum(stale), hash)
  record$MD5sum <- strrep("b", 32)
  expect_error(.policy_archive_retry(record, origin, sb$root), "checksum mismatch")
})

test_that("archive retry rejects failed downloads, mismatched checksums and incorrect metadata", {
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  record <- list(Package = "dcArchive", Version = "1.0.0", Source = "Repository",
                 Repository = "CRAN")
  retry <- function(rec = record) .policy_archive_retry(rec, "https://cloud.r-project.org", sb$root)
  download <- .policy_archive_download
  result <- function(path) stop("connection lost")
  testthat::local_mocked_bindings(
    .recovery_cache_entries = function(...) "unlabelled",
    .policy_archive_download = function(url, path) result(path)
  )
  expect_null(retry())
  result <- function(path) 1L
  expect_null(retry())

  dir.create("dcArchive")
  writeLines(c("Package: dcArchive", "Version: 2.0.0", "Repository: CRAN"),
             "dcArchive/DESCRIPTION")
  archive <- file.path(sb$root, "dcArchive_1.0.0.tar.gz")
  utils::tar(archive, "dcArchive", compression = "gzip", tar = "internal")
  result <- function(path) download(.recovery_file_url(archive), path)
  expect_error(retry(c(record, list(SHA256 = strrep("a", 64)))), "SHA256 checksum mismatch")
  expect_null(retry())
})

test_that("archive requests use URL-specific renv headers and redact hook errors", {
  url <- "https://private.invalid/src/contrib/a.tar.gz"
  old <- options(renv.download.override = NULL, renv.download.headers = function(request) {
    expect_identical(request, url)
    list(Authorization = "secret")
  })
  on.exit(options(old), add = TRUE)
  received <- NULL
  testthat::local_mocked_bindings(download.file = function(url, destfile, headers, ...) {
    received <<- headers
    0L
  }, .package = "utils")
  expect_identical(.policy_archive_download(url, tempfile()), 0L)
  expect_identical(received, c(Authorization = "secret"))
  options(renv.download.override = function(...) stop("401 Unauthorized: secret"))
  error <- tryCatch(.policy_archive_download(url, tempfile()), error = identity)
  expect_false(grepl("secret", as.character(error)))
})

test_that("verified direct source builds populate an empty cache for offline restore", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  wd <- setwd(sb$root)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  pkg <- "directSource"
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: directSource", "Version: 1.0", "Title: Test", "Description: Test.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: CC0",
               "Repository: CRAN"), file.path(pkg, "DESCRIPTION"))
  writeLines("export(fixture)", file.path(pkg, "NAMESPACE"))
  index <- file.path("repo", "src", "contrib")
  dir.create(index, recursive = TRUE)
  build <- function(marker, broken = FALSE) {
    writeLines(c(sprintf('fixture <- function() "%s"', marker), if (broken) 'stop("broken rebuild")'),
               file.path(pkg, "R", "f.R"))
    utils::tar(file.path(index, "directSource_1.0.tar.gz"), pkg, compression = "gzip", tar = "internal")
    tools::write_PACKAGES(index, type = "source")
  }
  build("original")
  repo <- c(CRAN = .recovery_file_url("repo"))
  opts <- options(renv.config.repos.override = repo, renv.config.cache.enabled = FALSE,
                  pkgType = "source",
                  renv.cache.linkable = TRUE, renv.config.cache.symlinks = TRUE)
  on.exit(options(opts), add = TRUE)
  install <- function(rebuild = FALSE, library = tempfile(tmpdir = sb$root)) {
    args <- list(project = sb$project, library = library, repos = repo, type = "source", rebuild = rebuild)
    result <- renv3_install(pkg, args_install = args, backend = "native", details = TRUE)
    expect_identical(result$status, "complete")
    .recovery_run_fixture(library, pkg)
  }
  expect_identical(install(), "original")
  expect_equal(nrow(renv3_cache_list(pkg)), 0L)
  options(renv.config.cache.enabled = TRUE)
  retained <- tempfile(tmpdir = sb$root)
  expect_identical(install(library = retained), "original")
  cached <- renv3_cache_list(pkg)
  expect_identical(cached$version, "1.0")

  build("broken", broken = TRUE)
  args <- list(project = sb$project, library = retained, repos = repo, type = "source", rebuild = TRUE)
  failed <- renv3_install("directSource@1.0", args_install = args, backend = "native", details = TRUE)
  expect_identical(failed$status, "failed")
  expect_identical(failed$packages[[1L]]$outcome, "failed_retained")
  expect_identical(.recovery_run_fixture(retained, pkg), "original")
  expect_identical(renv3_cache_list(pkg), cached)

  # Rebuilding changed source with the same version cannot use or replace
  # the first build. Its marker must survive both requests.
  build("changed")
  expect_identical(install(TRUE), "changed")
  expect_identical(renv3_cache_list(pkg), cached)

  # Simulate another writer publishing the original build after planning
  # but before renv installs the forced rebuild.
  version <- dirname(dirname(cached$path))
  waiting <- paste0(version, "-waiting")
  plan <- .source_requests
  install_during_publication <- function(...) {
    expect_true(file.rename(version, waiting))
    published <- FALSE
    testthat::local_mocked_bindings(.source_requests = function(...) {
      records <- plan(...)
      if (!published) {
        stopifnot(file.rename(waiting, version))
        published <<- TRUE
      }
      records
    })
    result <- install(...)
    expect_true(published)
    result
  }
  rebuilds <- list(TRUE, c("other", pkg), "*", c("other", NA_character_))
  for (rebuild in rebuilds) {
    expect_identical(install_during_publication(rebuild), "changed")
    expect_identical(.recovery_run_fixture(dirname(cached$path), pkg), "original")
  }
  # Different repositories can publish identical DESCRIPTIONs with different
  # code. A concurrent cache publication must leave both builds usable.
  original <- repo
  expect_true(file.rename("repo", "other"))
  repo <- c(CRAN = .recovery_file_url("other"))
  options(renv.config.repos.override = repo)
  library <- renv::paths$library(project = sb$project)
  expect_identical(install_during_publication(FALSE, library), "changed")
  expect_true(getOption("renv.cache.linkable"))
  origin <- function(path) unname(read.dcf(file.path(path, "DESCRIPTION"))[1L, "RemoteRepos"])
  expect_identical(origin(file.path(library, pkg)), unname(repo))
  expect_identical(origin(cached$path), unname(original))
  expect_identical(.recovery_run_fixture(dirname(cached$path), pkg), "original")

  # With type omitted, pkgType = "source" still uses the source planner on Windows and macOS.
  expect_identical(.source_requests, plan)
  for (rebuild in rebuilds) {
    target <- tempfile(tmpdir = sb$root)
    args <- list(project = sb$project, library = target, repos = repo, rebuild = rebuild)
    result <- renv3_install(pkg, args_install = args, backend = "native",
                            prefer_binaries = FALSE, details = TRUE)
    expect_identical(result$status, "complete")
    expect_true(getOption("renv.config.cache.enabled"))
    expect_identical(.recovery_run_fixture(target, pkg), "changed")
    expect_identical(.recovery_run_fixture(dirname(cached$path), pkg), "original")
  }

  expect_true(file.rename("other", "offline"))
  repo <- original
  options(renv.config.repos.override = repo)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(repo)),
               Packages = list(directSource = list(Package = pkg, Version = "1.0", Hash = cached$hash,
                                                    Source = "Repository", Repository = "CRAN")))
  warm <- renv3_restore_exact(sb$project, sb$library, lockfile = lock, prefer_binaries = FALSE)
  expect_identical(warm$status, "complete")
  expect_identical(warm$packages[[1L]]$acquisition, "cache")
  expect_identical(.recovery_run_fixture(sb$library, pkg), "original")
})
