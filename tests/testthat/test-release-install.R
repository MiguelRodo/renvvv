test_that("manual install and image prewarm use only the selected exact binary", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fixture <- .release_fixture(file.path(sb$root, "fixture"))
  requests <- character()
  local_mocked_bindings(.release_download = function(url, dest) {
    requests <<- c(requests, url)
    file.copy(fixture$archive, dest)
  })
  path <- file.path(sb$project, "renv.lock")
  rec <- list(Package = "catalogueDemo", Version = "1.0.0", Source = "Repository",
              Repository = "CRAN", Requirements = "R")
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = "https://cloud.r-project.org")),
               Packages = list(catalogueDemo = rec))
  renv::lockfile_write(lock, path)
  original <- readBin(path, "raw", file.size(path))
  old <- setwd(sb$project)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  manual <- file.path(sb$root, "manual")
  dir.create(manual)
  expect_error(renvvv_install_github_release_binary("catalogueDemo", catalogue = fixture$catalogue), "exact")
  asset <- renvvv_install_github_release_binary("catalogueDemo@1.0.0", catalogue = fixture$catalogue, library = manual)
  expect_identical(asset$url, fixture$asset$url)
  expect_identical(unname(read.dcf(file.path(manual, "catalogueDemo", "DESCRIPTION"))[1L, "Version"]), "1.0.0")
  cache <- file.path(sb$root, "baked")
  warm <- renvvv_prewarm_github_release_binaries(c(path, path), fixture$catalogue, cache)
  expect_identical(warm$results[[1L]]$status, "complete")
  expect_identical(warm$results[[1L]]$packages[[1L]]$acquisition, "binary")
  expect_identical(requests, rep(asset$url, 2L))
  expect_identical(Sys.getenv("RENV_PATHS_CACHE"), sb$cache)
  Sys.setenv(RENV_PATHS_CACHE = cache)
  opts <- options(renvvv.providers = function() stop("unexpected network request"))
  on.exit(options(opts), add = TRUE)
  restored <- renvvv_restore(args_restore = list(lockfile = path, project = sb$project,
                                                  library = sb$library),
                             binary_policy = "exact", details = TRUE)
  expect_identical(restored$packages[[1L]]$acquisition, "cache")
  expect_identical(readBin(path, "raw", file.size(path)), original)
})

test_that("repo discovery lists only compatible assets and latest is explicit", {
  sb <- .recovery_sandbox()
  f <- .release_fixture(sb$root)
  original <- f$asset
  revision <- function(version) {
    x <- original
    x$version <- x$revision <- version
    x$url <- gsub("1.0.0", version, x$url, fixed = TRUE)
    x
  }
  wrong <- revision("10.0")
  wrong$distro <- "elsewhere"
  first <- revision("0.9")
  latest <- original
  latest$url <- sub("-1.0.0/", "-1.0.0-r2/", latest$url, fixed = TRUE)
  assets <- list(first, wrong, latest)
  requests <- character()
  local_mocked_bindings(.release_download = function(url, dest) {
    requests <<- c(requests, url)
    if (url == "https://raw.githubusercontent.com/community/builds/HEAD/releases.json") {
      jsonlite::write_json(list(schema = 1L, assets = assets), dest, auto_unbox = TRUE, null = "null")
    } else {
      stopifnot(url == latest$url, file.copy(f$archive, dest))
    }
  })
  list_assets <- function(...) renvvv_github_release_binaries("catalogueDemo", "community/builds", ...)
  expect_identical(list_assets()$version, c("1.0.0", "0.9"))
  expect_identical(list_assets(compatible_only = FALSE)$reason, c("distro", "", ""))
  expect_false(any(grepl("tar.gz", requests)))
  install <- function(ref) renvvv_install_github_release_binary(ref, repo = "community/builds",
                                                              library = sb$library)
  expect_error(install("catalogueDemo@10.0"), "distro")
  expect_error(install("catalogueDemo@2.0"), "available approved versions")
  expect_error(install("catalogueDemo"), "exact")
  expect_identical(install("catalogueDemo@latest")$url, latest$url)
  expect_identical(install("catalogueDemo@1.0.0")$version, "1.0.0")
  assets <- c(assets, list(latest))
  expect_error(install("catalogueDemo@latest"), "Ambiguous")
  assets[[1]]$url <- sub("community/builds", "untrusted/other", first$url)
  expect_error(list_assets(), "outside")
  expect_error(list_assets(catalogue = f$catalogue), "not both")
})

test_that("image warming tries exact first and can disable the newer-binary pass", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  f <- .release_fixture(sb$root)
  repo <- file.path(sb$root, "repo")
  contrib <- file.path(repo, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  file.copy(f$archive, file.path(contrib, "catalogueDemo_1.0.0.tar.gz"))
  tools::write_PACKAGES(contrib, type = "source", fields = "Built")
  rec <- list(Package = "catalogueDemo", Version = "0.9.0", Source = "Repository",
              Repository = "CRAN", Requirements = "R")
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(repo))),
               Packages = list(catalogueDemo = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  previous <- Sys.getenv("RENVVV_PREWARM_RELAXED", unset = NA_character_)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENVVV_PREWARM_RELAXED") else
    Sys.setenv(RENVVV_PREWARM_RELAXED = previous), add = TRUE)
  Sys.setenv(RENVVV_PREWARM_RELAXED = "false")
  strict <- suppressWarnings(renvvv_prewarm_github_release_binaries(path, cache = sb$cache))
  expect_identical(strict$results, strict$exact)
  expect_identical(strict$results[[1L]]$packages[[1L]]$state, "missing")
  Sys.unsetenv("RENVVV_PREWARM_RELAXED")
  warm <- suppressWarnings(renvvv_prewarm_github_release_binaries(path, cache = sb$cache))
  expect_identical(warm$exact[[1L]]$packages[[1L]]$state, "missing")
  expect_identical(warm$results[[1L]]$packages[[1L]]$state, "substituted@1.0.0")
  expect_identical(warm$results[[1L]]$packages[[1L]]$acquisition, "binary")
  expect_identical(tools::md5sum(path), before)
})
