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

test_that("explicit snapshots restore the versioned release URL into an empty cache", {
  skip_if_not("lock" %in% names(formals(renv::install)))
  sb <- .recovery_sandbox()
  fixture <- .release_fixture(file.path(sb$root, "fixture"))
  work <- file.path(sb$root, "fixture", "builder")
  old <- setwd(work)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  release <- "3.22"
  # Use real renv URL resolution and installation, redirecting only the
  # network transfer to the fixture standing in for the published asset.
  requests <- character()
  opts <- options(renv.config.auto.snapshot = TRUE, repos = c(CRAN = .empty_repo()),
                  renv.config.repos.override = .empty_repo(),
                  renv.bioconductor.repos = c(BioCsoft = .empty_repo()),
                  renv.download.override = function(url, destfile, ...) {
                    requests <<- c(requests, url)
                    stopifnot(identical(url, asset$url))
                    utils::download.file(.recovery_file_url(fixture$archive), destfile,
                                         mode = "wb", quiet = TRUE)
                  })
  on.exit(options(opts), add = TRUE)
  env <- Sys.getenv(c("BIOCONDUCTOR_VERSION", "R_BIOC_VERSION", "RENV_PATHS_SOURCE"), unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(env)[is.na(env)])
    if (any(!is.na(env))) do.call(Sys.setenv, as.list(env[!is.na(env)]))
  }, add = TRUE)
  local_mocked_bindings(.release_download = function(url, dest) {
    stopifnot(file.copy(fixture$archive, dest))
  })
  sha <- strrep("b", 40)
  pkg <- fixture$asset$package
  file <- file.path(pkg, "DESCRIPTION")
  base <- as.list(read.dcf(file)[1L, ])
  for (source in c("Repository", "GitHub", "Bioconductor")) {
    asset <- fixture$asset
    asset$url <- sub("community/builds", paste0("community/builds-", source), asset$url)
    desc <- base
    if (source == "GitHub") {
      asset$source <- paste0("owner/mono@", sha)
      asset$revision <- sha
      asset$source_url <- paste0("https://codeload.github.com/owner/mono/tar.gz/", sha)
      desc <- c(desc, list(RemoteType = "github", RemoteUsername = "owner",
                           RemoteRepo = "mono", RemoteSha = sha))
    }
    if (source == "Bioconductor") {
      Sys.setenv(BIOCONDUCTOR_VERSION = release, R_BIOC_VERSION = release)
      asset$bioc <- release
      asset$source <- "Bioconductor"
      desc$biocViews <- "Software"
      desc$Repository <- paste("Bioconductor", release)
    }
    desc[["X-Binary-Source"]] <- asset$source
    desc[["X-Binary-Revision"]] <- asset$revision
    write.dcf(desc, file)
    utils::tar(fixture$archive, pkg, compression = "gzip", tar = "internal")
    asset$sha256 <- .policy_sha256(fixture$archive)
    jsonlite::write_json(list(schema = 1L, assets = list(asset)), fixture$catalogue,
                         auto_unbox = TRUE, null = "null")
    project <- file.path(sb$project, source)
    lib <- file.path(project, "library")
    dir.create(lib, recursive = TRUE)
    install <- if (source == "GitHub") renvvv_install_github_release_binary else
      renv3_install_github_release_binary
    requests <- character()
    install("catalogueDemo@1.0.0", catalogue = fixture$catalogue, library = lib)
    expect_length(requests, 0L)
    lock <- file.path(project, "renv.lock")
    expect_false(file.exists(lock))
    renv::snapshot(project = project, library = lib, packages = pkg, prompt = FALSE, force = TRUE)
    record <- renv::lockfile_read(lock)$Packages[[pkg]]
    expect_identical(record$Source, "URL")
    expect_identical(record$Version, "1.0.0")
    expect_identical(record$RemoteType, "url")
    expect_identical(record$RemoteUrl, asset$url)
    expect_identical(record$RemotePkgRef, paste0("url::", asset$url))
    expect_null(record$Path)
    cache <- file.path(project, "cold-cache")
    dir.create(cache)
    Sys.setenv(RENV_PATHS_CACHE = cache, RENV_PATHS_SOURCE = file.path(project, "cold-source"))
    restored <- file.path(project, "restored")
    dir.create(restored)
    renv::restore(project = project, library = restored, lockfile = lock, packages = pkg,
                  prompt = FALSE)
    expect_identical(requests, asset$url)
    expect_identical(.pkg_installed_version(pkg, restored), "1.0.0")
    restored_desc <- read.dcf(file.path(restored, pkg, "DESCRIPTION"))[1L, ]
    expect_identical(unname(restored_desc["X-Binary-Source"]), asset$source)
    expect_identical(unname(restored_desc["X-Binary-Revision"]), asset$revision)
    expect_identical(unname(restored_desc["RemoteUrl"]), asset$url)
    expect_identical(unname(restored_desc["RemoteType"]), "url")
    expect_identical(unname(restored_desc["X-Binary-Source-SHA256"]), asset$source_sha256)
  }
})
