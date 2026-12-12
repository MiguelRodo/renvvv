test_that("release selection requires an approved exact origin and target", {
  skip_if_not_installed("jsonlite")
  testthat::local_mocked_bindings(.provider_platform = function(...) {
    list(os = "Linux", distro = "noble", arch = "x86_64", bioc = "3.20")
  })
  old <- Sys.getenv("R_BIOC_VERSION", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("R_BIOC_VERSION") else Sys.setenv(R_BIOC_VERSION = old),
          add = TRUE)
  Sys.setenv(R_BIOC_VERSION = "3.20")
  asset <- list(package = "example", version = "1.0-0", source = "Bioconductor",
                revision = strrep("a", 40), source_url = "https://example.org/example.tar.gz",
                source_sha256 = strrep("b", 64), os = "linux", arch = "x86_64", distro = "noble",
                r_patch = as.character(getRversion()), bioc = "3.20", status = "published",
                redistribution_approved = TRUE, reviewer = "reviewer", sha256 = strrep("c", 64),
                url = paste0("https://github.com/example/builds/releases/download/",
                             "example-1.0-0/example_1.0-0-target.tar.gz"))
  pending <- asset
  pending$redistribution_approved <- FALSE
  testthat::local_mocked_bindings(.release_download = function(url, dest) {
    jsonlite::write_json(list(schema = 1L, assets = list(asset, pending)), dest, auto_unbox = TRUE)
  })
  catalogue <- .release_catalogue("https://example.org/releases.json")
  expect_length(catalogue, 2)
  expect_identical(.release_select(catalogue, "example", "1.0-0"), asset)
  expect_error(.release_catalogue("http://example.org/releases.json"), "HTTPS")
  expect_error(.release_select(catalogue, "example", "1.0.0"), "No approved")
  select <- function(a, record = NULL) .release_select(list(a), "example", "1.0-0", record, TRUE)
  expect_null(select(pending))
  for (key in c("os", "arch", "distro", "r_patch", "status")) {
    other <- asset
    other[[key]] <- "other"
    expect_null(select(other))
  }
  plain <- asset
  plain$source <- "CRAN"
  plain["bioc"] <- list(NULL)
  expect_null(select(plain))
  other <- asset
  other$bioc <- "3.21"
  expect_null(select(other))
  other <- asset
  other$url <- sub("github.com", "github.com.example.org", asset$url, fixed = TRUE)
  expect_error(select(other), "GitHub release")
  other$url <- sub("example-1.0-0/", "latest/", asset$url, fixed = TRUE)
  expect_error(select(other), "GitHub release")
  record <- list(Package = "example", Version = "1.0-0", Source = "Bioconductor",
                 git_last_commit = strrep("a", 8))
  expect_identical(select(asset, record), asset)
  record$git_last_commit <- strrep("d", 8)
  expect_null(select(asset, record))
  git <- asset
  git$source <- paste0("community/repo@", asset$revision)
  git$source_url <- paste0("https://codeload.github.com/community/repo/tar.gz/", asset$revision)
  candidates <- list(asset, git)
  expect_error(.release_select(candidates, "example", "1.0-0", optional = TRUE), "Ambiguous")
  pin <- list(Package = "example", Version = "1.0-0", Source = "GitHub",
              RemoteUsername = "community", RemoteRepo = "repo", RemoteSha = git$revision)
  expect_identical(.release_select(candidates, "example", "1.0-0", pin), git)
  pin$RemoteSha <- strrep("e", 40)
  expect_null(select(git, pin))
  git$revision <- pin$RemoteSha
  expect_error(select(git), "Git source")
})

test_that("verified acquisition checks actual installed bytes and never overwrites an archive", {
  sb <- .recovery_sandbox()
  fixture <- .release_fixture(sb$root)
  record <- list(Package = "catalogueDemo", Version = "1.0.0", Source = "Repository",
                 Repository = "https://cloud.r-project.org")
  assets <- .release_catalogue(fixture$catalogue)
  asset <- .release_select(assets, "catalogueDemo", "1.0.0", record)
  record$Repository <- "https://example.org"
  expect_null(.release_select(assets, "catalogueDemo", "1.0.0", record, optional = TRUE))
  testthat::local_mocked_bindings(.release_download = function(url, dest) {
    file.copy(fixture$archive, dest)
  })
  wrong <- asset
  wrong$sha256 <- strrep("0", 64)
  expect_error(.release_fetch(wrong, sb$library), "checksum")
  wrong <- asset
  wrong$source_sha256 <- strrep("0", 64)
  expect_error(.release_fetch(wrong, sb$library), "provenance")
  expect_length(list.files(sb$library), 0)
  file <- .release_fetch(asset, sb$library)
  expect_identical(basename(file), "catalogueDemo_1.0.0.tar.gz")
  expect_identical(.policy_sha256(file), asset$sha256)
  expect_error(.release_fetch(asset, sb$library), "Cannot stage")
})

test_that("both spellings expose the same release catalogue API", {
  expect_identical(renv3_github_release_binaries, renvvv_github_release_binaries)
  expect_identical(renv3_install_github_release_binary, renvvv_install_github_release_binary)
  expect_identical(renv3_prewarm_github_release_binaries, renvvv_prewarm_github_release_binaries)
})

test_that("restore keeps versioned binary release URLs exact, including with an empty cache", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fixture <- .release_fixture(file.path(sb$root, "fixture"))
  asset <- fixture$asset
  rec <- list(Package = asset$package, Version = asset$version, Source = "URL",
              RemoteType = "url", RemoteUrl = asset$url, RemotePkgRef = paste0("url::", asset$url),
              "X-Binary-Source" = asset$source, "X-Binary-Revision" = asset$revision,
              "X-Binary-Source-SHA256" = asset$source_sha256)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list(catalogueDemo = rec))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  requests <- character()
  old <- options(renv.download.override = function(url, destfile, ...) {
    if (startsWith(url, "file://")) return(utils::download.file(url, destfile, mode = "wb", quiet = TRUE))
    requests <<- c(requests, url)
    stopifnot(identical(url, asset$url), file.copy(fixture$archive, destfile))
    0L
  }, renvvv.providers = function() stop("unexpected provider discovery"))
  on.exit(options(old), add = TRUE)
  local_mocked_bindings(.backend_delegate = function(...) stop("unexpected pak worker"))
  first <- renv3_restore_exact(project = sb$project, library = sb$library)
  expect_identical(first$status, "complete")
  expect_identical(first$packages[[1L]]$origin, asset$url)
  expect_identical(first$packages[[1L]]$acquisition, "binary")
  expect_identical(requests, asset$url)
  args <- list(project = sb$project, library = file.path(sb$root, "second"))
  second <- renv3_restore(args_restore = args, details = TRUE)
  expect_identical(second$status, "complete")
  expect_identical(second$selected_backend, "native")
  expect_identical(second$packages[[1L]]$acquisition, "cache")
  expect_identical(requests, asset$url)
  expect_identical(tools::md5sum(path), before)

  # Repeat from cold caches with an ordinary repository package in the lock.
  cold <- .recovery_sandbox()
  mixed <- .recovery_fixture()$cases$consistent
  mixed$Packages <- c(lock$Packages, mixed$Packages["dcABefore"])
  args$library <- cold$library
  args$lockfile <- mixed
  ordinary <- renv3_restore(args_restore = args, details = TRUE, prefer_binaries = FALSE)
  expect_identical(ordinary$status, "complete")
  expect_identical(.pkg_installed_version("dcABefore", args$library), "1.0.0")
  expect_identical(.pkg_installed_version(asset$package, args$library), asset$version)
  expect_identical(requests, rep(asset$url, 2L))
  expect_error(renv3_restore(args_restore = args, prefer_cache = TRUE), "Locked binary")
  expect_error(renv3_restore(args_restore = args, relaxed = TRUE), "Locked binary")

  modified <- rec
  modified$RemoteUrl <- sub(paste0("-R", getRversion()), "-R0.0.1", asset$url, fixed = TRUE)
  expect_false(.policy_release_target(modified, NULL))
  modified$RemoteUrl <- sub("-plain", "-Bioc0.0", asset$url)
  expect_false(.policy_release_target(modified, NULL))
  expect_false(.policy_release_target(modified, "3.20"))
  modified$RemoteUrl <- sub("-linux-.*", "-custom.tar.gz", asset$url)
  expect_true(.policy_release_target(modified, NULL))
  modified <- rec
  modified$RemotePkgRef <- "url::https://example.org/foo"
  expect_false(.policy_release_url(modified))
  modified <- rec
  modified$Path <- "local.tar.gz"
  expect_false(.policy_release_url(modified))
  modified <- rec
  modified$Version <- "9.9.9"
  expect_false(.policy_release_url(modified))
  desc <- read.dcf(file.path(sb$library, asset$package, "DESCRIPTION"))[1L, ]
  desc["X-Binary-Revision"] <- "other"
  expect_false(.policy_origin(desc, rec, asset$url, NULL))
})
