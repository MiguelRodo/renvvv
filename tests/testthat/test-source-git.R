test_that("native source retrieval authenticates and verifies the selected GitHub subdirectory", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  sb <- .recovery_sandbox()
  wd <- setwd(sb$root)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  sha <- strrep("a", 40L)
  subdir <- "packages/labTools"
  root <- "team-mono-aaaaaaa"
  src <- file.path(root, subdir)
  dir.create(file.path(src, "R"), recursive = TRUE)
  desc <- file.path(src, "DESCRIPTION")
  writeLines(c("Package: labTools", "Version: 1.0", "Title: Test", "Description: Test.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: CC0"), desc)
  writeLines("export(fixture)", file.path(src, "NAMESPACE"))
  writeLines('fixture <- function() "private"', file.path(src, "R", "f.R"))
  archive <- file.path(sb$root, "mono.tar.gz")
  utils::tar(archive, root, compression = "gzip", tar = "internal")
  dir.create("repo")
  env <- Sys.getenv(c("GITHUB_TOKEN", "GITHUB_PAT", "GH_TOKEN", "RENV_DOWNLOAD_METHOD"), unset = NA)
  on.exit({
    Sys.unsetenv(names(env))
    if (any(!is.na(env))) do.call(Sys.setenv, as.list(env[!is.na(env)]))
  }, add = TRUE)
  Sys.unsetenv(c("GITHUB_TOKEN", "GH_TOKEN"))
  Sys.setenv(GITHUB_PAT = "offline-fixture", RENV_DOWNLOAD_METHOD = "libcurl")
  opts <- options(renv.download.override = NULL, renv.download.headers = NULL)
  on.exit(options(opts), add = TRUE)
  requests <- character()
  base <- "https://api.github.com/repos/team/mono/"
  endpoints <- c("commits/v1", paste0("contents/", subdir, "/DESCRIPTION?ref=", sha),
                 paste0("tarball/", sha))
  stub <- function(url, destfile, headers = NULL, ...) {
    if (!startsWith(url, base) || !identical(headers[["Authorization"]], "token offline-fixture")) {
      stop("Unexpected or unauthenticated download.")
    }
    path <- substring(url, nchar(base) + 1L)
    requests <<- c(requests, path)
    if (path == endpoints[1L]) writeLines(sha, destfile)
    else if (path == endpoints[2L]) file.copy(desc, destfile, overwrite = TRUE)
    else if (path == endpoints[3L]) file.copy(archive, destfile, overwrite = TRUE)
    else stop("Unavailable")
    0L
  }
  testthat::local_mocked_bindings(download.file = stub, .package = "renv")
  testthat::local_mocked_bindings(download.file = stub, .package = "utils")
  args <- list(project = sb$project, library = sb$library, repos = c(CRAN = .recovery_file_url("repo")),
               type = "source")
  result <- renv3_install("team/mono/packages/labTools@v1", args_install = args,
                          backend = "native", details = TRUE)
  expect_true(all(endpoints %in% requests))
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "labTools"), "private")
  installed <- read.dcf(file.path(sb$library, "labTools", "DESCRIPTION"))[1L, ]
  expected <- c(Version = "1.0", RemoteType = "github", RemoteUsername = "team",
                RemoteRepo = "mono", RemoteSubdir = subdir, RemoteRef = "v1", RemoteSha = sha)
  expect_identical(installed[names(expected)], expected)

  expect_null(getOption("renv.download.headers"))
  expect_null(.source_description(archive, "labTools", sb$root, remote = TRUE))
  expect_null(.source_description(archive, "labTools", sb$root, remote = TRUE, subdir = "../labTools"))
  dir.create(file.path(src, "Meta"))
  utils::tar(archive, root, compression = "gzip", tar = "internal")
  expect_null(.source_description(archive, "labTools", sb$root, remote = TRUE, subdir = subdir))
})
