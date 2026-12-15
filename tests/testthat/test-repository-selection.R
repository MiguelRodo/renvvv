test_that("a mirror replaces a repository label but cannot replace a pinned private URL", {
  locked <- c(Lab = "https://locked.invalid/private")
  mirror <- c(Lab = "https://mirror.invalid/packages")
  lock <- list(R = list(Repositories = as.list(locked)), Packages = list(
    pkg = list(Package = "pkg", Version = "1.0", Source = "Repository", Repository = "Lab"),
    git = list(Source = "GitHub", RemoteSha = strrep("a", 40)),
    release = list(Source = "URL", RemoteUrl = "https://example.invalid/release.tar.gz")
  ))
  for (repos in list(mirror, unname(mirror))) {
    selected <- .restore_repositories(lock, repos)
    expect_identical(selected$R$Repositories, as.list(mirror))
    expect_identical(selected$Packages, lock$Packages)
  }
  expect_error(.restore_repositories(lock, c(CRAN = "https://cran.r-project.org")),
               "matching named repository")
  lock$Packages$pkg$RemoteRepos <- unname(locked)
  expect_error(.restore_repositories(lock, mirror), "locked package origin")
  lock$Packages$pkg$Repository <- unname(locked)
  expect_error(.restore_repositories(lock, mirror), "locked package origin")
  error <- tryCatch(.repository_override(c(Lab = "https://user:secret@host.invalid")),
                    error = identity)
  expect_s3_class(error, "error")
  expect_false(grepl("secret", conditionMessage(error)))
})

test_that("ordinary and strict restores use the selected origin cold and warm", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  previous <- setwd(sb$root)
  on.exit(setwd(previous), add = TRUE, after = FALSE)
  old <- options(renv.config.repos.override = NULL, renv.config.pak.enabled = NULL,
                 renvvv.provision_renv = TRUE)
  variable <- Sys.getenv("RENV_CONFIG_REPOS_OVERRIDE", unset = NA_character_)
  on.exit({
    options(old)
    if (is.na(variable)) Sys.unsetenv("RENV_CONFIG_REPOS_OVERRIDE") else
      Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = variable)
  }, add = TRUE)
  testthat::local_mocked_bindings(
    .backend_engine = function(...) stop("unexpected worker bootstrap"),
    .backend_pak_problem = function(...) "no cache integration"
  )
  pkg <- "dcMirror"
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  writeLines(c("Package: dcMirror", "Version: 1.0.0", "Title: Test", "Description: Test.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: CC0"),
             file.path(pkg, "DESCRIPTION"))
  writeLines("export(fixture)", file.path(pkg, "NAMESPACE"))
  repo <- function(marker) {
    dir <- file.path(marker, "src", "contrib")
    dir.create(dir, recursive = TRUE)
    writeLines(sprintf('fixture <- function() "%s"', marker), file.path(pkg, "R", "fixture.R"))
    utils::tar(file.path(dir, "dcMirror_1.0.0.tar.gz"), pkg, compression = "gzip", tar = "internal")
    tools::write_PACKAGES(dir, type = "source")
    c(Lab = .recovery_file_url(marker))
  }
  locked <- repo("locked")
  mirror <- repo("mirror")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(locked)),
               Packages = list(dcMirror = list(Package = pkg, Version = "1.0.0",
                                               Source = "Repository", Repository = "Lab")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  bytes <- function() readBin(path, "raw", file.size(path))
  before <- bytes()
  Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = paste0("Lab=", mirror))
  restore <- function(method, marker, origin, acquisition) {
    lib <- tempfile(tmpdir = sb$root)
    args <- list(project = sb$project, library = lib)
    if (method == "explicit") args$repos <- locked
    result <- if (method == "exact") {
      renv3_restore_exact(sb$project, lib)
    } else renv3_restore(args_restore = args, details = TRUE)
    expect_identical(result$status, "complete")
    expect_identical(result$packages[[1L]]$acquisition, acquisition)
    expect_identical(.recovery_run_fixture(lib, pkg), marker)
    desc <- read.dcf(file.path(lib, pkg, "DESCRIPTION"))
    expect_identical(unname(desc[1L, "RemoteRepos"]), unname(origin))
    expect_identical(bytes(), before)
  }
  expect_true(file.rename("locked", "excluded"))
  restore("ordinary", "mirror", mirror, "source")
  expect_true(file.rename("excluded", "locked"))
  # A same-version cache entry from the mirror cannot replace this build.
  restore("explicit", "locked", locked, "source")
  expect_identical(renv::config$repos.override(), mirror)
  options(renv.config.repos.override = unname(mirror))
  expect_true(file.rename("mirror", "offline"))
  restore("exact", "mirror", mirror, "cache")
  expect_identical(renv::config$repos.override(), unname(mirror))

  archive <- repo("archive")
  src <- file.path("archive", "src", "contrib")
  dest <- file.path(src, "Archive", pkg)
  dir.create(dest, recursive = TRUE)
  file <- "dcMirror_1.0.0.tar.gz"
  expect_true(file.rename(file.path(src, file), file.path(dest, file)))
  unlink(list.files(src, pattern = "^PACKAGES", full.names = TRUE))
  file.create(file.path(src, "PACKAGES"))
  options(renv.config.repos.override = archive)
  restore("exact", "archive", archive, "source")
  cache <- options(renv.config.cache.enabled = FALSE)
  on.exit(options(cache), add = TRUE)
  args <- list(project = sb$project, library = sb$library, type = "source", repos = locked)
  result <- renv3_install(pkg, args_install = args, details = TRUE)
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, pkg), "locked")
  expect_identical(renv::config$repos.override(), archive)
})
