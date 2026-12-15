test_that("upgrade targets the selected project and keeps unrelated pins", {
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx))
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  project <- getwd()
  library <- renv::paths$library(project = project)
  lock <- renv::paths$lockfile(project = project)
  version <- .pkg_installed_version("renv", library)
  repo <- tempfile()
  dir.create(file.path(repo, "src/contrib"), recursive = TRUE)
  writeLines(c("Package: renv", paste("Version:", version), "NeedsCompilation: no"),
             file.path(repo, "src/contrib/PACKAGES"))
  repos <- c(CRAN = .recovery_file_url(repo))
  original <- getOption("repos")
  paths <- .libPaths()
  if (file.exists(lock)) unlink(lock)
  # Give the isolated project copy an explicit, portable repository identity.
  path <- file.path(library, "renv/DESCRIPTION")
  stopifnot(startsWith(normalizePath(path, winslash = "/"), paste0(project, "/")))
  desc <- read.dcf(path)
  desc <- desc[, !startsWith(colnames(desc), "Remote"), drop = FALSE]
  write.dcf(cbind(desc, RemoteRepos = unname(repos)), path)
  result <- renv3_upgrade(project, repos = repos)
  expect_identical(result$installed, version)
  expect_true(result$changed)
  expect_identical(names(renv::lockfile_read(lock)$Packages), "renv")
  other <- list(Package = "example", Version = "1.2.3", Source = "Repository", Repository = "CRAN")
  renv::record(list(example = other), lockfile = lock)
  activate <- "renv/activate.R"
  saved <- readBin(lock, "raw", file.size(lock))
  for (target in c("stable", version)) {
    writeLines(sub(version, "0.0.1", readLines(activate), fixed = TRUE), activate)
    expect_true(renv3_upgrade(project, target, repos)$changed)
    expect_true(sprintf('version <- "%s"', version) %in% trimws(readLines(activate)))
    expect_identical(readBin(lock, "raw", file.size(lock)), saved)
  }
  Sys.setFileTime(activate, Sys.time() - 3600)
  previous <- file.mtime(activate)
  expect_false(renvvv_upgrade(project, version, repos)$changed)
  expect_identical(file.mtime(activate), previous)
  expect_equal(renv::lockfile_read(lock)$Packages$example, other)
  write.dcf(cbind(desc, RemoteRepos = "https://packagemanager.posit.co/cran/latest"), path)
  mirror <- renv::lockfile_read(lock)
  mirror$R$Repositories$CRAN <- "https://cloud.r-project.org"
  renv::lockfile_write(mirror, lock)
  saved <- tools::md5sum(c(lock, path))
  expect_false(renv3_upgrade(project, version, c(CRAN = "https://cran.r-project.org"))$changed)
  expect_error(suppressWarnings(renv3_upgrade(project, version, c(local = .empty_repo()))))
  expect_identical(tools::md5sum(c(lock, path)), saved)
  expect_identical(.libPaths(), paths)
  expect_identical(getOption("repos"), original)
  expect_true(file.exists("renv/activate.R"))
})

test_that("upgrade refuses unsafe targets and arbitrary Git refs", {
  expect_error(renv3_upgrade(version = "fork/renv"), "exact renv version")
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx))
  expect_error(renv3_upgrade(), "safe project-local")
})

.upgrade_fixture <- function() {
  repo <- tempfile()
  contrib <- file.path(repo, "src/contrib")
  dir.create(contrib, recursive = TRUE)
  old <- setwd(repo)
  on.exit(setwd(old))
  dir.create("renv")
  writeLines(c("Package: renv", "Version: 9.8.7", "Title: Test Fixture",
               "Description: Upgrade fixture.", "Author: Fixture",
               "Maintainer: Fixture <fixture@example.invalid>", "License: CC0"),
             "renv/DESCRIPTION")
  file.create("renv/NAMESPACE")
  utils::tar(file.path(contrib, "renv_9.8.7.tar.gz"), "renv", compression = "gzip")
  # Windows defaults to indexing .zip binaries, leaving this source repository empty.
  expect_equal(tools::write_PACKAGES(contrib, type = "source"), 1L)
  repo
}

test_that("setup creates a new profile lock directory before installing to an external library", {
  sb <- .recovery_sandbox()
  old <- options(renv.userdir.override = file.path(sb$root, "user"))
  on.exit(options(old), add = TRUE)
  profile <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(profile)) Sys.unsetenv("RENV_PROFILE") else
    Sys.setenv(RENV_PROFILE = profile), add = TRUE)
  Sys.setenv(RENV_PROFILE = "dev", RENV_CONFIG_PAK_ENABLED = "FALSE")
  project <- sb$project
  writeLines(c("Package: demo", "Version: 0.1", "Imports: renv"), file.path(project, "DESCRIPTION"))
  dir.create(file.path(project, "renv"))
  writeLines("# existing activation script", file.path(project, "renv/activate.R"))
  library <- renv::paths$library(project = project)
  stopifnot(startsWith(library, file.path(sb$root, "user/")))
  lock <- file.path(project, "renv/profiles/dev/renv.lock")
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  blocked <- file.path(project, "renv/profiles")
  file.create(blocked)
  expect_error(renv3_upgrade(project, "9.8.7", repos), "lockfile directory")
  expect_false(dir.exists(library))
  unlink(blocked)
  run <- renv3_setup(project, upgrade = "9.8.7", repos = repos, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(.pkg_installed_version("renv", library), "9.8.7")
  expect_identical(renv::lockfile_read(lock)$Packages$renv$Version, "9.8.7")
  expect_false(file.exists(file.path(project, "renv.lock")))
})

test_that("release and main select the installed version and source independently", {
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx))
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  project <- getwd()
  worker <- getNamespaceVersion("renv")
  repo <- .upgrade_fixture()
  contrib <- file.path(repo, "src/contrib")
  repos <- c(local = .recovery_file_url(repo))
  lock <- renv::paths$lockfile(project = project)
  cran <- c(CRAN = .empty_repo())
  renv::lockfile_write(list(R = list(Version = as.character(getRversion()), Repositories = cran),
                            Packages = list()), lock)
  writeLines(c("Type: Project", "Package: demo", "Version: 0.1", "Imports: renv"), "DESCRIPTION")
  before <- tools::md5sum(lock)
  expect_error(renv3_upgrade(project, "9.8.7", c(CRAN = unname(repos))), "distinct name")
  expect_identical(tools::md5sum(lock), before)
  expect_identical(.pkg_installed_version("renv", renv::paths$library(project = project)),
                   as.character(worker))
  run <- renv3_setup(project, upgrade = "9.8.7", repos = repos, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$phases$restore$renv_pin$action, "present")
  result <- run$phases$upgrade
  expect_equal(unlist(renv::lockfile_read(lock)$R$Repositories), c(cran, repos))
  expect_identical(.pkg_installed_version("renv", result$library), "9.8.7")
  expect_identical(renv::lockfile_read(result$lockfile)$Packages$renv$Version, "9.8.7")
  expect_true(any(grepl("9.8.7", readLines("renv/activate.R"), fixed = TRUE)))
  expect_identical(getNamespaceVersion("renv"), worker)

  # Reuse the same version for a different source. No real GitHub requests.
  sha <- strrep("a", 40L)
  pat <- Sys.getenv("GITHUB_PAT", unset = NA)
  Sys.setenv(GITHUB_PAT = "offline-fixture")
  on.exit(if (is.na(pat)) Sys.unsetenv("GITHUB_PAT") else Sys.setenv(GITHUB_PAT = pat), add = TRUE)
  old <- options(renv.download.override = function(url, destfile, ...) {
    if (!startsWith(url, "https://api.github.com/repos/rstudio/renv/")) stop("Unexpected origin")
    if (endsWith(url, "/commits/main")) {
      writeLines(sha, destfile)
    } else if (endsWith(url, paste0("/contents/DESCRIPTION?ref=", sha))) {
      file.copy(file.path(repo, "renv/DESCRIPTION"), destfile, overwrite = TRUE)
    } else if (endsWith(url, paste0("/tarball/", sha))) {
      file.copy(file.path(contrib, "renv_9.8.7.tar.gz"), destfile, overwrite = TRUE)
    } else stop("Unavailable")
    0L
  })
  on.exit(options(old), add = TRUE)
  main <- renv3_upgrade(project, "main", repos)
  expect_true(main$changed)
  activate <- "renv/activate.R"
  writeLines(sub(sha, strrep("b", 40L), readLines(activate), fixed = TRUE), activate)
  expect_true(renv3_upgrade(project, "main", repos)$changed)
  expect_true(any(grepl(sha, readLines(activate), fixed = TRUE)))
  expect_identical(renv::lockfile_read(main$lockfile)$Packages$renv$RemoteSha, sha)
  desc <- read.dcf(file.path(main$library, "renv/DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteSha"]), sha)
  expect_identical(getNamespaceVersion("renv"), worker)
})

test_that("an R package can use renv's default project-specific library", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: example", "Version: 1.0"), file.path(sb$project, "DESCRIPTION"))
  expect_no_error(.upgrade_check(sb$project))
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  expect_error(.upgrade_check(sb$project), "safe project-local")
})
