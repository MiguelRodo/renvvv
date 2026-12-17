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
  generated <- readLines(activate)
  writeLines(c(sprintf('version <- "%s"', version), 'file.create("activated")'), activate)
  expect_true(.upgrade_activation_matches(activate, version, NULL))
  cat("local({\n", file = activate, append = TRUE)
  expect_true(renv3_upgrade(project, version, repos)$changed)
  expect_false(file.exists("activated"))
  expect_identical(readLines(activate), generated)
  expect_identical(readBin(lock, "raw", file.size(lock)), saved)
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

test_that("explicit upgrades respect the original lock, saved rules and setup phases", {
  sb <- .recovery_sandbox()
  project <- sb$project
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  lock <- renv::paths$lockfile(project = project)
  library <- renv::paths$library(project = project)
  record <- list(Package = "renv", Version = "9.7.0", Source = "Repository", Repository = "local")
  renv::lockfile_write(list(R = list(Version = as.character(getRversion()), Repositories = repos),
                            Packages = list(renv = record)), lock)
  before <- tools::md5sum(lock)
  config <- file.path(project, "renvvv.json")
  writeLines('{"operations":{"upgrade":{"limits":{"renv":"patch"}}}}', config)
  expect_error(renvvv_upgrade(project, "9.8.7", repos), "movement limit")
  expect_error(renv3_setup(project, upgrade = TRUE, repos = repos, snapshot = FALSE), "movement limit")
  writeLines('{"skip":["renv"]}', config)
  expect_error(renv3_upgrade(project, "main", repos), "protects project renv")
  unlink(config)
  expect_error(renv3_upgrade(project, "9.8.7", repos, pins = list(renv = list(version = "locked"))),
               "protects project renv")
  expect_error(renv3_setup(project, upgrade = "9.8.7", repos = repos, update = TRUE,
                           policy = list(operations = list(update = list(limit = "exact")))),
               "movement limit")
  expect_identical(tools::md5sum(lock), before)
  expect_false(file.exists(file.path(project, "renv/activate.R")))
  expect_false(dir.exists(library))
})

test_that("setup checks the installed renv before bare activation", {
  sb <- .recovery_sandbox()
  project <- sb$project
  library <- renv::paths$library(project = project)
  stopifnot(startsWith(library, paste0(project, "/")))
  dir.create(library, recursive = TRUE)
  stopifnot(file.copy(find.package("renv"), library, recursive = TRUE))
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  expect_error(renv3_setup(project, upgrade = TRUE, repos = repos, limit = "exact"), "movement limit")
  expect_false(file.exists(file.path(project, "renv/activate.R")))
  expect_false(file.exists(renv::paths$lockfile(project = project)))
})

test_that("upgrade refuses unsafe targets and arbitrary Git refs", {
  expect_error(renv3_upgrade(version = "fork/renv"), "exact renv version")
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx))
  expect_error(renv3_upgrade(), "safe project-local")
})

test_that("locked upgrades preserve unrelated files at the project renv destination", {
  sb <- .recovery_sandbox()
  project <- sb$project
  target <- file.path(renv::paths$library(project = project), "renv")
  stopifnot(startsWith(target, paste0(project, "/")))
  dir.create(dirname(target), recursive = TRUE)
  lock <- renv::paths$lockfile(project = project)
  activate <- file.path(project, "renv/activate.R")
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  renv::lockfile_write(list(R = list(Version = as.character(getRversion()), Repositories = repos),
                            Packages = list()), lock)
  writeLines("# existing activation script", activate)
  check <- function(marker) {
    files <- c(marker, lock, activate)
    before <- tools::md5sum(files)
    expect_error(renv3_setup(project, upgrade = "9.8.7", repos = repos), "existing project renv")
    expect_identical(tools::md5sum(files), before)
    expect_error(renv3_upgrade(project, "9.8.7", repos), "existing project renv")
    expect_identical(tools::md5sum(files), before)
  }
  writeLines("original", target)
  check(target)
  unlink(target)
  dir.create(target)
  marker <- file.path(target, "keep")
  writeLines("original", marker)
  check(marker)
  dir.create(file.path(target, "Meta"))
  file.create(file.path(target, "Meta/package.rds"))
  writeLines(c("Package: other", "Version: 1.0"), file.path(target, "DESCRIPTION"))
  check(marker)
})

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
  library <- renv::paths$library(project = project)
  expect_identical(.pkg_installed_version("renv", library), as.character(worker))

  # Fail verification after the real package swap and both metadata writes.
  files <- c(lock, "renv/activate.R", file.path(library, "renv/DESCRIPTION"))
  saved <- tools::md5sum(files)
  if (.Platform$OS.type == "unix") for (path in files[1:2]) {
    mode <- file.mode(path)
    tryCatch({
      Sys.chmod(path, "0444")
      if (file.access(path, 2L) != 0L) {
        expect_error(renv3_upgrade(project, "9.8.7", repos), "read-only")
        expect_identical(tools::md5sum(files), saved)
      }
    }, finally = Sys.chmod(path, mode))
  }
  expect_error(testthat::with_mocked_bindings(
    renv3_upgrade(project, "9.8.7", repos),
    .upgrade_activation_matches = function(...) FALSE
  ), "activation script")
  expect_identical(tools::md5sum(files), saved)
  expect_true(.recovery_loadable("renv", library, .recovery_probe_script(repo)))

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
  prior <- renv::lockfile_read(lock)
  prior$Packages$renv$Version <- "9.7.0"
  renv::lockfile_write(prior, lock)
  saved <- tools::md5sum(files)
  expect_error(renv3_upgrade(project, "main", repos, limit = "patch"), "movement limit")
  expect_identical(tools::md5sum(files), saved)
  newer <- renv::lockfile_read(lock)
  newer$Packages$renv$Version <- "9.8.8"
  renv::lockfile_write(newer, lock)
  saved <- tools::md5sum(files)
  for (target in c("main", "stable")) {
    expect_error(renv3_upgrade(project, target, repos), "older than the installed or locked")
    expect_identical(tools::md5sum(files), saved)
  }
  expect_true(renv3_upgrade(project, "9.8.7", repos, limit = "exact", limits = c(renv = "patch"))$changed)
  expect_identical(renv::lockfile_read(lock)$Packages$renv$Version, "9.8.7")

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

test_that("release retrieval stages the artifact in a canonical directory", {
  old <- options(renv.config.ppm.enabled = FALSE, renv.config.crandb.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  sb <- .recovery_sandbox()
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  release <- .upgrade_release(file.path(sb$project, "."), sb$library, "9.8.7", repos, FALSE)
  path <- release$install$Path
  expect_identical(path, normalizePath(path, winslash = "/", mustWork = TRUE))
  expect_identical(dirname(dirname(path)), sb$project)
})

test_that("an explicit renv release uses the first repository supplying that version", {
  sb <- .recovery_sandbox()
  Sys.setenv(RENV_CONFIG_CACHE_ENABLED = "FALSE")
  project <- sb$project
  old <- options(renv.userdir.override = file.path(sb$root, "user"))
  on.exit(options(old), add = TRUE)
  writeLines(c("Package: demo", "Version: 1.0"), file.path(project, "DESCRIPTION"))
  repo <- .upgrade_fixture()
  repos <- c(empty = .empty_repo(), private = .recovery_file_url(repo))
  renv::lockfile_write(list(R = list(Version = as.character(getRversion()), Repositories = repos),
                            Packages = list()), file.path(project, "renv.lock"))
  expect_error(renv3_upgrade(project, "stable", c(repos, bad = "https://user:pass@example.org")),
               "repository URLs")
  result <- renv3_upgrade(project, "9.8.7", repos)
  expect_true(file.exists(file.path(project, "renv/activate.R")))
  lock <- renv::lockfile_read(result$lockfile)
  expect_identical(result$installed, "9.8.7")
  expect_identical(lock$Packages$renv$Repository, "private")
  expect_identical(lock$R$Repositories$private, unname(repos["private"]))
  desc <- read.dcf(file.path(result$library, "renv/DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteRepos"]), unname(repos["private"]))
  # The installed copy and a verified private cache entry both work offline.
  stopifnot(file.rename(repo, paste0(repo, "-offline")))
  expect_false(renv3_upgrade(project, "9.8.7", rev(repos))$changed)
  Sys.setenv(RENV_CONFIG_CACHE_ENABLED = "TRUE")
  cached <- file.path(renv::paths$cache()[1L], "renv", "9.8.7", strrep("a", 32L))
  stopifnot(dir.create(cached, recursive = TRUE),
            file.rename(file.path(result$library, "renv"), file.path(cached, "renv")))
  expect_true(renv3_upgrade(project, "9.8.7", repos)$changed)
  expect_identical(.pkg_installed_version("renv", result$library), "9.8.7")
})

test_that("an archived renv release keeps its repository ahead of a later index", {
  sb <- .recovery_sandbox()
  Sys.setenv(RENV_CONFIG_CACHE_ENABLED = "FALSE")
  project <- sb$project
  dir.create(file.path(project, "renv"))
  writeLines("# existing activation script", file.path(project, "renv/activate.R"))
  repo <- .upgrade_fixture()
  contrib <- file.path(repo, "src/contrib")
  archive <- file.path(contrib, "Archive/renv")
  dir.create(archive, recursive = TRUE)
  name <- "renv_9.8.7.tar.gz"
  stopifnot(file.rename(file.path(contrib, name), file.path(archive, name)))
  unlink(file.path(contrib, c("PACKAGES.rds", "PACKAGES.gz")))
  writeLines(character(), file.path(contrib, "PACKAGES"))
  repos <- c(first = .recovery_file_url(repo), second = .recovery_file_url(.upgrade_fixture()))
  result <- renv3_upgrade(project, "9.8.7", repos)
  expect_identical(renv::lockfile_read(result$lockfile)$Packages$renv$Repository, "first")
  desc <- read.dcf(file.path(result$library, "renv/DESCRIPTION"))
  expect_identical(unname(desc[1L, "Version"]), "9.8.7")
  expect_identical(unname(desc[1L, "RemoteRepos"]), unname(repos["first"]))
})

test_that("upgrade rolls back when another writer changes or creates the lock", {
  ctx <- .setup_renv_project()
  on.exit(.teardown_renv_project(ctx))
  Sys.unsetenv("RENV_PATHS_LOCKFILE")
  project <- getwd()
  lock <- renv::paths$lockfile(project = project)
  library <- renv::paths$library(project = project)
  files <- c("renv/activate.R", file.path(library, "renv/DESCRIPTION"))
  saved <- tools::md5sum(files)
  repos <- c(local = .recovery_file_url(.upgrade_fixture()))
  other <- list(Package = "example", Version = "1.0.0", Source = "Repository", Repository = "local")
  input <- list(R = list(Version = as.character(getRversion()), Repositories = repos),
                Packages = list(example = other))
  concurrent <- input
  concurrent$Packages$example$Version <- "3.0.0"
  stage <- paste0(lock, ".renvvv-stage")
  for (existing in c(TRUE, FALSE)) {
    if (existing) renv::lockfile_write(input, lock) else unlink(lock)
    expect_error(testthat::with_mocked_bindings(
      renv3_upgrade(project, "9.8.7", repos),
      .recovery_loadable = function(...) {
        renv::lockfile_write(concurrent, lock)
        TRUE
      }
    ), "Lockfile changed during upgrade")
    expect_equal(renv::lockfile_read(lock)$Packages, concurrent$Packages)
    expect_identical(tools::md5sum(files), saved)
    expect_false(dir.exists(stage))
  }
  dir.create(stage)
  expect_error(renv3_upgrade(project, "9.8.7", repos), "Cannot stage the project lockfile")
  expect_true(dir.exists(stage))
  expect_identical(tools::md5sum(files), saved)
})
