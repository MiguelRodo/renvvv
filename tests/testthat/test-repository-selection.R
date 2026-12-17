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
  # Only the native hook can provide this private archive.
  hidden <- file.path(sb$root, "hidden.tar.gz")
  expect_true(file.rename(file.path(dest, file), hidden))
  archive_url <- paste(archive, "src/contrib/Archive", pkg, file, sep = "/")
  requests <- character()
  download <- function(url, destfile, ...) {
    requests <<- c(requests, url)
    if (identical(url, archive_url)) return(file.copy(hidden, destfile))
    if (any(!startsWith(url, paste0(archive, "/")))) stop("unexpected repository")
    utils::download.file(url, destfile, ...)
  }
  options(renv.config.repos.override = archive)
  prior <- options(renv.download.override = download)
  on.exit(options(prior), add = TRUE)
  for (mode in c("ordinary", "exact")) {
    requests <- character()
    restore(mode, "archive", archive, "source")
    expect_true(paste(archive, "src/contrib/Archive", pkg, file, sep = "/") %in% requests)
    expect_true(all(startsWith(requests, paste0(archive, "/"))))
  }
  # A separate, excluded GitHub pin must not force the private package
  # through standard resolution, which would query public crandb.
  mixed <- lock
  mixed$Packages$gitPin <- list(Package = "gitPin", Version = "1.0.0", Source = "GitHub",
                                RemoteUsername = "team", RemoteRepo = "gitPin",
                                RemoteSha = strrep("a", 40))
  policy <- options(renvvv.restore_policy = "exact")
  on.exit(options(policy), add = TRUE)
  requests <- character()
  target <- tempfile(tmpdir = sb$root)
  mixed_result <- renv3_restore(skip = "gitPin", details = TRUE, args_restore = list(
    project = sb$project, library = target, lockfile = mixed))
  expect_identical(mixed_result$status, "complete")
  expect_identical(.recovery_run_fixture(target, pkg), "archive")
  expect_true(archive_url %in% requests)
  expect_true(all(startsWith(requests, paste0(archive, "/"))))
  expect_identical(mixed$Packages$gitPin$RemoteSha, strrep("a", 40))
  expect_true(file.rename(hidden, file.path(dest, "offline")))
  requests <- character()
  miss <- renv3_restore_exact(sb$project, sb$library)
  expect_identical(miss$packages[[1L]]$acquisition, "missing")
  expect_identical(miss$attempts, 0L)
  expect_true(all(startsWith(requests, paste0(archive, "/"))))
  expect_identical(bytes(), before)
  options(renv.download.override = prior$renv.download.override)
  cache <- options(renv.config.cache.enabled = FALSE)
  on.exit(options(cache), add = TRUE)
  args <- list(project = sb$project, library = sb$library, type = "source", repos = locked)
  result <- renv3_install(pkg, args_install = args, details = TRUE)
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, pkg), "locked")
  rebuilt <- 0L
  args$rebuild <- TRUE
  testthat::local_mocked_bindings(install = function(packages, rebuild, ...) {
    expect_true(rebuild)
    expect_identical(packages[[1L]]$RemoteRepos, unname(locked))
    expect_true(file.exists(packages[[1L]]$Path))
    rebuilt <<- rebuilt + 1L
    if (rebuilt == 1L) stop("fixture build failure")
  }, .package = "renv")
  suppressWarnings(renv3_install(pkg, args_install = args))
  expect_identical(rebuilt, 2L)
  expect_identical(renv::config$repos.override(), archive)
})

test_that("a mirror never redirects a broken lock or hides a protected lock path", {
  sb <- .recovery_sandbox()
  mirror <- c(CRAN = .recovery_file_url(sb$root))
  opts <- options(renv.config.repos.override = mirror)
  on.exit(options(opts), add = TRUE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(mirror)),
               Packages = list(pkg = list(Package = "pkg", Version = "1.0", Source = "Repository",
                                          Repository = "CRAN")))
  default <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, default)
  bad <- file.path(sb$root, "bad.lock")
  writeLines("{", bad)
  protected <- file.path(sb$library, "pkg", "other.lock")
  dir.create(dirname(protected))
  renv::lockfile_write(lock, protected)
  bytes <- function() lapply(c(default, bad, protected), function(path) readBin(path, "raw", file.size(path)))
  before <- bytes()
  attempts <- 0L
  testthat::local_mocked_bindings(.backend_delegate = function(...) {
    attempts <<- attempts + 1L
    stop("unexpected retrieval")
  })
  restore <- function(path) renv3_restore_exact(sb$project, sb$library, lockfile = path)
  expect_error(restore(file.path(sb$root, "missing.lock")), "Cannot read the requested")
  expect_error(restore(bad))
  expect_error(restore(protected), "must not contain project metadata or a lockfile")
  expect_identical(attempts, 0L)
  expect_identical(bytes(), before)
})

test_that("only requested roots and their transitive dependencies require a mirror", {
  repo <- c(CRAN = "file:///cran")
  record <- function(name, label = "CRAN") {
    list(Package = name, Version = "1.0", Source = "Repository", Repository = label)
  }
  lock <- list(R = list(Repositories = list(CRAN = "file:///cran", Lab = "file:///lab")),
               Packages = list(client = record("client"), dep = record("dep"), other = record("other", "Lab")))
  lock$Packages$client$Requirements <- "dep"
  skip <- c("dep", "other")
  expect_identical(.restore_repositories(lock, repo, skip)$R$Repositories, as.list(repo))
  lock$Packages$dep$Imports <- "other (>= 1.0)"
  expect_error(.restore_repositories(lock, repo, skip), "locked package origin")

  lock$Packages <- lock$Packages["client"]
  lock$Packages$client$Repository <- NULL
  expect_error(.restore_repositories(lock, repo), "locked package origin")
  lock$R$Repositories <- as.list(repo)
  expect_identical(.restore_repositories(lock, unname(repo))$Packages$client$Repository, "CRAN")
  expect_error(.restore_repositories(lock, c(CRAN = "file:///other")), "locked package origin")
  lock$Packages$client$RemoteRepos <- "file:///other"
  expect_error(.restore_repositories(lock, repo), "locked package origin")
})

test_that("selected Bioconductor mirrors retain the release and explicit origins", {
  mirror <- c(BioCsoft = "https://mirror.invalid/packages/3.20/bioc",
              BioCann = "https://mirror.invalid/packages/3.20/data/annotation")
  lock <- list(R = list(Repositories = list(CRAN = "file:///cran")),
               Bioconductor = list(Version = "3.20"),
               Packages = list(pkg = list(Package = "pkg", Version = "1.0", Source = "Bioconductor",
                                          Repository = "Bioconductor 3.20")))
  selected <- .restore_repositories(lock, mirror)
  expect_identical(selected$R$Repositories, as.list(mirror))
  rec <- lock$Packages$pkg
  expect_identical(.policy_record_repository(rec, mirror, "3.20"), mirror[["BioCsoft"]])
  rec$git_url <- "https://git.bioconductor.org/data/annotation/pkg"
  expect_identical(.policy_record_repository(rec, mirror, "3.20"), mirror[["BioCann"]])
  expect_error(.restore_repositories(lock, sub("3.20", "3.21", mirror)), "locked package origin")
  named <- lock
  named$Packages$pkg$Source <- "Repository"
  for (label in names(mirror)) {
    named$Packages$pkg$Repository <- label
    expect_identical(.restore_repositories(named, mirror)$R$Repositories, as.list(mirror))
    wrong <- sub("3.20", "3.19", mirror, fixed = TRUE)
    expect_error(.restore_repositories(named, wrong), "locked package origin")
    expect_true(is.na(.policy_record_repository(named$Packages$pkg, wrong, "3.20")))
  }
  # A non-Bioconductor repository may use the same URL layout for its own releases.
  named$Packages$pkg$Repository <- "Lab"
  lab <- c(Lab = "https://mirror.invalid/packages/1.2/lab")
  expect_identical(.restore_repositories(named, lab)$R$Repositories, as.list(lab))
  lock$Packages$pkg$RemoteRepos <- .policy_bioc_repos("3.20")[["BioCsoft"]]
  expect_error(.restore_repositories(lock, mirror), "locked package origin")
})

test_that("source prewarming caches verified archives and preserves rejected entries", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  repo <- file.path("mirror", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  packages <- c("coldSource", "rejectedSource")
  records <- stats::setNames(lapply(packages, function(pkg) {
    dir.create(file.path(pkg, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", pkg), "Version: 1.0", "Title: Source Fixture",
                 "Description: Cache fixture.", "License: CC0", "Author: Fixture",
                 "Maintainer: Fixture <fixture@example.invalid>"), file.path(pkg, "DESCRIPTION"))
    writeLines("export(fixture)", file.path(pkg, "NAMESPACE"))
    writeLines("fixture <- function() 'ready'", file.path(pkg, "R", "fixture.R"))
    utils::tar(file.path(repo, paste0(pkg, "_1.0.tar.gz")), pkg, compression = "gzip", tar = "internal")
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "Lab")
  }), packages)
  tools::write_PACKAGES(repo, type = "source")
  mirror <- c(Lab = .recovery_file_url("mirror"))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(mirror)),
               Packages = records)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  rejected <- file.path(renv::paths$cache(), "rejectedSource", "1.0", strrep("a", 32), "rejectedSource")
  dir.create(rejected, recursive = TRUE)
  desc <- file.path(rejected, "DESCRIPTION")
  writeLines(c("Package: rejectedSource", "Version: 1.0", "RemoteRepos: file:///other"), desc)
  before <- tools::md5sum(c(path, desc))
  opts <- options(pkgType = "source", renv.config.repos.override = mirror)
  on.exit(options(opts), add = TRUE)
  testthat::local_mocked_bindings(.provider_type = function(...) "source")
  result <- renv3_prewarm(project = sb$project, backend = "native", binary_policy = "exact")
  expect_identical(result$status, "partial")
  expect_identical(result$packages[[1L]]$acquisition, "source")
  expect_identical(result$packages[[2L]]$state, "missing")
  expect_length(list.files(sb$library), 0L)
  expect_true(file.rename("mirror", "offline"))
  warm <- renv3_prewarm(project = sb$project, backend = "native", relaxed = FALSE)
  expect_identical(warm$packages[[1L]]$acquisition, "cache")
  expect_identical(warm$attempts, 0L)
  expect_identical(tools::md5sum(c(path, desc)), before)
})

test_that("a project renv origin can verify a local pin without joining the download mirrors", {
  locked <- c(Lab = "https://locked.invalid/project")
  mirror <- c(CRAN = "https://mirror.invalid/packages")
  pin <- list(Package = "renv", Version = "9.8.7", Source = "Repository", Repository = "Lab")
  lock <- list(R = list(Repositories = as.list(locked)), Packages = list(renv = pin))
  selected <- .restore_repositories(lock, mirror)
  expect_identical(.restore_repositories(selected, mirror), selected)
  repos <- .policy_repositories(selected)
  expect_identical(repos, mirror)
  expect_true(is.na(.policy_record_repository(selected$Packages$renv, repos)))
  sb <- .recovery_sandbox()
  testthat::local_mocked_bindings(install = function(...) stop("unexpected install"), .package = "renv")
  result <- .populate_renv(selected, sb$library, sb$project, project_requires = TRUE)
  expect_identical(result$action, "blocked")
  expect_false(result$native_attempted)
})

test_that("direct source installation preserves a Git commit and caller settings", {
  skip_on_cran()
  skip_if_not_installed("pkgload")
  skip_if_not("enrich" %in% names(formals(renv::record)))
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture()
  paths <- .libPaths()
  source <- Sys.getenv("RENV_PATHS_SOURCE", unset = NA)
  args <- list(type = "source", project = sb$project, library = sb$library,
               repos = c(Local = .recovery_file_url(sb$root)), dependencies = FALSE, rebuild = TRUE)
  renv3_install(paste0("git::", remote$url, "@", remote$first), args_install = args)
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
  desc <- read.dcf(file.path(sb$library, "dcRemote", "DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteSha"]), remote$first)
  expect_identical(.libPaths(), paths)
  expect_identical(Sys.getenv("RENV_PATHS_SOURCE", unset = NA), source)
})
