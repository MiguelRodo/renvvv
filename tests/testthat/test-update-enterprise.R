test_that("GitHub Enterprise port and subdirectory survive a same-version branch advance", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture(subdir = "packages/dcRemote")
  host <- "127.0.0.1:8443"
  base <- paste0("https://", host)
  protocol <- Sys.getenv("GIT_ALLOW_PROTOCOL", unset = NA)
  on.exit(if (is.na(protocol)) Sys.unsetenv("GIT_ALLOW_PROTOCOL") else
    Sys.setenv(GIT_ALLOW_PROTOCOL = protocol), add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file")
  # Keep Git's actual --get-url check. Serve only the expected lookup locally.
  ls_remote <- .update_ls_remote
  lookups <- 0L
  offline <- FALSE
  testthat::local_mocked_bindings(.update_ls_remote = function(git, args, config = NULL) {
    if (identical(args[1L], "--symref") && identical(args[2L], shQuote(paste0(base, "/org/dcRemote.git")))) {
      if (offline) return(NULL)
      args[2L] <- shQuote(remote$url)
    }
    if (identical(args[1L], shQuote(paste0(base, "/org/dcRemote.git")))) {
      lookups <<- lookups + 1L
      if (offline) return(NULL)
      args[1L] <- shQuote(remote$url)
    }
    ls_remote(git, args, config)
  })
  rec <- list(Package = "dcRemote", Version = "1.0.0", Source = "GitHub",
              RemoteType = "github", RemoteUsername = "org", RemoteRepo = "dcRemote",
              RemoteHost = host, RemoteSubdir = "packages/dcRemote", RemoteRef = "main",
              RemoteSha = remote$first)
  path <- file.path(sb$project, "renv.lock")
  lock <- list(R = list(Version = as.character(getRversion())), Packages = list(dcRemote = rec))
  renv::lockfile_write(lock, path)
  hash <- tools::md5sum(path)
  sha <- remote$first
  requests <- character()
  root <- environment(remote$advance)$src
  # renv's graph installer bypasses the download override for archives.
  cache <- function() {
    dir <- file.path(sb$root, "root", "source", "github", "dcRemote")
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    archive <- file.path(dir, paste0("dcRemote_", sha, ".tar.gz"))
    stopifnot(system2("git", c("-C", shQuote(root), "archive", "--prefix=mono/",
                              "--format=tar.gz", "-o", shQuote(archive), sha)) == 0L)
  }
  download <- function(url, destfile, ...) {
    requests <<- c(requests, url)
    prefix <- paste0(base, "/repos/org/dcRemote/")
    if (identical(url, sub("/$", "", prefix))) {
      writeLines('{"default_branch":"main"}', destfile)
      return(0L)
    }
    stopifnot(startsWith(url, prefix))
    endpoint <- substring(url, nchar(prefix) + 1L)
    refs <- c("main", "refs/heads/main", sha, substr(sha, 1, 8))
    if (endpoint %in% paste0("commits/", refs)) {
      writeLines(sha, destfile)
    } else if (endpoint == paste0("contents/packages/dcRemote/DESCRIPTION?ref=", sha)) {
      file.copy(file.path(root, rec$RemoteSubdir, "DESCRIPTION"), destfile, overwrite = TRUE)
    } else stop("fixture 404")
    0L
  }
  old <- options(renv.config.github.host = "other.invalid", renv.gitcreds.enabled = FALSE,
                 renv.download.override = download, repos = c(CRAN = .recovery_file_url(sb$root)))
  on.exit(options(old), add = TRUE)
  run <- function() renv3_update(backend = "native", prefer_binaries = FALSE, details = TRUE,
    args_update = list(project = sb$project, library = sb$library))
  check <- function(value) {
    expect_identical(.recovery_run_fixture(sb$library, rec$Package), value)
    desc <- as.list(read.dcf(file.path(sb$library, rec$Package, "DESCRIPTION"))[1L, ])
    expect_true(.update_github_location_matches(rec, desc))
    expect_identical(desc$RemoteSha, sha)
    expect_identical(tools::md5sum(path), hash)
    expect_identical(renv::config$github.host(), "other.invalid")
    expect_true(all(startsWith(requests, paste0(base, "/"))))
  }
  cache()
  result <- run()
  expect_identical(result$packages[[1L]]$outcome, "installed", info = paste(requests, collapse = " "))
  check("A")
  head_run <- function(pin = remote$first) {
    lock$Packages$dcRemote$RemoteRef <- "HEAD"
    lock$Packages$dcRemote$RemoteSha <- pin
    renv3_update(backend = "native", prefer_binaries = FALSE, details = TRUE,
      args_update = list(project = sb$project, library = sb$library, lockfile = lock))
  }
  expect_true(.recovery_cleanup(file.path(sb$library, rec$Package)))
  expect_identical(head_run(strrep("0", 40))$packages[[1L]]$outcome, "held_back")
  expect_false(dir.exists(file.path(sb$library, rec$Package)))
  expect_identical(head_run()$packages[[1L]]$outcome, "installed")
  expect_true(paste0(base, "/repos/org/dcRemote") %in% requests)
  desc <- file.path(sb$library, rec$Package, "DESCRIPTION")
  expect_identical(as.list(read.dcf(desc)[1L, ])$RemoteRef, "main")
  expect_identical(head_run()$packages[[1L]]$outcome, "already_current")
  check("A")
  requests <- character()
  offline <- TRUE
  expect_identical(head_run()$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  offline <- FALSE
  next_sha <- remote$advance()
  expect_identical(head_run()$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  expect_false(.update_source_matches(file.path(sb$library, rec$Package), rec, NULL))
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  check("A")
  sha <- next_sha
  cache()
  public <- utils::modifyList(rec, list(RemoteHost = "api.github.com"))
  expect_false(.update_branch_tip(public, sha))
  expect_true(.update_branch_tip(rec, sha))
  expect_identical(run()$packages[[1L]]$outcome, "updated")
  check("B")
  sha <- remote$first
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  sha <- next_sha
  check("B")
  requests <- character()
  bare <- file.path(dirname(root), "dcRemote.git")
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", "main", sha)), 0L)
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  expect_identical(head_run(sha)$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  check("B")

  tag <- utils::modifyList(rec, list(RemoteRef = "v1"))
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", "v1", sha)), 0L)
  expect_null(.update_enterprise_reason(utils::modifyList(tag, list(RemoteSha = sha)), tempfile()))
  expect_false(.update_branch_tip(tag, sha))
  expect_match(.update_enterprise_reason(tag, tempfile()), "unique branch")
  expect_identical(system2("git", c("-C", shQuote(bare), "-c", "user.name=fixture",
    "-c", "user.email=f@example.invalid", "tag", "-a", "release", "-m", "test", rec$RemoteSha)), 0L)
  for (ref in c("release", "refs/tags/release")) {
    tag$RemoteRef <- ref
    expect_null(.update_enterprise_reason(tag, tempfile()))
    expect_match(.update_enterprise_reason(utils::modifyList(tag, list(RemoteSha = sha)), tempfile()),
                 "unique branch")
  }
  missing <- tempfile()
  dir.create(missing)
  on.exit(unlink(missing, recursive = TRUE), add = TRUE)
  run_missing <- function(ref) {
    lock$Packages$dcRemote$RemoteRef <- ref
    renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
      args_update = list(project = sb$project, library = missing, lockfile = lock))
  }
  for (private in c("fixture.invalid", host)) {
    lock$Packages$dcRemote$RemoteHost <- private
    offline <- TRUE
    result <- run_missing("HEAD")
    expect_identical(result$packages[[1L]]$outcome, "held_back")
    expect_length(result$attempt_log, 0L)
    expect_length(requests, 0L)
  }
  offline <- FALSE
  expect_identical(run_missing("refs/tags/v1")$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  expect_identical(run_missing("refs/tags/absent")$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  # Stale API result at the lock SHA must fail before installation.
  sha <- rec$RemoteSha
  expect_identical(run_missing("refs/heads/main")$packages[[1L]]$outcome, "held_back")
  expect_false(dir.exists(file.path(missing, rec$Package)))
  expect_gt(length(requests), 0L)
  # A tag named main now collides with the API's default branch. Even a
  # fresh install at the recorded commit must reject the ambiguous source.
  expect_identical(run_missing("HEAD")$packages[[1L]]$outcome, "held_back")
  expect_false(dir.exists(file.path(missing, rec$Package)))
  short <- substr(sha, 1L, 8L)
  expect_identical(run_missing(short)$packages[[1L]]$outcome, "installed")
  pin_path <- file.path(missing, rec$Package, "DESCRIPTION")
  expect_identical(as.list(read.dcf(pin_path)[1L, ])$RemoteRef, sha)
  expect_identical(run_missing(short)$packages[[1L]]$outcome, "already_current")
  expect_identical(.recovery_run_fixture(missing, rec$Package), "A")
  pin <- utils::modifyList(rec, list(RemoteRef = short))
  pin$RemoteSha <- paste0(short, strrep("0", 32))
  expect_match(.update_enterprise_reason(pin, pin_path), "does not match")
  expect_true(.recovery_cleanup(dirname(pin_path)))
  requests <- character()
  lookups <- 0L
  Sys.setenv(GIT_CONFIG_KEY_0 = "url.https://github.com/.insteadOf",
             GIT_CONFIG_VALUE_0 = paste0(base, "/"))
  expect_identical(run_missing("main")$packages[[1L]]$outcome, "held_back")
  expect_identical(lookups, 0L)
  expect_length(requests, 0L)
})

test_that("invalid enterprise hosts are held without echoing credentials", {
  sb <- .recovery_sandbox()
  for (host in c("user:fake-secret@fixture.invalid", "fixture.invalid:65536",
                 "fixture.invalid:0", "fixture.invalid:443/path")) {
    rec <- list(Package = "dcRemote", Version = "1.0.0", Source = "GitHub",
                RemoteType = "github", RemoteUsername = "org", RemoteRepo = "dcRemote",
                RemoteHost = host, RemoteRef = "HEAD", RemoteSha = strrep("a", 40L))
    lock <- list(Packages = list(dcRemote = rec))
    result <- renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
      args_update = list(project = sb$project, library = sb$library, lockfile = lock))
    expect_identical(result$packages[[1L]]$outcome, "held_back")
    expect_length(result$attempt_log, 0L)
    expect_false(any(grepl("fake-secret", unlist(result), fixed = TRUE)))
  }
})

test_that("private Git verification overrides a scoped redirect policy and keeps HEAD pinned", {
  skip_if(!nzchar(Sys.which("git")))
  rec <- list(Package = "dcRemote", Source = "GitHub", RemoteType = "github",
              RemoteUsername = "org", RemoteRepo = "dcRemote", RemoteHost = "Mixed.invalid",
              RemoteRef = "main", RemoteSha = strrep("a", 40))
  url <- "https://Mixed.invalid/org/dcRemote.git"
  ls_remote <- .update_ls_remote
  testthat::local_mocked_bindings(.update_ls_remote = function(git, args, config = NULL) {
    if (identical(args[1L], "--get-url")) return(ls_remote(git, args))
    policy <- system2(git, c("-c", "http.https://mixed.invalid/org/.followRedirects=true",
      config, "config", "--get-urlmatch", "http.followRedirects", shQuote(url)), stdout = TRUE)
    expect_identical(policy, "false")
    if (identical(args[1L], "--symref")) {
      return(c("ref: refs/heads/main\tHEAD", paste(rec$RemoteSha, "HEAD", sep = "\t")))
    }
    paste(rec$RemoteSha, "refs/heads/main", sep = "\t")
  })
  expect_null(.update_enterprise_reason(rec, tempfile()))
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  write.dcf(as.data.frame(rec), path)
  rec$RemoteRef <- "HEAD"
  expect_null(.update_enterprise_reason(rec, path))
  rec$RemoteSha <- strrep("b", 40)
  expect_match(.update_enterprise_reason(rec, path), "does not match")
})

test_that("literal private HEAD is current only with a verified default branch", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture()
  rec <- list(Package = "dcRemote", Version = "1.0.0", Source = "GitHub",
              RemoteType = "github", RemoteUsername = "org", RemoteRepo = "dcRemote",
              RemoteHost = "fixture.invalid:8443", RemoteRef = "HEAD", RemoteSha = remote$first)
  src <- environment(remote$advance)$src
  fields <- grep("^Remote", names(rec), value = TRUE)
  cat(paste(fields, unlist(rec[fields]), sep = ": "), file = file.path(src, "DESCRIPTION"),
      append = TRUE, sep = "\n")
  utils::install.packages(src, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  lock <- list(Packages = list(dcRemote = rec))
  run <- function() renv3_update(backend = "native", details = TRUE, prefer_binaries = FALSE,
    args_update = list(project = sb$project, library = sb$library, lockfile = lock))
  lookup <- .update_ls_remote
  offline <- FALSE
  testthat::local_mocked_bindings(.update_ls_remote = function(git, args, config = NULL) {
    if (args[1L] == "--get-url") return(lookup(git, args))
    expect_identical(args, c("--symref", shQuote("https://fixture.invalid:8443/org/dcRemote.git"), "HEAD"))
    if (offline) return(NULL)
    args[2L] <- shQuote(remote$url)
    lookup(git, args, config)
  })
  old <- options(repos = c(CRAN = .empty_repo()), renv.gitcreds.enabled = FALSE,
    renv.download.override = function(url, destfile, ...) {
      stopifnot(url == "https://fixture.invalid:8443/repos/org/dcRemote/commits/HEAD")
      writeLines(rec$RemoteSha, destfile)
      0L
    })
  on.exit(options(old), add = TRUE)
  result <- run()
  expect_identical(result$status, "complete")
  expect_identical(result$packages[[1L]]$outcome, "already_current")
  offline <- TRUE
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  offline <- FALSE
  remote$advance()
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
})
