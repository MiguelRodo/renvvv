test_that("GitHub Enterprise port and subdirectory survive a same-version branch advance", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture(subdir = "packages/dcRemote")
  host <- "127.0.0.1:8443"
  base <- paste0("https://", host)
  protocol <- Sys.getenv("GIT_ALLOW_PROTOCOL", unset = NA)
  on.exit(if (is.na(protocol)) Sys.unsetenv("GIT_ALLOW_PROTOCOL") else
    Sys.setenv(GIT_ALLOW_PROTOCOL = protocol), add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file", GIT_CONFIG_VALUE_0 = paste0(base, "/org/"))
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
    stopifnot(startsWith(url, prefix))
    endpoint <- substring(url, nchar(prefix) + 1L)
    if (endpoint == "commits/main") {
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
  sha <- remote$advance()
  cache()
  public <- utils::modifyList(rec, list(RemoteHost = "api.github.com"))
  expect_false(.update_branch_tip(public, sha))
  expect_true(.update_branch_tip(rec, sha))
  expect_identical(run()$packages[[1L]]$outcome, "updated")
  check("B")
  requests <- character()
  bare <- file.path(dirname(root), "dcRemote.git")
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", "main", sha)), 0L)
  expect_identical(run()$packages[[1L]]$outcome, "held_back")
  expect_length(requests, 0L)
  check("B")

  tag <- utils::modifyList(rec, list(RemoteRef = "v1"))
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", "v1", sha)), 0L)
  expect_null(.update_enterprise_reason(utils::modifyList(tag, list(RemoteSha = sha)), tempfile()))
  expect_false(.update_branch_tip(tag, sha))
  expect_match(.update_enterprise_reason(tag, tempfile()), "unique branch")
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
