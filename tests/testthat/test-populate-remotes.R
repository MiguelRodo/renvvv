test_that("named private Git dependencies are isolated from repository namesakes", {
  skip_on_cran()
  skip_if_not(nzchar(Sys.which("git")))
  skip_if_not("enrich" %in% names(formals(renv::record)))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  repo <- file.path(sb$root, "mono")
  dir.create(repo)
  stopifnot(file.copy(file.path(fx$workspace, "dcProbe"), repo, recursive = TRUE))
  writeLines('fixture <- function() "private"', file.path(repo, "dcProbe", "R", "fixture.R"))
  git <- function(...) system2("git", c("-C", shQuote(repo), ...), stdout = TRUE)
  git("init", "-q")
  git("add", ".")
  git("-c", "user.name=fixture", "-c", "user.email=test@example.invalid", "commit", "-qm", "pin")
  sha <- git("rev-parse", "HEAD")
  writeLines('fixture <- function() "changed"', file.path(repo, "dcProbe", "R", "fixture.R"))
  git("-c", "user.name=fixture", "-c", "user.email=test@example.invalid", "commit", "-qam", "later")
  url <- "https://example.invalid/user/mono.git"
  vars <- c("GIT_CONFIG_COUNT", "GIT_CONFIG_KEY_0", "GIT_CONFIG_VALUE_0", "GIT_ALLOW_PROTOCOL",
            "GIT_TERMINAL_PROMPT", "RENV_PATHS_LIBRARY")
  previous <- Sys.getenv(vars, unset = NA)
  on.exit({
    Sys.unsetenv(vars)
    if (any(!is.na(previous))) do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
  }, add = TRUE)
  Sys.setenv(GIT_CONFIG_COUNT = "1", GIT_CONFIG_KEY_0 = paste0("url.", .recovery_file_url(repo), ".insteadOf"),
             GIT_CONFIG_VALUE_0 = url, GIT_ALLOW_PROTOCOL = "file", GIT_TERMINAL_PROMPT = "0",
             RENV_PATHS_LIBRARY = file.path(sb$root, "new-library"))
  writeLines(c("Package: demo", "Version: 1.0",
               "Imports: dcProbe, dcProbeUser, dcDep, dcRight, dcABefore, dcZAfter",
               paste0("Remotes: dcProbe=git::", url, ":dcProbe@", sha, ","),
               paste0("  dcDep=git::https://example.invalid/user/absent.git@", sha, ","),
               "  dcABefore=git::https://user:fake-secret@example.invalid/user/repo.git"),
             file.path(sb$project, "DESCRIPTION"))
  lookups <- character()
  lookup <- .scan_cached
  testthat::local_mocked_bindings(.scan_cached = function(pkg, ...) {
    lookups <<- c(lookups, pkg)
    lookup(pkg, ...)
  })
  # A stale public namesake and its client must also be withheld in the locked phase.
  lock <- fx$cases$right
  path <- file.path(sb$project, "renv.lock")
  for (locked in c(FALSE, TRUE)) {
    if (locked) {
      renv::lockfile_write(lock, path)
      before <- tools::md5sum(path)
    }
    output <- capture.output(messages <- capture.output(
      run <- renv3_setup(sb$project, if (locked) sb$library, repos = c(CRAN = fx$repo),
                         prefer_binaries = FALSE), type = "message"
    ))
    expect_false(any(grepl("fake-secret", c(output, messages, unlist(run)))))
    expect_false(any(c("dcDep", "dcProbe", "dcABefore") %in% lookups))
    pop <- run$phases$populate
    expect_identical(run$status, "partial", info = paste(c(messages, unlist(pop$scan$unresolved)), collapse = "\n"))
    expect_identical(.recovery_run_fixture(run$library, "dcProbe"), "private")
    expect_identical(.recovery_run_fixture(run$library, "dcProbeUser"), "1.0.0")
    expect_identical(.recovery_run_fixture(run$library, "dcZAfter"), "1.0.0")
    expect_false(any(dir.exists(file.path(run$library, c("dcDep", "dcRight", "dcABefore")))))
    desc <- read.dcf(file.path(run$library, "dcProbe", "DESCRIPTION"))[1L, ]
    expect_identical(unname(desc["RemoteSha"]), sha)
    expect_identical(unname(desc["RemoteUrl"]), url)
    expect_identical(unname(desc["RemoteSubdir"]), "dcProbe")
    rows <- stats::setNames(pop$packages, vapply(pop$packages, `[[`, "", "package"))
    expect_identical(rows$dcDep$outcome, "failed")
    expect_identical(rows$dcRight$outcome, "dependency_blocked")
    expect_match(rows$dcDep$reason, "package=owner")
    if (locked) expect_identical(tools::md5sum(path), before) else expect_false(file.exists(path))
  }
})

test_that("reading requirements does not try to resolve unlabelled remotes", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbe",
               "Remotes: private/mono"), file.path(sb$project, "DESCRIPTION"))
  testthat::local_mocked_bindings(.remote_plan = function(...) stop("unexpected lookup"))
  expect_null(.populate_requirements(sb$project, NULL)$remotes)
})
