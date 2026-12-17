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
      run <- renv3_setup(sb$project, if (locked) sb$library, snapshot = FALSE, repos = c(CRAN = fx$repo),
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
    expect_false("dcProbe" %in% names(run$phases$verify$unresolved))
    expect_identical(run$phases$verify$reused, 3L)
    expect_null(attr(pop, "target_checks"))
    expect_gt(pop$timings$verification, 0)
    expect_identical(unname(desc["RemoteSha"]), sha)
    expect_identical(unname(desc["RemoteUrl"]), url)
    expect_identical(unname(desc["RemoteSubdir"]), "dcProbe")
    rows <- stats::setNames(pop$packages, vapply(pop$packages, `[[`, "", "package"))
    expect_identical(rows$dcDep$outcome, "failed")
    expect_identical(rows$dcRight$outcome, "dependency_blocked")
    expect_match(rows$dcDep$reason, "package=owner")
    if (locked) expect_identical(tools::md5sum(path), before) else expect_false(file.exists(path))
  }

  # Exercise publication separately. Discovery withholds a conflicting locked source.
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbe",
               paste0("Remotes: dcProbe=git::", url, ":dcProbe@", sha)),
             file.path(sb$project, "DESCRIPTION"))
  lock$Packages <- fx$cases$policy$Packages["dcProbe"]
  renv::lockfile_write(lock, path)
  expect_identical(lock$Packages$dcProbe$Version, unname(desc["Version"]))
  verify <- run$phases$verify
  verify$packages_verified <- intersect(verify$packages_verified, "dcProbe")
  verify$unresolved <- list()
  fidelity <- .setup_fidelity(lock, list(verify = verify), sb$library)
  expect_identical(fidelity$summary, "different")
  repos <- c(CRAN = fx$repo)
  published <- .setup_snapshot(sb$project, sb$library, path, .setup_lock_state(path),
                               lock, verify, repos)
  expect_true(published$written, info = published$reason)
  saved <- renv::lockfile_read(path)$Packages$dcProbe
  expect_true(.policy_git(saved))
  expect_identical(saved$RemoteUrl, url)
  expect_identical(saved$RemoteSubdir, "dcProbe")
  expect_identical(saved$RemoteSha, sha)

  before <- tools::md5sum(path)
  for (snapshot in c(FALSE, TRUE)) {
    again <- renv3_setup(sb$project, sb$library, snapshot = snapshot, repos = repos,
                         prefer_binaries = FALSE)
    expect_identical(again$environment_status, "complete")
    expect_identical(again$snapshot_outcome, if (snapshot) "unchanged" else "skipped")
    expect_identical(again$phases$restore$attempts, 0L)
    expect_identical(tools::md5sum(path), before)
    expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "private")
  }

  # Only the client is requested. Its private dependency has a public namesake.
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbeUser"),
             file.path(sb$project, "DESCRIPTION"))
  lock$Packages <- list(dcProbe = saved, dcABefore = fx$cases$consistent$Packages$dcABefore)
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  for (operation in c("populate", "setup")) {
    target <- file.path(sb$root, operation)
    dir.create(target)
    run <- if (operation == "populate") {
      renv3_populate(sb$project, target, packages = "dcProbeUser", prefer_binaries = FALSE)
    } else {
      renv3_setup(sb$project, target, packages = "dcProbeUser", prefer_binaries = FALSE,
                  snapshot = FALSE)
    }
    expect_identical(run$status, "complete")
    expect_identical(.recovery_run_fixture(target, "dcProbeUser"), "1.0.0")
    expect_identical(.recovery_run_fixture(target, "dcProbe"), "private")
    expect_identical(read.dcf(file.path(target, "dcProbe", "DESCRIPTION"))[1L, "RemoteSha"][[1L]], sha)
    expect_false(dir.exists(file.path(target, "dcABefore")))
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("reading requirements does not try to resolve unlabelled remotes", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbe",
               "Remotes: private/mono"), file.path(sb$project, "DESCRIPTION"))
  testthat::local_mocked_bindings(.remote_plan = function(...) stop("unexpected lookup"))
  expect_null(.populate_requirements(sb$project, NULL)$remotes)
})

test_that("an ambiguous unnamed remote preserves named conflicts in fully locked projects", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$right
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcDep, dcRight",
               "Remotes: dcDep=team/private, team/unreachable"), file.path(sb$project, "DESCRIPTION"))
  resolve <- .remote_record
  testthat::local_mocked_bindings(.remote_record = function(project, spec, package = NULL, locked = NULL) {
    if (!is.null(locked)) resolve(project, spec, package, locked)
  })
  result <- renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_false(identical(result$status, "complete"))
  expect_length(result$scan$requested, 0L)
  expect_setequal(names(result$scan$unresolved), c("Remotes", "dcDep", "dcRight"))
  expect_identical(result$attempts, 0L)
  expect_false(any(dir.exists(file.path(sb$library, c("dcDep", "dcRight")))))
  expect_identical(tools::md5sum(path), before)
})

test_that("unlocked setup never updates an installed public namesake after remote failure", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  previous <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = sb$library)
  library <- renv::paths$library(project = sb$project)
  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  utils::install.packages("dcUp", lib = library, repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcUp", "Remotes: dcUp=team/private"),
             file.path(sb$project, "DESCRIPTION"))
  testthat::local_mocked_bindings(.remote_record = function(...) NULL)
  run <- renv3_setup(sb$project, snapshot = FALSE, repos = c(CRAN = fx$new), update = TRUE, prefer_binaries = FALSE)
  expect_false(identical(run$status, "complete"))
  expect_identical(run$phases$populate$scan$remote_packages, "dcUp")
  expect_identical(run$phases$update$attempts, 0L)
  expect_identical(.recovery_run_fixture(run$library, "dcUp"), "1.0.0")
  expect_false(file.exists(run$lockfile))
})

test_that("explicit Git tags require matching refs on locked commits", {
  remote <- list(type = "git", url = "https://example.invalid/team/repo.git", ref = "v2.0")
  pin <- list(Source = "git", RemoteUrl = remote$url, RemoteSha = strrep("a", 40L))
  expect_false(.remote_matches(pin, remote))
  pin$RemoteRef <- "v1.0"
  expect_false(.remote_matches(pin, remote))
  pin$RemoteRef <- "v2.0"
  expect_true(.remote_matches(pin, remote))
  remote$ref <- "aaaaaaa"
  expect_true(.remote_matches(pin, remote))
  remote$ref <- strrep("b", 40L)
  expect_false(.remote_matches(pin, remote))
})

test_that("declared recommended forks need a project installation at the requested commit", {
  sb <- .recovery_sandbox()
  recommended <- rownames(utils::installed.packages(lib.loc = .Library, priority = "recommended"))
  skip_if_not(length(recommended) > 0L)
  pkg <- recommended[1L]
  sha <- strrep("a", 40L)
  writeLines(c("Package: demo", "Version: 1.0", paste("Imports:", pkg, ", stats"),
               paste0("Remotes: ", pkg, "=team/fork@", sha, ", stats=team/stats@", sha)),
             file.path(sb$project, "DESCRIPTION"))
  testthat::local_mocked_bindings(.remote_record = function(project, spec, package) {
    list(Package = package, Version = "1.0.0", Source = "git", RemoteSha = sha)
  })
  lock <- list(R = list(Repositories = list(CRAN = .empty_repo())), Packages = list())
  scan <- .restore_scan(sb$project, lock, sb$library)
  expect_identical(scan$requested, pkg)
  expect_identical(scan$records[[pkg]]$RemoteSha, sha)
  phases <- list(populate = list(scan = list(remote_packages = pkg)))
  requirements <- .populate_requirements(sb$project, NULL)
  result <- .setup_verify(phases, sb$library, requirements)
  expect_identical(result$checked, 1L)
  expect_match(result$unresolved[[pkg]], "Git commit")
})

test_that("init and unlocked population discover Remotes dependencies only through the selected mirror", {
  skip_on_cran()
  skip_if_not("enrich" %in% names(formals(renv::record)))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  remote <- .recovery_git_fixture()
  vars <- c("RENV_PATHS_LIBRARY", "GIT_ALLOW_PROTOCOL")
  prior <- Sys.getenv(vars, unset = NA)
  on.exit({
    Sys.unsetenv(vars)
    if (any(!is.na(prior))) do.call(Sys.setenv, as.list(prior[!is.na(prior)]))
  }, add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file")
  original <- c(CRAN = .recovery_file_url(sb$root))
  mirror <- c(CRAN = fx$repo)
  calls <- character()
  available <- utils::available.packages
  testthat::local_mocked_bindings(available.packages = function(...) {
    args <- list(...)
    calls <<- c(calls, args$repos, args$contriburl)
    available(...)
  }, .package = "utils")
  old <- options(repos = original, renv.config.repos.override = mirror,
                 renv.download.override = function(url, ...) {
                   calls <<- c(calls, url)
                   utils::download.file(url, ...)
                 })
  on.exit(options(old), add = TRUE)

  for (locked in c(FALSE, TRUE)) {
    project <- tempfile(tmpdir = sb$root)
    dir.create(project)
    Sys.setenv(RENV_PATHS_LIBRARY = tempfile(tmpdir = sb$root))
    path <- renv::paths$lockfile(project = project)
    pkg <- if (locked) "dcABefore" else "dcZAfter"
    writeLines(c("Package: demo", "Version: 1.0", paste("Imports: dcRemote,", pkg),
                 paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
               file.path(project, "DESCRIPTION"))
    if (locked) {
      lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(original)),
                   Packages = list())
      renv::lockfile_write(lock, path)
      before <- tools::md5sum(path)
    }
    calls <- character()
    result <- if (locked) {
      renv3_init(project, snapshot = FALSE, details = TRUE, prefer_binaries = FALSE)
    } else renv3_populate(project, prefer_binaries = FALSE)
    expect_true(fx$repo %in% calls)
    expect_false(any(startsWith(calls, unname(original))))
    expect_identical(result$status, "complete")
    library <- renv::paths$library(project = project)
    expect_identical(.recovery_run_fixture(library, pkg), "1.0.0")
    expect_identical(.recovery_run_fixture(library, "dcRemote"), "A")
    desc <- read.dcf(file.path(library, pkg, "DESCRIPTION"))
    expect_identical(unname(desc[1L, "RemoteRepos"]), fx$repo)
    if (locked) expect_identical(tools::md5sum(path), before) else expect_false(file.exists(path))
  }
})

test_that("population reports locked remote conflicts only for reached dependencies", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  lock <- .recovery_fixture()$cases$policy
  lock$Packages <- lock$Packages[c("dcProbe", "dcDep", "dcRight")]
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbe, dcDep",
               "Remotes: dcProbe=team/private, dcDep=team/other"),
             file.path(sb$project, "DESCRIPTION"))
  populate <- function(roots) {
    renv3_populate(sb$project, sb$library, lock, packages = roots, prefer_binaries = FALSE)
  }
  empty <- populate(character())
  expect_identical(empty$status, "complete")
  expect_length(empty$packages, 0L)
  expect_length(empty$scan$unresolved, 0L)
  run <- populate(c("dcProbeUser", "dcABefore"))
  expect_identical(run$status, "partial")
  expect_setequal(names(run$scan$unresolved), c("dcProbe", "dcProbeUser"))
  rows <- stats::setNames(run$packages, vapply(run$packages, `[[`, "", "package"))
  expect_identical(rows$dcProbe$outcome, "failed")
  expect_identical(rows$dcProbeUser$outcome, "dependency_blocked")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_false(any(dir.exists(file.path(sb$library, c("dcProbe", "dcProbeUser", "dcDep", "dcRight")))))
})
