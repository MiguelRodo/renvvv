# Staged recovery regressions, ported from MiguelRodo/DevContainerFeatures#333
# (test/_global/renv-cache-recovery.sh) onto deterministic local repositories.

.recovery_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("pkgload")
}

.recovery_rows <- function(result) {
  stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
}

# Restore through the public API from a working directory without a lockfile.
.recovery_restore_public <- function(sb, lock, ...) {
  old <- setwd(sb$root)
  on.exit(setwd(old))
  suppressMessages(renvvv_restore(
    args_restore = list(lockfile = lock, library = sb$library, project = sb$project),
    details = TRUE, ...
  ))
}

.recovery_write_lock <- function(lock, path) {
  renv::lockfile_write(lock, path)
  unname(tools::md5sum(path))
}

test_that("exact native recovery installs independent packages around a conflict", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock_path <- file.path(sb$project, "renv.lock")
  before <- .recovery_write_lock(fx$cases$incompatible, lock_path)
  old_libpaths <- .libPaths()
  old_pak <- getOption("renv.config.pak.enabled")

  result <- .recovery_restore_public(sb, lock_path, backend = "native")
  rows <- .recovery_rows(result)

  expect_identical(result$status, "partial")
  expect_identical(result$selected_backend, "native")
  for (pkg in c("dcABefore", "dcDep", "dcRight", "dcZAfter")) {
    expect_identical(rows[[pkg]]$recovery$state, "exact", info = pkg)
    expect_identical(rows[[pkg]]$usability$loadability, "loadable", info = pkg)
    expect_identical(rows[[pkg]]$lockfile_match, "match", info = pkg)
  }
  expect_identical(rows$dcLeft$lockfile_match, "missing")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
  expect_identical(rows$dcLeft$outcome, "missing")
  expect_false(file.exists(file.path(sb$library, "dcLeft")))
  strategies <- vapply(result$attempt_log, `[[`, "", "strategy")
  expect_identical(strategies, c("batch", "native_fallback"))
  expect_identical(unname(tools::md5sum(lock_path)), before)
  expect_identical(.libPaths(), old_libpaths)
  expect_identical(getOption("renv.config.pak.enabled"), old_pak)
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
})

test_that("broken, missing and blocked packages do not stop independent ones", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  result <- .recovery_restore_public(sb, fx$cases$failures, backend = "native")
  rows <- .recovery_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$dcABefore$recovery$state, "exact")
  expect_identical(rows$dcZAfter$recovery$state, "exact")
  for (pkg in c("dcMissing", "dcBlocked", "dcBroken")) {
    expect_identical(rows[[pkg]]$outcome, "missing", info = pkg)
    expect_false(file.exists(file.path(sb$library, pkg)), info = pkg)
  }
})

test_that("recovery retains a working dependency instead of replacing it", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  .recovery_restore_public(sb, fx$cases$left, backend = "native")
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")

  result <- .recovery_restore_public(sb, fx$cases$incompatible, backend = "native",
                                     split_depth = 0L)
  rows <- .recovery_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$dcDep$recovery$publication, "retained")
  expect_identical(rows$dcDep$recovery$state, "different@1.0.0")
  expect_identical(rows$dcDep$outcome, "failed_retained")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_false(file.exists(file.path(sb$library, "dcRight")))
})

test_that("a matching version from another repository is never exact", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  .recovery_restore_public(sb, fx$cases$right, backend = "native")
  lock <- fx$cases$right
  lock$R$Repositories <- list(CRAN = "file:///different-recovery-origin")
  for (relaxed in c(FALSE, TRUE)) {
    result <- .recovery_restore_public(sb, lock, backend = "native", relaxed = relaxed)
    rows <- .recovery_rows(result)
    expect_identical(rows$dcDep$recovery$state, "unverified", info = relaxed)
    expect_identical(rows$dcDep$outcome, "unverified", info = relaxed)
    expect_identical(result$status, "failed", info = relaxed)
  }
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
})

test_that("invalid configuration is fatal before any installation", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- fx$cases$consistent
  lock$Python <- list(Version = "3.12.0")
  expect_error(.recovery_restore_public(sb, lock, relaxed = TRUE), "does not support")
  lock <- fx$cases$consistent
  lock$R$Repositories <- list(CRAN = "relative-path")
  expect_error(.recovery_restore_public(sb, lock, relaxed = TRUE), "named repository URLs")
  expect_error(.recovery_restore_public(sb, fx$cases$consistent, backend = "native",
                                        split_depth = 4L), "integer from 0 to 3")
  expect_error(.recovery_restore_public(sb, fx$cases$consistent, backend = "native",
                                        skip_incompatible = TRUE), "relaxed")
  dir.create(file.path(sb$library, ".renvvv-recovery"))
  expect_error(.recovery_restore_public(sb, fx$cases$consistent, backend = "native"),
               "Cannot lock the target library")
  unlink(file.path(sb$library, ".renvvv-recovery"), recursive = TRUE)
  expect_identical(list.files(sb$library), character())
})

test_that("an out-of-scope lockfile uses the standard restore with the backend", {
  .recovery_skip()
  lock <- list(
    R = list(Version = as.character(getRversion()),
             Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(praise = list(Package = "praise", Version = "1.0.0", Source = "GitHub",
                                  RemoteType = "github", RemoteUsername = "rladies",
                                  RemoteRepo = "praise"))
  )
  expect_identical(
    tryCatch(.recovery_scope(lock, required = TRUE), error = conditionMessage),
    "Recovery requires repository records and their locked dependencies: praise"
  )
  staged <- suppressMessages(.recovery_restore(
    list(requested = "native", selected = "native"), relaxed = FALSE,
    skip_incompatible = FALSE, split_depth = 3L, skip = character(), non_github = TRUE,
    prefer_cache = FALSE, transactional = FALSE, args_restore = list(lockfile = lock),
    ncpus = NULL, details = TRUE
  ))
  expect_null(staged)
})

test_that("relaxed restore substitutes a same-repository version and says so", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock_path <- file.path(sb$project, "renv.lock")
  before <- .recovery_write_lock(fx$cases$unavailable, lock_path)

  exact <- .recovery_restore_public(sb, lock_path, backend = "native")
  expect_identical(exact$status, "failed")
  expect_false(file.exists(file.path(sb$library, "dcABefore")))

  relaxed <- .recovery_restore_public(sb, lock_path, backend = "native", relaxed = TRUE)
  rows <- .recovery_rows(relaxed)
  expect_identical(relaxed$status, "partial")
  expect_identical(rows$dcABefore$recovery$state, "different@1.0.0")
  expect_identical(rows$dcABefore$outcome, "substituted")
  expect_identical(rows$dcABefore$usability$loadability, "loadable")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(unname(tools::md5sum(lock_path)), before)
})

test_that("prewarming caches both sides of a conflict without a project library", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE)
  result <- suppressMessages(renvvv_prewarm(fx$cases$build_policy, backend = "native",
                                            project = sb$project))
  states <- vapply(result$packages, `[[`, "", "state")
  names(states) <- vapply(result$packages, `[[`, "", "package")
  expect_identical(result$operation, "prewarm")
  expect_identical(result$selected_backend, "native")
  expect_identical(unname(states[c("dcDep", "dcLeft", "dcLinker", "dcProbe")]), rep("exact", 4L))
  expect_true("dcDep@1.0.0" %in% result$additional_records)
  expect_identical(list.files(sb$library), character())
  cached <- function(pkg, version) {
    length(Sys.glob(file.path(renv::paths$cache(), pkg, version, "*", pkg))) > 0L
  }
  expect_true(cached("dcDep", "1.0.0"))
  expect_true(cached("dcDep", "2.0.0"))
  expect_true(cached("dcLeft", "1.0.0"))
})

test_that("skip_incompatible changes publication only, offline over a shared cache", {
  .recovery_skip()
  fx <- .recovery_fixture()
  shared <- .recovery_sandbox()
  old <- setwd(shared$root)
  on.exit(setwd(old), add = TRUE)
  suppressMessages(renvvv_prewarm(fx$cases$build_policy, backend = "native",
                                  project = shared$project))
  suppressMessages(renvvv_prewarm(fx$cases$consistent, backend = "native",
                                  project = shared$project))
  repo <- file.path(fx$workspace, "repo")
  hidden <- paste0(repo, ".offline")
  stopifnot(file.rename(repo, hidden))
  on.exit(file.rename(hidden, repo), add = TRUE)
  cache_state <- function() {
    files <- list.files(shared$cache, recursive = TRUE, all.files = TRUE, full.names = TRUE)
    tools::md5sum(files)
  }
  cache_before <- cache_state()
  marker <- file.path(shared$root, "probe-origins.log")
  results <- list()
  for (policy in c("permissive", "skip")) {
    sb <- .recovery_sandbox(cache = shared$cache)
    entry <- function(pkg) {
      Sys.glob(file.path(renv::paths$cache(), pkg, "1.0.0", "*", pkg))[1L]
    }
    stopifnot(.recovery_link(entry("dcLeft"), file.path(sb$library, "dcLeft")),
              .recovery_link(entry("dcMixed"), file.path(sb$library, "dcMixed")),
              file.copy(entry("dcProbe"), sb$library, recursive = TRUE))
    path <- file.path(sb$library, "dcProbe", "DESCRIPTION")
    desc <- as.data.frame(read.dcf(path))
    desc$Repository <- desc$RemoteRepos <- "file:///wrong-probe-origin"
    write.dcf(desc, path)
    Sys.setenv(DC_PROBE_MARKER = marker)
    results[[policy]] <- .recovery_restore_public(
      sb, fx$cases$policy, backend = "native", relaxed = TRUE,
      skip_incompatible = policy == "skip"
    )
    results[[paste0(policy, "_library")]] <- sb$library
  }
  expect_identical(cache_state(), cache_before)
  expect_false(file.exists(marker) && any(grepl("wrong-probe-origin", readLines(marker))))
  for (policy in c("permissive", "skip")) {
    result <- results[[policy]]
    rows <- .recovery_rows(result)
    expect_identical(result$status, "partial", info = policy)
    expect_identical(result$recovery$cache[c("identities", "locked", "total")],
                     list(identities = 9L, locked = 8L, total = 10L), info = policy)
    expect_identical(rows$dcABefore$recovery$publication, "installed", info = policy)
    expect_identical(rows$dcABefore$outcome, "substituted", info = policy)
    expect_identical(rows$dcMissing$recovery$publication, "missing", info = policy)
    expect_identical(rows$dcLeft$recovery$publication, "retained", info = policy)
    expect_identical(rows$dcLeft$usability$dependencies, "incompatible", info = policy)
    expect_identical(rows$dcLeft$usability$loadability, "unloadable", info = policy)
    issue <- rows$dcLeft$usability$issues[[1L]]
    expect_identical(issue[c("dependency", "operator", "required_version", "actual_version")],
                     list(dependency = "dcDep", operator = "==", required_version = "1.0.0",
                          actual_version = "2.0.0"), info = policy)
    expect_identical(as.character(issue$matching_cached_versions), "1.0.0", info = policy)
    expect_identical(rows$dcProbe$recovery$origin, "unverified", info = policy)
    expect_identical(rows$dcProbe$usability$loadability, "unverified", info = policy)
    expect_identical(rows$dcProbeUser$recovery$publication, "skipped", info = policy)
    expect_identical(rows$dcProbeUser$usability$dependency_origins, "unverified", info = policy)
    expect_identical(rows$dcMixed$usability$dependencies, "incompatible", info = policy)
    expect_identical(rows$dcMixed$usability$dependency_origins, "unverified", info = policy)
    expect_identical(rows$dcMixed$recovery$state, "unverified", info = policy)
    expect_identical(.recovery_run_fixture(results[[paste0(policy, "_library")]], "dcRight"),
                     "1.0.0", info = policy)
  }
  permissive <- .recovery_rows(results$permissive)
  skip <- .recovery_rows(results$skip)
  expect_identical(permissive$dcLinker$recovery$publication, "installed")
  expect_identical(permissive$dcLinker$usability$loadability, "loadable")
  expect_identical(permissive$dcLeftUser$recovery$publication, "installed")
  expect_identical(permissive$dcLeftUser$usability$loadability, "unloadable")
  expect_identical(skip$dcLinker$recovery$publication, "skipped")
  expect_identical(skip$dcLeftUser$recovery$publication, "skipped")
  expect_identical(skip$dcLeftUser$outcome, "skipped_incompatible")
  expect_identical(results$permissive$recovery$publication,
                   list(installed = 5L, retained = 3L, skipped = 1L, missing = 1L))
  expect_identical(results$skip$recovery$publication,
                   list(installed = 3L, retained = 3L, skipped = 3L, missing = 1L))
})

test_that("each record's origin is its own named repository", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  extra <- file.path(sb$root, "extra", "src", "contrib")
  dir.create(extra, recursive = TRUE)
  stopifnot(file.copy(file.path(fx$workspace, "repo", "src", "contrib", "dcZAfter_1.0.0.tar.gz"),
                      extra))
  tools::write_PACKAGES(extra, type = "source")
  lock <- fx$cases$consistent
  lock$R$Repositories$EXTRA <- .recovery_file_url(file.path(sb$root, "extra"))
  lock$Packages$dcZAfter$Repository <- "EXTRA"
  result <- .recovery_restore_public(sb, lock, backend = "native")
  rows <- .recovery_rows(result)
  expect_identical(result$status, "complete")
  expect_identical(rows$dcZAfter$recovery$origin, "verified")
  installed <- read.dcf(file.path(sb$library, "dcZAfter", "DESCRIPTION"))[1L, ]
  installed_origin <- if ("RemoteRepos" %in% names(installed)) installed[["RemoteRepos"]] else
    installed[["Repository"]]
  expect_identical(sub("/+$", "", installed_origin), lock$R$Repositories$EXTRA)

  # The same version from the other named repository is not that record's origin.
  lock$Packages$dcABefore$Repository <- "EXTRA"
  rows <- .recovery_rows(.recovery_restore_public(sb, lock, backend = "native"))
  expect_identical(rows$dcABefore$recovery$state, "unverified")
})

.recovery_pak_engine <- function() {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  if (!nzchar(store)) skip("Set RENVVV_TEST_PAK_ENGINE to a verified cache-aware renv engine store")
  engine <- Sys.glob(file.path(store, "*", "engine-*"))
  if (!length(engine)) skip("No verified engine in RENVVV_TEST_PAK_ENGINE")
  skip_if_not_installed("callr")
  skip_if_not_installed("pak", "0.11.2")
  engine[[1L]]
}

# Run the public API in a fresh process whose renv is the cache-aware engine.
.recovery_with_engine <- function(engine, fun, args) {
  callr::r(function(engine, package, fun, args) {
    .libPaths(c(engine, .libPaths()))
    pkgload::load_all(package, quiet = TRUE, export_all = TRUE, helpers = FALSE)
    source(file.path(package, "tests", "testthat", "helper-recovery-fixture.R"))
    suppressMessages(do.call(fun, args))
  }, list(engine, normalizePath(testthat::test_path("..", "..")), fun, args),
  env = c(callr::rcmd_safe_env(), RENV_CONFIG_PAK_ENABLED = NA_character_))
}

test_that("pak recovery partitions by repository metadata, then falls back to native", {
  .recovery_skip()
  engine <- .recovery_pak_engine()
  fx <- .recovery_fixture(wide = TRUE)
  out <- .recovery_with_engine(engine, function(lock) {
    sb <- .recovery_sandbox()
    old <- setwd(sb$root)
    on.exit(setwd(old), add = TRUE)
    result <- renvvv_restore(args_restore = list(lockfile = lock, library = sb$library),
                             details = TRUE, backend = "auto")
    list(result = result, renv = as.character(utils::packageVersion("renv")),
         dep = .recovery_run_fixture(sb$library, "dcDep"))
  }, list(fx$cases$multiple))
  result <- out$result
  rows <- .recovery_rows(result)
  states <- vapply(rows, function(row) row$recovery$state, "")
  expect_identical(result$selected_backend, "pak")
  expect_identical(sum(states == "exact"), 11L)
  expect_setequal(names(states)[states != "exact"],
                  c("dcLeft", "dcOtherBad", "dcOverlap", "dcBlockedBoth"))
  log <- result$attempt_log
  backends <- vapply(log, `[[`, "", "backend")
  strategies <- vapply(log, `[[`, "", "strategy")
  expect_identical(sum(backends == "pak"), 2L)
  expect_identical(strategies[backends == "pak"], c("batch", "partition"))
  expect_true(all(strategies[backends == "renv"] == "native_fallback"))
  expect_identical(out$dep, "2.0.0")
})

.recovery_update_public <- function(sb, fx, ...) {
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$new))
  on.exit({
    setwd(old)
    options(old_repos)
  })
  suppressMessages(renvvv_update(
    args_update = list(project = sb$project, library = sb$library),
    details = TRUE, prefer_binaries = FALSE, ...
  ))
}

.recovery_check_update <- function(result, sb, lock_md5) {
  rows <- .recovery_rows(result)
  expect_identical(result$status, "partial")
  expect_identical(rows$dcUp$outcome, "updated")
  expect_identical(rows$dcUp$after$version, "2.0.0")
  expect_identical(rows$dcUp$usability$loadability, "loadable")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  # A failed upgrade retains the previous working installation.
  expect_identical(rows$dcFail$outcome, "failed_retained")
  expect_identical(rows$dcFail$after$version, "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcFail"), "1.0.0")
  expect_identical(rows$dcStay$outcome, "already_current")
  expect_identical(rows$dcAbsent$outcome, "installed")
  expect_identical(.recovery_run_fixture(sb$library, "dcAbsent"), "1.0.0")
  # A newer installed version is never requested, so never downgraded.
  expect_identical(.recovery_run_fixture(sb$library, "dcNew"), "3.0.0")
  requested <- unlist(lapply(result$attempt_log, `[[`, "packages"))
  expect_false(any(c("dcStay", "dcNew", "renv") %in% requested))
  expect_identical(rows$renv$outcome, "skipped")
  expect_false(file.exists(file.path(sb$library, "renv")))
  expect_identical(unname(tools::md5sum(file.path(sb$project, "renv.lock"))), lock_md5)
}

test_that("native update recovery keeps failed upgrades and installs absent identities", {
  .recovery_skip()
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  lock_md5 <- unname(tools::md5sum(.recovery_update_project(sb, fx)))
  old_snapshot <- getOption("renv.config.auto.snapshot")
  result <- .recovery_update_public(sb, fx, backend = "native")
  .recovery_check_update(result, sb, lock_md5)
  expect_identical(result$selected_backend, "native")
  expect_identical(as.character(result$effective_backends), "renv")
  strategies <- vapply(result$attempt_log, `[[`, "", "strategy")
  expect_identical(strategies[[1L]], "batch")
  expect_true("native_fallback" %in% strategies)
  expect_identical(getOption("renv.config.auto.snapshot"), old_snapshot)

  # Repeating the update re-requests only the still-failing upgrade.
  again <- .recovery_update_public(sb, fx, backend = "native")
  requested <- unique(unlist(lapply(again$attempt_log, `[[`, "packages")))
  expect_identical(requested, "dcFail")
})

test_that("pak update recovery bisects, falls back to native and keeps failures", {
  .recovery_skip()
  engine <- .recovery_pak_engine()
  fx <- .recovery_update_fixture()
  out <- .recovery_with_engine(engine, function(fx) {
    sb <- .recovery_sandbox()
    lock_md5 <- unname(tools::md5sum(.recovery_update_project(sb, fx)))
    old <- setwd(sb$root)
    on.exit(setwd(old), add = TRUE)
    options(repos = c(CRAN = fx$new))
    result <- renvvv_update(args_update = list(project = sb$project, library = sb$library),
                            details = TRUE, prefer_binaries = FALSE, backend = "auto")
    list(result = result, sb = sb, lock_md5 = lock_md5,
         lock_now = unname(tools::md5sum(file.path(sb$project, "renv.lock"))),
         run = vapply(c("dcUp", "dcFail", "dcAbsent", "dcNew"), function(p) {
           .recovery_run_fixture(sb$library, p)
         }, ""))
  }, list(fx))
  result <- out$result
  rows <- .recovery_rows(result)
  expect_identical(result$selected_backend, "pak")
  expect_identical(unname(out$run), c("2.0.0", "1.0.0", "1.0.0", "3.0.0"))
  expect_identical(rows$dcUp$outcome, "updated")
  expect_identical(rows$dcFail$outcome, "failed_retained")
  expect_identical(rows$dcStay$outcome, "already_current")
  expect_identical(out$lock_now, out$lock_md5)
  backends <- vapply(result$attempt_log, `[[`, "", "backend")
  expect_identical(backends[[1L]], "pak")
  expect_true("renv" %in% backends)
  requested <- unlist(lapply(result$attempt_log, `[[`, "packages"))
  expect_false(any(c("dcStay", "dcNew", "renv") %in% requested))
})

test_that("restore_and_update forwards the backend and continues after a partial restore", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  renv::lockfile_write(fx$cases$incompatible, file.path(sb$project, "renv.lock"))
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$repo))
  on.exit({
    setwd(old)
    options(old_repos)
  }, add = TRUE)
  result <- suppressMessages(renvvv_restore_and_update(
    args_restore = list(project = sb$project, library = sb$library),
    args_update = list(project = sb$project, library = sb$library),
    details = TRUE, prefer_binaries = FALSE, backend = "native"
  ))
  expect_identical(result$operation, "restore_and_update")
  expect_identical(result$phases$restore$status, "partial")
  expect_identical(result$phases$restore$selected_backend, "native")
  expect_identical(result$phases$update$selected_backend, "native")
  rows <- .recovery_rows(result$phases$update)
  expect_identical(rows$dcRight$outcome, "already_current")
  # The update phase still retried the identity the exact restore could not provide.
  expect_true("dcLeft" %in% unlist(lapply(result$phases$update$attempt_log, `[[`, "packages")))
})
