# Staged recovery regressions, ported from MiguelRodo/DevContainerFeatures#333
# (test/_global/renv-cache-recovery.sh) onto deterministic local repositories.

.recovery_skip <- function(extended = TRUE) {
  # The extended regression matrix builds and installs many local packages.
  # Keep representative native failure and update tests in CRAN checks.
  if (extended) skip_on_cran()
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
  # The conflict is named and the other packages are already verified.
  expect_identical(strategies, "batch")
  expect_identical(unname(tools::md5sum(lock_path)), before)
  expect_identical(.libPaths(), old_libpaths)
  expect_identical(getOption("renv.config.pak.enabled"), old_pak)
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
})

test_that("broken, missing and blocked packages do not stop independent ones", {
  .recovery_skip(extended = FALSE)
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

test_that("a replacement that would break a working package is rolled back", {
  .recovery_skip()
  fx <- .recovery_fixture()
  # retain_installed = TRUE never stages a replacement; the default stages one,
  # then rolls it back because dcLeft (dcDep == 1.0.0) would stop loading.
  for (retain in c(TRUE, FALSE)) {
    sb <- .recovery_sandbox()
    .recovery_restore_public(sb, fx$cases$left, backend = "native")
    expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")

    output <- testthat::capture_messages(result <- renvvv_restore(
      args_restore = list(lockfile = fx$cases$incompatible, library = sb$library,
                          project = sb$project),
      details = TRUE, backend = "native", split_depth = 0L, retain_installed = retain,
      limits = c(dcDep = "major")
    ))
    rows <- .recovery_rows(result)
    expect_identical(result$status, "partial", info = as.character(retain))
    expect_identical(rows$dcDep$recovery$publication, "retained", info = as.character(retain))
    expect_identical(rows$dcDep$recovery$state, "different@1.0.0", info = as.character(retain))
    expect_identical(rows$dcDep$outcome, "failed_retained", info = as.character(retain))
    expect_identical(any(grepl("Rolled back replacement of dcDep: would break dcLeft", cli::ansi_strip(output))),
                     !retain, info = as.character(retain))
    expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
    expect_false(file.exists(file.path(sb$library, "dcRight")))
    expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
  }
})

test_that("ordinary restore replaces a wrong installed version unless retained", {
  .recovery_skip()
  fx <- .recovery_fixture()
  for (retain in c(FALSE, TRUE)) {
    sb <- .recovery_sandbox()
    .recovery_restore_public(sb, fx$cases$left, backend = "native")
    unlink(file.path(sb$library, "dcLeft"), recursive = TRUE)
    result <- .recovery_restore_public(sb, fx$cases$right, backend = "native",
                                       retain_installed = retain, limits = c(dcDep = "major"))
    rows <- .recovery_rows(result)
    if (retain) {
      expect_identical(rows$dcDep$outcome, "failed_retained")
      expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
      expect_false(file.exists(file.path(sb$library, "dcRight")))
    } else {
      expect_identical(result$status, "complete")
      expect_identical(rows$dcDep$recovery$publication, "replaced")
      expect_identical(rows$dcDep$outcome, "installed")
      expect_identical(result$recovery$publication$replaced, 1L)
      expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
      expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
    }
  }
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

  blocked <- .fixture_diagnostics(
    .recovery_restore_public(sb, lock_path, backend = "native", relaxed = TRUE),
    "could not resolve dependencies for dcABefore 9.0.0; using dependencies from the latest version (1.0.0)"
  )
  expect_identical(blocked$status, "failed")
  expect_false(file.exists(file.path(sb$library, "dcABefore")))
  expect_identical(unname(tools::md5sum(lock_path)), before)

  lock <- fx$cases$unavailable
  lock$Packages$dcABefore$Version <- "1.0.1"
  before <- .recovery_write_lock(lock, lock_path)
  ordinary <- .fixture_diagnostics(
    .recovery_restore_public(sb, lock_path, backend = "native"),
    "could not resolve dependencies for dcABefore 1.0.1; using dependencies from the latest version (1.0.0)"
  )
  expect_identical(ordinary$status, "failed")
  expect_false(file.exists(file.path(sb$library, "dcABefore")))

  relaxed <- .fixture_diagnostics(
    .recovery_restore_public(sb, lock_path, backend = "native", relaxed = TRUE),
    "could not resolve dependencies for dcABefore 1.0.1; using dependencies from the latest version (1.0.0)"
  )
  rows <- .recovery_rows(relaxed)
  expect_identical(relaxed$status, "complete")
  expect_identical(rows$dcABefore$recovery$state, "different@1.0.0")
  expect_identical(rows$dcABefore$outcome, "substituted")
  expect_identical(rows$dcABefore$usability$loadability, "loadable")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(unname(tools::md5sum(lock_path)), before)
})

test_that("prewarming keeps the locked side of a source conflict without a project library", {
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
  expect_identical(unname(states[c("dcDep", "dcProbe")]), rep("exact", 2L))
  expect_identical(unname(states[c("dcLeft", "dcLinker")]), rep("missing", 2L))
  expect_false("dcDep@1.0.0" %in% result$additional_records)
  expect_identical(list.files(sb$library), character())
  cached <- function(pkg, version) {
    length(Sys.glob(file.path(renv::paths$cache(), pkg, version, "*", pkg))) > 0L
  }
  expect_true(cached("dcDep", "2.0.0"))
  expect_identical(result$status, "partial")
})

test_that("prewarming falls back to the standard restore outside the staged scope", {
  .recovery_skip()
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE)
  # renv redirects repositories to its own test repository under R CMD check.
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old_repos), add = TRUE)
  # dcRight requires dcDep, which is not locked: outside the staged engine's scope.
  lock <- fx$cases$consistent
  lock$Packages$dcDep <- NULL
  result <- suppressMessages(renvvv_prewarm(lock, backend = "native", project = sb$project))
  states <- vapply(result$packages, `[[`, "", "state")
  names(states) <- vapply(result$packages, `[[`, "", "package")
  expect_identical(result$strategy, "standard")
  expect_match(result$strategy_reason, "locked dependencies")
  expect_identical(result$status, "complete")
  expect_identical(unname(states[c("dcABefore", "dcRight", "dcZAfter")]), rep("exact", 3L))
  expect_identical(list.files(sb$library), character())
  expect_true(length(Sys.glob(file.path(renv::paths$cache(), "dcRight", "1.0.0", "*",
                                        "dcRight"))) > 0L)

  staged <- suppressMessages(renvvv_prewarm(fx$cases$right, backend = "native",
                                            project = sb$project))
  expect_identical(staged$strategy, "staged")
  expect_null(staged$strategy_reason)
})

test_that("skip_incompatible changes publication only, offline over a shared cache", {
  .recovery_skip()
  fx <- .recovery_fixture()
  shared <- .recovery_sandbox()
  old <- setwd(shared$root)
  on.exit(setwd(old), add = TRUE)
  # Populate each side explicitly. Prewarming never downgrades a dependency.
  left <- fx$cases$build_policy
  left$Packages$dcDep$Version <- "1.0.0"
  suppressMessages(renvvv_prewarm(left, backend = "native", project = shared$project))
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
  lock <- fx$cases$policy
  lock$Packages$dcABefore$Version <- "1.0.1"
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
    results[[policy]] <- .fixture_diagnostics(
      .recovery_restore_public(
        sb, lock, backend = "native", relaxed = TRUE,
        skip_incompatible = policy == "skip"
      ),
      "/repo/src/contrib/PACKAGES"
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
                   list(installed = 5L, replaced = 0L, retained = 3L, skipped = 1L, missing = 1L))
  expect_identical(results$skip$recovery$publication,
                   list(installed = 3L, replaced = 0L, retained = 3L, skipped = 3L, missing = 1L))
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

# Run the public API in a fresh process whose renv is the cache-aware engine:
# the source tree in development, the installed package under R CMD check.
.recovery_with_engine <- function(engine, fun, args) {
  callr::r(function(engine, package, helper, fun, args) {
    .libPaths(c(engine, .libPaths()))
    if (file.exists(file.path(package, "DESCRIPTION"))) {
      pkgload::load_all(package, quiet = TRUE, export_all = TRUE, helpers = FALSE)
    } else {
      attach(asNamespace("renvvv"), name = "renvvv-internals")
    }
    source(helper)
    suppressMessages(do.call(fun, args))
  }, list(engine, normalizePath(testthat::test_path("..", "..")),
          normalizePath(testthat::test_path("helper-recovery-fixture.R")), fun, args),
  env = c(callr::rcmd_safe_env(), RENV_CONFIG_PAK_ENABLED = NA_character_),
  # A leaked tests/testthat/.Rprofile must not activate another renv.
  user_profile = FALSE)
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
  # Under R CMD check, renv otherwise redirects repositories to its own test repo.
  old_repos <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit({
    setwd(old)
    options(old_repos)
  })
  suppressMessages(renvvv_update(
    args_update = list(project = sb$project, library = sb$library),
    prefer_binaries = FALSE, skip = "dcSkipped", ...
  ))
}

.recovery_installed <- function(library) {
  packages <- list.files(library)
  packages <- packages[file.exists(file.path(library, packages, "DESCRIPTION"))]
  vapply(stats::setNames(packages, packages), .pkg_installed_version, "", library = library)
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
  # A successful upgrade that would break a working consumer is held back.
  expect_identical(rows$dcBase$outcome, "held_back")
  expect_match(rows$dcBase$reason, "would break dcConsumer")
  expect_identical(.recovery_run_fixture(sb$library, "dcConsumer"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcBase"), "1.0.0")
  # Skipping a package also protects it from transitive upgrades.
  expect_identical(rows$dcSkipped$outcome, "skipped")
  expect_identical(.recovery_run_fixture(sb$library, "dcSkipped"), "1.0.0")
  expect_identical(rows$dcWant$outcome, "held_back")
  expect_match(rows$dcWant$reason, "dcSkipped")
  expect_null(rows$dcWant$policy_failure)
  expect_identical(result$policy_compliance, "compliant")
  expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
  expect_identical(unname(tools::md5sum(file.path(sb$project, "renv.lock"))), lock_md5)
}

test_that("native update recovery keeps failed upgrades and installs absent identities", {
  .recovery_skip(extended = FALSE)
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  lock_md5 <- unname(tools::md5sum(.recovery_update_project(sb, fx)))
  old_snapshot <- getOption("renv.config.auto.snapshot")
  result <- .recovery_update_public(sb, fx, backend = "native", details = TRUE)
  .recovery_check_update(result, sb, lock_md5)
  expect_identical(result$selected_backend, "native")
  expect_identical(as.character(result$effective_backends), "renv")
  strategies <- vapply(result$attempt_log, `[[`, "", "strategy")
  expect_identical(strategies[[1L]], "batch")
  expect_true("native_fallback" %in% strategies)
  expect_identical(getOption("renv.config.auto.snapshot"), old_snapshot)

  # Repeating the update re-requests only upgrades that are still outstanding.
  again <- .recovery_update_public(sb, fx, backend = "native", details = TRUE)
  requested <- unique(unlist(lapply(again$attempt_log, `[[`, "packages")))
  # The index already rules out dcWant because its upgrade needs a skipped dependency.
  expect_setequal(requested, c("dcFail", "dcBase"))
  expect_identical(.recovery_rows(again)$dcWant$outcome, "held_back")
})

test_that("update decisions and results do not depend on details", {
  .recovery_skip()
  fx <- .recovery_update_fixture()
  installed <- list()
  for (details in c(TRUE, FALSE)) {
    sb <- .recovery_sandbox()
    .recovery_update_project(sb, fx)
    result <- .recovery_update_public(sb, fx, backend = "native", details = details)
    if (!details) expect_true(result)
    installed[[as.character(details)]] <- .recovery_installed(sb$library)
  }
  expect_identical(installed[["TRUE"]], installed[["FALSE"]])
  expect_identical(unname(installed[["TRUE"]][c("dcUp", "dcBase", "dcAbsent")]),
                   c("2.0.0", "1.0.0", "1.0.0"))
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
    # An explicit mirror override forces native resolution. This test exercises
    # automatic pak on the same local repository recorded in the lock.
    options(repos = c(CRAN = fx$new), renv.config.repos.override = NULL)
    result <- renvvv_update(args_update = list(project = sb$project, library = sb$library),
                            details = TRUE, prefer_binaries = FALSE, backend = "auto",
                            skip = "dcSkipped")
    list(result = result, sb = sb, lock_md5 = lock_md5,
         lock_now = unname(tools::md5sum(file.path(sb$project, "renv.lock"))),
         run = vapply(c("dcUp", "dcFail", "dcAbsent", "dcNew", "dcConsumer", "dcSkipped"), function(p) {
           .recovery_run_fixture(sb$library, p)
         }, ""))
  }, list(fx))
  result <- out$result
  rows <- .recovery_rows(result)
  expect_identical(result$selected_backend, "pak")
  expect_identical(unname(out$run), c("2.0.0", "1.0.0", "1.0.0", "3.0.0", "1.0.0", "1.0.0"))
  expect_identical(rows$dcBase$outcome, "held_back")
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
  .recovery_skip(extended = FALSE)
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  renv::lockfile_write(fx$cases$incompatible, file.path(sb$project, "renv.lock"))
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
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

test_that("update recovery updates an installed git remote at the same version", {
  .recovery_skip()
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture()
  suppressMessages(renv::install(paste0("git::", remote$url),
                                 library = sb$library, project = sb$project, prompt = FALSE))
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
  second <- remote$advance()
  lock <- list(
    R = list(Version = as.character(getRversion()),
             Repositories = list(CRAN = "file:///nonexistent-renvvv-repo")),
    Packages = list(dcRemote = list(
      Package = "dcRemote", Version = "1.0.0", Source = "git", RemoteType = "git",
      RemoteUrl = remote$url, RemoteSha = remote$first
    ))
  )
  path <- file.path(sb$project, "renv.lock")
  pinned <- lock
  pinned$Packages$dcRemote$RemoteRef <- remote$first
  lock_md5 <- .recovery_write_lock(pinned, path)
  result <- .recovery_update_public(sb, NULL, backend = "native", details = TRUE)
  expect_identical(.recovery_rows(result)$dcRemote$outcome, "held_back")
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
  expect_identical(.provision_installed("dcRemote", sb$library)$commit, remote$first)
  expect_identical(unname(tools::md5sum(path)), lock_md5)

  lock_md5 <- .recovery_write_lock(lock, path)
  for (details in c(TRUE, FALSE)) {
    result <- .recovery_update_public(sb, NULL, backend = "native", details = details)
  }
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "B")
  desc <- read.dcf(file.path(sb$library, "dcRemote", "DESCRIPTION"))[1L, ]
  expect_identical(unname(desc[["RemoteSha"]]), second)
  expect_identical(unname(desc[["RemoteUrl"]]), remote$url)
  expect_identical(unname(tools::md5sum(path)), lock_md5)

  # Absent remotes are installed from the recorded remote, not by name.
  unlink(file.path(sb$library, "dcRemote"), recursive = TRUE)
  result <- .recovery_update_public(sb, NULL, backend = "native", details = TRUE)
  rows <- .recovery_rows(result)
  expect_identical(rows$dcRemote$outcome, "installed")
  desc <- read.dcf(file.path(sb$library, "dcRemote", "DESCRIPTION"))[1L, ]
  expect_identical(unname(desc[["RemoteUrl"]]), remote$url)
  expect_identical(.recovery_update_reference(lock$Packages$dcRemote, "dcRemote"),
                   paste0("git::", remote$url))
  expect_identical(
    .recovery_update_reference(list(RemoteUsername = "org", RemoteRepo = "mono",
                                    RemoteSubdir = "pkg", RemoteRef = "v1"), "pkg"),
    "org/mono/pkg@v1"
  )
})

test_that("update recovery rejects a renamed git package without losing independent installs", {
  .recovery_skip()
  existing <- .recovery_sandbox()
  fx <- .recovery_fixture()
  remote <- .recovery_git_fixture(imports = "dcZAfter")
  lock <- fx$cases$consistent
  lock$Packages <- list(
    dcRemote = list(Package = "dcRemote", Version = "1.0.0", Source = "git", RemoteType = "git",
                    RemoteUrl = remote$url, RemoteRef = "main", RemoteSha = remote$first),
    dcABefore = lock$Packages$dcABefore
  )
  path <- file.path(existing$project, "renv.lock")
  lock_md5 <- .recovery_write_lock(lock, path)
  run <- function(sb) .recovery_update_public(sb, list(new = fx$repo), backend = "native", details = TRUE)
  run(existing)
  expect_identical(.recovery_run_fixture(existing$library, "dcRemote"), "A")
  expect_identical(.recovery_run_fixture(existing$library, "dcZAfter"), "1.0.0")

  remote$advance("dcOther")
  result <- run(existing)
  expect_false(dir.exists(file.path(existing$library, "dcOther")))
  expect_identical(.recovery_run_fixture(existing$library, "dcRemote"), "A")
  expect_identical(unname(tools::md5sum(path)), lock_md5)

  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  lock_md5 <- .recovery_write_lock(lock, path)
  result <- run(sb)
  expect_identical(.recovery_rows(result)$dcRemote$outcome, "missing")
  expect_false(dir.exists(file.path(sb$library, "dcOther")))
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(unname(tools::md5sum(path)), lock_md5)
})

test_that("update recovery installs an absent pinned git subdirectory", {
  .recovery_skip()
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture(subdir = "packages/dcRemote")
  remote$advance()
  record <- list(Package = "dcRemote", Version = "1.0.0", Source = "git", RemoteType = "git",
                 RemoteUrl = remote$url, RemoteSubdir = "packages/dcRemote",
                 RemoteRef = remote$first, RemoteSha = remote$first)
  expect_identical(.recovery_update_reference(record, "dcRemote"),
                   paste0("git::", remote$url, ":packages/dcRemote@", remote$first))
  path <- file.path(sb$project, "renv.lock")
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = "file:///nonexistent-renvvv-repo")),
               Packages = list(dcRemote = record))
  lock_md5 <- .recovery_write_lock(lock, path)
  result <- .recovery_update_public(sb, NULL, backend = "native", details = TRUE)
  expect_identical(.recovery_rows(result)$dcRemote$outcome, "installed")
  desc <- as.list(read.dcf(file.path(sb$library, "dcRemote", "DESCRIPTION"))[1L, ])
  expect_identical(desc$RemoteUrl, remote$url)
  expect_identical(desc$RemoteSubdir, record$RemoteSubdir)
  expect_identical(desc$RemoteSha, remote$first)
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
  expect_identical(unname(tools::md5sum(path)), lock_md5)
})

test_that("update recovery verifies generic git refs on staged dependencies", {
  .recovery_skip()
  remote <- .recovery_git_fixture()
  old <- Sys.getenv("GIT_ALLOW_PROTOCOL", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("GIT_ALLOW_PROTOCOL") else
    Sys.setenv(GIT_ALLOW_PROTOCOL = old), add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file")
  second <- remote$advance()
  path <- tempfile()
  dir.create(path)
  on.exit(unlink(path, recursive = TRUE), add = TRUE)
  record <- list(Source = "git", RemoteType = "git", RemoteUrl = remote$url,
                 RemoteRef = "main", RemoteSha = remote$first)
  stage <- function(ref, sha = second) {
    write.dcf(data.frame(RemoteType = "git", RemoteUrl = remote$url,
                         RemoteRef = ref, RemoteSha = sha), file.path(path, "DESCRIPTION"))
  }
  matches <- function(rec) .update_source_matches(path, rec, NULL)
  stage("main")
  expect_true(matches(record))
  expect_false(matches(utils::modifyList(record, list(RemoteUrl = paste0(remote$url, "x")))))
  expect_false(matches(utils::modifyList(record, list(RemoteSubdir = "R/pkg"))))
  stage("other")
  expect_false(matches(record))
  for (ref in c(remote$first, substr(remote$first, 1, 8), "refs/tags/v1", "v1")) {
    record$RemoteRef <- ref
    stage(ref)
    expect_false(matches(record))
    stage(ref, remote$first)
    expect_true(matches(record))
  }
  for (invalid in c("../pkg", "/pkg", "pkg@main", "a:b", "a//b", "")) {
    expect_false(.update_supported(utils::modifyList(record, list(RemoteSubdir = invalid))))
    expect_false(.update_supported(utils::modifyList(record, list(RemoteRef = invalid))))
  }
  expect_false(.update_supported(utils::modifyList(record, list(RemoteRef = second))))
})

test_that("final update changes never downgrade or change the source of installed packages", {
  .recovery_skip()
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  utils::install.packages(c("dcUp", "dcPull", "dcWant", "dcSkipped"), lib = sb$library,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  utils::install.packages(fx$newer, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  # dcSkipped came from GitHub; a repository build must not replace it.
  path <- file.path(sb$library, "dcSkipped", "DESCRIPTION")
  desc <- read.dcf(path)
  write.dcf(cbind(desc, RemoteType = "github", RemoteHost = "api.github.com",
                  RemoteUsername = "org", RemoteRepo = "dcSkipped", RemoteSha = "abc123"), path)
  record <- function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  }
  # Only the roots are requested: dcNew and dcSkipped change only transitively.
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = list(dcUp = record("dcUp"), dcPull = record("dcPull"),
                               dcWant = record("dcWant")))
  lock_md5 <- .recovery_write_lock(lock, file.path(sb$project, "renv.lock"))
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit({
    setwd(old)
    options(old_repos)
  }, add = TRUE)
  messages <- cli::ansi_strip(testthat::capture_messages(
    result <- renvvv_update(args_update = list(project = sb$project, library = sb$library),
                            prefer_binaries = FALSE, backend = "native", details = TRUE)
  ))
  rows <- .recovery_rows(result)
  expect_identical(rows$dcUp$outcome, "updated")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  # dcPull 2.0.0 needs dcNew 2.0.0; the installed 3.0.0 is never downgraded.
  expect_true(any(grepl("dcNew.*would downgrade 3.0.0 to 2.0.0", messages)))
  expect_identical(.recovery_run_fixture(sb$library, "dcNew"), "3.0.0")
  expect_identical(rows$dcPull$outcome, "held_back")
  expect_identical(.recovery_run_fixture(sb$library, "dcPull"), "1.0.0")
  # dcWant 2.0.0 needs dcSkipped 2.0.0, which exists only in the repository.
  expect_true(any(grepl("dcSkipped.*would change its source from github", messages)))
  desc <- read.dcf(file.path(sb$library, "dcSkipped", "DESCRIPTION"))[1L, ]
  expect_identical(unname(desc[c("Version", "RemoteType")]), c("1.0.0", "github"))
  expect_identical(rows$dcWant$outcome, "held_back")
  expect_identical(.recovery_run_fixture(sb$library, "dcWant"), "1.0.0")
  # Outstanding work is judged in the target library after publication.
  not_updated <- grep("Not updated", messages, value = TRUE)
  expect_length(not_updated, 1L)
  expect_match(not_updated, "dcPull")
  expect_match(not_updated, "dcWant")
  expect_no_match(not_updated, "dcUp")
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
  expect_identical(unname(tools::md5sum(file.path(sb$project, "renv.lock"))), lock_md5)
})

test_that("an update that cannot hold a change back stops without publishing", {
  .recovery_skip()
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  utils::install.packages(c("dcUp", "dcPull"), lib = sb$library,
                          repos = c(CRAN = fx$old), type = "source", quiet = TRUE)
  utils::install.packages(fx$newer, lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  record <- function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  }
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = list(dcUp = record("dcUp"), dcPull = record("dcPull")))
  .recovery_write_lock(lock, file.path(sb$project, "renv.lock"))
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit({
    setwd(old)
    options(old_repos)
  }, add = TRUE)
  # Fault injection: staging links (several at once) work; relinking one
  # held-back package does not.
  link <- .recovery_link
  local_mocked_bindings(.recovery_link = function(target, path) {
    if (length(target) > 1L) link(target, path) else FALSE
  })
  expect_error(
    suppressMessages(renvvv_update(args_update = list(project = sb$project, library = sb$library),
                                   prefer_binaries = FALSE, backend = "native")),
    "Cannot hold back dcNew"
  )
  # Nothing was published: the successful dcUp upgrade was not applied either.
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcNew"), "3.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcPull"), "1.0.0")
  expect_false(dir.exists(file.path(sb$library, ".renvvv-recovery")))
})

test_that("a backend restore through the standard path is exact", {
  .recovery_skip()
  fx <- .recovery_update_fixture()
  sb <- .recovery_sandbox()
  record <- function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  }
  # The repository has dcStay 1.0.0 but only dcUp 2.0.0, not the locked 1.0.0.
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$new)),
               Packages = list(dcUp = record("dcUp"), dcStay = record("dcStay")))
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  old <- setwd(sb$root)
  old_repos <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit({
    setwd(old)
    options(old_repos)
  }, add = TRUE)
  # transactional = TRUE routes to the standard restore.
  result <- .fixture_diagnostics(
    suppressMessages(renvvv_restore(
      args_restore = list(project = sb$project, library = sb$library), transactional = TRUE,
      prefer_binaries = FALSE, backend = "native", details = TRUE
    )),
    "could not resolve dependencies for dcUp 1.0.0; using dependencies from the latest version (2.0.0)"
  )
  rows <- .recovery_rows(result)
  expect_identical(.recovery_run_fixture(sb$library, "dcStay"), "1.0.0")
  expect_identical(rows$dcStay$after$version, "1.0.0")
  # The unpinned 2.0.0 is not installed by name, and the restore is not complete.
  expect_false(file.exists(file.path(sb$library, "dcUp")))
  expect_identical(rows$dcUp$lockfile_match, "missing")
  expect_false(identical(result$status, "complete"))
  requested <- unlist(lapply(result$attempt_log, `[[`, "kind"))
  expect_false("install" %in% requested)

  # The status rule itself: a different version or commit is not complete.
  row <- function(version, commit = NA_character_, outcome = "installed") {
    list(outcome = outcome, lockfile = list(version = "1.0.0", source = NA, commit = "abc"),
         after = list(version = version, source = "CRAN", commit = commit))
  }
  status <- function(...) .provision_exact_status(list(status = "complete", packages = list(...)))$status
  expect_identical(status(row("1.0.0", "ABC")), "complete")
  expect_identical(status(row("1.0.0", "def")), "partial")
  expect_identical(status(row("2.0.0", "abc")), "partial")
  expect_identical(status(row("2.0.0", "abc", outcome = "skipped")), "complete")
})
