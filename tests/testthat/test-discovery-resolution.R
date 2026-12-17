test_that("a worker solves shared dependencies before the caller reads an index", {
  store <- Sys.getenv("RENVVV_TEST_PAK_ENGINE")
  skip_if(!nzchar(store), "No verified upstream pak engine was supplied")
  skip_if(is.null(.backend_pak_problem(renv_only = TRUE)), "Session already supports cache-aware pak")
  sb <- .recovery_sandbox()
  repo <- .recovery_file_url(sb$root)
  old <- options(renvvv.tool_dir = store, renvvv.provision_renv = NULL,
                 renv.config.pak.enabled = NULL, renv.config.repos.override = NULL,
                 repos = c(CRAN = repo))
  on.exit(options(old), add = TRUE)
  previous <- setwd(sb$root)
  on.exit(setwd(previous), add = TRUE, after = FALSE)
  contrib <- file.path(sb$root, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  make <- function(package, dependency = NULL, broken = FALSE, version = "1.2.0") {
    dir.create(file.path(package, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", package), paste("Version:", version), "Title: Local Test",
                 "Description: Local development dependency.",
                 "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT",
                 if (length(dependency)) paste0("Imports: ", dependency, " (>= 1.1.0)")),
               file.path(package, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (length(dependency)) paste0("import(", dependency, ")")),
               file.path(package, "NAMESPACE"))
    writeLines(if (broken) "stop('broken')" else sprintf("fixture <- function() '%s'", version),
               file.path(package, "R", "fixture.R"))
    utils::tar(file.path(contrib, paste0(package, "_", version, ".tar.gz")), package,
               compression = "gzip", tar = "internal")
    unlink(package, recursive = TRUE)
  }
  make("ddShared")
  make("ddClient", "ddShared")
  make("ddFirst", "ddShared")
  make("ddSecond", "ddShared")
  make("ddBroken", broken = TRUE)
  make("ddBlocked", "ddBroken")
  make("ddSuccess")
  make("ddNeedsRenv", "renv")
  make("ddIndependent")
  make("renv")
  make("MASS", version = "99.0")
  tools::write_PACKAGES(contrib, type = "source")
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(renv = list(Package = "renv", Source = "Repository",
                                           Repository = "CRAN", Version = "1.0.0")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: ddFirst (>= 1.1.0), ddSecond"),
             file.path(sb$project, "DESCRIPTION"))
  exact <- renv3_restore_exact(sb$project, sb$library)
  expect_length(exact$packages, 0L)
  lookup <- .scan_cached
  lookups <- 0L
  testthat::local_mocked_bindings(.scan_cached = function(...) {
    lookups <<- lookups + 1L
    lookup(...)
  })
  index <- utils::available.packages
  calls <- 0L
  testthat::local_mocked_bindings(available.packages = function(...) {
    calls <<- calls + 1L
    index(...)
  }, .package = "utils")
  # The worker must use the selected in-memory lock even with an invalid default.
  writeLines("{", path)
  result <- renv3_populate(sb$project, sb$library, lockfile = lock, ncpus = 1L)
  expect_identical(readLines(path), "{")
  renv::lockfile_write(lock, path)
  expect_identical(calls, 0L)
  expect_identical(lookups, 0L)
  expect_identical(result$status, "complete")
  expect_true("pak" %in% result$effective_backends)
  expect_setequal(result$scan$planned, c("ddFirst", "ddSecond", "ddShared"))
  for (pkg in result$scan$planned) {
    expect_identical(.recovery_run_fixture(sb$library, pkg), "1.2.0")
    expect_identical(.pkg_installed_version(pkg, sb$library), "1.2.0")
    desc <- read.dcf(file.path(sb$library, pkg, "DESCRIPTION"))[1L, ]
    expect_true(.recovery_same_origin(desc, pkg, repo))
  }
  # Both an empty target and a fully populated one must work offline.
  expect_true(file.rename(contrib, paste0(contrib, "-offline")))
  warm <- renv3_restore_relaxed(sb$project, file.path(sb$root, "warm"), ncpus = 1L)
  expect_identical(warm$status, "complete")
  expect_length(warm$effective_backends, 0L)
  expect_identical(calls, 0L)
  args <- list(project = sb$project, library = sb$library, ncpus = 1L)
  if ("snapshot" %in% names(formals(renv3_setup))) args$snapshot <- FALSE
  setup <- do.call(renv3_setup, args)
  expect_identical(setup$status, "complete")
  expect_length(setup$effective_backends, 0L)
  expect_identical(calls, 0L)
  expect_true(file.rename(paste0(contrib, "-offline"), contrib))
  unlink(file.path(sb$project, "DESCRIPTION"))
  partial <- renv3_restore_relaxed(sb$project, sb$library, ncpus = 1L,
                                   extra = c("ddBroken", "ddBlocked", "ddSuccess"))
  expect_identical(partial$status, "partial")
  expect_true(all(c("pak", "renv") %in% partial$effective_backends))
  rows <- stats::setNames(partial$packages, vapply(partial$packages, `[[`, "", "package"))
  expect_true("pak" %in% rows$ddSuccess$backends)
  expect_true("ddBroken" %in% rows$ddBlocked$recovery$blocked_by)
  expect_identical(.recovery_run_fixture(sb$library, "ddSuccess"), "1.2.0")
  expect_false(any(dir.exists(file.path(sb$library, c("ddBroken", "ddBlocked")))))
  # The same failed source should still explain the blocked client when
  # only the independent request can be linked from the warm cache.
  mixed <- file.path(sb$root, "mixed")
  dir.create(file.path(mixed, "renv"), recursive = TRUE)
  writeLines("# existing project", file.path(mixed, "renv", "activate.R"))
  target <- renv::paths$library(project = mixed)
  dir.create(target, recursive = TRUE)
  expect_true(file.copy(find.package("renv"), target, recursive = TRUE))
  retry <- renv3_populate(mixed, extra = c("ddSuccess", "ddBroken", "ddBlocked"), ncpus = 1L)
  mixed_rows <- stats::setNames(retry$packages, vapply(retry$packages, `[[`, "", "package"))
  expect_identical(retry$status, "partial")
  expect_true(startsWith(mixed_rows$ddSuccess$cache, "cache_hit_"))
  expect_identical(mixed_rows$ddBlocked$recovery$blocked_by, rows$ddBlocked$recovery$blocked_by)
  ids <- vapply(retry$attempt_log, `[[`, "", "id")
  expect_false(anyDuplicated(ids) > 0L)
  for (row in retry$packages) {
    expect_equal(length(row$attempt_ids), row$attempts)
    expect_true(all(row$attempt_ids %in% ids))
  }

  first <- renv3_populate(mixed, extra = "ddShared", ncpus = 1L)
  expect_identical(first$status, "complete")
  shared <- renv3_populate(mixed, extra = c("ddShared", "ddClient"), ncpus = 1L)
  shared_rows <- Filter(function(row) row$package == "ddShared", shared$packages)
  expect_identical(shared$status, "complete")
  expect_length(shared_rows, 1L)
  expect_identical(shared_rows[[1L]]$usability$loadability, "loadable")
  expect_identical(.recovery_run_fixture(target, "ddClient"), "1.2.0")

  needs <- renv3_populate(sb$project, sb$library, ncpus = 1L,
                          extra = c("ddNeedsRenv", "ddIndependent"))
  expect_identical(needs$status, "partial")
  expect_identical(needs$renv_pin$action, "blocked")
  expect_true("pak" %in% needs$effective_backends)
  pak_attempts <- Filter(function(event) {
    identical(event$backend, "pak") && "ddNeedsRenv" %in% event$packages
  }, needs$attempt_log)
  expect_gt(length(pak_attempts), 0L)
  expect_gte(needs$elapsed, sum(vapply(pak_attempts, `[[`, 0, "elapsed")))
  expect_equal(needs$attempts, length(needs$attempt_log))
  expect_identical(.recovery_run_fixture(sb$library, "ddIndependent"), "1.2.0")
  expect_false(any(dir.exists(file.path(sb$library, c("renv", "ddNeedsRenv")))))
  expect_identical(tools::md5sum(path), before)

  if ("MASS" %in% .snapshot_recommended() &&
      utils::packageVersion("MASS", lib.loc = .Library) < "99.0") {
    cold <- .recovery_sandbox()
    # renv chooses a different library for package projects.
    writeLines(c("Type: Project", "Imports: MASS (>= 99.0), ddAbsent"),
               file.path(cold$project, "DESCRIPTION"))
    dir.create(file.path(cold$project, "renv"))
    writeLines("# existing project", file.path(cold$project, "renv/activate.R"))
    target <- renv::paths$library(project = cold$project)
    dir.create(target, recursive = TRUE)
    stopifnot(file.copy(find.package("renv"), target, recursive = TRUE))
    recovered <- renv3_populate(cold$project, ncpus = 1L)
    expect_identical(recovered$status, "partial")
    expect_true("pak" %in% recovered$effective_backends)
    expect_identical(names(recovered$scan$unresolved), "ddAbsent")
    expect_identical(.pkg_installed_version("MASS", target), "99.0")
    expect_identical(.recovery_run_fixture(target, "MASS"), "99.0")
    expect_false(file.exists(file.path(cold$project, "renv.lock")))

    writeLines(c("Type: Project", "Imports: MASS (>= 99.0)"), file.path(sb$project, "DESCRIPTION"))
    stale <- renv3_populate(sb$project, sb$library, ncpus = 1L)
    expect_true("MASS" %in% stale$scan$planned)
    expect_identical(.recovery_run_fixture(sb$library, "MASS"), "99.0")
    expect_identical(tools::md5sum(path), before)
  }

  # Keep the older tarball out of the index used by the cold worker.
  make("renv", version = "1.0.0")
  for (installed in c(FALSE, TRUE)) {
    cold <- .recovery_sandbox()
    dir.create(file.path(cold$project, "renv"))
    activate <- file.path(cold$project, "renv", "activate.R")
    writeLines("# existing project", activate)
    target <- renv::paths$library(project = cold$project)
    if (installed) {
      dir.create(target, recursive = TRUE)
      utils::install.packages(file.path(contrib, "renv_1.0.0.tar.gz"), lib = target,
                              repos = NULL, type = "source", quiet = TRUE)
      expect_identical(.recovery_run_fixture(target, "renv"), "1.0.0")
      description <- file.path(target, "renv", "DESCRIPTION")
      before <- tools::md5sum(description)
    }
    lockless <- renv3_populate(cold$project, ncpus = 1L,
                               extra = c("ddNeedsRenv", "ddIndependent"))
    expect_identical(lockless$status, "partial")
    expect_identical(lockless$renv_pin$action, if (installed) "present" else "blocked")
    expect_true("pak" %in% lockless$effective_backends)
    expect_identical(.recovery_run_fixture(target, "ddIndependent"), "1.2.0")
    expect_false(dir.exists(file.path(target, "ddNeedsRenv")))
    if (installed) {
      retry <- renv3_populate(cold$project, ncpus = 1L,
                              extra = c("ddIndependent", "ddAbsent"))
      expect_identical(retry$status, "partial")
      expect_true("ddAbsent" %in% names(retry$scan$unresolved))
      missing <- Filter(function(row) row$package == "ddAbsent", retry$packages)
      expect_length(missing, 1L)
      expect_identical(missing[[1L]]$outcome, "missing")
      expect_identical(missing[[1L]]$library, normalizePath(target, winslash = "/"))
      expect_null(missing[[1L]]$after)
      expect_identical(.recovery_run_fixture(target, "ddIndependent"), "1.2.0")
      expect_identical(tools::md5sum(description), before)
      expect_identical(.recovery_run_fixture(target, "renv"), "1.0.0")
    } else {
      expect_false(dir.exists(file.path(target, "renv")))
    }
    expect_identical(readLines(activate), "# existing project")
    expect_false(file.exists(file.path(cold$project, "renv.lock")))
  }

  # A readable, compatible version can still fail the target namespace probe.
  bad <- .recovery_sandbox()
  dir.create(file.path(bad$project, "renv"))
  writeLines("# existing project", file.path(bad$project, "renv/activate.R"))
  # Keep renv on the same project library as the direct requirements change.
  desc <- file.path(bad$project, "DESCRIPTION")
  writeLines(c("Type: Project", "Imports: renv, ddIndependent"), desc)
  target <- renv::paths$library(project = bad$project)
  dir.create(target, recursive = TRUE)
  utils::install.packages(file.path(contrib, "renv_1.2.0.tar.gz"), lib = target,
                          repos = NULL, type = "source", quiet = TRUE)
  runtime <- file.path(target, "renv")
  unlink(file.path(runtime, "Meta", "nsInfo.rds"))
  writeLines("import(renvvvNonexistentDependency)", file.path(runtime, "NAMESPACE"))
  before <- tools::md5sum(file.path(runtime, c("DESCRIPTION", "NAMESPACE")))
  expect_identical(.pkg_installed_version("renv", target), "1.2.0")
  for (request in c("cold", "mixed", "retained")) {
    extra <- if (request == "mixed") "ddShared" else character()
    direct <- renv3_populate(bad$project, ncpus = 1L, extra = extra)
    if (request != "retained") {
      expect_true("pak" %in% direct$effective_backends)
      expect_identical(direct$renv_pin$action, "blocked")
    }
    expect_identical(direct$status, "partial")
    expect_match(direct$scan$unresolved[["renv"]], "unusable")
    expect_identical(.recovery_run_fixture(target, "ddIndependent"), "1.2.0")
  }
  writeLines("Type: Project", desc)
  indirect <- renv3_populate(bad$project, ncpus = 1L, extra = c("ddNeedsRenv", "ddIndependent"))
  expect_identical(indirect$status, "partial")
  expect_identical(indirect$renv_pin$action, "blocked")
  expect_false(dir.exists(file.path(target, "ddNeedsRenv")))
  independent <- renv3_populate(bad$project, ncpus = 1L, extra = "ddSuccess")
  expect_identical(independent$status, "complete")
  expect_identical(.recovery_run_fixture(target, "ddSuccess"), "1.2.0")
  expect_identical(.recovery_run_fixture(target, "ddIndependent"), "1.2.0")
  expect_identical(tools::md5sum(names(before)), before)
  writeLines(c("Type: Project", "Imports: renv"), desc)
  writeLines("malformed DCF", file.path(runtime, "DESCRIPTION"))
  invalid <- renv3_populate(bad$project, ncpus = 1L)
  expect_identical(invalid$status, "partial")
  expect_match(invalid$scan$unresolved[["renv"]], "unusable")
  expect_identical(readLines(file.path(runtime, "DESCRIPTION")), "malformed DCF")
  expect_false(file.exists(file.path(bad$project, "renv.lock")))
})

test_that("a staged dependency cannot displace pins or bypass project constraints", {
  sb <- .recovery_sandbox()
  stage <- file.path(sb$root, "staged")
  repo <- .recovery_file_url(sb$root)
  write_candidate <- function(pkg, origin = repo) {
    path <- file.path(stage, pkg)
    dir.create(file.path(path, "Meta"), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(), file.path(path, "Meta", "package.rds"))
    writeLines(c(paste("Package:", pkg), "Version: 1.2.0", paste("RemoteRepos:", origin),
                 if (pkg == "client") "Imports: shared (>= 1.1.0)",
                 paste0("Built: R ", getRversion(), "; ; ; ", .Platform$OS.type)),
               file.path(path, "DESCRIPTION"))
  }
  write_candidate("client")
  dir.create(file.path(stage, "_cache"))
  write_candidate("shared")
  bounds <- data.frame(Package = "client", Require = ">=", Version = "1.1.0")
  plan <- list(requested = "client", discovered = list(deps = bounds), repos = c(CRAN = repo))
  lock <- list(Packages = list())
  check <- function() .scan_staged(stage, plan, lock, sb$library)
  expect_named(check(), c("client", "shared"))
  lock$Packages$shared <- list(Package = "shared", Source = "GitHub", RemoteSha = strrep("a", 40L))
  expect_null(check())
  lock$Packages$shared <- NULL
  cat("Imports: boot\n", file = file.path(stage, "shared", "DESCRIPTION"), append = TRUE)
  if ("boot" %in% .recovery_base_packages()) expect_named(check(), c("client", "shared"))
  lock$Packages$boot <- list(Package = "boot", Source = "Repository", Version = "99.0")
  expect_null(check())
  lock$Packages$boot <- NULL
  write_candidate("shared")
  plan$discovered$deps$Version <- "2.0.0"
  expect_null(check())
  plan$discovered$deps <- bounds
  write_candidate("shared", "https://unrelated.invalid")
  expect_null(check())
  write_candidate("shared")
  dir.create(file.path(sb$library, "shared"))
  expect_null(check())
})

test_that("discovery requests recommendations outside the bundled version", {
  skip_if_not("MASS" %in% .snapshot_recommended())
  skip_if(utils::packageVersion("MASS", lib.loc = .Library) >= "99.0")
  sb <- .recovery_sandbox()
  contrib <- file.path(sb$root, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  writeLines(c("Package: MASS", "Version: 99.0"), file.path(contrib, "PACKAGES"))
  lock <- .init_empty_lock()
  lock$R$Repositories <- list(CRAN = .recovery_file_url(sb$root))
  attr(lock, "renvvv.lockless") <- TRUE
  scan <- function(version) {
    writeLines(c("Type: Project", paste0("Imports: MASS (>= ", version, ")")),
               file.path(sb$project, "DESCRIPTION"))
    .restore_scan(sb$project, lock, sb$library)
  }
  expect_length(scan("1.0")$requested, 0L)
  expect_identical(scan("99.0")$records$MASS$Version, "99.0")
  attr(lock, "renvvv.lockless") <- NULL
  lock$Packages$other <- list(Package = "other", Version = "1.0", Source = "Repository",
                              Repository = "CRAN")
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  expect_length(scan("1.0")$requested, 0L)
  expect_identical(scan("99.0")$records$MASS$Version, "99.0")
  expect_identical(tools::md5sum(path), before)
  lock$Packages$MASS <- list(Package = "MASS", Version = "1.0", Source = "Repository",
                             Repository = "CRAN")
  expect_length(scan("99.0")$requested, 0L)
})
