.unify_test_lock <- function(path, repo, packages) {
  records <- lapply(names(packages), function(name) {
    list(Package = name, Version = packages[[name]], Source = "Repository", Repository = "CRAN")
  })
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
    Packages = stats::setNames(records, names(packages))
  ), path)
  path
}

.unify_test_run <- function(sb, strategy, lockfiles, ...) {
  renvvv_unify(lockfiles, lockfile = tempfile("restore-", tmpdir = sb$root),
               backend = "native", strategy = strategy, ...)
}

test_that("unification applies deterministic precedence and preserves the inputs", {
  sb <- .recovery_sandbox()
  fixtures <- .recovery_fixture()$cases
  repo <- fixtures$left$R$Repositories$CRAN
  a <- .unify_test_lock(file.path(sb$project, "a.lock"), repo,
                       c(dcDep = "2.0.0", dcABefore = "1.0.0", renv = "1.0.0"))
  b <- .unify_test_lock(file.path(sb$project, "b.lock"), repo,
                       c(dcDep = "1.0.0", dcZAfter = "1.0.0"))
  inputs <- tools::md5sum(c(a, b))
  old <- getwd()
  lib <- .libPaths()
  renv_project <- renv::project()
  old_lock_env <- Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA)
  old_repos <- getOption("repos")

  sequential <- .unify_test_run(sb, "last-lockfile-wins", c(a, b), exclude = "dcZAfter",
                                packages = c("dcDep@2.0.0", "dcProbeUser"))
  highest <- .unify_test_run(sb, "latest-package-version-wins", c(a, b))
  reversed <- .unify_test_run(sb, "last-lockfile-wins", c(b, a))
  expect_equal(sequential$status, "complete")
  expect_equal(highest$status, "complete")
  expect_equal(reversed$status, "complete")
  expect_identical(sequential$restore$packages$dcDep$actual$Version, "1.0.0")
  expect_identical(reversed$restore$packages$dcDep$actual$Version, "2.0.0")
  expect_identical(highest$restore$packages$dcDep$actual$Version, "2.0.0")
  expect_true(highest$restore$packages$dcDep$conflict)
  expect_setequal(names(sequential$restore$records), c("dcDep", "dcABefore", "dcProbeUser", "dcProbe"))
  expect_setequal(names(highest$restore$records), c("dcDep", "dcABefore", "dcZAfter"))
  expect_true(all(vapply(sequential$restore$packages, function(row) row$usability == "loadable", FALSE)))
  expect_identical(tools::md5sum(c(a, b)), inputs)
  expect_identical(getwd(), old)
  expect_identical(.libPaths(), lib)
  expect_identical(renv::project(), renv_project)
  expect_identical(Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA), old_lock_env)
  expect_identical(getOption("repos"), old_repos)
  expect_setequal(renvvv_cache_list("dcDep")$version, c("1.0.0", "2.0.0"))
  old_options <- options(renv.config.repos.override = c(CRAN = repo))
  on.exit(options(old_options), add = TRUE)
  renv::restore(project = sb$project, library = sb$library,
                lockfile = sequential$restore$lockfile, repos = c(CRAN = repo),
                prompt = FALSE)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbeUser"), "1.0.0")
  expect_error(renvvv_unify(c(a, b), lockfile = a), "aliases an input")
  expect_identical(tools::md5sum(c(a, b)), inputs)
})

test_that("snapshot paths cannot replace an input through an alias", {
  sb <- .recovery_sandbox()
  input <- .unify_test_lock(file.path(sb$project, "input.lock"), "file:///unused",
                           c(dcDep = "1.0.0"))
  checksum <- tools::md5sum(input)
  alias <- file.path(sb$root, "alias")
  if (!.recovery_link(sb$project, alias)) skip("Directory links unavailable.")
  new <- file.path(sb$root, "new.lock")
  expect_error(renvvv_unify(input, lockfile = file.path(alias, "input.lock")),
               "aliases an input")
  expect_error(renvvv_unify(input, lockfile = new, update_lockfile = file.path(alias, "input.lock")),
               "aliases an input")
  expect_error(renvvv_unify(input, lockfile = new, update_lockfile = new),
               "distinct snapshot paths")
  expect_false(file.exists(new))
  writeLines("existing snapshot", new)
  expect_error(renvvv_unify(input, lockfile = new), "already exists")
  expect_identical(readLines(new), "existing snapshot")
  expect_identical(tools::md5sum(input), checksum)
})

test_that("inputs with incompatible package environments leave snapshot paths untouched", {
  sb <- .recovery_sandbox()
  a <- .unify_test_lock(file.path(sb$project, "a.lock"), "file:///unused", c(dcDep = "1.0.0"))
  b <- file.path(sb$project, "b.lock")
  output <- file.path(sb$root, "unified.lock")
  lock <- renv::lockfile_read(a)
  lock$R$Version <- "3.6.3"
  lock$Bioconductor <- list(Version = "3.10")
  renv::lockfile_write(lock, a)
  lock$R$Version <- as.character(getRversion())
  lock$Bioconductor$Version <- "3.20"
  renv::lockfile_write(lock, b)
  inputs <- tools::md5sum(c(a, b))

  expect_warning(
    expect_error(renvvv_unify(c(a, b), lockfile = output), "different Bioconductor versions"),
    "while inputs record R 3.6.3"
  )
  expect_identical(tools::md5sum(c(a, b)), inputs)
  expect_false(file.exists(output))

  lock$Python <- list(Version = "3.11.0", Type = "virtualenv", Name = "python")
  renv::lockfile_write(lock, b)
  expect_error(renvvv_unify(b, lockfile = output), "Cannot unify a Python environment")
  expect_false(file.exists(output))
})

test_that("both policies preserve usable choices and report missing packages", {
  sb <- .recovery_sandbox()
  fixtures <- .recovery_fixture()$cases
  a <- file.path(sb$project, "a.lock")
  b <- file.path(sb$project, "b.lock")
  renv::lockfile_write(fixtures$left, a)
  second <- fixtures$right
  second$Packages <- c(second$Packages, fixtures$failures$Packages[c("dcMissing", "dcZAfter")])
  renv::lockfile_write(second, b)
  sequential <- .unify_test_run(sb, "last-lockfile-wins", c(a, b))
  highest <- .unify_test_run(sb, "latest-package-version-wins", c(a, b))

  expect_equal(sequential$status, "partial")
  expect_equal(highest$status, "partial")
  expect_identical(sequential$restore$packages$dcDep$actual$Version, "1.0.0")
  expect_identical(sequential$restore$packages$dcDep$selected$Version, "2.0.0")
  expect_identical(sequential$restore$packages$dcDep$status, "retained")
  expect_identical(highest$restore$packages$dcDep$actual$Version, "2.0.0")
  expect_setequal(names(sequential$restore$records), c("dcDep", "dcLeft", "dcZAfter"))
  expect_setequal(names(highest$restore$records), c("dcDep", "dcRight", "dcZAfter"))
  expect_identical(sequential$restore$packages$dcMissing$status, "missing")
  expect_identical(highest$restore$packages$dcLeft$status, "missing")

  excluded <- .unify_test_run(sb, "latest-package-version-wins", b, exclude = "dcDep")
  expect_identical(excluded$status, "partial")
  expect_identical(names(excluded$restore$records), "dcZAfter")
  expect_identical(excluded$restore$packages$dcRight$status, "missing")
})

test_that("an unavailable highest version falls back to a requested, usable version", {
  sb <- .recovery_sandbox()
  fixtures <- .recovery_fixture()$cases
  repo <- fixtures$left$R$Repositories$CRAN
  a <- .unify_test_lock(file.path(sb$project, "a.lock"), repo, c(dcDep = "2.0.0"))
  b <- .unify_test_lock(file.path(sb$project, "b.lock"), repo, c(dcDep = "9.0.0"))
  result <- .fixture_diagnostics(
    .unify_test_run(sb, "latest-package-version-wins", c(a, b)),
    "could not resolve dependencies for dcDep 9.0.0; using dependencies from the latest version (2.0.0)"
  )
  expect_identical(result$status, "partial")
  expect_identical(result$restore$packages$dcDep$selected$Version, "9.0.0")
  expect_identical(result$restore$packages$dcDep$actual$Version, "2.0.0")
  expect_identical(result$restore$packages$dcDep$status, "retained")
})

test_that("highest requested versions are numeric and equal versions retain source precedence", {
  sb <- .recovery_sandbox()
  version_repo <- function(label, version) {
    root <- file.path(sb$root, label)
    contrib <- file.path(root, "src", "contrib")
    dir.create(contrib, recursive = TRUE)
    old <- setwd(root)
    on.exit(setwd(old))
    dir.create("dcVersion")
    writeLines(c("Package: dcVersion", paste("Version:", version), "Title: Version Fixture",
                 paste("Description: A version fixture from", label), "Author: Fixture Author",
                 "Maintainer: Fixture Author <fixture@example.invalid>", "License: CC0"),
               "dcVersion/DESCRIPTION")
    dir.create("dcVersion/R")
    writeLines("export(fixture)", "dcVersion/NAMESPACE")
    writeLines(paste("fixture <- function()", shQuote(label)), "dcVersion/R/f.R")
    status <- system2(file.path(R.home("bin"), "R"), c("CMD", "build", "dcVersion"),
                      stdout = FALSE, stderr = FALSE)
    tarball <- paste0("dcVersion_", version, ".tar.gz")
    expect_equal(status, 0L)
    expect_true(file.rename(tarball, file.path(contrib, tarball)))
    expect_equal(tools::write_PACKAGES(contrib, type = "source"), 1L)
    .recovery_file_url(root)
  }
  first <- version_repo("first", "1.10.0")
  second <- version_repo("second", "1.9.0")
  third <- version_repo("third", "1.10.0")
  a <- .unify_test_lock(file.path(sb$project, "a.lock"), first, c(dcVersion = "1.10.0"))
  b <- .unify_test_lock(file.path(sb$project, "b.lock"), second, c(dcVersion = "1.9.0"))
  c <- .unify_test_lock(file.path(sb$project, "c.lock"), third, c(dcVersion = "1.10.0"))
  latest <- .unify_test_run(sb, "latest-package-version-wins", c(a, b))
  expect_identical(latest$status, "complete")
  expect_identical(latest$restore$records$dcVersion$Version, "1.10.0")
  expect_identical(latest$restore$packages$dcVersion$preferred, 1L)

  cold_run <- function() {
    cold <- .recovery_sandbox()
    .unify_test_run(cold, "latest-package-version-wins", c(a, c))
  }
  tie <- cold_run()
  row <- tie$restore$packages$dcVersion
  expect_identical(tie$status, "complete")
  expect_true(row$conflict)
  expect_identical(row$preferred, 2L)
  expect_identical(.unify_identity(row$actual, tie$restore$repos)$source, third)

  # Same version, wrong repository. A warm cache must not turn this
  # into an exact match or relabel the installed package in the snapshot.
  unavailable <- file.path(sb$root, "unavailable", "src", "contrib")
  dir.create(unavailable, recursive = TRUE)
  file.create(file.path(unavailable, "PACKAGES"))
  unavailable <- .recovery_file_url(file.path(sb$root, "unavailable"))
  missing <- .unify_test_lock(file.path(sb$project, "missing.lock"), unavailable,
                             c(dcVersion = "1.10.0"))
  for (strategy in c("last-lockfile-wins", "latest-package-version-wins")) {
    tie <- .unify_test_run(sb, strategy, c(a, missing))
    row <- tie$restore$packages$dcVersion
    expect_identical(tie$status, "partial")
    expect_true(row$conflict)
    expect_identical(row$preferred, 2L)
    expect_identical(.unify_identity(row$actual, tie$restore$repos)$source, first)
    expect_identical(row$status, "retained")
  }
})

test_that("unified update covers packages from both locks, unresolved identities and extras", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  a <- .unify_test_lock(file.path(sb$project, "a.lock"), fx$old,
                       c(dcUp = "1.0.0", dcAbsent = "1.0.0"))
  b <- .unify_test_lock(file.path(sb$project, "b.lock"), fx$old, c(dcBase = "1.0.0"))
  read_bytes <- function(path) readBin(path, what = "raw", n = file.size(path))
  inputs <- lapply(c(a, b), read_bytes)
  outdated <- c("dcUp", "dcBase", "dcNew")

  # Observe the real restore output before any update work begins.
  snapshot <- .unify_snapshot
  restore_bytes <- NULL
  testthat::local_mocked_bindings(.unify_snapshot = function(project, library, repos, destination, phase) {
    result <- snapshot(project, library, repos, destination, phase)
    if (identical(phase, "restore")) restore_bytes <<- read_bytes(result$lockfile)
    result
  })

  for (strategy in c("last-lockfile-wins", "latest-package-version-wins")) {
    restore_path <- tempfile("restore-", tmpdir = sb$root)
    updated_path <- tempfile("update-", tmpdir = sb$root)
    restore_bytes <- NULL
    result <- renvvv_unify(c(a, b), lockfile = restore_path, update_lockfile = updated_path,
                           packages = "dcNew@1.0.0", repos = c(CRAN = fx$new, old = fx$old),
                           strategy = strategy, backend = "native")
    before <- renv::lockfile_read(result$restore$lockfile)$Packages
    after <- renv::lockfile_read(result$update$lockfile)$Packages
    attempts <- result$update$result$attempt_log
    attempted <- unique(unlist(lapply(attempts, `[[`, "packages"), use.names = FALSE))
    expect_identical(result$restore$status, "partial")
    expect_identical(result$update$status, "complete")
    expect_setequal(attempted, c(outdated, "dcAbsent"))
    expect_setequal(names(before), outdated)
    expect_true(all(vapply(before, function(record) record$Version == "1.0.0", FALSE)))
    expect_setequal(names(after), c(outdated, "dcAbsent"))
    expect_true(all(vapply(after[outdated], function(record) record$Version == "2.0.0", FALSE)))
    expect_identical(after$dcAbsent$Version, "1.0.0")
    expect_identical(lapply(c(a, b), read_bytes), inputs)
    expect_identical(read_bytes(result$restore$lockfile), restore_bytes)
  }
})

test_that("an extras-only environment retries missing references during update", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  result <- renvvv_unify(packages = c("dcUp", "dcUnlisted"),
                         lockfile = file.path(sb$root, "restore.lock"),
                         update_lockfile = file.path(sb$root, "update.lock"),
                         repos = fx$new, backend = "native")

  expect_identical(result$status, "partial")
  expect_identical(result$restore$status, "partial")
  expect_identical(result$update$status, "partial")
  expect_identical(result$restore$packages$dcUnlisted$status, "missing")
  retry <- result$update$extra_retry$attempt_log
  expect_setequal(unlist(lapply(retry, `[[`, "packages"), use.names = FALSE), "dcUnlisted")
  expect_identical(names(renv::lockfile_read(result$restore$lockfile)$Packages), "dcUp")
  updated <- renv::lockfile_read(result$update$lockfile)$Packages
  expect_identical(names(updated), "dcUp")
  expect_identical(updated$dcUp$Version, "2.0.0")
})
