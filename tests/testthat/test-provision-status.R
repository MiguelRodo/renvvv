test_that("a usable substitution succeeds unless a mandatory policy fails", {
  row <- list(package = "demo", lockfile = list(version = "1.0"), lockfile_match = "different",
              outcome = "substituted", usability = list(dependencies = "compatible",
                                                        loadability = "loadable"))
  rows <- list(row)
  result <- .provision_assess(list(status = .provision_status(rows), packages = rows))
  expect_identical(result$status, "complete")
  expect_identical(result$environment_status, "complete")
  expect_identical(result$lockfile_fidelity, "different")
  expect_identical(result$policy_compliance, "compliant")
  expect_identical(result$snapshot_outcome, "skipped")
  result$packages[[1L]]$policy_failure <- "A release pin is required."
  violation <- .provision_assess(result)
  expect_identical(violation$status, "failed")
  expect_identical(violation$environment_status, "complete")
  expect_identical(violation$policy_compliance, "violated")
  setup <- .provision_assess(list(status = "complete", phases = list(restore = violation)),
                             fidelity = "different", snapshot = "partial")
  expect_identical(setup$status, "failed")
  expect_identical(setup$policy_compliance, "violated")
  expect_identical(setup$snapshot_outcome, "partial")
})

test_that("package identity, runtime and build evidence remain independent", {
  sb <- .recovery_sandbox()
  origin <- "https://fixture.invalid"
  hash <- strrep("a", 64)
  record <- list(Package = "demo", Version = "1.0.0", Source = "Repository",
                 Repository = "local", SHA256 = hash)
  lock <- list(R = list(Version = "3.0.0", Repositories = list(local = origin)),
               Packages = list(demo = record), Bioconductor = list(Version = "3.21"))
  path <- file.path(sb$library, "demo")
  dir.create(path)
  desc <- list(Package = "demo", Version = "1.0.0", RemoteRepos = origin,
               RemoteArchiveSHA256 = toupper(hash),
               Built = sprintf("R %s; %s; today; %s", getRversion(), R.version$platform,
                               .Platform$OS.type))
  evidence <- function() .fidelity_package(record, desc, path, lock)
  expect_equal(evidence()$identity, "match")
  expect_equal(evidence()$platform, "match")
  runtime <- .fidelity_report(list(evidence()), lock$R$Version, lock$Bioconductor$Version)
  expect_identical(runtime$r_version$status, "different")
  expect_identical(runtime$bioconductor$status, "unverified")
  desc$RemoteArchiveSHA256 <- NULL
  expect_equal(evidence()$identity, "unverified")
  desc$RemoteArchiveSHA256 <- strrep("b", 64)
  expect_equal(evidence()$checksum, "different")
  expect_equal(evidence()$source, "match")
  desc$RemoteArchiveSHA256 <- hash
  desc$RemoteRepos <- "https://other.invalid"
  expect_equal(evidence()$source, "different")
  desc$RemoteRepos <- NULL
  expect_equal(evidence()$source, "unverified")
  desc$RemoteRepos <- origin
  desc$Built <- "R 3.6.1; different-platform; today; unix"
  expect_equal(evidence()$identity, "match")
  expect_equal(evidence()$platform, "different")
  desc$Built <- NULL
  expect_equal(evidence()$platform, "unverified")
  desc$Repository <- "Bioconductor 3.22"
  expect_equal(.fidelity_report(list(evidence()), NULL, "3.21")$bioconductor$status, "different")
  expect_equal(.fidelity_report(list(evidence()), NULL, "3.22")$bioconductor$status, "match")
})

test_that("a Git pin needs the original commit and detached copies cannot prove a cache hash", {
  record <- list(Package = "demo", Version = "1.0.0", Source = "GitHub",
                 RemoteType = "github", RemoteUsername = "org", RemoteRepo = "demo",
                 RemoteSha = strrep("a", 40))
  desc <- record
  evidence <- function() .fidelity_package(record, desc, tempdir(), list())
  expect_equal(evidence()$identity, "match")
  record$Hash <- strrep("1", 32)
  expect_equal(evidence()$cache_hash, "unverified")
  expect_equal(evidence()$identity, "unverified")
  desc$RemoteSha <- NULL
  expect_equal(evidence()$source, "unverified")
  desc$RemoteSha <- strrep("b", 40)
  expect_equal(evidence()$source, "different")
  expect_equal(evidence()$identity, "different")
})

test_that("lockless population and both update paths reject an unloadable current package", {
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  lib <- renv::paths$library(project = sb$project)
  dir.create(lib, recursive = TRUE)
  stopifnot(file.copy(find.package("renv"), lib, recursive = TRUE))
  writeLines("# existing project", file.path(sb$project, "renv/activate.R"))
  writeLines(c("library(dcUp)", "library(dcStay)"), file.path(sb$project, "analysis.R"))
  packages <- c("dcUp", "dcStay")
  utils::install.packages(packages, lib = lib, repos = c(CRAN = fx$old),
                          type = "source", quiet = TRUE)
  writeLines('stop("broken")', file.path(lib, "dcStay", "R", "dcStay"))
  old <- options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  on.exit(options(old), add = TRUE)

  populated <- renv3_populate(sb$project, prefer_binaries = FALSE)
  path <- renv::paths$lockfile(project = sb$project)
  expect_false(file.exists(path))
  expect_identical(.recovery_run_fixture(lib, "dcUp"), "1.0.0")

  records <- lapply(packages, function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  })
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$old)),
               Packages = stats::setNames(records, packages))
  renv::lockfile_write(lock, path)
  options(repos = c(CRAN = fx$old), renv.config.repos.override = fx$old)
  current <- renv3_update(args_update = list(project = sb$project, library = lib),
                          backend = "native", prefer_cache = TRUE, prefer_binaries = FALSE,
                          details = TRUE)
  expect_true(all(vapply(current$packages, function(row) row$outcome == "already_current", FALSE)))
  expect_identical(.recovery_run_fixture(lib, "dcUp"), "1.0.0")

  lock$R$Repositories$CRAN <- fx$new
  renv::lockfile_write(lock, path)
  options(repos = c(CRAN = fx$new), renv.config.repos.override = fx$new)
  updated <- renv3_update(args_update = list(project = sb$project, library = lib),
                          backend = "native", prefer_binaries = FALSE, details = TRUE)
  expect_identical(.recovery_run_fixture(lib, "dcUp"), "2.0.0")
  for (result in list(populated, current, updated)) {
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    expect_identical(rows$dcStay$usability$loadability, "unloadable")
    expect_identical(rows$dcUp$usability$loadability, "loadable")
    expect_identical(result$status, "partial")
    expect_identical(result$environment_status, "partial")
  }
})

test_that("transactional restore checks retained packages and leaves exclusions unprobed", {
  skip_on_cran()
  skip_if_not("transactional" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  repos <- c(CRAN = .recovery_update_fixture(repository = "CRAN")$old)
  packages <- c("dcStay", "dcUp", "dcSkipped")
  utils::install.packages(packages, lib = sb$library, repos = repos, type = "source", quiet = TRUE)
  writeLines('stop("broken")', file.path(sb$library, "dcStay", "R", "dcStay"))
  records <- lapply(packages, function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  })
  renv::lockfile_write(list(
    R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
    Packages = stats::setNames(records, packages)
  ), file.path(sb$project, "renv.lock"))
  testthat::local_mocked_bindings(restore = function(transactional = FALSE, ...) NULL,
                                  .package = "renv")
  result <- renv3_restore(transactional = TRUE, backend = "native", details = TRUE,
                          prefer_binaries = FALSE, args_restore = list(
                            project = sb$project, library = sb$library, exclude = "dcSkipped"))
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(rows$dcStay$usability$loadability, "unloadable")
  expect_identical(rows$dcUp$usability$loadability, "loadable")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "1.0.0")
  expect_identical(rows$dcSkipped$outcome, "skipped")
  expect_identical(rows$dcSkipped$usability$loadability, "unverified")
  expect_identical(result$status, "partial")
  expect_identical(result$environment_status, "partial")
})
