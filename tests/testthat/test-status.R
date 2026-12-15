test_that("offline status distinguishes exact versions, stale pins and failed loads", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  project <- sb$project
  library <- sb$library
  pkgs <- c("dcABefore", "dcZAfter", "dcProbe")
  utils::install.packages(pkgs, lib = library, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  lock <- fx$cases$failures
  lock$Packages <- lock$Packages[c("dcABefore", "dcMissing", "dcZAfter")]
  lock$Packages$dcABefore <- list(Package = "dcABefore", Version = "1.0.0",
    Source = "GitHub", RemoteUsername = "example", RemoteRepo = "one",
    RemoteSha = strrep("a", 40))
  lock$Packages$dcProbe <- list(Package = "dcProbe", Version = "2.0.0",
                                Source = "Repository", Repository = "CRAN")
  lock$Packages$dcZAfter$Version <- "0.9.0"
  path <- file.path(project, "renv.lock")
  renv::lockfile_write(lock, path)
  cat("RemoteType: github\nRemoteUsername: example\nRemoteRepo: one\nRemoteSha: ",
      strrep("b", 40), "\n", file = file.path(library, "dcABefore", "DESCRIPTION"),
      sep = "", append = TRUE)
  cat("Imports: dcMissing\n", file = file.path(library, "dcProbe", "DESCRIPTION"), append = TRUE)
  writeLines(c("Package: project", "Version: 1.0.0", "Imports: dcABefore (>= 2.0.0)"),
             file.path(project, "DESCRIPTION"))
  writeLines("stop('never run startup')", file.path(project, ".Rprofile"))
  contents <- list.files(project, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  before <- tools::md5sum(contents)
  inspect <- function(load) {
    report <- renv3_status(project, library, check_load = load)
    expect_identical(report$comparison, "incomplete")
    stats::setNames(report$packages, vapply(report$packages, `[[`, "", "package"))
  }
  rows <- inspect(FALSE)
  expect_identical(rows$dcABefore$version_match, "match")
  expect_identical(rows$dcABefore$source_match, "different")
  other <- lock$Packages$dcABefore
  other$RemoteSha <- strrep("b", 40)
  other$RemoteRepo <- "other"
  expect_identical(.status_source(file.path(library, "dcABefore"), other, lock), "different")
  expect_identical(rows$dcABefore$stale$required, "2.0.0")
  expect_identical(rows$dcMissing$version_match, "missing")
  expect_identical(rows$dcZAfter$version_match, "newer")
  expect_identical(rows$dcProbe$version_match, "older")
  expect_identical(rows$dcProbe$requirements, "blocked")
  expect_identical(as.character(rows$dcProbe$blocked_by), "dcMissing")
  expect_identical(rows$dcZAfter$loadability, "not_checked")
  expect_identical(rows$dcZAfter$source_availability, "not_checked")
  expect_identical(inspect(TRUE)$dcZAfter$loadability, "loadable")
  # Require a runtime library that does not exist in this disposable build.
  writeLines('dyn.load("missing-dcZAfter-library")', file.path(library, "dcZAfter", "R", "dcZAfter"))
  expect_identical(inspect(TRUE)$dcZAfter$loadability, "failed")
  expect_identical(tools::md5sum(contents), before)
  expect_identical(list.files(project, all.files = TRUE, no.. = TRUE, full.names = TRUE), contents)
})

test_that("status reports an empty project and preserves caller settings", {
  sb <- .recovery_sandbox()
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  result <- renvvv_status(sb$project, sb$library, profile = "test")
  expect_identical(result$comparison, "no_lock")
  expect_length(result$packages, 0L)
  expect_identical(Sys.getenv("RENV_PROFILE", unset = NA), old)
})

test_that("status checks DESCRIPTION requirements independently of discovery", {
  sb <- .recovery_sandbox()
  lock <- list(R = list(Version = as.character(getRversion())), Packages = list())
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  desc <- file.path(sb$project, "DESCRIPTION")
  writeLines(c("Package: project", "Version: 1.0.0", "Depends: R (>= 99.0)"), desc)
  target <- renv::paths$library(project = sb$project)
  expect_identical(as.character(renv3_status(sb$project)$libraries), target)
  # renv discovers itself from the lockfile even with no package records.
  renv::settings$ignored.packages(c("renv", "dcIgnored"), project = sb$project)
  result <- renv3_status(sb$project)
  expect_identical(result$comparison, "incomplete")
  expect_match(result$issues[["R"]], "requires R >= 99.0", fixed = TRUE)
  expect_length(result$packages, 0L)
  cat("Imports: dcIgnored\n", file = desc, append = TRUE)
  row <- renv3_status(sb$project, sb$library)$packages[[1L]]
  expect_identical(row$package, "dcIgnored")
  expect_identical(row$version_match, "missing")
})

test_that("status follows library order through transitive dependencies", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old_lib <- file.path(sb$root, "old_lib")
  dir.create(old_lib)
  new_lib <- sb$library
  utils::install.packages(c("dcDep", "dcRight"), lib = new_lib, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  old <- file.path(fx$workspace, "repo/src/contrib/Archive/dcDep/dcDep_1.0.0.tar.gz")
  utils::install.packages(old, lib = old_lib, repos = NULL, type = "source", quiet = TRUE)
  renv::lockfile_write(fx$cases$right, file.path(sb$project, "renv.lock"))
  inspect <- function(libraries) {
    rows <- renv3_status(sb$project, libraries, check_load = TRUE)$packages
    stats::setNames(rows, vapply(rows, `[[`, "", "package"))
  }
  rows <- inspect(c(old_lib, new_lib))
  expect_identical(rows$dcDep$installed, "1.0.0")
  expect_identical(rows$dcRight$requirements, "blocked")
  expect_identical(rows$dcRight$loadability, "not_checked")
  expect_true(file.rename(file.path(new_lib, "dcRight"), file.path(old_lib, "dcRight")))
  rows <- inspect(c(new_lib, old_lib))
  expect_identical(rows$dcDep$installed, "2.0.0")
  expect_identical(rows$dcRight$requirements, "satisfied")
  expect_identical(rows$dcRight$loadability, "loadable")
  cat("Imports: dcMissing\n", file = file.path(new_lib, "dcDep", "DESCRIPTION"), append = TRUE)
  expect_identical(as.character(inspect(c(new_lib, old_lib))$dcRight$blocked_by), "dcMissing")
})

test_that("status distinguishes conflicting sources from missing evidence", {
  sb <- .recovery_sandbox()
  desc <- file.path(sb$library, "DESCRIPTION")
  rec <- list(Package = "fixture", Version = "1.0.0", Source = "Repository", Repository = "CRAN")
  fields <- c("Package: fixture", "Version: 1.0.0")
  writeLines(fields, desc)
  expect_identical(.status_source(sb$library, rec, NULL), "unverified")
  writeLines(c(fields, "RemoteType: github", paste("RemoteSha:", strrep("b", 40))), desc)
  expect_identical(.status_source(sb$library, rec, NULL), "different")
  rec$Source <- "URL"
  rec$RemoteType <- "url"
  rec$RemoteUrl <- "https://example.invalid/one.tar.gz"
  writeLines(c(fields, "RemoteType: url", "RemoteUrl: https://example.invalid/two.tar.gz"), desc)
  expect_identical(.status_source(sb$library, rec, NULL), "different")
})

test_that("different spellings of equal versions have no upgrade direction", {
  expect_identical(.status_version("1.0-1", "1.0.1"), "equivalent")
  expect_identical(.status_version("1.0.1", "1.0-1"), "equivalent")
})
