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
