test_that("snapshot preserves a skipped dependency closure and its repository", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  dir.create(file.path(sb$library, "demo"))
  writeLines(c("Package: demo", "Version: 2.0.0", "Repository: CRAN"),
             file.path(sb$library, "demo", "DESCRIPTION"))
  record <- function(pkg, deps = NULL) {
    list(Package = pkg, Version = "1.2.0", Source = "Repository", Repository = "CRAN",
         Requirements = deps)
  }
  origin <- .recovery_file_url(sb$root)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = origin)),
               Packages = list(client = record("client", "helper"), helper = record("helper", "leaf"),
                               leaf = record("leaf"), demo = record("demo")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  snapshot <- function() renv3_snapshot(sb$project, sb$library, "demo", skip = "client")
  result <- snapshot()
  expect_identical(result$status, "complete", info = result$snapshot_error)
  saved <- renv::lockfile_read(path)
  expect_setequal(names(saved$Packages), names(lock$Packages))
  repos <- unlist(saved$R$Repositories)
  expect_identical(.recovery_record_repository(saved$Packages$leaf, repos), origin)
  expect_identical(.recovery_record_repository(saved$Packages$demo, repos), .empty_repo())

  lock$Packages$helper$Imports <- "demo (< 2.0.0)"
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- snapshot()
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_match(result$unresolved$helper, "demo < 2.0.0")
  expect_identical(tools::md5sum(path), before)

  lock$Packages$helper$Imports <- NULL
  lock$Packages$leaf <- NULL
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- snapshot()
  expect_identical(result$status, "partial", info = result$snapshot_error)
  expect_identical(result$unresolved$helper, "leaf")
  expect_identical(tools::md5sum(path), before)

  lock$Packages$helper$Repository <- "missing"
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- snapshot()
  expect_identical(result$status, "failed")
  expect_match(result$snapshot_error, "repository")
  expect_identical(tools::md5sum(path), before)
})

test_that("standalone snapshot anchors movement to the original lock with or without pins", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  dir.create(file.path(sb$library, "demo"))
  writeLines(c("Package: demo", "Version: 2.0.0", "Repository: CRAN"),
             file.path(sb$library, "demo", "DESCRIPTION"))
  record <- function(pkg) {
    list(Package = pkg, Version = "1.2.0", Source = "Repository", Repository = "CRAN")
  }
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list(demo = record("demo"), other = record("other")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  for (pins in list(NULL, list(other = list(exact = TRUE)))) {
    result <- renv3_snapshot(sb$project, sb$library, "demo", limits = c(demo = "patch"), pins = pins)
    expect_match(result$omitted[["demo"]], "policy")
    expect_identical(tools::md5sum(path), before)
  }
  result <- renv3_snapshot(sb$project, sb$library, "demo", limits = c(demo = "major"))
  expect_identical(result$status, "complete", info = result$snapshot_error)
  expect_identical(renv::lockfile_read(path)$Packages$demo$Version, "2.0.0")
})
