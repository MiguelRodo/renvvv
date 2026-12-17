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

test_that("an exact Git root cannot be replaced by a subdirectory at the same commit", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  record <- list(Package = "demo", Version = "1.0", Source = "GitHub",
                 RemoteHost = "api.github.com", RemoteType = "github",
                 RemoteUsername = "owner", RemoteRepo = "monorepo",
                 RemoteRef = "main", RemoteSha = strrep("a", 40))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list(demo = record))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  dir.create(file.path(sb$library, "demo"))
  record$Source <- NULL
  record$RemoteSubdir <- "other"
  write.dcf(as.data.frame(record, stringsAsFactors = FALSE), file.path(sb$library, "demo", "DESCRIPTION"))
  result <- renv3_snapshot(sb$project, sb$library, "demo", pins = list(demo = list(exact = TRUE)))
  expect_false(identical(result$status, "complete"))
  expect_match(result$omitted[["demo"]], "policy")
  expect_identical(tools::md5sum(path), before)
})

test_that("snapshot retains the resolved private Bioconductor channel of skipped packages", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  dir.create(file.path(sb$library, "demo"))
  writeLines(c("Package: demo", "Version: 2.0.0", "Repository: CRAN"),
             file.path(sb$library, "demo", "DESCRIPTION"))
  mirror <- "https://private.invalid/packages/3.21/bioc"
  repos <- list(CRAN = .empty_repo(), BioCsoft = mirror)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = repos),
               Bioconductor = list(Version = "3.21"),
               Packages = list(privateTool = list(Package = "privateTool", Version = "1.0",
                                                  Source = "Bioconductor")))
  path <- file.path(sb$project, "renv.lock")
  origin <- function(x) {
    .policy_record_repository(x$Packages$privateTool, .policy_repositories(x), x$Bioconductor$Version)
  }
  for (label in c("Bioconductor 3.21", "BioCsoft")) {
    lock$Packages$privateTool$Repository <- label
    renv::lockfile_write(lock, path)
    expect_identical(origin(renv::lockfile_read(path)), mirror)
    result <- renv3_snapshot(sb$project, sb$library, "demo", skip = "privateTool")
    expect_identical(result$status, "complete", info = result$snapshot_error)
    expect_identical(origin(renv::lockfile_read(path)), mirror)
  }
  fresh <- lock
  fresh$Packages <- list()
  fresh$R$Repositories$BioCsoft <- "https://other.invalid/packages/3.21/bioc"
  expect_error(.snapshot_retain(fresh, lock, "privateTool"), "Conflicting Bioconductor")
})

test_that("standalone publication retains verified archive checksums for the next exact request", {
  sb <- .recovery_sandbox()
  repo <- .empty_repo()
  old <- options(repos = c(CRAN = repo))
  on.exit(options(old), add = TRUE)
  sha <- strrep("a", 64)
  md5 <- strrep("b", 32)
  record <- list(Package = "demo", Version = "1.0.0", Source = "Repository",
                 Repository = "CRAN", SHA256 = sha, MD5sum = md5)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
               Packages = list(demo = record))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  dir.create(file.path(sb$library, "demo"))
  desc <- file.path(sb$library, "demo", "DESCRIPTION")
  writeLines(c("Package: demo", "Version: 1.0.0", "Repository: CRAN", "RemoteType: standard",
               paste("RemoteRepos:", repo), paste("RemoteArchiveSHA256:", sha),
               paste("RemoteArchiveMD5sum:", md5)), desc)
  run <- function() renv3_snapshot(sb$project, sb$library, "demo", pins = list(demo = list(exact = TRUE)))
  for (i in 1:2) {
    result <- run()
    expect_identical(result$status, "complete", info = result$snapshot_error)
    saved <- renv::lockfile_read(path)$Packages$demo
    expect_identical(saved$SHA256, sha)
    expect_identical(saved$MD5sum, md5)
  }
  before <- tools::md5sum(path)
  writeLines(sub(sha, strrep("c", 64), readLines(desc), fixed = TRUE), desc)
  expect_false(identical(run()$status, "complete"))
  expect_identical(tools::md5sum(path), before)
})

test_that("protected records keep keyed Requirements and their version bounds", {
  sb <- .recovery_sandbox()
  old <- options(repos = c(CRAN = .empty_repo()))
  on.exit(options(old), add = TRUE)
  dir.create(file.path(sb$library, "demo"))
  path <- file.path(sb$project, "renv.lock")
  record <- list(Package = "client", Version = "1.0", Source = "Repository", Repository = "CRAN",
                 Requirements = list(demo = ">= 1.0"))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = .empty_repo())),
               Packages = list(client = record))
  for (version in c("1.2", "0.9")) {
    renv::lockfile_write(lock, path)
    before <- tools::md5sum(path)
    writeLines(c("Package: demo", paste("Version:", version), "Repository: CRAN"),
               file.path(sb$library, "demo", "DESCRIPTION"))
    result <- renv3_snapshot(sb$project, sb$library, "demo", skip = "client")
    if (version == "1.2") {
      expect_identical(result$status, "complete", info = result$snapshot_error)
      expect_setequal(names(result$packages), c("client", "demo"))
    } else {
      expect_identical(result$status, "partial")
      expect_match(result$unresolved$client, "demo >= 1.0")
      expect_identical(tools::md5sum(path), before)
    }
  }
})
