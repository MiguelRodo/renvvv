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
