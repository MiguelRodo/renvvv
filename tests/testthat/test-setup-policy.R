test_that("setup provisions and verifies locked roots selected only for population", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  for (snapshot in c(FALSE, TRUE)) {
    sb <- .recovery_sandbox()
    path <- file.path(sb$project, "renv.lock")
    renv::lockfile_write(fx$cases$consistent, path)
    before <- tools::md5sum(path)
    writeLines('{"operations":{"restore":{"packages":[]},
      "populate":{"packages":["dcRight","dcZAfter"],"skip":["dcZAfter"]}}}',
      file.path(sb$project, "renvvv.json"))
    result <- renv3_setup(sb$project, sb$library, snapshot = snapshot, prefer_binaries = FALSE)
    expect_length(result$phases$restore$packages, 0L)
    expect_identical(result$environment_status, "complete")
    expect_setequal(as.character(result$phases$verify$packages_verified), c("dcRight", "dcDep"))
    expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")
    expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
    expect_false(any(dir.exists(file.path(sb$library, c("dcABefore", "dcZAfter")))))
    expect_identical(result$lockfile_fidelity, "exact")
    expect_identical(result$snapshot_outcome, if (snapshot) "unchanged" else "skipped")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("setup rechecks a shared restore root against the population pin", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  setup <- function(version, snapshot) {
    writeLines(sprintf('{"operations":{"populate":{"packages":["dcABefore"],
      "pins":{"dcABefore":{"version":"%s"}}}}}', version), file.path(sb$project, "renvvv.json"))
    renv3_setup(sb$project, sb$library, snapshot = snapshot, prefer_binaries = FALSE)
  }
  expect_identical(setup("1.0.0", FALSE)$status, "complete")
  for (snapshot in c(FALSE, TRUE)) {
    matching <- setup("1.0.0", snapshot)
    expect_identical(matching$status, "complete")
    expect_identical(matching$policy_compliance, "compliant")
    expect_identical(matching$phases$restore$attempts, 0L)
    expect_identical(matching$phases$populate$attempts, 0L)
    expect_length(matching$phases$populate$packages, 0L)
    expect_identical(matching$phases$verify$verified, 1L)
    expect_identical(tools::md5sum(path), before)

    mismatch <- setup("1.0.9", snapshot)
    expect_identical(mismatch$status, "failed")
    expect_identical(mismatch$policy_compliance, "violated")
    expect_identical(mismatch$phases$restore$status, "complete")
    expect_identical(mismatch$phases$populate$packages[[1L]]$package, "dcABefore")
    expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("setup snapshot needs a compatible locked copy of a skipped prerequisite", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  repos <- c(CRAN = fx$repo)
  old <- options(renv.config.pak.enabled = FALSE, repos = repos)
  on.exit(options(old), add = TRUE)
  writeLines("library(dcProbeUser)", file.path(sb$project, "analysis.R"))
  writeLines('{"operations":{"snapshot":{"skip":["dcProbe"]}}}', file.path(sb$project, "renvvv.json"))
  path <- file.path(sb$project, "renv.lock")
  lock <- fx$cases$policy
  lock$Packages <- lock$Packages["dcProbe"]
  for (present in c(FALSE, TRUE)) {
    original <- lock
    if (!present) original$Packages <- list()
    renv::lockfile_write(original, path)
    original <- renv::lockfile_read(path)
    before <- tools::md5sum(path)
    result <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE)
    expect_identical(result$environment_status, "complete")
    expect_true("dcProbeUser" %in% result$phases$verify$packages_verified)
    expect_identical(.recovery_run_fixture(sb$library, "dcProbeUser"), "1.0.0")
    saved <- renv::lockfile_read(path)$Packages
    if (!present) {
      expect_identical(result$snapshot_outcome, "partial")
      expect_true("dcProbeUser" %in% result$phases$snapshot$omitted)
      expect_null(saved$dcProbeUser)
      expect_identical(tools::md5sum(path), before)
    } else {
      expect_identical(result$snapshot_outcome, "written")
      expect_identical(saved$dcProbeUser$Version, "1.0.0")
      expect_identical(saved$dcProbe, original$Packages$dcProbe)
    }
  }
})

test_that("setup compares update-only packages to their original identities", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  writeLines('{"operations":{"restore":{"packages":[]},"populate":{"packages":[]},
              "update":{"packages":["dcABefore"]}}}', file.path(sb$project, "renvvv.json"))
  result <- renv3_setup(sb$project, sb$library, update = TRUE, prefer_binaries = FALSE)
  expect_identical(result$phases$update$packages[[1L]]$lockfile$version, "1.0.0")
  expect_identical(result$lockfile_fidelity, "exact")
  expect_identical(result$environment_status, "complete")
  expect_identical(tools::md5sum(path), before)
})

test_that("partial setup cannot break a retained client's recorded upper bound", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages[c("dcRight", "dcDep")]
  lock$Packages$dcRight$Imports <- "dcDep (< 2.0)"
  lock$Packages$dcDep$Version <- "1.0.0"
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  result <- renv3_setup(sb$project, sb$library, packages = "dcDep", skip = "dcRight",
                        pins = list(dcDep = list(version = "2.0.0")), prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(result$snapshot_outcome, "partial")
  expect_true("dcDep" %in% result$phases$snapshot$omitted)
  expect_identical(tools::md5sum(path), before)
})

test_that("snapshot-only digest evidence is checked even for an unchanged version", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  path <- file.path(sb$project, "renv.lock")
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  # Make a private copy before adding archive evidence.
  private <- tempfile(tmpdir = sb$root)
  dir.create(private)
  expect_true(file.copy(file.path(sb$library, "dcABefore"), private, recursive = TRUE))
  desc <- file.path(private, "dcABefore", "DESCRIPTION")
  lines <- grep("^RemoteArchiveSHA256:", readLines(desc), invert = TRUE, value = TRUE)
  sha <- strrep("a", 64)
  config <- list(operations = list(snapshot = list(pins = list(dcABefore = list(sha256 = sha)))))
  for (digest in list(NULL, strrep("b", 64), sha)) {
    writeLines(c(lines, if (length(digest)) paste("RemoteArchiveSHA256:", digest)), desc)
    result <- renv3_setup(sb$project, private, policy = config, prefer_binaries = FALSE)
    expect_identical(result$environment_status, "complete")
    if (identical(digest, sha)) {
      expect_identical(result$policy_compliance, "compliant")
      expect_identical(renv::lockfile_read(path)$Packages$dcABefore$SHA256, sha)
    } else {
      expect_identical(result$policy_compliance, "violated")
      expect_identical(result$snapshot_outcome, "partial")
      expect_true("dcABefore" %in% result$phases$snapshot$policy_failures)
      expect_identical(tools::md5sum(path), before)
    }
  }
})

test_that("implicit snapshot.dev selection is independent of update roots and skips", {
  skip_on_cran()
  skip_if_not(is.function(renv::settings$snapshot.dev))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(renv.config.pak.enabled = FALSE, repos = c(CRAN = fx$repo))
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages["dcABefore"]
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  lock$Packages <- list()
  renv::lockfile_write(lock, path)
  renv::settings$snapshot.type("implicit", project = sb$project)
  renv::settings$snapshot.dev(TRUE, project = sb$project)
  for (used in c(FALSE, TRUE)) {
    writeLines(c("Package: demo", "Version: 1.0", if (used) "Suggests: dcABefore"),
               file.path(sb$project, "DESCRIPTION"))
    rule <- if (used) "skip" else "packages"
    writeLines(sprintf('{"operations":{"update":{"%s":["dcABefore"]}}}', rule),
               file.path(sb$project, "renvvv.json"))
    for (snapshot in c(FALSE, TRUE)) {
      run <- renv3_setup(sb$project, sb$library, update = TRUE, snapshot = snapshot,
                         prefer_binaries = FALSE)
      expect_identical(run$status, "complete")
      expect_identical("dcABefore" %in% run$phases$verify$packages_verified, used)
      expect_identical("dcABefore" %in% names(renv::lockfile_read(path)$Packages), used && snapshot)
    }
  }
})
