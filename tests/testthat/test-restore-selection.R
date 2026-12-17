test_that("a subset applies mirror and binary restrictions only to selected sources", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  stopifnot(file.copy(file.path(fx$workspace, "dcABefore"), sb$project, recursive = TRUE))
  lock <- list(
    R = list(Version = as.character(getRversion()), Repositories = list(CRAN = fx$repo)),
    Packages = list(
      dcABefore = list(Package = "dcABefore", Version = "1.0.0",
                       Source = "Local", Path = "./dcABefore"),
      dcOther = list(Package = "dcOther", Version = "1.0.0",
                     Source = "Repository", Repository = "https://excluded.invalid/private")
    )
  )
  file <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, file)
  before <- tools::md5sum(file)
  args <- list(project = sb$project, library = sb$library, packages = "dcABefore",
               repos = c(CRAN = fx$repo))
  binary <- renv3_restore(args_restore = args, args_install = list(type = "binary"),
                          binary_policy = "exact", details = TRUE)
  expect_identical(binary$status, "failed")
  expect_match(binary$packages[[1L]]$reason, "binary-only")
  expect_false(dir.exists(file.path(sb$library, "dcABefore")))
  source <- renv3_restore(args_restore = args, args_install = list(type = "source"),
                          binary_policy = "exact", details = TRUE)
  expect_identical(source$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcABefore"), "1.0.0")
  expect_identical(tools::md5sum(file), before)

  # A configured exact subset must keep the same acquisition safeguards
  # when a plain repository record replaces the local source.
  old <- options(renvvv.restore_policy = "exact")
  on.exit(options(old), add = TRUE)
  lock$Packages$dcABefore <- list(Package = "dcABefore", Version = "1.0.0",
                                  Source = "Repository", Repository = "CRAN")
  renv::lockfile_write(lock, file)
  before <- tools::md5sum(file)
  args$library <- file.path(sb$root, "subset")
  binary <- renv3_restore(args_restore = args, args_install = list(type = "binary"),
                          prefer_binaries = FALSE, details = TRUE)
  expect_identical(binary$status, "failed")
  expect_identical(binary$attempts, 0L)
  expect_false(dir.exists(file.path(args$library, "dcABefore")))
  verified <- renv3_restore(args_restore = args, prefer_binaries = FALSE, details = TRUE)
  expect_identical(verified$status, "complete")
  expect_identical(verified$recovery$mode, "exact")
  expect_identical(.recovery_run_fixture(args$library, "dcABefore"), "1.0.0")
  expect_false(dir.exists(file.path(args$library, "dcOther")))
  expect_identical(tools::md5sum(file), before)
})

test_that("status never resolves a remote, even when the remote is unnamed", {
  sb <- .recovery_sandbox()
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProbe",
               "Remotes: private/mono"), file.path(sb$project, "DESCRIPTION"))
  testthat::local_mocked_bindings(.remote_plan = function(...) stop("unexpected lookup"))
  expect_identical(renv3_status(sb$project, sb$library)$comparison, "no_lock")
})
