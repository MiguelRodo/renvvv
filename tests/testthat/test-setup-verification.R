test_that("setup reuses published probes only through read-only discovery", {
  skip_on_cran()
  skip_if_not(all(c("strict", "retry") %in% names(formals(renv::restore))))
  sb <- .recovery_sandbox()
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress, renv.config.pak.enabled = FALSE,
                 renv.config.cache.enabled = FALSE)
  on.exit(options(old), add = TRUE)
  lock <- .recovery_fixture()$cases$right
  renv::lockfile_write(lock, file.path(sb$project, "renv.lock"))
  original <- .recovery_loadable
  calls <- character()
  testthat::local_mocked_bindings(.recovery_loadable = function(pkg, lib, script, ...) {
    calls <<- c(calls, lib)
    original(pkg, lib, script, ...)
  })
  run <- renv3_setup(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(run$status, "complete")
  expect_identical(run$phases$verify$reused, 2L)
  expect_identical(sum(calls == sb$library), 2L)
  expect_true(any(calls != sb$library))
  expect_null(attr(run$phases$restore, "target_checks"))
  expect_true(run$phases$verify$elapsed >= 0)
  messages <- readLines(progress)
  expect_true(any(grepl("Checked 2 of 2 final packages, reused 2 .*s elapsed", messages)))
  timings <- run$phases$restore$timings
  expect_gt(timings$verification, 0)
  expect_gt(timings$backend, 0)
  expect_identical(.recovery_run_fixture(sb$library, "dcRight"), "1.0.0")

  requirements <- .populate_requirements(sb$project, lock, FALSE)
  evidence <- list(identity = .setup_identity(sb$library, .recovery_base_packages()),
                   packages = names(lock$Packages))
  verify <- function(phases = run$phases) .setup_verify(phases, sb$library, requirements, evidence)
  expect_identical(verify(c(run$phases, list(update = list())))$reused, 0L)
  populated <- run$phases
  populated$populate$scan$planned <- "dcNew"
  expect_identical(verify(populated)$reused, 0L)
  path <- file.path(sb$library, "dcDep", "DESCRIPTION")
  cat("RemoteSha: changed\n", file = path, append = TRUE)
  calls <- character()
  expect_identical(verify()$reused, 0L)
  expect_identical(length(calls), 2L)
  evidence$identity <- .setup_identity(sb$library, .recovery_base_packages())
  writeLines('stop("broken")', file.path(sb$library, "dcDep", "R", "dcDep"))
  expect_true("dcRight" %in% names(verify()$unresolved))
})
