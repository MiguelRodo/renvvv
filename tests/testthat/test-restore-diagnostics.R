test_that("native restore shows a direct compiler error and a separate download failure", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(.recovery_fixture()$cases$failures, path)
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress, renv.verbose = FALSE)
  on.exit(options(old))
  result <- renv3_restore(
    args_restore = list(lockfile = path, project = sb$project, library = sb$library),
    backend = "native", binary_policy = "exact", prefer_binaries = FALSE, details = TRUE
  )
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(result$status, "partial")
  expect_match(rows$dcBroken$recovery$error, "intentional fixture compilation failure")
  expect_match(rows$dcMissing$recovery$error, "[Dd]ownload")
  expect_identical(rows$dcBlocked$recovery$blocked_by, "dcMissing")
  expect_null(rows$dcBlocked$recovery$error)
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
  lines <- readLines(progress)
  for (pkg in c("dcBroken", "dcMissing")) {
    expect_true(paste0("strategy ", pkg, ": ", rows[[pkg]]$recovery$error) %in% lines)
  }

  messages <- testthat::capture_messages(renv3_restore(
    args_restore = list(lockfile = path, project = sb$project, library = sb$library),
    backend = "native", details = FALSE
  ))
  messages <- cli::ansi_strip(messages)
  failed <- grep("Could not restore ", messages, value = TRUE)
  expect_true(any(grepl("dcBroken", failed) & grepl("dcMissing", failed)))
  expect_true(any(grepl("dcBlocked is blocked by dcMissing", messages)))
})

test_that("only safe package-specific evidence is visible even with verbose renv", {
  sb <- .recovery_sandbox()
  progress <- file.path(sb$root, "progress")
  old <- options(renvvv.cli.progress = progress, renv.verbose = TRUE)
  on.exit(options(old))
  report <- new.env(parent = emptyenv())
  log <- file.path(sb$root, "log")
  output <- c(
    "- [fetch]: failed to download https://user:pw@example.org/file?token=private HTTP 404",
    "# build -----", "file.c:2:3: fatal error: missing.h: No such file or directory",
    "# other -----", "bad.c:2:3: error: #error Bearer private",
    "bad.c:3:4: error: https://user:pw@example.org/file",
    "bad.c:4:5: error: password private", "bad.c:5:6: error: private\033[31m",
    paste0("bad.c:6:7: error: ", strrep("private ", 50)), "ERROR: compilation failed"
  )
  expect_output(.recovery_install_log(writeLines(output), log), NA)
  error <- simpleError('failed to install "fetch", "build", "other", "client"')
  edges <- list(fetch = NULL, build = NULL, other = NULL, client = "build")
  suppressMessages(.recovery_source_errors(error, readLines(log), names(edges), edges, report))
  expect_identical(report$diagnostics, list(
    fetch = "Download failed: HTTP 404", build = output[3L], other = "Compilation failed."
  ))
  expect_false(any(grepl("private|example.org|user:pw", readLines(progress))))
})

test_that("automatic and legacy restore skip excluded roots on every attempt", {
  skip_if_not("exclude" %in% names(formals(renv::restore)))
  fx <- .recovery_fixture()
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Packages <- lock$Packages[c("dcABefore", "dcZAfter")]
  for (args in list(list(), list(backend = NULL))) {
    sb <- .recovery_sandbox()
    path <- file.path(sb$project, "renv.lock")
    renv::lockfile_write(lock, path)
    before <- tools::md5sum(path)
    args$args_restore <- list(lockfile = path, project = sb$project, library = sb$library,
                              exclude = "dcABefore")
    args$details <- TRUE
    result <- suppressMessages(do.call(renv3_restore, args))
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    expect_identical(result$status, "complete")
    expect_identical(rows$dcABefore$outcome, "skipped")
    expect_identical(rows$dcABefore$attempts, 0L)
    expect_false(file.exists(file.path(sb$library, "dcABefore")))
    expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")
    expect_identical(tools::md5sum(path), before)
  }
})

test_that("a requested subset cannot silently become a full restore", {
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library, packages = "dcMissing")
  expect_error(renv3_restore(args_restore = args), "Cannot read the requested renv lockfile", fixed = TRUE)
  expect_error(renv3_restore_and_update(args_restore = args), "for a subset", fixed = TRUE)
  expect_length(list.files(sb$library, all.files = TRUE, no.. = TRUE), 0L)
})
