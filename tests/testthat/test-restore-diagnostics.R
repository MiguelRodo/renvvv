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
  expect_true(any(grepl("dcBlocked is blocked by dcMissing", lines)))
  expect_identical(rows$dcBroken$recovery$planned_source, "source")
  expect_true(any(vapply(result$attempt_log, function(x) {
    identical(x$diagnostics$dcBroken, rows$dcBroken$recovery$error)
  }, FALSE)))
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
  previous <- Sys.getenv("RENVVV_LOG_DIR", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENVVV_LOG_DIR") else
    Sys.setenv(RENVVV_LOG_DIR = previous), add = TRUE)
  Sys.setenv(RENVVV_LOG_DIR = sb$root)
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
  saved <- readLines(list.files(sb$root, "^renvvv-failure-", full.names = TRUE))
  expect_length(saved, 3L)
  expect_true(any(grepl("missing.h", saved)))
  expect_false(any(grepl("private|example.org|user:pw", c(saved, readLines(progress)))))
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

test_that("GCC quotes and flags survive the diagnostic filter without leaking credentials", {
  gcc <- "eval_utils.c:5:11: error: implicit declaration of function \u2018PRENV\u2019"
  expect_identical(.recovery_diagnostic("pkg", NULL, paste0(gcc, " [-Wimplicit-function-declaration]")),
                   "eval_utils.c:5:11: error: implicit declaration of function 'PRENV'")
  expect_identical(.recovery_diagnostic("pkg", NULL, paste0(gcc, "; did you mean 'private'?")),
                   "eval_utils.c:5:11: error: implicit declaration of function 'PRENV'")
  arity <- "genstring.c:41:5: error: too many arguments to function 'fastrank'; expected 0, have 8"
  expect_match(.recovery_diagnostic("pkg", NULL, arity), "fastrank.*expected 0, have 8")
  expect_null(.recovery_diagnostic("pkg", NULL, paste(gcc, "token private")))
  expect_null(.recovery_diagnostic("pkg", NULL, "there is no package called 'github_pat_private'"))
  expect_identical(.recovery_diagnostic("pkg", NULL, "there is no package called 'helper'"),
                   "Missing package: helper")
})
