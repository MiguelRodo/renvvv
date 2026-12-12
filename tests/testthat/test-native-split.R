# Simulate interruption at the public installer boundary, after a real
# partial installation. All surviving requests go to the real renv backend.
.native_split_run <- function(depth, named, warm, policy = NULL) {
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  lock <- fx$cases$failures
  survivors <- c("dcProbe", "dcProbeUser", "dcABefore", "dcZAfter", "dcPakIndependent")
  lock$Packages <- lapply(stats::setNames(survivors, survivors), function(pkg) {
    list(Package = pkg, Version = "1.0.0", Source = "Repository", Repository = "CRAN",
         Requirements = if (pkg == "dcProbeUser") "dcProbe" else "R")
  })
  if (named) {
    lock$Packages <- c(lock$Packages, fx$cases$failures$Packages[c("dcMissing", "dcBlocked")])
    lock$Packages$dcIndirect <- list(Package = "dcIndirect", Version = "1.0.0",
                                    Source = "Repository", Repository = "CRAN",
                                    Requirements = "dcBlocked")
  }
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  real <- renv::restore
  calls <- list()
  interrupted <- function(packages, ..., strict, retry) {
    calls[[length(calls) + 1L]] <<- packages
    if (length(calls) == 1L) {
      real(packages = "dcProbe", ..., strict = strict, retry = retry)
      if (!named) stop("package installation failed")
    }
    if ("dcMissing" %in% packages) stop('failed to install "dcMissing"')
    real(packages = packages, ..., strict = strict, retry = retry)
  }
  testthat::local_mocked_bindings(restore = interrupted, .package = "renv")
  result <- if (warm) {
    renvvv_prewarm(path, project = sb$project, backend = "native", split_depth = depth,
                   binary_policy = policy, prefer_binaries = FALSE)
  } else {
    renvvv_restore(args_restore = list(lockfile = path, project = sb$project, library = sb$library),
                   backend = "native", split_depth = depth, binary_policy = policy,
                   prefer_binaries = FALSE, details = TRUE)
  }
  expect_identical(tools::md5sum(path), before)
  expect_identical(result$status, if (named) "partial" else "complete")
  expect_identical(result$attempts, length(calls))
  expect_identical(anyDuplicated(lapply(calls, sort)), 0L)
  expect_false("dcProbe" %in% unlist(calls[-1L]))
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  for (p in survivors) {
    expect_identical(if (warm) rows[[p]]$state else rows[[p]]$recovery$state, "exact")
  }
  if (named && depth > 0L) {
    expect_false(any(c("dcMissing", "dcBlocked", "dcIndirect") %in% unlist(calls[-1L])))
    for (p in c("dcBlocked", "dcIndirect")) {
      row <- if (warm) rows[[p]] else rows[[p]]$recovery
      expect_identical(row$blocked_by, "dcMissing")
    }
  }
  unname(vapply(result$attempt_log, `[[`, "", "strategy"))
}

test_that("named native failures partition unfinished work and preserve verified inputs", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  old <- .native_split_run(0L, TRUE, FALSE, "exact")
  expect_identical(old, c("batch", rep("native_fallback", 4L)))
  expect_identical(.native_split_run(1L, TRUE, FALSE, "exact"), c("batch", "partition"))
  expect_identical(.native_split_run(1L, TRUE, TRUE), c("batch", "partition"))
})

test_that("unnamed native failures bisect only remaining roots", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  old <- .native_split_run(0L, FALSE, TRUE, "exact")
  expect_identical(old, c("batch", rep("native_fallback", 4L)))
  expect_identical(.native_split_run(1L, FALSE, TRUE, "exact"), c("batch", "bisection", "bisection"))
  expect_identical(.native_split_run(1L, FALSE, FALSE), c("batch", "bisection", "bisection"))
})

test_that("native splitting respects the depth budget, deduplication and fatal errors", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  pkgs <- paste0("fixture", 1:8)
  records <- lapply(stats::setNames(pkgs, pkgs), function(p) {
    list(Package = p, Version = "1.0", Source = "Repository", Repository = "CRAN")
  })
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(sb$root))),
               Packages = records)
  calls <- list()
  error <- "package installation failed"
  diagnostic <- ""
  testthat::local_mocked_bindings(restore = function(packages, ..., strict, retry) {
    calls[[length(calls) + 1L]] <<- sort(packages)
    if (nzchar(diagnostic)) cat(diagnostic, "\n")
    stop(error)
  }, .package = "renv")
  run <- function(depth) {
    calls <<- list()
    suppressMessages(renvvv_restore(
      args_restore = list(lockfile = lock, library = sb$library, project = sb$project),
      backend = "native", split_depth = depth, binary_policy = "exact",
      prefer_binaries = FALSE, details = TRUE
    ))
  }
  for (depth in 0:3) {
    result <- run(depth)
    strategies <- vapply(result$attempt_log, `[[`, "", "strategy")
    expect_equal(sum(strategies == "bisection"), 2^(depth + 1L) - 2L)
    expect_identical(sum(lengths(calls) == 1L), 8L)
    expect_identical(anyDuplicated(calls), 0L)
    expect_identical(result$attempts, length(calls))
  }
  for (error in c("unknown repository configuration", "permission denied",
                  "SHA256 checksum mismatch", 'failed to install "unknown"')) {
    expect_error(run(3L), error)
    expect_length(calls, 1L)
  }
  error <- "package installation failed"
  diagnostic <- "Permission denied"
  expect_error(run(3L), "Fatal")
  expect_length(calls, 1L)
})
