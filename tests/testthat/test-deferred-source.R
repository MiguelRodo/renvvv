test_that("sources retry once with multiple newly published locked imports and unblock clients", {
  skip_if_not("strict" %in% names(formals(renv::restore)))
  # R CMD check hides undeclared imports even in the staged library. Model
  # ordinary R CMD INSTALL for these deliberately incomplete test packages.
  check <- Sys.getenv("_R_CHECK_INSTALL_DEPENDS_", unset = NA_character_)
  if (!is.na(check)) {
    Sys.unsetenv("_R_CHECK_INSTALL_DEPENDS_")
    on.exit(Sys.setenv(`_R_CHECK_INSTALL_DEPENDS_` = check), add = TRUE)
  }
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  opts <- options(renv.config.install.jobs = 1L)
  on.exit(options(opts), add = TRUE)
  dir.create("repo/src/contrib", recursive = TRUE)
  log <- file.path(sb$root, "attempts")
  make <- function(pkg, dep = NULL, hidden = NULL) {
    dir.create(file.path(pkg, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", pkg), "Version: 1.0", "Title: Test",
                 "Description: Test.", "Author: Test", "License: MIT",
                 "Maintainer: Test <test@example.org>",
                 if (length(dep)) paste("Imports:", dep)), file.path(pkg, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (length(c(hidden, dep)))
      paste0("importFrom(", c(hidden, dep), ", fixture)")), file.path(pkg, "NAMESPACE"))
    writeLines(c("fixture <- function() 'ok'",
                 if (pkg == "aAgain") "stop('permanent failure after missing import')"),
               file.path(pkg, "R", "f.R"))
    # Record real R CMD INSTALL invocations, including builds that fail.
    for (script in c("configure", "configure.win")) {
      path <- file.path(pkg, script)
      command <- paste("echo", pkg, ">>", shQuote(log, type = "sh"))
      writeBin(charToRaw(paste0("#!/bin/sh\n", command, "\n")), path)
      Sys.chmod(path, "0755")
    }
    utils::tar(file.path("repo/src/contrib", paste0(pkg, "_1.0.tar.gz")), pkg,
               compression = "gzip", tar = "internal")
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN",
         Requirements = c("R", dep))
  }
  # A real, loadable ambient package must not rescue an undeclared import.
  dir.create("ambient")
  invisible(make("neverLocked"))
  expect_equal(system2(file.path(R.home("bin"), "R"),
                       c("CMD", "INSTALL", "-l", "ambient", "neverLocked"),
                       stdout = FALSE, stderr = FALSE), 0L)
  expect_true(file.remove("repo/src/contrib/neverLocked_1.0.tar.gz"))
  expect_identical(.recovery_run_fixture(normalizePath("ambient"), "neverLocked"), "ok")
  previous <- .libPaths()
  on.exit(.libPaths(previous), add = TRUE)
  .libPaths(c(normalizePath("ambient"), previous))
  writeLines(character(), log)
  # Lazy loading reports only the first missing namespace. The single retry
  # must see both verified imports while the ambient namespace stays hidden.
  records <- list(aEarly = make("aEarly", hidden = c("zLate", "zOther")),
                  aAmbient = make("aAmbient", hidden = c("zLate", "neverLocked")),
                  aAgain = make("aAgain", hidden = "zLate"),
                  bBad = make("bBad", hidden = "neverLocked"),
                  bHeld = make("bHeld", "aAgain"),
                  cChild = make("cChild", "aEarly"),
                  dBlocked = make("dBlocked", "bBad"),
                  eIndirect = make("eIndirect", "dBlocked"),
                  fFree = make("fFree"), zLate = make("zLate"), zOther = make("zOther"))
  tools::write_PACKAGES("repo/src/contrib", type = "source")
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url("repo"))), Packages = records)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  bytes <- function() readBin(path, "raw", file.size(path))
  before <- bytes()
  result <- renvvv_restore(args_restore = list(lockfile = path, project = sb$project,
                                              library = sb$library),
                           binary_policy = "exact", prefer_binaries = FALSE, details = TRUE)
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_identical(bytes(), before)
  expect_identical(result$status, "partial")
  expect_equal(sort(readLines(log)), sort(c("aAgain", "aAgain", "aEarly", "aEarly",
                                            "aAmbient", "aAmbient", "bBad", "cChild",
                                            "fFree", "zLate", "zOther")))
  for (p in c("aEarly", "cChild", "fFree", "zLate", "zOther"))
    expect_identical(.recovery_run_fixture(sb$library, p), "ok")
  retries <- Filter(function(x) x$strategy == "deferred_source", result$attempt_log)
  expect_identical(sort(unname(unlist(lapply(retries, `[[`, "packages")))),
                   c("aAgain", "aAmbient", "aEarly"))
  expect_identical(rows$aAmbient$recovery$state, "missing")
  expect_identical(rows$bHeld$recovery$blocked_by, "aAgain")
  expect_identical(rows$aAgain$reason, "Source installation failed.")
  expect_identical(rows$bBad$recovery$state, "missing")
  for (p in c("dBlocked", "eIndirect"))
    expect_true("bBad" %in% rows[[p]]$recovery$blocked_by)
})

test_that("a generic install summary cannot hide fatal source errors", {
  old <- options(renv.verbose = FALSE, renv.caution.verbose = FALSE,
                 renv.pretty.print.emitter = identity)
  on.exit(options(old))
  log <- tempfile()
  on.exit(unlink(log), add = TRUE)
  .recovery_install_log({
    if (isTRUE(getOption("renv.caution.verbose")))
      getOption("renv.pretty.print.emitter", writeLines)("Permission denied")
  }, log)
  expect_identical(readLines(log), "Permission denied")
  expect_identical(getOption("renv.pretty.print.emitter"), identity)
  expect_false(getOption("renv.caution.verbose"))
  e <- simpleError('failed to install "pkg"')
  for (line in c("Permission denied", "SHA256 checksum mismatch", "Read-only file system")) {
    expect_error(.recovery_source_errors(e, line, "pkg", list(pkg = character())), "Fatal")
  }
})
