# Run each case in a separate Rscript --vanilla session with an isolated temp directory.
# Rscript --vanilla tests/manual/windows-install.R direct verbose 3
# Rscript --vanilla tests/manual/windows-install.R direct default 3
# Install the intended renvvv build in a library visible to Rscript before wrapper mode.
# Rscript --vanilla tests/manual/windows-install.R wrapper default 2
# For renv 1.3.1 append "trace" to capture CMD INSTALL status before serialization.
# Rscript --vanilla tests/manual/windows-install.R direct verbose 1 disconnect
# This deliberately drops a successful worker reply.
# Expect "error reading from connection" and a nonzero exit for that control.
#
# #163 on Windows R 4.6.2 and renv 1.3.1. Both direct and wrapper controls
# loaded the fixture in fresh sessions. Even one job uses a socket worker.
# Dropping its second message reproduced the error after CMD INSTALL exited 0
# and left the target empty. The original intermittent trigger remains unknown.
# Only worker summaries use fixed labels. Ordinary R and renv console output
# can include local paths. Use the synthetic package only.
args <- commandArgs(TRUE)
stopifnot(.Platform$OS.type == "windows", length(args) %in% 3:4, as.integer(args[3]) > 0,
          args[1] %in% c("direct", "wrapper"), args[2] %in% c("verbose", "default"))
verbose <- args[2] == "verbose"
options(renv.config.ppm.enabled = FALSE, renv.config.install.jobs = 1L,
        renv.config.install.shortcuts = FALSE, Ncpus = 1L)
if (verbose) options(renv.config.install.verbose = TRUE)
if (args[1] == "wrapper") options(renv.config.cache.enabled = FALSE)
Sys.setenv(RENV_PATHS_ROOT = file.path(tempdir(), "root"), RENV_CONFIG_CONSENT = "TRUE",
           RENV_CONFIG_PAK_ENABLED = "FALSE", MAKEFLAGS = "-j1")
print(R.version.string)
cat("renv", as.character(packageVersion("renv")), "\n")
if (args[1] == "wrapper") cat("renvvv", as.character(packageVersion("renvvv")), "\n")

failure_label <- function(e) {
  text <- conditionMessage(e)
  if (grepl(gettext("error reading from connection", domain = "R"), text, fixed = TRUE)) return("connection read error")
  if (grepl("package installation failed", text, fixed = TRUE)) return("package installation failed")
  if (grepl("permission denied|access is denied", text, ignore.case = TRUE)) return("access denied")
  "other error"
}
setwd(tempdir())
if (length(args) == 4L) {
  # renv starts the worker with stdout and stderr discarded and removes its script.
  # Instrument just this process, immediately before it writes the script.
  ns <- asNamespace("renv")
  launch <- as.list(body(ns$renv_graph_install_launch_socket))
  write_script <- which(vapply(launch, identical, FALSE, quote(writeLines(deparse(code), con = script))))
  stopifnot(args[4] %in% c("trace", "disconnect"), packageVersion("renv") == "1.3.1",
            length(write_script) == 1L, "data" %in% names(formals(ns$renv_graph_install_parse_result)))
  worker_log <- tempfile()
  # Record the parent error before quiet installs or retries can hide it.
  trace("renv_graph_install_parse_result", where = ns, print = FALSE, tracer = quote({
    if (inherits(data, "error")) {
      cat("Parent result", .GlobalEnv$failure_label(data), "\n", file = .GlobalEnv$worker_log, append = TRUE)
    }
  }))
  trace("renv_graph_install_launch_socket", where = ns, at = write_script, print = FALSE, tracer = quote({
    code <- substitute({
      record <- function(...) cat(..., file = LOG, append = TRUE)
      category <- function(lines) {
        for (line in lines) {
          if (grepl("socket|connection", line, ignore.case = TRUE)) return("connection")
          if (grepl("compilation failed|fatal error:", line, ignore.case = TRUE)) return("compiler")
          if (grepl("permission denied|access is denied", line, ignore.case = TRUE)) return("access")
        }
        "unknown"
      }
      serialize <- function(object, connection) {
        # The first message identifies the package. The second carries the build result.
        if (!identical(object, "dcZAfter")) {
          status <- attr(object, "status")
          if (inherits(object, "error")) status <- NA_integer_ else if (is.null(status)) status <- 0L
          record("CMD INSTALL exit", status, "\n")
          lines <- if (inherits(object, "error")) conditionMessage(object) else object
          if ("* DONE (dcZAfter)" %in% lines) {
            record("Build completion marker present\n")
          } else {
            record("Build incomplete", category(lines), "\n")
          }
          if (DROP && isTRUE(status == 0L)) {
            record("Simulating a lost worker reply\n")
            return(invisible(NULL))
          }
        }
        base::serialize(object, connection)
        record("Worker", Sys.getpid(), "serialized", length(object), "elements\n")
      }
      tryCatch(EXPR, error = function(e) {
        record("Worker exception", category(conditionMessage(e)), "\n")
        stop("Worker failed.")
      })
    }, list(EXPR = code, LOG = .GlobalEnv$worker_log, DROP = .GlobalEnv$args[4L] == "disconnect"))
  }))
}
dir.create("dcZAfter/R", recursive = TRUE)
writeLines(c("Package: dcZAfter", "Version: 1.0.0", "Description: Test package.",
             "Title: Test package", "Author: Test", "Maintainer: Test <t@example.invalid>",
             "License: MIT"), "dcZAfter/DESCRIPTION")
writeLines("export(fixture)", "dcZAfter/NAMESPACE")
writeLines('fixture <- function() "1.0.0"', "dcZAfter/R/fixture.R")
stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "build", "--no-build-vignettes", "dcZAfter")) == 0L)
archive <- normalizePath("dcZAfter_1.0.0.tar.gz", winslash = "/")
dir.create("repo/src/contrib", recursive = TRUE)
stopifnot(file.copy(archive, "repo/src/contrib"))
tools::write_PACKAGES("repo/src/contrib", type = "source")
repos <- c(CRAN = paste0("file:///", normalizePath("repo", winslash = "/")))
options(repos = repos, renv.config.repos.override = repos)
pin <- list(Package = "dcZAfter", Version = "1.0.0", Source = "Local", Path = archive,
            RemoteType = "standard", RemoteRepos = unname(repos), RemoteReposName = "CRAN",
            Cacheable = FALSE)
writeLines(c('lib <- commandArgs(TRUE)[1L]', 'loadNamespace("dcZAfter", lib.loc = lib)',
             'stopifnot(identical(dcZAfter::fixture(), "1.0.0"))'), "check.R")
probe <- function(i) {
  place <- tempfile("renvvv-recovery-")
  lib <- file.path(place, "library")
  project <- file.path(place, "project")
  dir.create(lib, recursive = TRUE)
  dir.create(project)
  Sys.setenv(RENV_PATHS_SOURCE = file.path(place, "source"), RENV_PATHS_CACHE = file.path(place, "cache"))
  request <- list(project = project, library = lib, dependencies = FALSE, type = "source", repos = repos)
  if (verbose) request$verbose <- TRUE
  ok <- tryCatch({
    if (args[1] == "direct") {
      do.call(renv::install, c(list(packages = list(pin), prompt = FALSE), request))
    } else {
      result <- renvvv::renv3_install("dcZAfter", args_install = request, backend = "native",
                                      ncpus = 1L, details = TRUE)
      print(result$status)
      if (!identical(result$status, "complete")) stop("package installation failed")
    }
    TRUE
  }, error = function(e) {
    message("Attempt ", i, " reported ", failure_label(e), ".")
    FALSE
  })
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "check.R", shQuote(lib)))
  if (length(args) == 4L && file.exists(worker_log)) {
    writeLines(readLines(worker_log))
    unlink(worker_log)
  }
  cat("Attempt", i, "load exit", status, "\n")
  ok && status == 0L
}
ok <- vapply(seq_len(as.integer(args[3])), probe, FALSE)
if (args[1] == "direct") stopifnot(!"renvvv" %in% loadedNamespaces())
print(ok)
stopifnot(all(ok))
