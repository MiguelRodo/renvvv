# Rscript --vanilla cli/tests/install.R /path/to/unpacked-release
bundle <- normalizePath(commandArgs(TRUE)[[1L]], mustWork = TRUE)
prefix <- file.path(tempdir(), "test prefix")
bin <- file.path(prefix, "bin")
library <- file.path(prefix, "lib/renv3")
windows <- .Platform$OS.type == "windows"
commands <- paste0(c("renv3", "renvvv"), if (windows) ".exe" else "")
binaries <- file.path(bin, commands)
script <- file.path(bundle, "install.R")
rscript <- file.path(R.home("bin"), if (windows) "Rscript.exe" else "Rscript")
run <- function(..., failure = NULL, offline = TRUE) {
  args <- c("--vanilla", shQuote(script), "--prefix", shQuote(prefix), if (offline) "--offline", ...)
  log <- suppressWarnings(system2(rscript, args, stdout = TRUE, stderr = TRUE))
  success <- is.null(attr(log, "status"))
  if (success != is.null(failure) || (!success && !any(grepl(failure, log, fixed = TRUE)))) {
    stop(paste(log, collapse = "\n"))
  }
}

# A conflict on either name anywhere on PATH must fail before creating the prefix.
original <- Sys.getenv("PATH")
other <- file.path(tempdir(), "other")
stopifnot(dir.create(other), file.copy(file.path(bundle, commands[[2L]]), other))
Sys.chmod(file.path(other, commands[[2L]]), "0755")
if (windows) other <- paste0('"', other, '"')
Sys.setenv(PATH = paste(original, other, sep = .Platform$path.sep))
run(failure = "already on PATH")
stopifnot(!file.exists(prefix))
Sys.setenv(PATH = original)

stopifnot(dir.create(bin, recursive = TRUE))
writeLines("mine", binaries[[1L]])
run(failure = "unrelated")
stopifnot(identical(readLines(binaries[[1L]]), "mine"), !file.exists(library))
unlink(binaries[[1L]])

# An obstructed parent directory is also a conflict.
blocker <- file.path(prefix, "lib")
writeLines("mine", blocker)
run(failure = "directories")
stopifnot(!any(file.exists(binaries)), identical(readLines(blocker), "mine"))
unlink(blocker)

run()
Sys.setenv(PATH = paste(bin, original, sep = .Platform$path.sep))
run()
version <- as.character(utils::packageVersion("renvvv", lib.loc = library))
for (exe in binaries) {
  stopifnot(identical(system2(exe, "--version", stdout = TRUE), paste("renv3", version)))
}
for (pkg in c("renv", "cli", "jsonlite")) find.package(pkg, lib.loc = library)

# Exercise two failure paths in a disposable copy of the release.
broken <- file.path(tempdir(), "interrupted upgrade")
stopifnot(dir.create(broken),
          all(file.copy(file.path(bundle, commands), broken)),
          file.copy(list.files(bundle, "tar[.]gz$", full.names = TRUE), broken))
original_script <- script
script <- file.path(broken, "install.R")

# Intercept dependency installation before any network request.
writeLines(c(
  'options(repos = c(local = "file:///mirror", CRAN = "@CRAN@"))',
  'find.package <- function(...) character()',
  'trace("install.packages", where = asNamespace("utils"), tracer = quote({',
  '  stopifnot(!interactive(), identical(pkgs, c("renv", "cli", "jsonlite")),',
  '            identical(repos, c(local = "file:///mirror", CRAN = "https://cloud.r-project.org")))',
  '  stop("Verified repository selection")',
  '}))',
  readLines(original_script)
), script)
run(failure = "Missing offline dependencies")
run(offline = FALSE, failure = "Verified repository selection")

# Force failure on the final upgrade move after both binaries were replaced.
writeLines(c(
  'file.rename <- function(from, to) {',
  '  if (endsWith(from, "new/lib/renv3")) return(FALSE)',
  '  base::file.rename(from, to)',
  '}',
  readLines(original_script)
), script)
before <- tools::md5sum(c(binaries, file.path(library, ".renv3-install")))
run(failure = "Cannot install")
stopifnot(identical(tools::md5sum(names(before)), before))
script <- original_script

# Unrelated library content must survive an attempted removal.
local <- file.path(library, "unrelated")
writeLines("mine", local)
run("--remove", failure = "modified")
stopifnot(identical(readLines(local), "mine"), all(file.exists(binaries)))
unlink(local)
run("--remove")
stopifnot(!any(file.exists(c(binaries, library))))
