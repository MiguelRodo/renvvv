# Rscript --vanilla install.R [--prefix DIR] [--offline] [--remove]
# This script and its sibling binaries and package archive form a release.
.windows <- .Platform$OS.type == "windows"
.commands <- c("renv3", "renvvv")
.binaries <- paste0(.commands, if (.windows) ".exe" else "")
.relative <- c(file.path("bin", .binaries), "lib/renv3")
.marker <- "lib/renv3/.renv3-install"

.link <- function(path) {
  links <- Sys.readlink(path)
  !is.na(links) & nzchar(links)
}

# Include added files and directories so even removal refuses local changes.
.manifest <- function(root) {
  paths <- .relative
  pending <- paths
  while (length(pending)) {
    full <- file.path(root, pending)
    if (any(.link(full)) || !all(file.exists(full))) stop("Unsafe or missing installation files.")
    pending <- unlist(lapply(pending[dir.exists(full)], function(dir) {
      entries <- list.files(file.path(root, dir), all.files = TRUE, no.. = TRUE)
      if (length(entries)) file.path(dir, entries)
    }))
    paths <- c(paths, pending)
  }
  paths <- sort(setdiff(paths, .marker), method = "radix")
  full <- file.path(root, paths)
  sums <- rep("dir", length(paths))
  files <- !dir.exists(full)
  sums[files] <- tools::md5sum(full[files])
  if (anyNA(sums)) stop("Cannot verify installed files.")
  paste(sums, paths)
}

.check_destination <- function(prefix, remove) {
  dest <- file.path(prefix, .relative)
  if (any(.link(c(dirname(dest), dest)))) stop("Refusing linked installation paths.")
  if (any(file.exists(dirname(dest)) & !dir.exists(dirname(dest)))) {
    stop("Expected bin and lib to be directories under ", prefix)
  }
  managed <- any(file.exists(dest))
  if (managed) {
    marker <- file.path(prefix, .marker)
    if (!file.exists(marker) || .link(marker) ||
        !identical(readLines(marker), .manifest(prefix))) {
      stop("Refusing to overwrite or remove an unrelated or modified installation in ", prefix)
    }
  }
  if (remove) return(managed)

  dirs <- strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1L]]
  names <- .binaries
  if (.windows) {
    dirs <- sub('^"(.*)"$', "\\1", dirs)
    extensions <- strsplit(Sys.getenv("PATHEXT", ".EXE;.BAT;.CMD;.COM"), ";")[[1L]]
    names <- c(names, as.vector(outer(.commands, extensions, paste0)))
  }
  dirs[!nzchar(dirs)] <- "."
  candidates <- as.vector(outer(dirs, names, file.path))
  found <- candidates[file.access(candidates, if (.windows) 0 else 1) == 0]
  if (managed) {
    found <- found[!normalizePath(found) %in% normalizePath(dest[1:2])]
  }
  if (length(found)) stop("Command already on PATH: ", found[[1L]])
  managed
}

.stage <- function(bundle, stage, previous, offline) {
  archive <- list.files(bundle, "^renvvv_[0-9.]+\\.tar\\.gz$", full.names = TRUE)
  if (length(archive) != 1L) stop("Expected one renvvv source archive beside install.R.")
  bin <- file.path(stage, "bin")
  lib <- file.path(stage, "lib/renv3")
  stopifnot(dir.create(bin), dir.create(lib, recursive = TRUE),
            all(file.copy(file.path(bundle, .binaries), bin)))
  binaries <- file.path(bin, .binaries)
  Sys.chmod(binaries, "0755")

  missing <- character()
  for (pkg in c("renv", "cli", "jsonlite")) {
    path <- find.package(pkg, lib.loc = c(.libPaths(), previous), quiet = TRUE)
    if (!length(path)) {
      missing <- c(missing, pkg)
    } else if (!file.copy(path[[1L]], lib, recursive = TRUE)) {
      stop("Cannot copy ", pkg)
    }
  }
  if (length(missing)) {
    if (offline) stop("Missing offline dependencies: ", paste(missing, collapse = ", "))
    repos <- getOption("repos")
    repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
    utils::install.packages(missing, lib = lib, repos = repos, dependencies = FALSE)
    for (pkg in missing) find.package(pkg, lib.loc = lib)
  }
  utils::install.packages(archive, repos = NULL, type = "source", lib = lib)
  version <- as.character(utils::packageVersion("renvvv", lib.loc = lib))
  for (exe in binaries) {
    if (!identical(system2(exe, "--version", stdout = TRUE), paste("renv3", version))) {
      stop("CLI and renvvv versions disagree.")
    }
  }
  Sys.unsetenv("RENV3_TOOL_LIBRARY")
  if (system2(binaries[[1L]], c("--project", shQuote(tempdir()), "doctor")) != 0L) {
    stop("Staged CLI failed doctor.")
  }
  writeLines(.manifest(stage), file.path(stage, .marker))
}

.install <- function(args) {
  prefix <- "~/.local"
  at <- match("--prefix", args)
  if (!is.na(at)) {
    prefix <- args[at + 1L]
    args <- args[-c(at, at + 1L)]
  }
  if (is.na(prefix) || !nzchar(prefix) || startsWith(prefix, "--") ||
      !all(args %in% c("--offline", "--remove"))) {
    stop("Usage: Rscript --vanilla install.R [--prefix DIR] [--offline] [--remove]")
  }
  prefix <- path.expand(prefix)
  remove <- "--remove" %in% args
  managed <- .check_destination(prefix, remove)
  if (remove && !managed) return(invisible(NULL))

  work <- file.path(prefix, ".renv3-install")
  if (!dir.create(work, recursive = TRUE, mode = "0700")) {
    stop("Cannot create installer workspace. Check permissions or interrupted install at ", work)
  }
  moved <- character()
  added <- character()
  committed <- FALSE
  on.exit({
    if (!committed) {
      for (path in rev(added)) unlink(file.path(prefix, path), recursive = TRUE, expand = FALSE)
      for (path in moved) {
        if (!file.rename(file.path(work, path), file.path(prefix, path))) {
          stop("Restore the saved installation from ", work)
        }
      }
    }
    unlink(work, recursive = TRUE, expand = FALSE)
  })
  stage <- file.path(work, "new")
  if (!remove) {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
    if (!file.exists(script)) script <- gsub("~+~", " ", script, fixed = TRUE)
    stopifnot(dir.create(stage))
    .stage(dirname(normalizePath(script, mustWork = TRUE)), stage,
           file.path(prefix, "lib/renv3"), "--offline" %in% args)
  }
  stopifnot(dir.create(file.path(work, "bin")), dir.create(file.path(work, "lib")))
  if (!identical(managed, .check_destination(prefix, remove))) stop("Installation changed.")
  for (path in .relative) {
    dest <- file.path(prefix, path)
    if (managed) {
      if (!file.rename(dest, file.path(work, path))) stop("Cannot back up ", dest)
      moved <- c(moved, path)
    }
    if (!remove) {
      if (!dir.exists(dirname(dest))) dir.create(dirname(dest))
      if (!file.rename(file.path(stage, path), dest)) stop("Cannot install ", dest)
      added <- c(added, path)
    }
  }
  committed <- TRUE
  if (!remove) message("Installed renv3 and renvvv. Add ", file.path(prefix, "bin"), " to PATH.")
}

.install(commandArgs(trailingOnly = TRUE))
