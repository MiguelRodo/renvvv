# One --vanilla process per request. Only the private result file is protocol data.
paths <- commandArgs(trailingOnly = TRUE)
ambient <- .libPaths()
tool <- Sys.getenv("RENV3_TOOL_LIBRARY")
if (nzchar(tool)) .libPaths(c(tool, ambient))
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("The renv3 CLI requires jsonlite in the R tool library.", call. = FALSE)
}
request <- jsonlite::read_json(paths[[1L]], simplifyVector = TRUE)

.profile <- function(project, profile) {
  if (is.null(profile)) {
    profile <- Sys.getenv("RENV_PROFILE")
    path <- file.path(project, "renv", "profile")
    if (!nzchar(profile) && file.exists(path)) {
      profile <- readLines(path, n = 1L, warn = FALSE)
      if (!length(profile)) profile <- ""
    }
  }
  if (!grepl("^[a-zA-Z0-9_-]*$", profile)) stop("Invalid renv profile name.")
  profile
}

.inventory <- function(project, library, profile) {
  lock <- renv::paths$lockfile(project = project)
  locked <- if (file.exists(lock)) renv::lockfile_read(lock)$Packages
  if (is.null(library)) {
    library <- renv::paths$library(project = project)
    configured <- any(nzchar(Sys.getenv(c("RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT",
                                          "RENV_PATHS_RENV"))))
    if (!configured && !nzchar(profile) && !file.exists(lock) && !dir.exists(library) &&
        !dir.exists(file.path(project, "renv"))) library <- ambient
  } else if (any(!dir.exists(library))) {
    stop("Expected existing status libraries.")
  }
  installed <- utils::installed.packages(lib.loc = library, noCache = TRUE)
  deps <- renv::dependencies(project, progress = FALSE, errors = "fatal")
  # renv can include installed package demos when scanning the active profile.
  for (lib in unique(c(library, renv::paths$library(project = project)))) {
    deps <- deps[!startsWith(deps$Source, paste0(lib, "/")), ]
  }
  discovered <- unique(deps$Package)
  packages <- sort(unique(c(rownames(installed), names(locked), discovered)))
  list(status = "complete", libraries = I(library), lockfile = if (file.exists(lock)) lock,
       packages = lapply(packages, function(pkg) {
         list(package = pkg, installed = installed[match(pkg, rownames(installed)), "Version"],
              locked = locked[[pkg]]$Version, discovered = pkg %in% discovered)
       }))
}

# Package publication can replace or unlink existing children of the target.
.check_library <- function(project, library) {
  if (is.null(library)) library <- renv::paths$library(project = project)
  canonical <- function(path) {
    if (!dir.exists(path)) {
      if (dirname(path) == path || basename(path) %in% c(".", "..") ||
          isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) {
        stop("Cannot safely resolve the target library.")
      }
      path <- file.path(canonical(dirname(path)), basename(path))
    } else {
      path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    }
    if (.Platform$OS.type == "windows") tolower(path) else path
  }
  target <- canonical(library)
  tools <- canonical(dirname(find.package("renvvv", lib.loc = .libPaths())))
  protected <- c(canonical(project), tools)
  if (dirname(target) == target || target %in% protected ||
      any(startsWith(protected, paste0(target, "/"))) ||
      startsWith(target, paste0(tools, "/"))) {
    stop("Unsafe target library. Choose a dedicated package library outside the tool library.")
  }
}

# Even a successful restore can rewrite an existing activation script.
.check_infrastructure <- function(project, startup, snapshot, upgrade) {
  if (Sys.getenv("RENV_PATHS_RENV", "renv") != "renv") {
    stop("Expected project-local renv infrastructure.")
  }
  files <- file.path(project, "renv/activate.R")
  if (!startup && !snapshot && !file.exists(files)) return(invisible(NULL))
  if (startup || snapshot) files <- c(files, file.path(project, ".Rbuildignore"))
  if (snapshot || upgrade) files <- c(files, renv::paths$lockfile(project = project))
  if (startup) {
    settings <- renv::paths$settings(project = project)
    files <- c(files, settings, file.path(dirname(settings), ".gitignore"),
               file.path(project, c(".Rprofile", "renv/profile", "renv/.gitignore")))
  }
  paths <- files
  if (startup) paths <- c(paths, renv::paths$library(project = project))
  if (any(dir.exists(files))) stop("Expected project infrastructure files.")
  # A missing destination can still be redirected by a linked parent.
  while (length(paths)) {
    existing <- paths[file.exists(paths)]
    if (any(nzchar(Sys.readlink(paths), keepNA = TRUE), na.rm = TRUE) ||
        any(normalizePath(existing, winslash = "/", mustWork = TRUE) != existing)) {
      stop("Unsafe linked project infrastructure path.")
    }
    paths <- unique(dirname(paths[dirname(paths) != paths]))
    paths <- paths[paths != project]
  }
}

.upgrade <- function(project) {
  lock <- renv::paths$lockfile(project = project)
  library <- renv::paths$library(project = project)
  if (!utils::file_test("-f", lock) || !dir.exists(library)) {
    stop("Upgrade requires an existing project lockfile and project library.")
  }
  protected <- normalizePath(c(ambient, tool[nzchar(tool)]), winslash = "/")
  if (any(nzchar(Sys.getenv(c("RENV_PATHS_LOCKFILE", "RENV_PATHS_LIBRARY",
                              "RENV_PATHS_LIBRARY_ROOT")))) || library %in% protected ||
      !startsWith(library, file.path(project, "renv/"))) {
    stop("Upgrade requires safe project-local paths.")
  }
  before <- renv::lockfile_read(lock)$Packages$renv$Version
  explain <- get0(".strategy_start", asNamespace("renvvv"), inherits = FALSE)
  if (!is.null(explain)) {
    explain("Upgrading project renv", project, library, lock,
            "Run native renv upgrade. This can change the lockfile, activation script and startup files.")
  }
  .libPaths(c(library, ambient))
  if (!identical(.libPaths()[[1L]], library)) stop("Cannot select project library.")
  # On lookup failure renv 1.3.1 otherwise switches to GitHub development tags.
  if (!is.null(request$repos)) {
    allowed <- paste0(sub("/+$", "", getOption("repos")), "/")
    options(renv.config.crandb.enabled = FALSE, renv.config.ppm.enabled = FALSE,
            renv.download.override = function(url, ...) {
              if (!any(startsWith(url, allowed))) stop("Upgrade requires renv in --repo.")
              utils::download.file(url, ...)
            })
  }
  changed <- renv::upgrade(project = project, prompt = FALSE, reload = FALSE)
  locked <- renv::lockfile_read(lock)$Packages$renv$Version
  desc <- file.path(library, "renv", "DESCRIPTION")
  installed <- if (file.exists(desc)) read.dcf(desc)[1L, "Version"]
  if (is.null(locked) || !identical(unname(installed), locked)) {
    stop("Project renv version does not match the lockfile after upgrade.")
  }
  list(status = "complete", changed = changed, library = library, lockfile = lock,
       before = before, installed = installed)
}

# Keep raw R outcomes. A successful installation may be a substitute or a
# discovery from the development scan, neither of which matches a lock pin.
.restore_outcome <- function(row) {
  if (length(row$recovery$blocked_by) || identical(row$outcome, "dependency_blocked")) return("blocked")
  if (isTRUE(row$outcome %in% c("skipped", "skipped_incompatible"))) return("skipped")
  if (isTRUE(row$outcome %in% c("substituted", "cache_hit_alternative"))) return("substituted")
  if (identical(row$recovery$state, "exact") ||
      isTRUE(row$outcome %in% c("installed", "already_satisfied", "updated", "cache_hit_exact"))) {
    if (is.null(row$lockfile)) return("added")
    if (identical(row$lockfile_match, "match")) return("exact")
  }
  "failed"
}

.restore_progress <- function(row) {
  name <- row$package
  if (!isTRUE(grepl("^[A-Za-z][A-Za-z0-9.]{0,63}$", name))) return(NULL)
  version <- row$after$version
  requested <- row$requested$version
  valid <- function(x) isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", x))
  paste0("strategy ", row$restore_outcome, " ", name,
         if (valid(version)) paste0(" ", version),
         if (valid(requested) && !identical(version, requested)) paste0(" (requested ", requested, ")"))
}

.dispatch <- function(req) {
  project <- req$project
  if (!dir.exists(project)) stop("Project directory does not exist.")
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  profile <- .profile(project, req$profile)
  Sys.setenv(RENV_PROFILE = profile)
  if (!is.null(req$cache)) Sys.setenv(RENV_PATHS_CACHE = req$cache)
  options(renv.config.auto.snapshot = FALSE,
          renvvv.quiet = isTRUE(req$quiet),
          renvvv.cli.progress = if (!isTRUE(req$quiet)) file.path(dirname(paths[[1L]]), "progress"))
  locked <- req$operation %in% c("restore", "restore_exact")
  if (!locked) options(renvvv.provision_renv = FALSE)
  if (!is.null(req$repos)) {
    repos <- unlist(req$repos)
    options(repos = repos, renv.config.repos.override = repos, renvvv.provision.keep_repos = TRUE)
  }
  if (nzchar(tool) && !length(find.package("renvvv", lib.loc = tool, quiet = TRUE))) {
    stop("The selected tool library must contain renvvv.")
  }
  for (pkg in c("renv", "cli", "renvvv")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Cannot load required R package ", pkg, ".")
  }
  if (package_version(getNamespaceVersion("renvvv")) < "0.13.0") {
    stop("renvvv 0.13.0 or newer is required.")
  }
  if (locked || req$operation %in% c("restore_relaxed", "restore_and_update", "populate",
                                     "install", "update", "init", "upgrade")) {
    .check_library(project, req$library)
  }
  upgrade <- req$operation == "upgrade"
  snapshot <- req$operation == "snapshot" || isTRUE(req$snapshot)
  startup <- upgrade || (req$operation %in% c("restore_relaxed", "populate", "init") &&
    !file.exists(renv::paths$lockfile(project = project)) &&
    !file.exists(file.path(project, "renv/activate.R")))
  restore <- locked || req$operation %in% c("restore_relaxed", "restore_and_update",
                                            "populate", "prewarm")
  if (startup || snapshot || restore) .check_infrastructure(project, startup, snapshot, upgrade)
  activate <- file.path(project, "renv/activate.R")
  if (restore && file.exists(activate)) {
    original <- readBin(activate, "raw", file.size(activate))
    on.exit({
      if (!file.exists(activate) || !identical(original, readBin(activate, "raw", file.size(activate)))) {
        writeBin(original, activate)
      }
    }, add = TRUE)
  }
  # renv 1.3.1 can remove the saved selector when writing project infrastructure.
  if (startup) {
    selector <- file.path(project, "renv/profile")
    if (file.exists(selector)) {
      saved <- readBin(selector, "raw", file.size(selector))
      on.exit(if (!file.exists(selector)) writeBin(saved, selector), add = TRUE)
    }
  }
  # The isolated restore worker needs the installed copy of renvvv. Other
  # operations, including snapshots, inspect only the ambient libraries.
  if (!locked) .libPaths(ambient)
  library <- req$library
  target <- list(project = project, library = library)
  backend <- if (is.null(req$backend)) "auto" else req$backend
  result <- switch(req$operation,
    doctor = {
      versions <- lapply(c(renv = "renv", renvvv = "renvvv", jsonlite = "jsonlite", pak = "pak"),
                         function(pkg) {
                           if (isNamespaceLoaded(pkg)) return(as.character(getNamespaceVersion(pkg)))
                           if (length(find.package(pkg, quiet = TRUE))) as.character(utils::packageVersion(pkg))
                         })
      versions$R <- as.character(getRversion())
      list(status = "complete", versions = versions, project = project, profile = profile,
           libraries = I(ambient), cache = I(renv::paths$cache()))
    },
    status = .inventory(project, library, profile),
    cache_list = list(status = "complete", entries = renvvv::renv3_cache_list(req$packages)),
    snapshot = {
      result <- renvvv::renv3_snapshot(project, library, req$packages, profile)
      result$libraries <- I(result$libraries)
      result$omitted <- as.list(result$omitted)
      result
    },
    restore = ,
    restore_exact = {
      lock <- renv::paths$lockfile(project = project)
      if (!utils::file_test("-f", lock)) stop("Restore requires a lockfile: ", lock)
      pin <- renv::lockfile_read(lock)$Packages[["renv"]]
      result <- if (req$operation == "restore_exact") {
        renvvv::renv3_restore_exact(project, library, details = TRUE)
      } else {
        # Keep the R default's native fallback for sources outside the binary planner.
        options(renvvv.restore_policy = "exact_then_newer")
        renvvv::renv3_restore(args_restore = target, skip = "renv", details = TRUE)
      }
      result$lockfile <- lock
      if (!is.null(pin) && is.null(result$renv_pin)) {
        result$renv_pin <- list(locked = pin$Version, action = "skipped")
      }
      result
    },
    restore_relaxed = ,
    populate = {
      target$details <- TRUE
      target$bioc <- req$bioc
      do.call(renvvv::renv3_populate, target)
    },
    restore_and_update = renvvv::renv3_restore_and_update(
      args_restore = target, args_update = target, args_install = target, details = TRUE
    ),
    install = renvvv::renv3_install(req$packages, args_install = target,
                                    backend = backend, details = TRUE),
    update = renvvv::renv3_update(args_update = target, args_install = target,
                                  backend = backend, details = TRUE),
    prewarm = renvvv::renv3_prewarm(project = project, backend = backend),
    init = renvvv::renv3_init(project, snapshot = isTRUE(req$snapshot), details = TRUE),
    upgrade = .upgrade(project),
    stop("Unsupported operation.")
  )
  if ((locked || req$operation %in% c("restore_relaxed", "populate")) && length(result$packages)) {
    result$packages <- lapply(result$packages, function(row) {
      row$restore_outcome <- .restore_outcome(row)
      row
    })
    if (!isTRUE(req$quiet) && length(result$packages) <= 20L) {
      messages <- unlist(lapply(result$packages, .restore_progress))
      try(suppressWarnings(cat(messages, file = getOption("renvvv.cli.progress"),
                               sep = "\n", append = TRUE)), silent = TRUE)
    }
  }
  result
}

# Repository credentials can also appear in backend diagnostics and package metadata.
.redact <- function(x) {
  if (is.list(x)) {
    x[] <- lapply(x, .redact)
  } else if (is.character(x)) {
    sensitive <- grepl("://[^/[:space:]]*@|://[^[:space:]]*[?#]|(token|password|secret|authorization)[=:]",
                       x, ignore.case = TRUE)
    x[sensitive] <- "[redacted]"
  }
  x
}

result <- tryCatch(.dispatch(request), error = function(e) {
  list(status = "error", message = conditionMessage(e))
})
# jsonlite drops names on atomic vectors, including scan failure reasons.
if (length(result$scan$unresolved)) result$scan$unresolved <- as.list(result$scan$unresolved)
result$protocol <- 1L
result$operation <- request$operation
jsonlite::write_json(.redact(result), paths[[2L]], auto_unbox = TRUE, null = "null", na = "null")
