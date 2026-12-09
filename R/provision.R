#' Provision a Project in a Fresh R Process
#'
#' Run the selected engine before loading renvvv's renv import. The worker
#' uses scratch renv metadata and does not source the project's startup files.
#' It skips the project's renv package; install or migrate that pin separately.
#' The original lockfile is not written. Operations keep their existing
#' best-effort semantics; this is not a strict restore.
#'
#' @param engine A descriptor returned by [renvvv::renvvv_provisioner()].
#' @param operation One of `"install"`, `"restore"`, `"update"`, or
#'   `"restore_and_update"`.
#' @param project Path to the project root.
#' @param library Explicit project package library, not the provisioning
#'   library. Use the path expected by the project's pinned renv.
#' @param cache Character vector of renv cache roots. `NULL` inherits
#'   `RENV_PATHS_CACHE` or uses the upstream default.
#' @param profile Profile name. `NULL` uses `RENV_PROFILE` or the project's
#'   `renv/profile` file, if present.
#' @param repos Named repository URLs for installation and updates. `NULL`
#'   uses the lockfile repositories if available, otherwise the caller's
#'   repositories. Restore uses lockfile repositories by default.
#' @param backend Backend for this attempt. Defaults to the engine's selected
#'   backend. Use `"native"` to retry a subset without pak, without changing
#'   the selected renv. `"pak"` requires an engine selected with pak available.
#' @param ... Named arguments for the corresponding renvvv function. Library,
#'   project, lockfile, and backend are controlled by the launcher. Interactive
#'   prompts, library cleaning, snapshotting, and BiocManager's direct installer
#'   are not supported in this worker.
#'
#' @return Invisibly, a list with the effective `engine` and the operation's
#'   `result`. A `TRUE` result does not imply every package was provisioned.
#' @export
renvvv_provision <- function(engine, operation, project, library, ...,
                              cache = NULL, profile = NULL, repos = NULL,
                              backend = engine$backend) {
  .provision_require("callr")
  .provision_require("fs")
  operation <- match.arg(operation, c("install", "restore", "update", "restore_and_update"))
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  if (!dir.exists(project)) stop("project must be a directory.")

  engine$library <- normalizePath(engine$library, winslash = "/", mustWork = TRUE)
  stamp <- readRDS(file.path(engine$library, "engine.rds"))
  fields <- c("version", "ref", "commit", "source", "pak_cache")
  if (!identical(stamp[fields], engine[fields])) {
    stop("The engine descriptor does not match a verified provisioner installation.")
  }
  backend <- match.arg(backend, c("native", "pak"))
  if (backend == "pak" && (!isTRUE(stamp$pak_cache) || is.null(engine$pak_path))) {
    stop("This engine was not selected with a verified pak backend.")
  }
  engine$attempt_backend <- backend
  engine$backend <- backend
  engine["pak_version"] <- list(if (backend == "pak") "0.11.2")
  if (!is.null(engine$pak_path)) engine["fallback_reason"] <- list(NULL)

  installed <- find.package("renvvv", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(installed)) stop("Install renvvv before starting a provisioning worker.")
  library <- .provision_path(library)
  user_libraries <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1L]]
  user_libraries <- vapply(user_libraries[nzchar(user_libraries)], .provision_path, "")
  if (identical(renv::project(), project) &&
      identical(.provision_path(.libPaths()[1L]), library)) {
    user_libraries <- setdiff(user_libraries, library)
  }
  protected <- c(.Library, .Library.site, dirname(engine$library), dirname(installed), user_libraries)
  protected <- vapply(protected[nzchar(protected)], .provision_path, "")
  if (.provision_overlaps(library, protected) ||
      library == project || startsWith(project, paste0(library, "/"))) {
    stop("library must not overlap a system, user, or provisioning library.")
  }

  args <- list(...)
  .provision_check_args(operation, args)
  probe <- .provision_probe
  environment(probe) <- baseenv()
  invisible(.provision_r(function(engine, operation, project, library, cache, profile, repos,
                                  args, installed, version, probe) {
    probe(engine)
    ns <- loadNamespace("renvvv", lib.loc = dirname(installed))
    if (!identical(as.character(getNamespaceVersion(ns)), version)) {
      stop("The worker requires the same installed version of renvvv as the caller.")
    }
    loadNamespace("cli")
    loadNamespace("fs")
    get(".provision_execute", ns)(engine, operation, project, library, cache, profile, repos, args)
  }, list(engine, operation, project, library, cache, profile, repos, args, installed[1L],
          as.character(getNamespaceVersion("renvvv")), probe),
  show = TRUE))
}

.provision_path <- function(path) {
  path <- as.character(fs::path_abs(path))
  if (file.exists(path)) return(as.character(fs::path_real(path)))
  parent <- dirname(path)
  if (identical(parent, path)) stop("Cannot resolve path: ", path)
  file.path(.provision_path(parent), basename(path))
}

.provision_overlaps <- function(path, protected) {
  if (.Platform$OS.type == "windows") {
    path <- tolower(path)
    protected <- tolower(protected)
  }
  prefix <- function(x) paste0(sub("/+$", "", x), "/")
  any(path == protected | startsWith(path, prefix(protected)) |
      startsWith(protected, prefix(path)))
}

.provision_check_args <- function(operation, args) {
  allowed <- names(formals(get(paste0("renvvv_", operation))))
  if (length(args) && (is.null(names(args)) || anyDuplicated(names(args)) ||
                      !all(names(args) %in% allowed))) {
    stop("Use unique, named arguments for the selected renvvv operation.")
  }
  if (!is.null(args$use_pak) || isTRUE(args$prompt) || isTRUE(args$biocmanager_install)) {
    stop("The worker controls the backend and does not use interactive or direct BiocManager installation.")
  }
  reserved <- c("library", "project", "lockfile", "lock", "clean")
  for (arg in c("args_restore", "args_install", "args_update")) {
    extra <- args[[arg]]
    if (!is.null(extra) && (!is.list(extra) || is.null(names(extra)) && length(extra) ||
        any(!nzchar(names(extra))) || anyDuplicated(names(extra)) ||
        any(vapply(names(extra), function(name) any(startsWith(reserved, name)), logical(1))))) {
      stop("Invalid or worker-controlled entries in ", arg, ".")
    }
  }
}

.provision_execute <- function(engine, operation, project, library, cache, profile, repos, args) {
  setwd(project)
  if (is.null(profile)) {
    profile <- Sys.getenv("RENV_PROFILE")
    path <- file.path(project, "renv", "profile")
    if (!nzchar(profile) && file.exists(path)) profile <- readLines(path, n = 1L, warn = FALSE)
  }
  if (length(profile) == 0L) profile <- ""
  if (length(profile) != 1L || is.na(profile) || !grepl("^[a-zA-Z0-9_-]*$", profile)) {
    stop("Invalid renv profile name.")
  }
  Sys.setenv(RENV_PROFILE = profile)
  lockfile <- renv::paths$lockfile(project = project)
  settings <- renv::paths$settings(project = project)
  lock <- if (file.exists(lockfile)) renv::lockfile_read(lockfile)
  if (is.null(lock) && operation != "install") stop("No lockfile found at ", lockfile)
  pin <- lock$Packages[["renv"]]$Version

  if (isTRUE(args$prefer_cache) &&
      (!"use" %in% getNamespaceExports("renv") || numeric_version(engine$version) < "1.2.4")) {
    stop("prefer_cache = TRUE requires renv >= 1.2.4.")
  }
  if (is.null(cache)) {
    cache <- Sys.getenv("RENV_PATHS_CACHE", unset = renv::paths$root("cache"))
  }
  if (!is.character(cache) || !length(cache) || anyNA(cache) || any(!nzchar(cache))) {
    stop("cache must contain one or more renv cache roots.")
  }
  cache <- unlist(strsplit(cache, if (.Platform$OS.type == "windows") ";" else "[:;]"))
  cache <- vapply(cache[nzchar(cache)], .provision_path, "")
  if (!length(cache) || .provision_overlaps(library, cache)) {
    stop("The target library and cache roots must not overlap.")
  }

  # Only upstream's scratch project may be activated or have its metadata changed.
  scratch <- tempfile("renvvv-project-")
  if (!dir.create(scratch, mode = "0700")) stop("Unable to create a scratch project.")
  on.exit({
    setwd(project)
    unlink(scratch, recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(RENV_PATHS_ROOT = file.path(scratch, "root"),
             RENV_PATHS_RENV = "renv",
             RENV_PATHS_LIBRARY = file.path(scratch, "library"),
             RENV_PATHS_LOCKFILE = file.path(scratch, "renv.lock"),
             RENV_PATHS_SANDBOX = file.path(scratch, "sandbox"),
             RENV_PATHS_CACHE = paste(cache, collapse = .Platform$path.sep),
             RENV_CONFIG_PAK_ENABLED = "FALSE")
  options(renv.config.auto.snapshot = FALSE, renv.config.activate.prompt = FALSE,
          renv.config.pak.enabled = FALSE,
          renv.config.user.profile = FALSE, renv.config.user.environ = FALSE,
          renv.config.sandbox.enabled = FALSE, renv.config.shims.enabled = FALSE,
          renv.config.synchronized.check = FALSE)
  if (file.exists(settings)) {
    destination <- renv::paths$settings(project = scratch)
    dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(settings, destination)) stop("Unable to stage project settings.")
  }
  if (!is.null(lock)) {
    lock$Python <- NULL
    renv::lockfile_write(lock, Sys.getenv("RENV_PATHS_LOCKFILE"))
  }

  setwd(scratch)
  renv::load(project = scratch, quiet = TRUE)
  if (!identical(normalizePath(renv::project(), winslash = "/"),
                 normalizePath(scratch, winslash = "/"))) {
    stop("The worker did not load its scratch project.")
  }
  if (!is.null(repos)) options(repos = repos)
  if (operation == "install") {
    packages <- args$packages
    if (!is.character(packages) || !length(packages) || anyNA(packages)) {
      stop("Supply a non-empty character vector of packages to install.")
    }
    if (any(vapply(packages, .extract_pkg_name, "") == "renv", na.rm = TRUE)) {
      stop("Changing the project renv pin is not a provisioning operation.")
    }
    local_paths <- file.path(project, packages)
    local <- file.exists(local_paths)
    args$packages[local] <- local_paths[local]
  } else {
    args$skip <- unique(c(args$skip, "renv"))
  }
  routes <- switch(operation, install = "install", restore = c("restore", "install"),
                   update = c("update", "install"),
                   restore_and_update = c("restore", "update", "install"))
  for (route in paste0("args_", routes)) args[[route]]$library <- library

  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(library)) stop("Cannot create target library: ", library)
  .libPaths(c(library, engine$library, .libPaths()))
  Sys.setenv(R_LIBS_USER = library)
  # The explicit target is the project library, not the scratch project's path.
  options(renv.cache.linkable = TRUE)
  if (engine$backend == "pak") {
    reason <- if ("pak" %in% names(lock$Packages)) {
      "the project pins pak, which upstream renv could load in place of the tool version"
    } else {
      .provision_start_pak(engine$pak_path, library)
    }
    if (is.null(reason)) {
      options(renv.config.pak.enabled = TRUE)
      Sys.setenv(RENV_CONFIG_PAK_ENABLED = "TRUE")
    } else {
      if (!isTRUE(engine$fallback_native)) stop("Cannot use pak: ", reason, ".")
      message("Using native renv: ", reason, ".")
      engine$backend <- "native"
      engine$fallback_reason <- reason
      engine["pak_version"] <- list(NULL)
    }
  }
  message("Worker: renv ", engine$version, " (", engine$commit, "); ", engine$backend,
          "; project library ", library)
  args$use_pak <- identical(engine$backend, "pak")
  result <- .provision_keep_renv(library, pin, {
    fun <- get(paste0("renvvv_", operation))
    do.call(fun, args)
  })
  invisible(list(engine = engine, result = result))
}

.provision_start_pak <- function(path, library) {
  if (is.null(.provision_load_pak(path))) {
    return("the selected released pak installation is no longer available")
  }
  # Start pak's process before renv scopes .libPaths() to the explicit target.
  paths <- .libPaths()
  on.exit(.libPaths(paths))
  .libPaths(c(library, dirname(path), paths))
  tryCatch({
    getExportedValue("pak", "lib_status")(lib = library)
    NULL
  }, error = function(e) paste("the pak worker could not start:", conditionMessage(e)))
}

.provision_keep_renv <- function(library, pin, code) {
  package <- file.path(library, "renv")
  present <- dir.exists(package)
  linked <- fs::is_link(package)
  if (linked && !present) stop("The target has a broken renv link: ", package)
  if (file.exists(package) && !present) stop("The target renv path is not a package directory.")
  if (present && length(pin) && !identical(.pkg_installed_version("renv", library), pin)) {
    stop("The target library's renv does not match the lockfile pin (", pin, ").")
  }
  fingerprint <- function() {
    if (!dir.exists(package)) return(NULL)
    files <- file.path(package, c("DESCRIPTION", "Meta/package.rds", "R/renv.rdb"))
    list(path = as.character(fs::path_real(package)), md5 = unname(tools::md5sum(files)))
  }
  before <- fingerprint()
  backup <- tempfile(".renvvv-pin-", tmpdir = library)
  if (!dir.create(backup, mode = "0700")) stop("Unable to prepare pin rollback.")
  preserve <- FALSE
  on.exit(if (!preserve) unlink(backup, recursive = TRUE), add = TRUE)
  saved <- file.path(backup, "renv")
  if (present) {
    copied <- if (linked) file.symlink(before$path, saved) else
      file.copy(package, backup, recursive = TRUE, copy.date = TRUE)
    if (!isTRUE(copied)) stop("Unable to back up the project's renv installation.")
  }
  on.exit({
    after <- tryCatch(fingerprint(), error = function(e) FALSE)
    changed <- !identical(before, after) ||
      (!present && (file.exists(package) || fs::is_link(package)))
    if (changed) {
      preserve <- TRUE
      if ((file.exists(package) || fs::is_link(package)) &&
          !file.rename(package, file.path(backup, "unexpected"))) {
        stop("Unable to quarantine a changed project renv. Backup: ", backup)
      }
      if (present && !file.rename(saved, package)) {
        stop("Unable to restore project renv. Backup: ", backup)
      }
      preserve <- FALSE
      stop("Provisioning attempted to change the project's renv; the change was rolled back.")
    }
  }, add = TRUE, after = FALSE)
  force(code)
}
