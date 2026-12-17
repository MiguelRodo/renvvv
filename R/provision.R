#' Provision a Project in a Fresh R Process
#'
#' Run the selected engine before loading renvvv's renv import. The worker
#' uses scratch renv metadata and does not source the project's startup files.
#' It skips the project's renv package; install or migrate that pin separately.
#' The original lockfile is not written. Operations keep their existing
#' best-effort semantics; this is not a strict restore.
#' Linked renv pins use a private copy during the operation. Do not run
#' concurrent writers against the same target. Process termination cannot
#' guarantee rollback or cleanup.
#'
#' @param engine A descriptor returned by [renvvv::renv3_provisioner()].
#' @param operation One of `"install"`, `"restore"`, `"update"`,
#'   `"restore_and_update"` or `"prewarm"`. Prewarming builds the project
#'   lockfile's packages into the cache in disposable libraries (see
#'   [renv3_prewarm()]); it requires `staged = TRUE` and ignores `library`.
#' @param project Path to the project root.
#' @param library Explicit project package library, not the provisioning
#'   library. Use the path expected by the project's pinned renv. `NULL` is
#'   accepted only for `"prewarm"`.
#' @param cache Character vector of renv cache roots. `NULL` inherits
#'   `RENV_PATHS_CACHE` or uses the upstream default.
#' @param profile Profile name. `NULL` uses `RENV_PROFILE` or the project's
#'   `renv/profile` file, if present.
#' @param repos Named repository URLs for all attempts. This explicitly
#'   overrides lockfile repositories. `NULL` uses the lockfile repositories
#'   when available and the caller's repositories otherwise. Ambient renv
#'   overrides and binary preferences never replace the selected URLs.
#'   With an explicit `binary_policy`, `repos` restricts permitted source URLs.
#'   Use the provider profile to add verified binary mirrors.
#'   Pass `binary_policy = "exact"` or `"exact_or_newer"` through `...` to
#'   `"restore"` or `"prewarm"` with `staged = TRUE`. See [renv3_restore()].
#' @param backend Backend for this attempt. Defaults to the engine's selected
#'   backend. Use `"native"` to retry a subset without pak, without changing
#'   the selected renv. `"pak"` requires an engine selected with pak available.
#' @param staged Logical. If `TRUE`, pass the engine's backend to the
#'   operation as `backend`, selecting renvvv's recovery behaviour (staged
#'   restore and update recovery) instead of the legacy `use_pak` path.
#'   Default is `FALSE`.
#' @param ... Named arguments for the corresponding renvvv function. Library,
#'   project, lockfile, and backend are controlled by the launcher. Interactive
#'   prompts, forced rebuilds, library cleaning, snapshotting, and BiocManager's direct installer
#'   are not supported in this worker.
#'
#' @return Invisibly, a list with the effective `engine` and the operation's
#'   `result`. A `TRUE` result does not imply every package was provisioned.
#' @export
#' @rdname renvvv_provision
#' @aliases renvvv_provision
renv3_provision <- function(engine, operation, project, library, ...,
                              cache = NULL, profile = NULL, repos = NULL,
                              backend = engine$backend, staged = FALSE) {
  if (.cache_site_policy()) {
    stop("The isolated worker cannot preserve site cache ownership or permissions. Use native renv.",
         call. = FALSE)
  }
  tool_paths <- c(callr = .provision_require("callr"),
                  fs = .provision_require("fs"), cli = .provision_require("cli"))
  operation <- match.arg(operation, c("install", "restore", "update", "restore_and_update",
                                      "prewarm"))
  if (operation == "prewarm") {
    if (!isTRUE(staged)) stop("Prewarming in the worker requires staged = TRUE.")
    # A disposable target: nothing is published to a project library.
    library <- tempfile("renvvv-prewarm-")
    on.exit(unlink(library, recursive = TRUE), add = TRUE)
  }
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
  user_libraries <- .provision_paths(Sys.getenv("R_LIBS_USER"))
  ambient_libraries <- .libPaths()
  external_libraries <- c(.provision_paths(Sys.getenv(c(
    "R_LIBS", "R_LIBS_SITE", "RENV_CONFIG_EXTERNAL_LIBRARIES"
  ))), renv::config$external.libraries())
  tool_libraries <- dirname(tool_paths)
  if (.provision_active_library(project, library)) {
    user_libraries <- setdiff(user_libraries, library)
    ambient_libraries <- setdiff(ambient_libraries, library)
    tool_libraries <- setdiff(tool_libraries, library)
  }
  protected <- unique(c(ambient_libraries, external_libraries, .Library, .Library.site, dirname(engine$library),
                        dirname(installed), tool_libraries, user_libraries,
                        if (!is.null(engine$pak_path)) dirname(engine$pak_path)))
  protected <- vapply(protected[nzchar(protected)], .provision_path, "")
  .provision_check_project_library(project, library)
  if (.provision_overlaps(library, protected)) {
    stop("library must not overlap a system, user, or provisioning library.")
  }

  args <- list(...)
  .provision_check_args(operation, args)
  probe <- .provision_probe
  environment(probe) <- baseenv()
  args$.staged <- isTRUE(staged)
  invisible(.provision_r(function(engine, operation, project, library, cache, profile, repos,
                                  args, installed, tools, version, probe, protected) {
    probe(engine)
    for (package in names(tools)) {
      loadNamespace(package, lib.loc = dirname(tools[[package]]))
    }
    ns <- loadNamespace("renvvv", lib.loc = dirname(installed))
    if (!identical(as.character(getNamespaceVersion(ns)), version)) {
      stop("The worker requires the same installed version of renvvv as the caller.")
    }
    if (operation == "restore" && !is.null(args$args_restore[["packages"]]) &&
        !"packages" %in% names(formals(get("renv3_restore_exact", ns)))) {
      stop("The worker requires an installed renvvv with subset restore support.")
    }
    if (!is.null(engine$population) && !exists(".policy_pak_first", ns, inherits = FALSE)) {
      stop("The worker requires an installed renvvv with population support.")
    }
    get(".provision_execute", ns)(engine, operation, project, library, cache, profile,
                                  repos, args, protected, getwd(),
                                  getOption("renvvv.provision.original_root"))
  }, list(engine, operation, project, library, cache, profile, repos, args, installed[1L],
          tool_paths[c("cli", "fs")], as.character(getNamespaceVersion("renvvv")), probe, protected),
  show = TRUE, isolate_site = TRUE))
}

#' @export
renvvv_provision <- renv3_provision

.provision_active_library <- function(project, library) {
  identical(renv::project(), project) && requireNamespace("fs", quietly = TRUE) &&
    identical(.provision_path(.libPaths()[1L]), library)
}

.provision_path <- function(path) {
  path <- as.character(fs::path_abs(path))
  if (file.exists(path)) return(as.character(fs::path_real(path)))
  parent <- dirname(path)
  if (identical(parent, path)) stop("Cannot resolve path: ", path)
  file.path(.provision_path(parent), basename(path))
}

.provision_paths <- function(x) {
  paths <- unlist(strsplit(x, if (.Platform$OS.type == "windows") ";" else "[:;]"))
  vapply(paths[nzchar(paths)], .provision_path, "", USE.NAMES = FALSE)
}

.provision_prefix <- function(path) {
  if (.Platform$OS.type == "windows") path <- tolower(path)
  paste0(sub("/+$", "", path), "/")
}

# A package replacement can remove either the link or its destination.
.provision_file_dirs <- function(files) {
  files <- files[file.exists(files)]
  dirs <- dirname(c(files, normalizePath(files, winslash = "/", mustWork = TRUE)))
  vapply(unique(dirs), .provision_library, "")
}

.provision_check_project_library <- function(project, library, lockfile = NULL) {
  target <- .provision_prefix(library)
  if (startsWith(.provision_prefix(project), target)) {
    stop("The target library must not be the project directory or its ancestor.", call. = FALSE)
  }

  # Publishing a package can replace a whole profile, even an inactive one.
  root <- .provision_library(.project_renv_root(project))
  profiles <- .provision_library(file.path(root, "profiles"))
  files <- c(renv::paths$lockfile(project = project), renv::paths$settings(project = project),
             if (is.character(lockfile)) lockfile)
  protected <- c(root, profiles, .provision_file_dirs(files))
  if (any(startsWith(.provision_prefix(protected), target)) ||
      .provision_prefix(dirname(library)) == .provision_prefix(profiles)) {
    stop("The target library must not contain project metadata or a lockfile.", call. = FALSE)
  }
}

.provision_overlaps <- function(path, protected) {
  if (!length(protected)) return(FALSE)
  path <- .provision_prefix(path)
  protected <- .provision_prefix(protected)
  any(startsWith(path, protected) | startsWith(protected, path))
}

.provision_check_args <- function(operation, args) {
  allowed <- names(formals(get(paste0("renvvv_", operation))))
  if (length(args) && (is.null(names(args)) || anyDuplicated(names(args)) ||
                      !all(names(args) %in% allowed))) {
    stop("Use unique, named arguments for the selected renvvv operation.")
  }
  if (operation %in% c("update", "restore_and_update")) {
    if (!is.null(args$check) && !isFALSE(args$check)) {
      stop("Use renv3_update(check = TRUE) directly for a read-only plan.")
    }
    .update_args(args$args_update)
    .update_args(args$args_install)
  }
  if (operation == "prewarm" && (!is.null(args$lockfile) || !is.null(args$project))) {
    stop("The worker prewarms the project's own lockfile.")
  }
  if (!is.null(args$use_pak) || !is.null(args$backend) || isTRUE(args$prompt) || isTRUE(args$biocmanager_install)) {
    stop("The worker controls the backend and does not use interactive or direct BiocManager installation.")
  }
  reserved <- c("library", "project", "lockfile", "lock", "clean", "repos", "rebuild")
  for (arg in c("args_restore", "args_install", "args_update")) {
    extra <- args[[arg]]
    if (!is.null(extra) && (!is.list(extra) || is.null(names(extra)) && length(extra) ||
        any(!nzchar(names(extra))) || anyDuplicated(names(extra)) ||
        any(vapply(names(extra), function(name) any(startsWith(reserved, name)), logical(1))))) {
      stop("Invalid or worker-controlled entries in ", arg, ".")
    }
  }
  if (isTRUE(args$transactional)) stop("The worker cannot promise a transactional restore.")
  .check_operation_controls(operation, args_restore = args$args_restore,
                            args_update = args$args_update, args_install = args$args_install)
}

.provision_execute <- function(engine, operation, project, library, cache, profile,
                               repos, args, protected, scratch, root) {
  # Force getwd() before changing directory. Otherwise staging can rewrite the project lock.
  force(scratch)
  setwd(project)
  profile <- .provision_profile(project, profile)
  .set_profile(profile)
  lockfile <- renv::paths$lockfile(project = project)
  lockfile <- .provision_path(lockfile)
  if (!startsWith(lockfile, paste0(project, "/"))) {
    stop("The selected lockfile must be inside the target project: ", lockfile)
  }
  .provision_check_project_library(project, library)
  settings <- renv::paths$settings(project = project)
  external <- renv::settings$external.libraries(project = project)
  if (length(external)) {
    stop("Project external libraries are not supported by the isolated worker.")
  }
  # Keep population metadata in memory. The scratch lock is for activation only.
  population <- isTRUE(args$.staged) && !is.null(engine$population)
  discovery <- population && operation == "install"
  if (population && operation %in% c("restore", "install")) {
    lock <- engine$population
    if (!discovery) args$args_restore$lockfile <- lock
    engine$population <- NULL
  } else {
    lock <- if (file.exists(lockfile)) renv::lockfile_read(lockfile)
  }
  if (is.null(lock) && operation != "install") stop("No lockfile found at ", lockfile)
  pin <- lock$Packages[["renv"]]$Version
  .strategy_start(operation, project, library, lockfile, profile = profile, lock = lock)
  options(renvvv.strategy.started = TRUE)
  if (operation %in% c("restore", "restore_and_update", "prewarm")) {
    .provision_check_sources(lock)
  }
  explicit_repos <- !is.null(repos)
  image_repos <- getOption("repos")
  if (is.null(repos)) repos <- lock$R$Repositories
  if (!length(repos)) repos <- getOption("repos")

  if (is.null(cache)) {
    cache <- Sys.getenv("RENV_PATHS_CACHE", unset = NA)
    if (is.na(cache)) {
      if (is.na(root)) {
        Sys.unsetenv("RENV_PATHS_ROOT")
        root <- renv::paths$root()
        Sys.setenv(RENV_PATHS_ROOT = file.path(scratch, "root"))
      }
      cache <- file.path(root, "cache")
    }
  }
  if (!is.character(cache) || !length(cache) || anyNA(cache) || any(!nzchar(cache))) {
    stop("cache must contain one or more renv cache roots.")
  }
  cache <- .provision_paths(cache)
  if (!length(cache) || any(vapply(cache, .provision_overlaps, FALSE,
                                  protected = c(library, protected))) ||
      any(cache == project | startsWith(project, paste0(cache, "/")))) {
    stop("Cache roots must not overlap the target, a system/user library, or the provisioning library.")
  }

  # Only the scratch project may be activated or have its metadata changed.
  for (prefix in Sys.getenv(c("RENV_PATHS_PREFIX", "RENV_PATHS_PREFIX_OVERRIDE"))) {
    if (nzchar(prefix) && (!grepl("^[a-zA-Z0-9._-]+$", prefix) ||
                         prefix %in% c(".", ".."))) {
      stop("Unsupported renv platform prefix.")
    }
  }
  pak_cache <- file.path(scratch, "pak-cache")
  Sys.setenv(RENV_PATHS_RENV = "renv",
             RENV_PATHS_LIBRARY = file.path(scratch, "library"),
             RENV_PATHS_LOCKFILE = file.path(scratch, "renv.lock"),
             RENV_PATHS_SANDBOX = file.path(scratch, "sandbox"),
             RENV_PATHS_CACHE = paste(cache, collapse = .Platform$path.sep),
             RENV_CONFIG_PAK_ENABLED = "FALSE", RENV_PPM_ENABLED = "FALSE",
             R_PKG_CACHE_DIR = pak_cache, PKG_CACHE_DIR = pak_cache,
             PKG_METADATA_CACHE_DIR = file.path(pak_cache, "metadata"),
             PKG_PACKAGE_CACHE_DIR = file.path(pak_cache, "packages"),
             PKG_SYSREQS = "FALSE", PKG_SYSREQS_DB_UPDATE = "FALSE")
  options(renv.config.auto.snapshot = FALSE, renv.config.activate.prompt = FALSE,
          renv.config.pak.enabled = FALSE,
          renv.config.user.profile = FALSE, renv.config.user.environ = FALSE,
          renv.config.sandbox.enabled = FALSE, renv.config.shims.enabled = FALSE,
          renv.config.synchronized.check = FALSE, renv.config.sysreqs.check = FALSE,
          renvvv.provision.keep_repos = TRUE)
  if (file.exists(settings)) {
    destination <- renv::paths$settings(project = scratch)
    dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(settings, destination)) stop("Unable to stage project settings.")
  }
  if (!is.null(lock)) {
    lock$Python <- NULL
    # Loading a lock with a Bioconductor section bootstraps BiocManager
    # before the policy can try the offline cache. Hide that section during
    # scratch activation only, then restore it for the policy's origin checks.
    bootstrap <- lock
    if (!is.null(args$binary_policy)) bootstrap$Bioconductor <- NULL
    renv::lockfile_write(bootstrap, Sys.getenv("RENV_PATHS_LOCKFILE"))
  }

  setwd(scratch)
  renv::load(project = scratch, quiet = TRUE)
  if (!is.null(args$binary_policy) && explicit_repos) {
    options(renvvv.provision.allowed_repos = unname(.recovery_url(unlist(repos))))
  }
  if (!is.null(args$binary_policy) && !is.null(lock$Bioconductor)) {
    renv::lockfile_write(lock, Sys.getenv("RENV_PATHS_LOCKFILE"))
  }
  if (!identical(normalizePath(renv::project(), winslash = "/"),
                 normalizePath(scratch, winslash = "/"))) {
    stop("The worker did not load its scratch project.")
  }
  # Resolve only after a cache miss. Preserve image defaults across renv::load()
  # without replacing the lockfile's origins or an explicit repository choice.
  providers <- function() {
    .binary_providers(repos, lock$Bioconductor$Version, image_repos, explicit_repos)
  }
  options(repos = repos, renv.config.repos.override = repos, renvvv.providers = providers,
          renvvv.provision.ppm = engine$ppm_enabled)
  if (operation == "install") {
    packages <- args$packages
    if (!is.character(packages) || !length(packages) || anyNA(packages)) {
      stop("Supply a non-empty character vector of packages to install.")
    }
    if (any(vapply(packages, .extract_pkg_name, "") == "renv", na.rm = TRUE)) {
      stop("Changing the project renv pin is not a provisioning operation.")
    }
    # Keep init's version constraints but use the worker's staged project settings.
    if (!is.null(attr(packages, "init_constraints"))) {
      attr(args$packages, "init_constraints")$project <- NULL
    }
    local_paths <- file.path(project, packages)
    local <- file.exists(local_paths)
    args$packages[local] <- local_paths[local]
  } else if (operation != "prewarm") {
    args$skip <- unique(c(args$skip, "renv"))
  }
  routes <- switch(operation, install = "install", restore = c("restore", "install"),
                   update = c("update", "install"),
                   restore_and_update = c("restore", "update", "install"),
                   prewarm = character())
  for (route in routes) args[[paste0("args_", route)]]$library <- library

  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(library)) stop("Cannot create target library: ", library)
  .libPaths(c(library, engine$library))
  Sys.setenv(R_LIBS_USER = library)
  # The explicit target is the project library, not the scratch project's path.
  # renv 1.0.0 does not include the R library when given an explicit restore
  # destination. Its internal snapshot still inventories recommended packages.
  base_inventory <- if (utils::compareVersion(engine$version, "1.0.0") <= 0L) .Library
  options(renv.cache.linkable = TRUE, renvvv.provision.base_inventory = base_inventory)
  # Staged restore isolates the project's pak record from the solver and
  # routes that record through native renv. Legacy calls lack this isolation.
  staged_lock <- isTRUE(args$.staged) && operation %in% c("restore", "prewarm")
  engine <- .provision_activate_backend(engine, library, if (!staged_lock) lock)
  .strategy("Isolated worker uses renv ", engine$version, " from upstream commit ",
            engine$commit, if (engine$backend == "pak") " with pak 0.11.2." else " with native renv.")
  staged <- isTRUE(args$.staged)
  args$.staged <- NULL
  if (staged) {
    args$backend <- engine$backend
  } else {
    args$use_pak <- identical(engine$backend, "pak")
  }
  if (operation == "prewarm") {
    # renvvv_prewarm() never writes a project library; the scratch project
    # carries the staged lockfile and project settings.
    args$lockfile <- Sys.getenv("RENV_PATHS_LOCKFILE")
    args$project <- scratch
    return(invisible(list(engine = engine, result = do.call(renvvv_prewarm, args))))
  }
  result <- tryCatch(.provision_keep_renv(library, pin, {
    fun <- get(paste0("renvvv_", operation))
    # The pin guard may signal during on.exit, after the install completed.
    attempt <- do.call(fun, args)
  }), renvvv_pin_rollback = function(e) {
    # Only disposable discovery may retry natively after a successful rollback.
    if (!discovery) stop(e)
    attempt$pin_rollback <- TRUE
    attempt
  })
  invisible(list(engine = engine, result = result))
}

.provision_activate_backend <- function(engine, library, lock) {
  if (engine$backend != "pak") return(engine)
  reason <- if ("pak" %in% names(lock$Packages)) {
    "the project pins pak, which upstream renv could load in place of the tool version"
  } else {
    .provision_start_pak(engine$pak_path, library)
  }
  if (is.null(reason)) {
    options(renv.config.pak.enabled = TRUE)
    Sys.setenv(RENV_CONFIG_PAK_ENABLED = "TRUE")
    return(engine)
  }
  if (!isTRUE(engine$fallback_native)) stop("Cannot use pak: ", reason, ".")
  .strategy("Falling back to native renv because ", .strategy_reason(reason), ".")
  engine$backend <- "native"
  engine$fallback_reason <- reason
  engine["pak_version"] <- list(NULL)
  engine
}

.provision_check_sources <- function(lock) {
  local <- vapply(lock$Packages, function(record) {
    source <- tolower(c(record$Source, record$RemoteType))
    path <- c(record$Path, record$RemotePath, record$RemoteUrl)
    if ("local" %in% source) return(TRUE)
    "url" %in% source &&
      (!length(path) || any(!grepl("^(/|[a-zA-Z]:[/\\\\]|[a-zA-Z]+://)", path)))
  }, logical(1))
  if (any(local)) {
    stop("Local or project-relative lockfile sources are unsupported: ",
         paste(names(local)[local], collapse = ", "))
  }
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
  contents <- function(path) {
    files <- list.files(path, all.files = TRUE, recursive = TRUE, no.. = TRUE)
    sums <- unname(tools::md5sum(file.path(path, files)))
    if (anyNA(sums) || !dir.exists(path)) stop("Unable to verify renv contents: ", path)
    stats::setNames(sums, files)
  }
  referent <- if (present) as.character(fs::path_real(package))
  before <- if (present) contents(referent)
  backup <- tempfile(".renvvv-pin-", tmpdir = library)
  if (!dir.create(backup, mode = "0700")) stop("Unable to prepare pin rollback.")
  preserve <- FALSE
  on.exit(if (!preserve) fs::dir_delete(backup), add = TRUE)
  copied <- file.path(backup, "copy")
  saved <- file.path(copied, "renv")
  link <- file.path(backup, "original-link")
  if (present) {
    dir.create(copied)
    if (!isTRUE(file.copy(referent, copied, recursive = TRUE, copy.date = TRUE)) ||
        (basename(referent) != "renv" &&
          !file.rename(file.path(copied, basename(referent)), saved)) ||
        !identical(contents(saved), before)) {
      stop("Unable to back up the project's renv installation.")
    }
  }
  staged <- FALSE
  failure <- NULL
  on.exit({
    exists <- file.exists(package) || fs::is_link(package)
    same <- function(path) tryCatch(identical(contents(path), before), error = function(e) FALSE)
    referent_changed <- linked && !same(referent)
    unchanged <- if (present) {
      dir.exists(package) && identical(unname(fs::is_link(package)), linked && !staged) &&
        same(package)
    } else {
      !exists
    }
    if (staged || !unchanged || referent_changed) {
      original <- if (!is.null(failure)) paste0(" Original error: ", conditionMessage(failure))
      preserve <- TRUE
      if (exists && !file.rename(package, file.path(backup, "unexpected"))) {
        stop("Unable to quarantine a changed project renv. Backup: ", backup, original)
      }
      replacement <- if (staged && !referent_changed) link else saved
      if (present && (!file.rename(replacement, package) || !same(package))) {
        stop("Unable to restore project renv. Backup: ", backup, original)
      }
      preserve <- FALSE
      if (referent_changed) {
        stop("The shared cache entry changed and was not repaired: ", referent,
             ". The project renv was restored from a private copy.", original)
      }
      if (!unchanged && is.null(failure)) {
        stop(errorCondition("Provisioning attempted to change the project's renv; the change was rolled back.",
                            class = "renvvv_pin_rollback"))
      }
    }
  }, add = TRUE, after = FALSE)
  withCallingHandlers({
    if (linked) {
      if (!file.rename(package, link)) stop("Unable to stage the project's renv link.")
      staged <- TRUE
      if (!isTRUE(file.copy(saved, library, recursive = TRUE, copy.date = TRUE))) {
        stop("Unable to stage a private copy of the project's renv.")
      }
    }
    force(code)
  }, error = function(e) failure <<- e)
}

# On Windows an empty value unsets the variable. renv's "default" selects
# the root portably and prevents nested calls from reading the saved profile.
.set_profile <- function(profile) {
  Sys.setenv(RENV_PROFILE = if (nzchar(profile)) profile else "default")
}

# renv path helpers read RENV_PROFILE directly. Keep the same selection for
# settings, policy, worker handoff and verification, including on early exits.
.scope_profile <- function(project, profile = NULL) {
  if (is.null(project)) project <- renv::project(default = getwd())
  profile <- .provision_profile(project, profile)
  previous <- Sys.getenv("RENV_PROFILE", unset = NA)
  restore <- if (is.na(previous)) quote(Sys.unsetenv("RENV_PROFILE")) else
    substitute(Sys.setenv(RENV_PROFILE = value), list(value = previous))
  do.call(on.exit, list(restore, add = TRUE), envir = parent.frame())
  .set_profile(profile)
  profile
}

.provision_profile <- function(project, profile) {
  if (is.null(profile)) {
    profile <- Sys.getenv("RENV_PROFILE", unset = NA)
    if (is.na(profile)) {
      path <- file.path(.project_renv_root(project), "profile")
      profile <- if (file.exists(path)) readLines(path, n = 1L, warn = FALSE) else ""
    }
  }
  if (length(profile) == 0L || identical(profile, "default")) profile <- ""
  if (length(profile) != 1L || is.na(profile) || !grepl("^[a-zA-Z0-9_-]*$", profile)) {
    stop("Invalid renv profile name.")
  }
  profile
}
