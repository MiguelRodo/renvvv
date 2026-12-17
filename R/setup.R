#' Set up a development project without taking a snapshot
#'
#' Initialise a new project if needed, optionally upgrade its renv pin,
#' restore locked packages with exact-first recovery, discover missing
#' dependencies, optionally update packages and verify the resulting library.
#' The exact and development phases share their work. Verified installs
#' do not need a second restore. The project renv is separate from the
#' provisioning worker used for cache-aware pak.
#'
#' @param project Project directory. Defaults to the working directory.
#' @param library Optional target library for an existing lockfile. Initialising
#'   and upgrading use the project's default library.
#' @param upgrade Leave the project pin alone by default. Use `TRUE` or
#'   `"stable"` for the latest released renv, `"main"` for rstudio/renv on
#'   GitHub, or a release version. Only this step may change the lockfile.
#' @param update If `TRUE`, run [renv3_update()] after population. No automatic
#'   snapshot is taken, so installed versions can differ from the lockfile.
#' @param repos Optional named repositories for initialisation, upgrade and
#'   update. Restoration uses the project's recorded origins.
#' @inheritParams renv3_populate
#' @inheritParams renv3_restore
#' @return Invisibly, the overall status, selected paths, named `phases` and
#'   effective backends. Check `phases$verify` for outstanding requirements.
#'   If an update resolves the only version shortfall, the population phase
#'   retains that history and setup can finish with status `"complete"`.
#'   A substitution leaves the restore phase and overall result partial.
#'   With `details = FALSE`, invisibly returns `TRUE` after the attempt.
#' @examples
#' \dontrun{
#' renv3_setup()
#' renv3_setup(upgrade = "main", update = TRUE)
#' }
#' @export
#' @rdname renvvv_setup
#' @aliases renvvv_setup
renv3_setup <- function(project = getwd(), library = NULL, upgrade = NULL, update = FALSE,
                        repos = NULL, details = TRUE, prefer_binaries = TRUE, ncpus = NULL,
                        dev = FALSE, extra = character()) {
  .check_discovery(dev, extra)
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  if (!is.logical(update) || length(update) != 1L || is.na(update)) stop("update must be TRUE or FALSE.")
  if (isTRUE(upgrade)) upgrade <- "stable"
  if (identical(upgrade, FALSE)) upgrade <- NULL
  if (!is.null(upgrade)) {
    .upgrade_version(upgrade)
    if (!is.null(library)) stop("Upgrade requires the default project library.")
  }
  .upgrade_repos(repos)
  profile <- .provision_profile(project, NULL)
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old))
  Sys.setenv(RENV_PROFILE = profile)
  path <- renv::paths$lockfile(project = project)
  if (!file.exists(path) && !is.null(library)) stop("Initialisation requires the default project library.")
  if (!is.null(upgrade)) .upgrade_check(project)
  target <- .provision_target_args(list(project = project, library = library))
  library <- target$library <- .provision_library(target$library)
  .strategy_start("Setting up the project", project, library, path,
    if (!file.exists(path)) "Initialise as needed. ",
    if (!is.null(upgrade)) paste0("Upgrade project renv to ", upgrade, ". Only this step can change the lockfile. ") else
      "Preserve the lockfile. ",
    "Try exact pins before compatible alternatives. Discover missing dependencies. ",
    if (update) "Update packages without snapshotting. ", "Verify the final library.")
  opts <- options(renv.config.auto.snapshot = FALSE, renvvv.restore_policy = "exact_then_newer",
                  renvvv.strategy.started = TRUE)
  on.exit(options(opts), add = TRUE)
  if (!is.null(repos)) {
    previous <- options(repos = repos)
    on.exit(options(previous), add = TRUE)
  }
  phases <- list()
  if (!file.exists(path) && !file.exists(file.path(.project_renv_root(project), "activate.R"))) {
    phases$init <- renv3_init(project, packages = character(), snapshot = FALSE, details = TRUE)
  }
  if (!is.null(upgrade)) {
    .strategy("Upgrading project renv to ", upgrade, " before installing packages.")
    phases$upgrade <- renv3_upgrade(project, upgrade, repos)
  }
  lock <- if (file.exists(path)) .restore_repositories(renv::lockfile_read(path))
  requirements <- .populate_requirements(project, lock, dev, resolve_remotes = !is.null(lock))
  # Compare locally. Never put environment values in results or send them
  # to a worker. The final probe must run here if the context changed.
  same_context <- if (!update) .setup_context()
  verify_opts <- options(renvvv.setup.verify = same_context)
  on.exit(options(verify_opts), add = TRUE)
  if (!is.null(lock)) {
    # A locked runtime dependency on renv must be met by the project, never by the worker.
    pin <- .populate_renv(lock, library, project, project_requires = requirements$renv)
    .strategy("Restoring locked packages. Only unresolved requests may use compatible newer versions.")
    phases$restore <- renv3_restore(args_restore = target, skip = c("renv", requirements$remotes$held),
                                   details = TRUE,
                                   prefer_binaries = prefer_binaries, ncpus = ncpus)
    if (!is.null(pin)) phases$restore$renv_pin <- pin
    if (isTRUE(pin$native_attempted)) {
      phases$restore$effective_backends <- I(union("renv", phases$restore$effective_backends))
    }
    empty <- .provision_result(.provision_begin("populate", character(), library = library, use_pak = FALSE))
    phases$populate <- .populate_discover(c(target, list(lockfile = lock)), requirements, pin,
                                         empty, prefer_binaries, ncpus, TRUE, dev, extra)
  }
  if (!is.null(repos) && (is.null(lock) || update)) {
    # Apply explicit repositories only after locked restoration and discovery.
    repo_opts <- options(renv.config.repos.override = repos, renvvv.provision.keep_repos = TRUE)
    on.exit(options(repo_opts), add = TRUE)
  }
  if (is.null(lock)) {
    phases$populate <- renv3_populate(project, prefer_binaries = prefer_binaries, ncpus = ncpus,
                                      dev = dev, extra = extra)
    phases$populate$operation <- "populate"
  }
  evidence <- attr(phases$populate, "target_checks")
  attr(phases$populate, "target_checks") <- NULL
  if (!is.null(phases$restore)) {
    if (!length(phases$populate$scan$planned) && !length(phases$populate$packages)) {
      evidence <- attr(phases$restore, "target_checks")
    }
    attr(phases$restore, "target_checks") <- NULL
  }
  if (update) {
    .strategy("Updating project packages without changing the renv pin or taking a snapshot.")
    args <- target
    added <- phases$populate$scan$planned
    missing_override <- is.null(lock) && nzchar(Sys.getenv("RENV_PATHS_LOCKFILE"))
    if (missing_override) {
      # Setup permits an absent override. Standalone update requires explicit locks to exist.
      lock <- args$lockfile <- list(Packages = .update_installed_records(target))
    } else if (length(added)) {
      installed <- .update_installed_records(target)
      lock$Packages <- c(lock$Packages, installed[intersect(added, names(installed))])
      args$lockfile <- lock
    }
    if (!is.null(lock) && !length(setdiff(names(lock$Packages), "renv"))) {
      .strategy("No project packages to update. Skipping the provisioning worker.")
      phases$update <- .provision_result(.provision_begin("update", character(), library = library,
                                                         use_pak = FALSE))
    } else {
      if (!is.null(repos)) {
        .strategy("Use the supplied update repositories in the current session.")
      }
      phases$update <- renv3_update(args_update = args, args_install = target,
                                   skip = c("renv", phases$populate$scan$remote_packages, requirements$remotes$held),
                                   backend = if (missing_override) "native" else "auto",
                                   prefer_binaries = prefer_binaries, ncpus = ncpus, details = TRUE)
    }
  }
  phases$verify <- .setup_verify(phases, library, requirements, evidence)
  status <- vapply(phases, `[[`, "", "status")
  if (update && isTRUE(phases$populate$scan$version_only) && phases$verify$status == "complete") {
    status["populate"] <- "complete"
  }
  status <- if (all(status == "complete")) "complete" else if (phases$verify$status == "failed") "failed" else "partial"
  used <- unique(as.character(unlist(lapply(phases, `[[`, "effective_backends"))))
  .strategy("Setup ", status, ". Verified ", phases$verify$verified, " of ", phases$verify$checked,
            " packages. No snapshot taken.")
  invisible(if (isTRUE(details)) list(operation = "setup", status = status, project = project,
    library = library, lockfile = path, profile = profile, phases = phases,
    effective_backends = I(used), snapshot = FALSE) else TRUE)
}

#' @export
renvvv_setup <- renv3_setup

.setup_context <- function() {
  current <- function() {
    env <- Sys.getenv()
    list(directory = getwd(), variables = env[order(names(env))])
  }
  initial <- current()
  pak <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  function(restore_backend = FALSE) {
    # .with_backend() also scopes the choice outside .recovery_run().
    if (restore_backend) {
      if (is.na(pak)) Sys.unsetenv("RENV_CONFIG_PAK_ENABLED") else Sys.setenv(RENV_CONFIG_PAK_ENABLED = pak)
    }
    identical(initial, current())
  }
}

# Only bridge a read-only discovery scan. Include the entire target because
# even a package outside the lock can affect namespace resolution.
.setup_identity <- function(library, base) {
  tryCatch({
    if (file.access(library, 4L) != 0L) return(NULL)
    paths <- list.files(library, full.names = TRUE)
    paths <- paths[file.exists(file.path(paths, "DESCRIPTION"))]
    if (!length(paths)) return(NULL)
    paths <- c(paths, file.path(.Library, base))
    description <- file.path(paths, "DESCRIPTION")
    hashes <- tools::md5sum(description)
    if (!requireNamespace("fs", quietly = TRUE)) return(NULL)
    # Follow the verified package root only. Links below it could point to
    # mutable files outside the tree, so use fresh probes in that case.
    roots <- normalizePath(paths, winslash = "/", mustWork = TRUE)
    children <- fs::dir_ls(roots, recurse = TRUE, all = TRUE)
    if (any(fs::is_link(children))) return(NULL)
    files <- c(roots, children)
    info <- file.info(files, extra_cols = FALSE)[c("size", "mtime", "ctime")]
    if (anyNA(hashes) || anyNA(info)) return(NULL)
    list(paths = roots,
         hashes = hashes, files = info)
  }, error = function(e) NULL, warning = function(w) NULL)
}

.setup_verify <- function(phases, library, requirements, evidence = NULL) {
  start <- proc.time()[["elapsed"]]
  rows <- list()
  failures <- c("failed", "failed_retained", "unverified", "missing", "dependency_blocked")
  for (phase in phases) for (row in phase$packages) {
    if (identical(row$outcome, "skipped")) next
    previous <- rows[[row$package]]
    if (row$outcome %in% c("already_current", "update_unavailable", "held_back") &&
        !is.null(previous) && previous$outcome %in% failures) next
    rows[[row$package]] <- row
  }
  pin <- phases$populate$renv_pin
  if (is.null(pin)) pin <- phases$restore$renv_pin
  deps <- requirements$direct
  remotes <- phases$populate$scan$remote_packages
  base <- .populate_base(remotes)
  packages <- union(names(rows), setdiff(deps$package, c("R", base)))
  if (!is.null(phases$upgrade) || !is.null(pin)) packages <- union(packages, "renv")
  progress <- .strategy_timer()
  reusable <- character()
  context <- getOption("renvvv.setup.verify")
  if (!is.null(evidence$identity) && is.null(phases$update) &&
      (is.null(context) || context()) &&
      identical(evidence$identity, .setup_identity(library, base))) {
    reusable <- evidence$packages
  }
  reused <- 0L
  # Keep discovery failures and recheck versions against the final library.
  issues <- as.list(phases$populate$scan$discovery_issues)
  dir <- tempfile("renvvv-verify-")
  if (!dir.create(dir, mode = "0700")) stop("Could not create a verification directory.")
  on.exit(unlink(dir, recursive = TRUE))
  probe <- .recovery_probe_script(dir)
  for (i in seq_along(packages)) {
    progress("Verifying the target library and project requirements. Checked ", i - 1L,
             " of ", length(packages), ", reused ", reused)
    pkg <- packages[[i]]
    row <- rows[[pkg]]
    if (pkg == "renv" && identical(pin$action, "blocked")) {
      issues[[pkg]] <- pin$reason
    } else if (!is.null(row) && row$outcome %in% failures) {
      issues[[pkg]] <- if (is.null(row$reason)) "Could not verify the package." else row$reason
    } else if (pkg %in% remotes && (!isTRUE(grepl("^[[:xdigit:]]{40}$", row$requested$commit)) ||
                                    !identical(.provision_installed(pkg, library)$commit, row$requested$commit))) {
      issues[[pkg]] <- "Could not verify the declared Git commit in the final library."
    } else if (pkg %in% reusable && identical(row$usability$loadability, "loadable")) {
      reused <- reused + 1L
    } else if (!.recovery_usable(pkg, library, character(), probe, base)) {
      issues[[pkg]] <- "Missing or unusable in the final library."
    }
  }
  issues <- .populate_versions(requirements, library, base, issues)$unresolved
  verified <- length(setdiff(packages, names(issues)))
  progress("Checked ", length(packages), " of ", length(packages),
           " final packages, reused ", reused, force = TRUE)
  list(operation = "verify", status = if (!length(issues)) "complete" else if (verified) "partial" else "failed",
       elapsed = proc.time()[["elapsed"]] - start, reused = reused,
       checked = length(packages), verified = verified, unresolved = issues)
}
