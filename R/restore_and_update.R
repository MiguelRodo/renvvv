#' @title Restore and Update renv Lockfile Packages
#'
#' @description
#' First restores packages from the lockfile, then updates them to the latest
#' versions. Combines `renv3_restore()` and `renv3_update()` in sequence.
#'
#' Before restoration, the combined operation checks both lockfile paths
#' against the target libraries and rejects options incompatible with the
#' update sources. Keep both lockfiles outside the libraries. See
#' [renv3_update()] for sources that require staged updates.
#'
#' If a renv project is detected (via `renv.lock` file) but not currently
#' active, the function will activate it. In interactive sessions, the user
#' will be prompted for confirmation before activation. In non-interactive
#' sessions, activation occurs automatically.
#'
#' @param biocmanager_install Logical.
#'   If `TRUE`, Bioconductor packages will be installed using
#'   `BiocManager::install`; otherwise,
#'   `renv::install("bioc::<package_name>")` will be used.
#'   Default is `FALSE`.
#' @param skip_if_dep_unavailable Logical. Passed to `renv3_update()`. If
#'   `TRUE`, skip installing a package during the update step when one of its
#'   lockfile-listed dependencies previously failed to install and is not
#'   currently available. Default is `TRUE`.
#' @param prompt Logical. Whether to prompt for user confirmation during renv
#'   operations. Default is `FALSE`.
#' @param transactional Must be `FALSE`. The restore and update phases are
#'   separate operations with independent retries.
#' @param args_restore List of restore arguments as in [renv3_restore()].
#'   Subset selection via `packages` is unavailable with update.
#'   Use `skip` for exclusions that should apply to both phases.
#' @param args_update List. Update arguments as in [renv3_update()].
#'   `exclude` applies only to the update phase. A preview request
#'   (`check = TRUE`) in `args_update` or `args_install` is rejected before
#'   restoration.
#'   In renv 1.3.1, `renv::update(check = TRUE)` can install packages through
#'   pak before processing the preview request. Even with pak disabled, renv
#'   can install a missing BiocManager to find Bioconductor repositories.
#'   To avoid changes to your working project, inspect updates in a disposable
#'   project copy with a separate library.
#' @param args_install List. Arbitrary arguments to pass down to `renv::install()`.
#' @param prefer_binaries Logical. If `TRUE` (default), look for compatible
#'   binaries within the caller's repository and package type settings.
#'   On Linux, use `args_install = list(type = "source")` to request source,
#'   since the default `pkgType = "source"` also serves Linux binaries.
#' @param ncpus Integer or `NULL`. Number of CPUs for parallel source builds.
#'   When `NULL` (default), respects any existing `getOption("Ncpus")`,
#'   otherwise uses scheduler environment variables (`SLURM_CPUS_PER_TASK`,
#'   `PBS_NP`, `NSLOTS`, `MC_CORES`) or caps at `min(4L, cores - 1L)`.
#' @param use_pak Logical. If `TRUE` and the `pak` package is installed,
#'   temporarily enables `renv.config.pak.enabled`. Default is `FALSE`.
#' @param prefer_cache Logical. If `TRUE`, the restore phase prefers cached
#'   versions as described in [renv3_restore()] and the update phase the
#'   newest cached versions, as described in [renv3_install()]. Default is
#'   `FALSE`.
#' @inheritParams renv3_install
#' @param retain_installed Logical. With `backend`, passed to the restore
#'   phase; see [renv3_restore()]. Default is `FALSE`.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results]
#'   with both phase results.
#'
#' @export
#' @rdname renvvv_restore_and_update
#' @inheritParams renv3_policy
#' @aliases renvvv_restore_and_update
renv3_restore_and_update <- function(packages = NULL, exclude = NULL, skip = NULL,
                                      biocmanager_install = FALSE,
                                      skip_if_dep_unavailable = TRUE,
                                      prompt = FALSE,
                                      transactional = FALSE,
                                      args_restore = list(),
                                      args_update = list(),
                                      args_install = list(),
                                      prefer_binaries = TRUE,
                                      ncpus = NULL,
                                      use_pak = FALSE,
                                      prefer_cache = FALSE,
                                      details = FALSE,
                                      backend = NULL,
                                      split_depth = 3L,
                                      retain_installed = FALSE,
                                      policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  args_update <- .update_args(args_update)
  args_install <- .update_args(args_install)
  .check_operation_controls("restore_and_update", transactional, args_restore,
                            args_update, args_install)
  if (!is.null(args_restore[["packages"]])) {
    stop("Use renv3_restore() for a subset. The update phase covers the project.", call. = FALSE)
  }
  if (missing(backend) && missing(use_pak)) backend <- "auto"
  backend <- .backend_args(backend, use_pak, !missing(use_pak))
  update <- args_update
  if (is.null(update$project)) update$project <- args_install$project
  if (is.null(update$library)) update$library <- args_install$library
  # Read both saved selectors before either phase overrides the caller's profile.
  project <- args_restore$project
  if (is.null(project)) project <- renv::project(default = getwd())
  update_project <- update$project
  if (is.null(update_project)) update_project <- renv::project(default = getwd())
  update_profile <- .provision_profile(update_project, NULL)
  restore_profile <- .scope_profile(project)
  restore_path <- renv::paths$lockfile(project = args_restore$project)
  .strategy_start("Restore and update", args_restore$project, args_restore$library, args_restore$lockfile,
    "Restore first, then check for updates even if some packages could not be restored.",
    if (isTRUE(prefer_cache) && .recovery_cache_enabled(args_restore$project))
      " Prefer cached packages in both phases.")
  .set_profile(update_profile)
  settings <- .update_settings(update$project)
  .check_update_controls(settings, args_update, args_install, backend,
                         prefer_cache, biocmanager_install, skip)
  .check_combined_targets(args_restore, update, args_install, backend, prefer_cache,
                          restore_path, restore_profile)
  update_lock <- .combined_update_lock(update, settings$root)
  records <- if (!is.null(update_lock)) {
    update$lockfile <- update_lock
    .update_lock_records(update)
  }
  .update_requires_staging(records, backend, prefer_cache, biocmanager_install,
                           prompt, args_update, args_install)
  # A combined worker has just one skip list shared by both phases.
  separate <- !is.null(policy) || length(skip) || length(pins) || length(limits) ||
    !is.null(limit) || !is.null(packages) || length(exclude) ||
    any(file.exists(file.path(c(project, settings$root), "renvvv.json")))
  if (identical(project, update_project) && !separate && !is.null(backend) &&
      !length(settings$types) && !length(settings$ignored)) {
    delegated <- .backend_delegate("restore_and_update", backend, environment())
    if (!is.null(delegated)) return(invisible(delegated))
  }
  selector <- if (is.null(backend)) {
    list(use_pak = use_pak)
  } else {
    list(backend = backend, split_depth = split_depth)
  }
  if (isTRUE(prefer_cache)) {
    .check_cache_options(
      transactional = transactional,
      args_restore = args_restore,
      args_install = args_install,
      args_update = args_update
    )
    if (!is.null(update$library) && is.null(args_restore$library)) {
      stop("Specify args_restore$library when setting an update library.")
    }
    if (is.null(args_install$library)) {
      args_install$library <- args_restore$library
    }
  }
  restore_packages <- packages
  restore_exclude <- exclude
  if (separate) {
    # Resolve both sets of pins and movement limits before restore changes the library.
    roots <- if (is.null(packages)) update[["packages"]] else packages
    holds <- unique(c(skip, update[["exclude"]], args_install[["exclude"]], settings$ignored))
    update_rules <- .operation_policy("update", settings$root, update$library, update_lock,
                                      policy, roots, exclude, holds, limit, pins, limits)
    if (.policy_restricted(update_rules) && (prefer_cache || biocmanager_install || transactional)) {
      stop("Package constraints require staged update.")
    }
  }
  .set_profile(restore_profile)
  if (separate) {
    restore_lock <- .recovery_lock(args_restore)
    restore_rules <- .operation_policy("restore", project, args_restore$library, restore_lock,
                                       policy, packages, exclude, skip, limit, pins, limits)
    old_rules <- options(renvvv.package.policy = restore_rules)
    on.exit(options(old_rules), add = TRUE)
    # Nested restore takes its selection from the caller.
    restore_packages <- restore_rules$packages
    restore_exclude <- restore_rules$exclude
    if (is.null(restore_packages) && length(restore_exclude)) {
      restore_packages <- setdiff(names(restore_lock$Packages), "renv")
    }
  }
  restored <- do.call(renvvv_restore, c(list(
    packages = restore_packages, exclude = restore_exclude, skip = skip,
    policy = policy, limit = limit, limits = limits, pins = pins,
    biocmanager_install = biocmanager_install,
    prompt = prompt,
    transactional = transactional,
    args_restore = args_restore,
    args_install = args_install,
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    prefer_cache = prefer_cache,
    details = details
  ), selector, if (!is.null(backend)) list(retain_installed = retain_installed)))
  .set_profile(update_profile)
  if (separate) options(renvvv.package.policy = update_rules)
  result <- do.call(renvvv_update, c(list(
    packages = packages, exclude = exclude, skip = skip,
    policy = policy, limit = limit, limits = limits, pins = pins,
    biocmanager_install = biocmanager_install,
    skip_if_dep_unavailable = skip_if_dep_unavailable,
    prompt = prompt,
    transactional = transactional,
    args_update = args_update,
    args_install = args_install,
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    prefer_cache = prefer_cache,
    details = details
  ), selector))
  if (separate) options(old_rules)
  if (!isTRUE(details)) {
    .strategy("Restore and update attempts finished. Review each phase for outstanding requests.")
    return(invisible(TRUE))
  }
  .strategy("Restore ", restored$status, ". Update ", result$status, ".")
  phases <- list(restore = restored, update = result)
  # Only an update in the same library can repair a failed restore.
  key <- function(row) paste(row$library, row$package, sep = "/")
  prior <- Filter(function(row) row$outcome != "skipped", restored$packages)
  index <- match(vapply(prior, key, ""), vapply(result$packages, key, ""))
  for (j in which(!is.na(index))) {
    i <- index[[j]]
    current <- result$packages[[i]]
    if (current$outcome == "skipped" ||
        (current$outcome %in% c("already_current", "update_unavailable", "held_back") &&
         .provision_status(list(prior[[j]])) == "failed")) {
      result$packages[[i]] <- prior[[j]]
    }
  }
  result$packages <- c(result$packages, prior[is.na(index)])
  if (length(prior)) result$status <- .provision_status(result$packages)
  result$operation <- "restore_and_update"
  result$phases <- phases
  result$effective_backends <- I(as.character(union(restored$effective_backends, result$effective_backends)))
  result$attempts <- restored$attempts + result$attempts
  result$attempt_log <- c(restored$attempt_log, result$attempt_log)
  result$elapsed <- restored$elapsed + result$elapsed
  invisible(.provision_assess(result))
}

#' @export
renvvv_restore_and_update <- renv3_restore_and_update

# Inspect the update lock before restore. Without a project lock, installed
# records can only be determined after restore.
.combined_update_lock <- function(update, root) {
  path <- update$lockfile
  if (is.null(path)) {
    path <- renv::paths$lockfile(project = root)
    if (!nzchar(Sys.getenv("RENV_PATHS_LOCKFILE")) && !file.exists(path)) return(NULL)
  }
  .recovery_lock(list(lockfile = path))
}

# Either phase can replace a package directory containing the other phase's lock.
.check_combined_targets <- function(restore, update, install, backend, prefer_cache,
                                    restore_path, restore_profile) {
  update_lock <- renv::paths$lockfile(project = update$project)
  locks <- unique(c(restore_path, update_lock,
                    if (is.character(restore$lockfile)) restore$lockfile,
                    if (is.character(update$lockfile)) update$lockfile))
  protected <- .provision_file_dirs(locks)
  if (!length(protected)) return(invisible(NULL))

  if (isTRUE(prefer_cache) && is.null(update$library)) update$library <- restore$library
  check <- function(target) {
    library <- target$library
    if (is.null(library) && !is.null(target$project)) {
      library <- renv::paths$library(project = target$project)
    }
    prefix <- .provision_prefix(.provision_library(library))
    if (any(startsWith(.provision_prefix(protected), prefix))) {
      stop("The target library must not contain project metadata or a lockfile.", call. = FALSE)
    }
  }
  implicit <- function(args) {
    is.null(args$library) && is.null(args$project) && is.null(args$lockfile)
  }
  active <- renv::project(default = NULL)
  worker <- !is.null(active) && dir.exists(active) && !is.null(backend)
  if (worker) {
    # An isolated worker defaults to the project instead of .libPaths()[1].
    if (backend != "native" && implicit(update)) {
      check(list(project = active))
    }
    if (implicit(update) && !nzchar(Sys.getenv("RENV_PATHS_LOCKFILE")) && !file.exists(update_lock)) {
      update$project <- active
    }
  }
  check(update)
  if (!is.null(install$project) || !is.null(install$library)) check(install)

  .scope_profile(restore$project, restore_profile)
  if (worker && backend != "native" && implicit(restore)) check(list(project = active))
  check(restore)
  if (!is.null(install$project) || !is.null(install$library)) check(install)
}
