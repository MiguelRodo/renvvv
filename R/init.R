#' Initialise an renv Project from the Cache
#'
#' Sets up an renv project, installs the packages it uses into the project
#' library, preferring versions already in the renv cache, and records them in
#' the lockfile. Package installation is best-effort, as with
#' [renv3_install()]: check the result (or the warnings) before relying on the
#' lockfile.
#'
#' If the project has neither a lockfile nor `renv/activate.R`, it is set up
#' with `renv::init(bare = TRUE)`, which copies the loaded renv into the
#' project library rather than downloading one. An existing project, including
#' its lockfile and renv version, is used as it is. The current session's
#' library paths and working directory are not changed and the project is not
#' loaded. Dependencies that are installed only in the session's other
#' libraries are also installed into the project library.
#'
#' @param project Project directory. Defaults to the current working directory.
#' @param packages Character vector of packages to install, with the references
#'   accepted by [renv3_install()]. `NULL` (default) installs the packages
#'   that `renv::dependencies()` finds in the project, other than base
#'   packages and renv. `character(0)` installs nothing.
#' @param prefer_cache Logical. Prefer the newest cached version of each
#'   package, downloading only on a cache miss; see [renv3_install()].
#'   Default is `TRUE`.
#' @param snapshot Logical. Whether to write the lockfile with
#'   `renv::snapshot()` afterwards. Default is `TRUE`.
#' @param details Logical. If `TRUE`, return the
#'   [provisioning result][provisioning_results] of the installation, with
#'   `operation = "init"`, `project`, `lockfile` (its path) and `snapshot`
#'   (whether it was written).
#' @param ... Further arguments for [renv3_install()], such as `backend`,
#'   `prefer_binaries`, `ncpus` and `prompt`.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a provisioning result.
#'
#'   If a requested snapshot cannot be written (for example because a package
#'   could not be installed), the run did not complete: by default this is an
#'   error, raised after installation; with `details = TRUE`, the result has
#'   `snapshot = FALSE`, the reason in `snapshot_error` and `status`
#'   `"partial"` (or `"failed"` if no package was installed), never
#'   `"complete"`.
#'
#' @examples
#' \dontrun{
#' # Set up the current directory, reusing cached package versions
#' renv3_init()
#'
#' # Only set up the project, without installing or snapshotting
#' renv3_init(packages = character(0), snapshot = FALSE)
#' }
#' @export
#' @rdname renvvv_init
#' @aliases renvvv_init
renv3_init <- function(project = NULL, packages = NULL, prefer_cache = TRUE,
                        snapshot = TRUE, details = FALSE, ...) {
  .check_renv()
  .ensure_cli()
  reserved <- intersect(names(list(...)), c("packages", "args_install", "prefer_cache",
                                            "details", "use_pak"))
  if (length(reserved)) {
    stop("Unsupported arguments for renvvv_init(): ", paste(reserved, collapse = ", "),
         call. = FALSE)
  }
  if (is.null(project)) project <- getwd()
  if (!dir.exists(project)) stop("Project directory not found: ", project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)

  lockfile <- renv::paths$lockfile(project = project)
  if (!file.exists(lockfile) && !file.exists(file.path(project, "renv", "activate.R"))) {
    cli::cli_alert_info("Initialising a bare renv project in {.path {project}}.")
    old_libpaths <- .libPaths()
    on.exit(.libPaths(old_libpaths), add = TRUE)
    init_args <- list(project = project, bare = TRUE, restart = FALSE)
    if ("load" %in% names(formals(renv::init))) init_args$load <- FALSE
    do.call(renv::init, init_args)
  }
  library <- renv::paths$library(project = project)
  dir.create(library, recursive = TRUE, showWarnings = FALSE)

  if (is.null(packages)) {
    deps <- renv::dependencies(project, progress = FALSE)
    base <- rownames(utils::installed.packages(priority = "base"))
    packages <- setdiff(unique(deps$Package), c("renv", base))
  }
  args_install <- list(library = library)
  if (!isTRUE(prefer_cache)) args_install$project <- project
  install <- function(packages) {
    renvvv_install(packages, args_install = args_install, prefer_cache = prefer_cache,
                   details = details, ...)
  }
  result <- if (length(packages)) {
    cli::cli_alert_info("Installing project dependencies: {.pkg {packages}}")
    install(packages)
  } else {
    cli::cli_alert_info("No packages to install.")
    if (isTRUE(details)) .provision_result(.provision_begin("init", character(), library = library, use_pak = FALSE))
  }
  # Dependencies satisfied only by the caller's libraries must also be in the
  # project library, or the project cannot load them and the snapshot fails.
  attempted <- character()
  repeat {
    missing <- setdiff(.init_missing_deps(library), attempted)
    if (!length(missing)) break
    attempted <- c(attempted, missing)
    cli::cli_alert_info("Installing dependencies missing from the project library: {.pkg {missing}}")
    result <- .init_merge(result, install(missing))
  }

  written <- FALSE
  snapshot_error <- NULL
  if (isTRUE(snapshot)) {
    written <- tryCatch({
      renv::snapshot(project = project, library = library, prompt = FALSE)
      TRUE
    }, error = function(e) {
      snapshot_error <<- .condition_message(e)
      FALSE
    })
  }
  if (!is.null(snapshot_error)) {
    if (!isTRUE(details)) {
      stop("renvvv_init() did not complete: the lockfile was not written: ",
           snapshot_error, call. = FALSE)
    }
    cli::cli_alert_danger("The lockfile was not written: {snapshot_error}")
    if (identical(result$status, "complete")) result$status <- "partial"
  }
  if (!isTRUE(details)) return(invisible(TRUE))
  result$operation <- "init"
  result$project <- project
  result$lockfile <- lockfile
  result$snapshot <- written
  result["snapshot_error"] <- list(snapshot_error)
  invisible(result)
}

#' @export
renvvv_init <- renv3_init

# Hard dependencies of the packages in `library` that it does not contain,
# other than base packages (recommended ones are installed, as renv does).
.init_missing_deps <- function(library) {
  installed <- list.files(library)
  installed <- installed[file.exists(file.path(library, installed, "DESCRIPTION"))]
  deps <- unique(unlist(lapply(file.path(library, installed), .recovery_dep_names)))
  base <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
  setdiff(deps, c(installed, base))
}

# Combine the results of successive installations into one.
.init_merge <- function(result, extra) {
  if (!is.list(result) || !is.list(extra)) return(result)
  result$packages <- c(result$packages, extra$packages)
  result$attempt_log <- c(result$attempt_log, extra$attempt_log)
  result$attempts <- result$attempts + extra$attempts
  result$effective_backends <- I(union(result$effective_backends, extra$effective_backends))
  statuses <- c(result$status, extra$status)
  result$status <- if (all(statuses == "complete")) "complete" else
    if (all(statuses == "failed")) "failed" else "partial"
  result$elapsed <- result$elapsed + extra$elapsed
  result
}
