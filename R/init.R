#' Initialise an renv Project from the Cache
#'
#' Sets up an renv project, installs the packages it uses into the project
#' library, preferring versions already in the renv cache, and records them in
#' the lockfile. Package installation is best-effort, as with
#' [renvvv_install()]: check the result (or the warnings) before relying on the
#' lockfile.
#'
#' If the project has neither a lockfile nor `renv/activate.R`, it is set up
#' with `renv::init(bare = TRUE)`, which copies the loaded renv into the
#' project library rather than downloading one. An existing project, including
#' its lockfile and renv version, is used as it is. The current session's
#' library paths and working directory are not changed and the project is not
#' loaded.
#'
#' @param project Project directory. Defaults to the current working directory.
#' @param packages Character vector of packages to install, with the references
#'   accepted by [renvvv_install()]. `NULL` (default) installs the packages
#'   that `renv::dependencies()` finds in the project, other than base
#'   packages and renv. `character(0)` installs nothing.
#' @param prefer_cache Logical. Prefer the newest cached version of each
#'   package, downloading only on a cache miss; see [renvvv_install()].
#'   Default is `TRUE`, or `FALSE` with a message when the loaded renv is older
#'   than 1.2.4.
#' @param snapshot Logical. Whether to write the lockfile with
#'   `renv::snapshot()` afterwards. Default is `TRUE`.
#' @param details Logical. If `TRUE`, return the
#'   [provisioning result][provisioning_results] of the installation, with
#'   `operation = "init"`, `project`, `lockfile` (its path) and `snapshot`
#'   (whether it was written).
#' @param ... Further arguments for [renvvv_install()], such as `backend`,
#'   `prefer_binaries`, `ncpus` and `prompt`.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a provisioning result.
#'
#' @examples
#' \dontrun{
#' # Set up the current directory, reusing cached package versions
#' renvvv_init()
#'
#' # Only set up the project, without installing or snapshotting
#' renvvv_init(packages = character(0), snapshot = FALSE)
#' }
#' @export
renvvv_init <- function(project = NULL, packages = NULL, prefer_cache = TRUE,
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
  if (missing(prefer_cache) && utils::packageVersion("renv") < "1.2.4") {
    cli::cli_alert_info("Not preferring cached versions: renv 1.2.4 or later is required.")
    prefer_cache <- FALSE
  }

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
  result <- if (length(packages)) {
    cli::cli_alert_info("Installing project dependencies: {.pkg {packages}}")
    renvvv_install(packages, args_install = args_install, prefer_cache = prefer_cache,
                   details = details, ...)
  } else {
    cli::cli_alert_info("No packages to install.")
    if (isTRUE(details)) .provision_result(.provision_begin("init", character(), library = library, use_pak = FALSE))
  }

  if (isTRUE(snapshot)) {
    renv::snapshot(project = project, library = library, prompt = FALSE)
  }
  if (!isTRUE(details)) return(invisible(TRUE))
  result$operation <- "init"
  result$project <- project
  result$lockfile <- lockfile
  result$snapshot <- isTRUE(snapshot) && file.exists(lockfile)
  invisible(result)
}
