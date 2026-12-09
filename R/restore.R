#' @title Restore renv Lockfile Packages
#'
#' @description
#' Restores packages from the lockfile, attempting to install the lockfile
#' versions. When individual packages fail, continues with the remaining
#' packages and retries failures individually.
#'
#' If an renv project is detected (via `renv.lock` file) but not currently
#' active, the function will activate it. In interactive sessions, the user
#' will be prompted for confirmation before activation. In non-interactive
#' sessions, activation occurs automatically.
#'
#' @param github Logical. Whether to process GitHub packages. Default is `TRUE`.
#' @param non_github Logical. Whether to process non-GitHub packages
#'   (CRAN and Bioconductor). Default is `TRUE`.
#' @param biocmanager_install Logical.
#'   If `TRUE`, Bioconductor packages will be installed using
#'   `BiocManager::install`; otherwise,
#'   `renv::install("bioc::<package_name>")` will be used.
#'   Default is `FALSE`.
#' @param skip Character vector. Package names to skip during restore.
#'   Default is `character(0)` (no packages skipped).
#' @param prompt Logical. Whether to prompt for user confirmation during renv
#'   operations. Default is `FALSE`.
#' @param transactional Logical. Whether to use transactional package
#'   restoration. Default is `FALSE`.
#' @param args_restore List. Arbitrary arguments to pass down to `renv::restore()`.
#' @param args_install List. Arbitrary arguments to pass down to `renv::install()`
#'   when fallback installations occur.
#' @param prefer_binaries Logical. If `TRUE` (default), temporarily configures
#'   binary package repositories (Posit Package Manager on supported Linux
#'   distros, `pkgType = "both"` on macOS/Windows) and enables
#'   `renv.config.ppm.enabled` for faster installations.
#' @param ncpus Integer or `NULL`. Number of CPUs for parallel source builds.
#'   When `NULL` (default), respects any existing `getOption("Ncpus")`,
#'   otherwise uses scheduler environment variables (`SLURM_CPUS_PER_TASK`,
#'   `PBS_NP`, `NSLOTS`, `MC_CORES`) or caps at `min(4L, cores - 1L)`.
#' @param use_pak Logical. If `TRUE` and the `pak` package is installed,
#'   temporarily enables `renv.config.pak.enabled`. Default is `FALSE`.
#' @inheritParams renvvv_install
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results].
#'
#' @examples
#' \dontrun{
#' # Restore all packages
#' renvvv_restore()
#'
#' # Only restore non-GitHub packages
#' renvvv_restore(github = FALSE)
#'
#' # Pass clean = FALSE to renv::restore
#' renvvv_restore(args_restore = list(clean = FALSE))
#'
#' # Accept cached versions instead of requiring the lockfile versions
#' renvvv_restore(prefer_cache = TRUE)
#' }
#'
#' @export
#' @aliases renv3_restore
renvvv_restore <- function(github = TRUE,
                           non_github = TRUE,
                           biocmanager_install = FALSE,
                           skip = character(0),
                           prompt = FALSE,
                           transactional = FALSE,
                           args_restore = list(),
                           args_install = list(),
                           prefer_binaries = TRUE,
                           ncpus = NULL,
                           use_pak = FALSE,
                           prefer_cache = FALSE,
                           details = FALSE) {
  if (isTRUE(prefer_cache)) {
    .check_cache_options(
      transactional = transactional,
      args_restore = args_restore,
      args_install = args_install
    )
    if (!is.null(args_install$library) && is.null(args_restore$library)) {
      stop("Specify args_restore$library when setting args_install$library.")
    }
    if (is.null(args_install$library)) {
      args_install$library <- args_restore$library
    }
  }

  # Sanitize to prevent overriding core arguments
  args_restore[c("packages", "prompt", "transactional")] <- NULL
  args_install[c("packages", "prompt")] <- NULL

  .check_renv()
  .ensure_cli()
  .check_renv_activation()

  if (isTRUE(details)) {
    args_restore <- .provision_target_args(args_restore)
    if (is.null(args_install$library) && is.null(args_install$project)) {
      args_install$library <- args_restore$library
      args_install$project <- args_restore$project
    }
    args_install <- .provision_target_args(args_install)
  }

  result <- .with_fast_options(
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    use_pak = use_pak,
    {
      cli::cli_h1("Starting renv environment restoration")

      lockfile_list_pkg <- if (isTRUE(details)) {
        .provision_lockfile(args_restore)
      } else {
        .renv_lockfile_read_pkgs()
      }
      package_list <- .renv_lockfile_pkg_get(lockfile_list_pkg)
      report <- if (isTRUE(details)) {
        .provision_begin(
          "restore", unlist(package_list, use.names = FALSE), lockfile_list_pkg,
          library = args_restore$library,
          fallback = args_install$library, use_pak = use_pak
        )
      }
      .renv_restore_or_update_impl(
        package_list = package_list,
        non_github = non_github,
        github = github,
        restore = TRUE,
        biocmanager_install = biocmanager_install,
        skip = skip,
        skip_if_dep_unavailable = TRUE,
        lockfile_list_pkg = lockfile_list_pkg,
        prompt = prompt,
        transactional = transactional,
        args_restore = args_restore,
        args_install = args_install,
        args_update = list(),
        prefer_cache = prefer_cache,
        report = report
      )
      cli::cli_h1("renv environment restoration completed")
      if (is.null(report)) TRUE else .provision_result(report)
    }
  )
  invisible(result)
}

#' @export
renv3_restore <- renvvv_restore
