#' @title Install Packages Robustly
#'
#' @description
#' A "tryhard" version of `renv::install()`. It first attempts to install all
#' specified packages in a single vectorized call. If that fails, it compares
#' the current installed packages and their versions against the state prior
#' to the installation attempt. Any package that is still missing or whose
#' version did not change will then be installed individually, ensuring that
#' one failing package does not prevent the installation of others.
#'
#' @param packages A character vector of packages to install. Can contain CRAN,
#'   Bioconductor, or GitHub package references (e.g., `"dplyr"`, `"user/repo@v1"`).
#' @param prompt Logical. Whether to prompt for user confirmation during
#'   installation. Default is `FALSE`.
#' @param args_install List. Arbitrary arguments to pass down to `renv::install()`.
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
#' @param prefer_cache Logical. If `TRUE`, first install the newest version
#'   available in the global renv cache by package name, even if it differs
#'   from the requested version or source. Cache misses use the normal
#'   installation path. A cached candidate replaces an installed version,
#'   even if it is older; without a cached candidate, normal installation
#'   is attempted. If the newest cached candidate has incompatible
#'   dependencies, older cached versions are not tried.
#'   This is not reproducible and can leave the library out of sync with the
#'   lockfile, which is not changed automatically. Missing or incompatible
#'   dependencies after fallback cause an error unless `details = TRUE`.
#'   It cannot be combined with
#'   transactional installation or different target libraries. With this
#'   option, the only supported `args_install`, `args_restore`, and
#'   `args_update` entry is `library`; other arguments such as `rebuild`,
#'   `lock`, `project`, and `clean` are rejected. If specifying a fallback or
#'   update library for a restore, also supply it in `args_restore$library`.
#'   Requires renv >= 1.2.4.
#'   Default is `FALSE`.
#' @param details Logical. If `TRUE`, return a machine-readable
#'   [provisioning result][provisioning_results] instead of `TRUE`.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results].
#'
#' @examples
#' \dontrun{
#' # Install multiple packages robustly
#' renvvv_install(c("dplyr", "ggplot2", "SATVILab/projr@dev"))
#'
#' # Pass arbitrary parameters down to renv::install
#' renvvv_install(c("dplyr"), args_install = list(rebuild = TRUE))
#'
#' # Prefer a cached version, downloading only on a cache miss
#' renvvv_install("dplyr", prefer_cache = TRUE)
#' }
#'
#' @export
#' @aliases renv3_install
renvvv_install <- function(packages,
                           prompt = FALSE,
                           args_install = list(),
                           prefer_binaries = TRUE,
                           ncpus = NULL,
                           use_pak = FALSE,
                           prefer_cache = FALSE,
                           details = FALSE) {
  if (isTRUE(prefer_cache)) {
    .check_cache_options(args_install = args_install)
  }
  # Sanitize to prevent overriding core arguments
  args_install[c("packages", "prompt")] <- NULL

  .check_renv()
  .ensure_cli()

  report <- if (isTRUE(details)) {
    args_install <- .provision_target_args(args_install)
    .provision_begin("install", packages, library = args_install$library,
                     fallback = args_install$library, use_pak = use_pak)
  }
  if (isTRUE(prefer_cache)) {
    requested <- vapply(packages, .extract_pkg_name, character(1))
    cached <- .renv_install_cached(
      packages, library = args_install$library, prompt = prompt, report = report
    )
    packages <- packages[
      !vapply(packages, .extract_pkg_name, character(1)) %in% cached
    ]
  }

  if (length(packages) == 0L) {
    if (isTRUE(prefer_cache)) {
      .check_cache_final(requested, library = args_install$library, report = report)
    }
    cli::cli_alert_info("No packages specified for installation.")
    return(invisible(if (is.null(report)) TRUE else .provision_result(report)))
  }

  .provision_ensure_library(report, args_install$library)
  result <- .with_fast_options(
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    use_pak = use_pak,
    .renv_install_robust_impl(
      packages = packages,
      prompt = prompt,
      args_install = args_install,
      report = report
    )
  )
  if (isTRUE(prefer_cache)) {
    .check_cache_final(requested, library = args_install$library, report = report)
  }
  invisible(if (is.null(report)) result else .provision_result(report))
}

.renv_install_robust_impl <- function(packages, prompt, args_install, report = NULL) {
  cli::cli_h1("Starting robust package installation")

  # Extract pure package names from references (e.g. "user/repo@v1" -> "repo")
  pkg_names <- vapply(packages, .extract_pkg_name, character(1))

  # Record installed versions for requested packages before installation
  old_versions <- vapply(
    pkg_names, .pkg_installed_version, character(1), library = args_install$library
  )
  names(old_versions) <- pkg_names

  cli::cli_alert_info("Attempting vectorized installation of {length(packages)} package(s).")

  call_args <- c(list(packages = packages, prompt = prompt), args_install)
  call_args <- call_args[!duplicated(names(call_args))]

  install_failed <- FALSE
  tryCatch(
    .provision_attempt(report, packages, args_install$library, "renv", "install",
                       do.call(renv::install, call_args)),
    error = function(e) {
      cli::cli_alert_danger("Vectorized installation encountered an error.")
      message("Error: ", e$message)
      install_failed <<- TRUE
    }
  )

  if (!install_failed) {
    cli::cli_alert_success("All packages successfully installed in vectorized mode.")
    cli::cli_h1("Robust package installation completed")
    return(invisible(TRUE))
  }

  cli::cli_alert_info("Checking package installation states for fallback...")

  new_versions <- vapply(
    pkg_names, .pkg_installed_version, character(1), library = args_install$library
  )
  names(new_versions) <- pkg_names

  pkgs_to_retry <- character(0)
  names_to_retry <- character(0)

  for (i in seq_along(packages)) {
    rem <- packages[i]
    nm <- pkg_names[i]

    if (!nzchar(nm) || is.na(nm)) {
      next # Skip malformed entries
    }

    # Identify failures: either completely missing, or version hasn't changed
    if (is.na(new_versions[[nm]])) {
      pkgs_to_retry <- c(pkgs_to_retry, rem)
      names_to_retry <- c(names_to_retry, nm)
    } else if (!is.na(old_versions[[nm]]) &&
               identical(new_versions[[nm]], old_versions[[nm]])) {
      # Note: If it was already up-to-date, it will trigger here too.
      # This is safe because individual renv::install handles up-to-date
      # packages gracefully.
      pkgs_to_retry <- c(pkgs_to_retry, rem)
      names_to_retry <- c(names_to_retry, nm)
    }
  }

  if (length(pkgs_to_retry) == 0L) {
    cli::cli_alert_success("Despite the error, all requested packages appear to be installed and updated.")
    cli::cli_h1("Robust package installation completed")
    return(invisible(TRUE))
  }

  cli::cli_alert_warning(
    "The following package(s) failed or did not update: {.pkg {names_to_retry}}"
  )
  cli::cli_alert_info("Attempting to install them individually.")

  failed_final <- character(0)

  for (i in seq_along(pkgs_to_retry)) {
    rem <- pkgs_to_retry[i]
    nm <- names_to_retry[i]

    cli::cli_alert_info("Installing {.pkg {nm}} ({rem})...")

    single_call_args <- c(list(packages = rem, prompt = prompt), args_install)
    single_call_args <- single_call_args[!duplicated(names(single_call_args))]

    tryCatch(
      {
        .provision_attempt(report, rem, args_install$library, "renv", "install",
                           do.call(renv::install, single_call_args))
        
        # Validate successful installation natively without loading namespaces
        if (is.na(.pkg_installed_version(nm, args_install$library))) {
          failed_final <- c(failed_final, nm)
          cli::cli_alert_danger("Failed to install {.pkg {nm}}.")
        } else {
          cli::cli_alert_success("Successfully installed {.pkg {nm}}.")
        }
      },
      error = function(e) {
        # Trust but verify on JSON errors
        if (is.na(.pkg_installed_version(nm, args_install$library))) {
          cli::cli_alert_danger("Error installing {.pkg {nm}}.")
          message("Error: ", e$message)
          failed_final <<- c(failed_final, nm)
        } else {
          cli::cli_alert_warning("renv reported an error, but {.pkg {nm}} is installed.")
        }
      }
    )
  }

  if (length(failed_final) > 0L) {
    cli::cli_alert_danger("The following package(s) ultimately failed to install: {.pkg {failed_final}}")
  } else {
    cli::cli_alert_success("All packages installed successfully after individual attempts.")
  }

  cli::cli_h1("Robust package installation completed")
  invisible(TRUE)
}

#' @export
renv3_install <- renvvv_install