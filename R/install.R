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
#' @param args_install List. Arguments for [renv::install()]. With
#'   `type = "source"` and renv 1.3.1, `include` and `exclude` select the
#'   requested package names before retrieval. Selected packages still
#'   require their dependencies. An explicit version or Git pin applies
#'   even when that dependency is excluded as a direct request. For a
#'   private Git repository whose name differs from its package name,
#'   use `"package=owner/repository@ref"` so the name is known even if
#'   the metadata lookup fails.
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
#'   A source-only request uses native renv to verify the downloaded
#'   archives. In that case `use_pak = TRUE` is a preference and
#'   `backend = "pak"` is rejected before installation.
#' @param prefer_cache Logical. If `TRUE`, first install the newest version
#'   available in the global renv cache by package name, even if it differs
#'   from the requested version or source. Cache misses use the normal
#'   installation path. A cached candidate replaces an installed version,
#'   even if it is older; without a cached candidate, normal installation
#'   is attempted. If the newest cached candidate has incompatible
#'   dependencies, older cached versions are not tried.
#'   This is not reproducible and can leave the library out of sync with the
#'   lockfile, which is not changed automatically. Afterwards, hard
#'   dependencies must be present and compatible in the target library (or,
#'   without an explicit library, the session's libraries), and packages
#'   published from the cache must load in a fresh R process. Otherwise this
#'   is an error, or with `details = TRUE` the packages are reported as not
#'   complete.
#'   It cannot be combined with
#'   transactional installation or different target libraries. With this
#'   option, use only `library` in `args_install`, `args_restore`, and
#'   `args_update`. Standalone [renv3_restore()] and [renv3_update()] also accept
#'   `args_restore$project` and `args_update$project`, respectively. Other arguments such
#'   as `rebuild`, `lock`, and `clean` are rejected. If specifying a fallback or
#'   update library for a restore, also supply it in `args_restore$library`.
#'   The newest cached version of each package and of its cached hard
#'   dependencies is requested explicitly from renv, which installs them from
#'   the cache without querying repositories; this works with older renv
#'   versions too.
#'   Default is `FALSE`.
#' @param details Logical. If `TRUE`, return a machine-readable
#'   [provisioning result][provisioning_results] instead of `TRUE`.
#' @param backend Omit for `"auto"`. Explicit `NULL` or a supplied `use_pak`
#'   retains the legacy session behaviour. `"native"` disables pak.
#'   `"auto"` prefers pak with renv's installed-package cache integration,
#'   respects `renv.config.pak.enabled = FALSE` and `RENV_CONFIG_PAK_ENABLED=false`,
#'   and reports a native fallback if unavailable. `"pak"` requires support.
#'   Explicit archive policies use native renv to preserve the verified file.
#'
#'   With an installed renvvv, callr, fs, jsonlite and released pak 0.11.2,
#'   eligible calls can use a separate R process with a pinned cache-aware
#'   renv from upstream main. A verified tool in `renvvv.tool_dir` or
#'   `RENVVV_TOOL_DIR` is reusable offline. Otherwise the default bootstrap
#'   uses a temporary directory removed on return or error. Set
#'   `options(renvvv.provision_renv = TRUE)` for persistent reuse, or
#'   `FALSE` to disable automatic provisioning. The corresponding environment
#'   variable is `RENVVV_PROVISION_RENV`.
#'
#'   Staged restores use native renv for the project's own pak pin and its
#'   dependents, keeping the solver separate. With `details = TRUE`,
#'   the result records `requested_backend`, `selected_backend` and
#'   `backend_reason` (and `provisioner` when an isolated engine ran);
#'   `effective_backends` lists the backends actually invoked. Supply
#'   `backend` or `use_pak`, not both.
#'
#'   With an explicit backend, a failed batch is retried as bounded halves
#'   with pak (see `split_depth`), then package by package with native renv.
#' @param split_depth Integer from 0 to 3. With `backend`, how many times a
#'   failed pak batch may be bisected per branch before native fallback.
#'   Default is `3`.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results].
#'
#' @examples
#' \dontrun{
#' # Install multiple packages robustly
#' renv3_install(c("dplyr", "ggplot2", "example/project@dev"))
#'
#' # Pass arbitrary parameters down to renv::install
#' renv3_install(c("dplyr"), args_install = list(rebuild = TRUE))
#'
#' # Prefer a cached version, downloading only on a cache miss
#' renv3_install("dplyr", prefer_cache = TRUE)
#' }
#'
#' @export
#' @rdname renvvv_install
#' @inheritParams renv3_policy
#' @aliases renvvv_install
renv3_install <- function(packages,
                           prompt = FALSE,
                           args_install = list(),
                           prefer_binaries = TRUE,
                           ncpus = NULL,
                           use_pak = FALSE,
                           prefer_cache = FALSE,
                           details = FALSE,
                           backend = NULL,
                           split_depth = 3L,
                           exclude = NULL, skip = NULL,
                           policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  if (missing(backend) && missing(use_pak)) backend <- "auto"
  backend <- .backend_args(backend, use_pak, !missing(use_pak))
  project <- args_install$project
  if (is.null(project)) project <- renv::project(default = getwd())
  .scope_profile(project)
  rules <- .operation_policy("install", project, args_install$library, NULL,
                             policy, NULL, exclude, skip, limit, pins, limits)
  constrained <- .policy_restricted(rules)
  if (.policy_scoped(rules) || constrained) {
    if (!isTRUE(use_pak) && !isFALSE(use_pak)) stop("use_pak must be TRUE or FALSE.")
    if (constrained && (identical(backend, "pak") || isTRUE(use_pak))) {
      stop("Forced pak cannot enforce package pins, skips or movement limits. Use auto or native.",
           call. = FALSE)
    }
    package_names <- vapply(packages, .extract_pkg_name, "")
    # Direct install requests override saved roots, but nested calls keep
    # the parent operation's scope.
    if (is.null(getOption("renvvv.package.policy"))) {
      rules$packages <- unname(package_names)
      rules$sources$packages <- "argument"
    }
    roots <- .policy_roots(package_names, rules)
    keep <- package_names %in% roots
    if (!all(keep)) {
      constraints <- attr(packages, "init_constraints")
      packages <- packages[keep]
      attr(packages, "init_constraints") <- constraints
    }
    rules$packages <- unname(roots)
    rules$sources$effective$packages <- I(rules$packages)
    # The worker receives selected references. Do not filter its dependencies again.
    if (!constrained) rules$packages <- rules$exclude <- NULL
    old_rules <- options(renvvv.package.policy = rules)
    on.exit(options(old_rules), add = TRUE)
  }
  if (constrained) {
    if (any(!packages %in% roots) || isTRUE(prompt) ||
        length(setdiff(names(args_install), c("project", "library", "repos")))) {
      stop("Constrained installation requires package names and a project, library or repositories.")
    }
    args <- .provision_target_args(args_install)
    repos <- .repository_override(args$repos)
    path <- renv::paths$lockfile(project = project)
    input <- if (file.exists(path)) renv::lockfile_read(path) else {
      list(R = list(Repositories = as.list(getOption("repos"))), Packages = list())
    }
    attr(input, "renvvv.lockless") <- !file.exists(path)
    lock <- input
    if (!is.null(repos)) {
      lock$Packages <- .policy_records(lock$Packages, rules)
      lock <- .restore_repositories(.policy_apply_pins(lock), repos, rules$skip)
      .policy_check_repositories(lock, c(roots, names(lock$Packages)))
    }
    target <- list(project = project, library = args$library, lockfile = lock, repos = repos)
    result <- .populate_locked(target, prefer_binaries, ncpus, TRUE, TRUE, NULL, FALSE,
                               unname(roots), backend = "native", input = input)
    result$operation <- "install"
    return(invisible(if (details) result else TRUE))
  }
  native_reason <- .check_operation_controls("install", args_install = args_install,
                                             backend = backend, use_pak = use_pak)
  if (!is.null(native_reason) && is.null(backend)) backend <- "native"
  if (isTRUE(prefer_cache)) {
    .check_cache_options(args_install = args_install)
    args_install$project <- attr(packages, "init_constraints")$project
    prefer_cache <- .recovery_cache_enabled(args_install$project)
  }
  if (!length(packages)) {
    args <- .provision_target_args(args_install)
    if (!isTRUE(details)) return(invisible(TRUE))
    report <- .provision_begin("install", character(), library = args$library, use_pak = use_pak)
    return(invisible(.backend_record(.provision_result(report), NULL)))
  }
  provider_opts <- .provider_options(args_install, packages = packages)
  on.exit(options(provider_opts), add = TRUE)
  if (is.null(native_reason) && identical(getOption("renvvv.provider.type"), "source")) {
    if (identical(backend, "pak")) {
      stop('backend = "pak" cannot install verified source archives. Use "auto" or "native".',
           call. = FALSE)
    }
    native_reason <- "verified source archives require native renv"
  }
  .strategy_start("Installing packages", args_install$project, args_install$library, NULL,
    "Try a batch first and retry only missing or unchanged packages after an error.",
    if (isTRUE(prefer_cache)) " Prefer the newest eligible cached versions, even across sources.",
    .strategy_package_type(prefer_binaries),
    if (!is.null(native_reason) && !identical(getOption("renvvv.provider.type"), "source"))
      " Bypass the installed-package cache during native rebuilds.",
    if (isTRUE(args_install$lock)) " Allow renv to update the lockfile." else " No snapshot requested.")
  if (identical(backend, "auto") && is.null(native_reason)) {
    native_reason <- .backend_session_reason(prefer_binaries)
    if (is.null(native_reason)) {
      native_reason <- .install_project_reason(args_install$project, packages)
    }
  }
  discovery <- isTRUE(attr(packages, "init_constraints")$discovery) &&
    identical(backend, "auto") && isTRUE(prefer_cache) && is.null(native_reason)
  if (!discovery && !is.null(backend) && is.null(native_reason)) {
    delegated <- .backend_delegate("install", backend, environment())
    if (!is.null(delegated)) return(invisible(delegated))
  }
  if (!is.null(backend)) .recovery_check_args(split_depth, "exact", FALSE)
  # Sanitize to prevent overriding core arguments
  args_install[c("packages", "prompt")] <- NULL

  .check_renv()
  .ensure_cli()
  selection <- if (!is.null(native_reason)) {
    requested <- if (!is.null(backend)) backend else if (isTRUE(use_pak)) "pak" else "renv"
    list(requested = requested, selected = "native", reason = native_reason)
  } else if (!is.null(backend) && !discovery) {
    .backend_select(backend, vapply(packages, .extract_pkg_name, character(1)))
  }

  if (!is.null(native_reason)) .strategy_backend(selection)

  # Resolve the target the same way with or without details, so version
  # checks and fallbacks use the library renv installs into.
  args_install <- .provision_target_args(args_install)
  report <- if (isTRUE(details)) {
    .provision_begin("install", packages, library = args_install$library,
                     fallback = args_install$library, use_pak = use_pak)
  }
  if (isTRUE(prefer_cache)) {
    constraints <- attr(packages, "init_constraints")
    requested <- vapply(packages, .extract_pkg_name, character(1))
    cached <- .renv_install_cached(
      packages, library = args_install$library, prompt = prompt, report = report
    )
    packages <- packages[
      !vapply(packages, .extract_pkg_name, character(1)) %in% cached
    ]
    if (length(packages)) .strategy("Trying the remaining requests after checking the cache.")
  }

  if (discovery && length(packages)) {
    delegated <- if (!isTRUE(prompt)) {
      .init_worker(packages, args_install, constraints, prefer_binaries, ncpus, split_depth)
    }
    if (!is.null(delegated)) {
      .check_cache_final(requested, args_install$library, report, cached)
      if (!isTRUE(details)) return(invisible(TRUE))
      if (!length(cached) && !length(report$events)) return(invisible(delegated))
      # Cache attempts precede discovery. Keep the verified target rows,
      # including failed sources, blocked clients and discovered dependencies.
      for (event in delegated$attempt_log) {
        event$id <- paste0("discovery:", event$id)
        report$events[[length(report$events) + 1L]] <- event
      }
      result <- .backend_record(.provision_result(report), list(
        requested = backend, selected = delegated$selected_backend, reason = delegated$backend_reason
      ))
      original <- vapply(result$packages, `[[`, "", "package")
      caller <- c("before", "cache", "attempts", "attempt_ids", "backends")
      for (row in delegated$packages) {
        i <- match(row$package, original)
        if (is.na(i)) {
          if (length(row$attempt_ids)) row$attempt_ids <- I(paste0("discovery:", row$attempt_ids))
          i <- length(result$packages) + 1L
        } else {
          row[caller] <- result$packages[[i]][caller]
        }
        result$packages[[i]] <- row
      }
      result$status <- .provision_status(result$packages)
      result$versions <- delegated$versions
      result$provisioner <- delegated$provisioner
      result$renv_pin <- delegated$renv_pin
      result$scan <- delegated$scan
      return(invisible(result))
    }
  } else if (discovery) {
    .strategy("Skipping isolated renv because the cache satisfied all requests.")
  }
  if (discovery) selection <- .backend_select(backend)
  if (length(packages) == 0L) {
    if (isTRUE(prefer_cache)) {
      .check_cache_final(requested, library = args_install$library, report = report,
                         cached = cached)
    }
    if (is.null(report)) {
      .strategy(if (isTRUE(prefer_cache) && length(cached)) "Install finished from cache." else
        "Install skipped because no packages were requested.")
    }
    return(invisible(if (is.null(report)) TRUE else
      .backend_record(.provision_result(report), selection)))
  }

  result <- .with_backend(selection$selected, .with_fast_options(
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    use_pak = is.null(selection) && isTRUE(use_pak),
    .renv_install_robust_impl(
      packages = packages,
      prompt = prompt,
      args_install = args_install,
      report = report,
      selection = selection,
      split_depth = split_depth
    )
  ))
  if (isTRUE(prefer_cache)) {
    .check_cache_final(requested, library = args_install$library, report = report,
                         cached = cached)
  }
  if (is.null(report)) return(invisible(result))
  result <- .recovery_probe_rows(.provision_result(report), report$libraries)
  invisible(.backend_record(result, selection))
}

#' @export
renvvv_install <- renv3_install

# renv maps a standalone "*" to NA, its wildcard for every package.
.rebuild_requested <- function(pkg, rebuild) {
  isTRUE(rebuild) || identical(rebuild, "*") || any(c(NA_character_, pkg) %in% rebuild)
}

.renv_install_robust_impl <- function(packages, prompt, args_install, report = NULL,
                                      selection = NULL, split_depth = 3L,
                                      windows = .Platform$OS.type == "windows") {
  # Extract pure package names from references (e.g. "user/repo@v1" -> "repo")
  pkg_names <- vapply(packages, .extract_pkg_name, character(1))
  pins <- list()
  # Native renv filters roots before building the dependency graph. Filter
  # before logging attempts so individual retries honour the same selection.
  if (identical(getOption("renvvv.provider.type"), "source")) {
    # Git repositories can declare a different package name. Resolve once,
    # before filtering, so retries use both the same name and the same commit.
    git <- which(grepl("/", packages, fixed = TRUE))
    if (length(git) && !.source_can_retrieve()) {
      if (length(args_install$include) || length(args_install$exclude)) {
        stop("Filtered Git installs require renv::retrieve(destdir = ...).", call. = FALSE)
      }
      git <- integer()
    }
    requests <- list()
    for (i in union(git, which(grepl("::|@", packages)))) {
      spec <- packages[[i]]
      if (i %in% git) {
        # renv strips a package= prefix before resolving the remote.
        declared <- NULL
        if (grepl("^[A-Za-z][A-Za-z0-9.]*[[:space:]]*=", spec)) {
          declared <- trimws(sub("=.*", "", spec))
          spec <- trimws(sub("^[^=]+=", "", spec))
        }
        record <- tryCatch(suppressWarnings(renv::record(
          spec, project = args_install$project, lockfile = list(), enrich = FALSE
        )$Packages[[1L]]), error = function(e) NULL)
        if (!.policy_git(record) || (!is.null(declared) && !identical(record$Package, declared))) {
          # Block only clients of this name, without fetching a public namesake.
          if (is.null(declared)) declared <- sub("[.]git$", "", pkg_names[[i]])
          problem <- if (.policy_git(record)) {
            paste0("Git metadata does not match the declared package ", declared, ".")
          } else {
            paste0("Git metadata is unavailable for ", declared, ".")
          }
          # Without a Remote field, renv matches installed dependencies by name alone.
          record <- list(Package = declared, Source = "Local", RemoteType = "renvvv-unresolved",
                         Path = tempfile("unresolved-remote-"))
          attr(record, "renvvv.remote_error") <- problem
        }
        pkg <- record$Package
      } else {
        if (!grepl("^([^:/@=]+::)?[A-Za-z][A-Za-z0-9.]*(@[0-9_.-]+)?$", spec)) next
        pkg <- sub("@.*", "", sub("^[^:]+::", "", spec))
        # record() resolves unversioned strings eagerly, even for omitted
        # roots. Keep the label and defer lookup until a client needs it.
        record <- if (grepl("@", spec, fixed = TRUE)) {
          spec
        } else if (startsWith(spec, "bioc::")) {
          list(Package = pkg, Source = "Bioconductor")
        } else {
          list(Package = pkg, Source = "Repository", Repository = sub("::.*", "", spec))
        }
      }
      if (!is.null(requests[[pkg]]) && !identical(requests[[pkg]], spec)) {
        stop("Conflicting source pins for ", pkg, ". Supply one source per package.", call. = FALSE)
      }
      requests[[pkg]] <- spec
      pins[[pkg]] <- record
      if (i %in% git || !identical(pkg, pkg_names[[i]])) {
        packages[i] <- pkg_names[i] <- pkg
        if (!is.null(report)) {
          report$packages[[i]]$package <- pkg
          report$packages[[i]]["before"] <- list(.provision_installed(pkg, report$library))
          if (is.list(record) && .policy_git(record)) {
            report$packages[[i]]$requested <- .provision_identity(record)
          }
        }
      }
    }
    keep <- !pkg_names %in% args_install$exclude
    if (length(args_install$include)) keep <- keep & pkg_names %in% args_install$include
    .provision_note(report, pkg_names[!keep], "skipped", "Filtered by include or exclude.")
    if (!any(keep)) return(invisible(TRUE))
    packages <- packages[keep]
    pkg_names <- pkg_names[keep]
  }

  # .libPaths() drops missing directories, which can shift the install target.
  .provision_ensure_library(args_install$library)
  # Record installed versions for requested packages before installation
  old_versions <- vapply(
    pkg_names, .pkg_installed_version, character(1), library = args_install$library
  )
  names(old_versions) <- pkg_names

  call_args <- c(list(packages = packages, prompt = prompt), args_install)
  call_args <- call_args[!duplicated(names(call_args))]
  # renv's pak subprocess needs access to pak when run with an explicit library.
  if (identical(selection$selected, "pak") && !"pak" %in% pkg_names) {
    tools <- tempfile("renvvv-tools-")
    on.exit(.recovery_cleanup(tools), add = TRUE)
    call_args$library <- .backend_pak_libraries(call_args$library, TRUE, tools)
  }

  # A later retry can repair a pin for a sibling that was never retried.
  check_pins <- function() {
    if (!length(failed_pins)) return(character())
    library <- .provision_library(args_install$library)
    failures <- .source_pin_failures(library, failed_pins, pin_repos)
    repaired <- names(Filter(function(pins) !any(pins %in% names(failures)), individual_pins))
    .provision_note(report, repaired, "pins_repaired", TRUE)
    blocked <- character()
    if (!length(failures)) return(blocked)
    libraries <- if (is.null(args_install$library)) .libPaths() else c(args_install$library, .Library)
    fields <- .source_dependency_fields(args_install)
    for (pkg in unique(pkg_names)) {
      if (!file.exists(file.path(library, pkg, "DESCRIPTION"))) next
      deps <- if (length(fields)) {
        tryCatch(.recovery_dependents_of(libraries, pkg, include_missing = TRUE, fields = fields),
                 error = function(e) character())
      }
      affected <- intersect(c(pkg, deps, individual_pins[[pkg]]), names(failures))
      if (!length(affected)) next
      reason <- paste(failures[affected], collapse = "\n")
      blocked <- c(blocked, pkg)
      .provision_note(report, pkg, "pin_error", reason)
      if (is.null(report)) {
        cli::cli_alert_danger("Unresolved source requirements for {.pkg {pkg}} ({.pkg {affected}}).")
      }
    }
    blocked
  }

  batch_error <- tryCatch({
    .provision_attempt(report, packages, args_install$library, "renv", "install",
                       .install_request(call_args, pins))
    NULL
  }, error = identity)

  if (is.null(batch_error)) {
    if (is.null(report)) .strategy("The install batch returned without error.")
    return(invisible(TRUE))
  }

  failed_pins <- attr(batch_error, "renvvv.failed_pins")
  pin_repos <- attr(batch_error, "renvvv.pin_repos")
  individual_pins <- list()
  .strategy("Batch install failed. Checking for missing or unchanged packages before retrying.")
  message("Error: ", .condition_message(batch_error))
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
    unresolved <- length(check_pins())
    if (is.null(report)) {
      if (unresolved) .strategy(unresolved, " installed with unresolved source requirements.")
      else .strategy("The batch check found no missing or unchanged packages.")
    }
    return(invisible(TRUE))
  }

  if (identical(selection$selected, "pak") && length(pkgs_to_retry) > 1L) {
    .strategy("Splitting the remaining requests into smaller pak batches to isolate failures.")
    outstanding <- function(batch) {
      batch[vapply(batch, function(ref) {
        nm <- .extract_pkg_name(ref)
        new <- .pkg_installed_version(nm, args_install$library)
        is.na(new) || identical(new, old_versions[[nm]])
      }, logical(1))]
    }
    .recovery_bisect(pkgs_to_retry, split_depth, function(batch) {
      call_args$packages <- batch
      tryCatch(
        .provision_attempt(report, batch, args_install$library, "pak", "install",
                           strategy = "bisection", .install_request(call_args, pins)),
        error = function(e) {
          if (.recovery_fatal(e)) stop(e)
          cli::cli_alert_warning("Batch installation failed for {.pkg {batch}}.")
        }
      )
    }, outstanding)
    keep <- pkgs_to_retry %in% outstanding(pkgs_to_retry)
    pkgs_to_retry <- pkgs_to_retry[keep]
    names_to_retry <- names_to_retry[keep]
    if (length(pkgs_to_retry) == 0L) {
      if (is.null(report)) .strategy("No missing or unchanged packages after pak retries.")
      return(invisible(TRUE))
    }
  }

  cli::cli_alert_warning(
    "The following package(s) failed or did not update: {.pkg {names_to_retry}}"
  )
  .strategy("Retrying each remaining package individually",
            if (!is.null(selection)) " with native renv", ".")

  failed_final <- character(0)
  rebuild_errors <- character()
  unresolved <- character()

  # When source resolution failed, the individual call is the first install.
  retry_worker <- windows && isTRUE(attr(batch_error, "renvvv.resolution_failed")) &&
    !isTRUE(attr(batch_error, "renvvv.install_attempted")) &&
    !.recovery_fatal(batch_error) && identical(selection$selected, "native") &&
    length(args_install$library) == 1L && isFALSE(prompt) &&
    is.null(args_install$transactional) && !isTRUE(args_install$lock) &&
    (is.null(args_install$rebuild) || isFALSE(args_install$rebuild))
  for (i in seq_along(pkgs_to_retry)) {
    rem <- pkgs_to_retry[i]
    nm <- names_to_retry[i]

    cli::cli_alert_info("Installing {.pkg {nm}} ({rem})...")

    single_call_args <- c(list(packages = rem, prompt = prompt), args_install)
    single_call_args <- single_call_args[!duplicated(names(single_call_args))]

    install_one <- function() .with_backend(
      if (!is.null(selection)) "native",
      .provision_attempt(report, rem, args_install$library, "renv", "install",
                         strategy = if (!is.null(selection)) "native_fallback" else "individual",
                         .install_request(single_call_args, pins))
    )
    tryCatch(
      {
        tryCatch(install_one(), error = function(e) {
          if (!retry_worker || !grepl("^[A-Za-z][A-Za-z0-9.]*$", rem) || nm %in% names(pins) ||
              sum(names_to_retry == nm) != 1L || !is.na(old_versions[[nm]]) ||
              isTRUE(attr(e, "renvvv.resolution_failed")) ||
              !identical(conditionMessage(e), paste0("package installation failed\n- ", nm)) ||
              !isTRUE(.recovery_absent(file.path(args_install$library, nm)))) stop(e)
          .strategy("Retrying the failed native installation of ", nm, " once.")
          install_one()
        })

        # Validate successful installation natively without loading namespaces
        if (is.na(.pkg_installed_version(nm, args_install$library))) {
          failed_final <- c(failed_final, nm)
          cli::cli_alert_danger("Failed to install {.pkg {nm}}.")
        } else {
          cli::cli_alert_success("Successfully installed {.pkg {nm}}.")
        }
      },
      error = function(e) {
        failed <- attr(e, "renvvv.failed_pins")
        if (length(failed)) {
          failed_pins[names(failed)] <<- failed
          pin_repos <<- attr(e, "renvvv.pin_repos")
          individual_pins[[nm]] <<- names(failed)
        }
        # Trust but verify on JSON errors
        if (is.na(.pkg_installed_version(nm, args_install$library))) {
          cli::cli_alert_danger("Error installing {.pkg {nm}}.")
          message("Error: ", .condition_message(e))
          failed_final <<- c(failed_final, nm)
        } else if (.rebuild_requested(nm, args_install$rebuild) &&
                   (!length(failed) || !is.null(e$parent))) {
          rebuild_errors <<- c(rebuild_errors, nm)
          .provision_note(report, nm, "rebuild_error", .condition_message(e))
          cli::cli_alert_danger("Failed to rebuild {.pkg {nm}}.")
          message("Error: ", .condition_message(e))
        } else if (length(failed)) {
          if (!is.null(e$parent)) message("Error: ", .condition_message(e$parent))
        } else if (isTRUE(attr(e, "renvvv.resolution_failed"))) {
          unresolved <<- c(unresolved, nm)
          cli::cli_alert_danger("Could not resolve source requirements for {.pkg {nm}}.")
          message("Error: ", .condition_message(e))
        } else {
          cli::cli_alert_warning("renv reported an error, but {.pkg {nm}} is installed.")
        }
      }
    )
  }

  unresolved <- length(union(unresolved, check_pins()))
  if (length(failed_final) > 0L) {
    cli::cli_alert_danger("The following package(s) ultimately failed to install: {.pkg {failed_final}}")
  }
  if (is.null(report)) .strategy("Install finished after individual retries. ",
                                 length(failed_final), " still missing.",
                                 if (length(rebuild_errors)) paste0(" ", length(rebuild_errors), " failed to rebuild."),
                                 if (unresolved) paste0(" ", unresolved, " installed with unresolved source requirements."))

  invisible(TRUE)
}
