.renv_restore_or_update_impl <- function(package_list,
                                         github,
                                         non_github,
                                         restore,
                                         biocmanager_install,
                                         skip = character(0),
                                         skip_if_dep_unavailable = TRUE,
                                         lockfile_list_pkg = NULL,
                                         prompt = FALSE,
                                         transactional = FALSE,
                                         args_restore = list(),
                                         args_install = list(),
                                         args_update = list(),
                                         prefer_cache = FALSE,
                                         report = NULL,
                                         exact = FALSE,
                                         cache_allowed = NULL) {
  lockfile_deps <- .renv_lockfile_deps_get(lockfile_list_pkg)

  cached_regular <- .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["regular"]],
    act = non_github,
    restore = restore,
    source = "CRAN",
    biocmanager_install = biocmanager_install,
    skip = skip,
    skip_if_dep_unavailable = skip_if_dep_unavailable,
    lockfile_deps = lockfile_deps,
    lockfile_packages = lockfile_list_pkg,
    prompt = prompt,
    transactional = transactional,
    args_restore = args_restore,
    args_install = args_install,
    args_update = args_update,
    prefer_cache = prefer_cache,
    cache_allowed = cache_allowed,
    report = report,
    exact = exact
  )

  cached_bioc <- .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["bioc"]],
    act = non_github,
    restore = restore,
    source = "Bioconductor",
    biocmanager_install = biocmanager_install,
    skip = skip,
    skip_if_dep_unavailable = skip_if_dep_unavailable,
    lockfile_deps = lockfile_deps,
    lockfile_packages = lockfile_list_pkg,
    prompt = prompt,
    transactional = transactional,
    args_restore = args_restore,
    args_install = args_install,
    args_update = args_update,
    prefer_cache = prefer_cache,
    cache_allowed = cache_allowed,
    report = report,
    exact = exact
  )

  cached_github <- .renv_restore_or_update_actual_wrapper(
    pkg = package_list[["gh"]],
    act = github,
    restore = restore,
    source = "GitHub",
    biocmanager_install = biocmanager_install,
    skip = skip,
    skip_if_dep_unavailable = skip_if_dep_unavailable,
    lockfile_deps = lockfile_deps,
    lockfile_packages = lockfile_list_pkg,
    prompt = prompt,
    transactional = transactional,
    args_restore = args_restore,
    args_install = args_install,
    args_update = args_update,
    prefer_cache = prefer_cache,
    cache_allowed = cache_allowed,
    report = report,
    exact = exact
  )
  if (isTRUE(prefer_cache)) {
    packages <- c(
      if (non_github) package_list[["regular"]],
      if (non_github) package_list[["bioc"]],
      if (github) package_list[["gh"]]
    )
    names <- vapply(packages, .extract_pkg_name, character(1))
    library <- if (restore) args_restore$library else args_update$library
    if (is.null(library) && !restore) library <- args_install$library
    .cache_substitution_summary(
      c(cached_regular, cached_bioc, cached_github),
      lockfile_packages = lockfile_list_pkg,
      library = library
    )
    .check_cache_final(setdiff(names, skip), library = library, report = report,
                       cached = c(cached_regular, cached_bioc, cached_github))
  }
  invisible(TRUE)
}

.renv_restore_or_update_actual_wrapper <- function(pkg,
                                                   act,
                                                   restore,
                                                   source,
                                                   biocmanager_install,
                                                   skip = character(0),
                                                   skip_if_dep_unavailable = TRUE,
                                                   lockfile_deps = list(),
                                                   lockfile_packages = NULL,
                                                   prompt = FALSE,
                                                   transactional = FALSE,
                                                   args_restore = list(),
                                                   args_install = list(),
                                                   args_update = list(),
                                                   prefer_cache = FALSE,
                                                   report = NULL,
                                                   exact = FALSE,
                                                   cache_allowed = NULL) {
  pkg_names <- vapply(pkg, .extract_pkg_name, character(1))
  
  idx_keep <- !pkg_names %in% skip
  pkg_to_process <- pkg[idx_keep]
  pkg_skipped <- pkg[!idx_keep]
  .provision_note(report, pkg_names[!idx_keep], "skipped", "Listed in skip.")
  if (!act) {
    .provision_note(report, pkg_names[idx_keep], "skipped", "Source disabled.")
  }

  if (length(pkg_skipped) > 0L) {
    skipped_names <- pkg_names[!idx_keep]
    action <- if (restore) "restoring" else "updating"
    cli::cli_alert_info(
      "Skipping {action} {source} packages: {.pkg {skipped_names}}"
    )
  }

  cached <- character(0)
  if (length(pkg_to_process) == 0L) {
    cli::cli_alert_info("No {source} packages to process.")
    return(invisible(if (isTRUE(prefer_cache)) cached else FALSE))
  }

  result <- if (act) {
    if (isTRUE(prefer_cache)) {
      library <- if (restore) args_restore$library else args_update$library
      if (restore && is.null(library) && !is.null(args_restore$project)) {
        library <- renv::paths$library(project = args_restore$project)
      }
      if (is.null(library) && !restore) library <- args_install$library
      candidates <- pkg_to_process
      if (restore) {
        # Locked versions already in the cache are linked by the ordinary restore.
        names_to_process <- vapply(pkg_to_process, .extract_pkg_name, character(1))
        records <- lockfile_packages[intersect(names_to_process, names(lockfile_packages))]
        hits <- .cache_locked_hits(records)
        # A name and version alone cannot identify a Git pin. Let renv
        # restore those records, even when a cache candidate imports one.
        pins <- union(names(Filter(.policy_git, lockfile_packages)),
                      c(skip, "renv"))
        candidates <- pkg_to_process[!names_to_process %in% c(hits, pins)]
        attr(candidates, "init_constraints") <- list(
          project = args_restore$project, retained = pins, allowed = cache_allowed
        )
      }
      cached <- if (length(candidates)) .renv_install_cached(
        candidates, library = library, prompt = prompt, report = report
      ) else character()
      pkg_to_process <- pkg_to_process[
        !vapply(pkg_to_process, .extract_pkg_name, character(1)) %in% cached
      ]
      if (length(pkg_to_process) == 0L) return(invisible(cached))
    }

    action <- if (restore) "Restoring" else "Installing latest"
    cli::cli_alert_info("{action} {source} packages.")
    .renv_restore_update_actual(
      pkg_to_process,
      restore,
      biocmanager_install,
      is_bioc = (source == "Bioconductor"),
      skip_if_dep_unavailable = skip_if_dep_unavailable,
      lockfile_deps = lockfile_deps,
      lockfile_packages = lockfile_packages,
      prompt = prompt,
      transactional = transactional,
      args_restore = args_restore,
      args_install = args_install,
      args_update = args_update,
      report = report,
      exact = exact
    )
  } else {
    action <- if (restore) "restoring" else "installing"
    cli::cli_alert_info("Skipping {action} {source} packages.")
  }
  invisible(if (isTRUE(prefer_cache)) cached else result)
}

.renv_restore_update_actual <- function(pkg, restore, biocmanager_install,
                                        is_bioc,
                                        skip_if_dep_unavailable = TRUE,
                                        lockfile_deps = list(),
                                        lockfile_packages = NULL,
                                        prompt = FALSE,
                                        transactional = FALSE,
                                        args_restore = list(),
                                        args_install = list(),
                                        args_update = list(),
                                        report = NULL,
                                        exact = FALSE) {
  if (length(pkg) == 0L) {
    return(invisible(FALSE))
  }

  .ensure_cli()

  pkg_type <- if (is_bioc) {
    "Bioconductor"
  } else if (all(grepl("/", pkg))) {
    "GitHub"
  } else {
    "CRAN"
  }

  pkg_names <- vapply(pkg, .extract_pkg_name, character(1))
  library <- if (restore) args_restore$library else args_update$library
  if (is.null(library) && !restore) library <- args_install$library

  valid_idx <- nzchar(pkg_names) & !is.na(pkg_names)
  if (!all(valid_idx)) {
    invalid_pkgs_clean <- gsub("[{}]", "", pkg[!valid_idx])
    cli::cli_alert_warning("Skipping malformed package entries: {.pkg {invalid_pkgs_clean}}")
    pkg <- pkg[valid_idx]
    pkg_names <- pkg_names[valid_idx]
    if (length(pkg) == 0L) return(invisible(FALSE))
  }

  if (restore) {
    cli::cli_alert_info(
      "Attempting to restore {pkg_type} packages: {.pkg {pkg_names}}"
    )
    
    # Safe combination of defaults + user arguments
    call_args <- .renv_restore_args(
      packages = pkg_names,
      prompt = prompt,
      transactional = transactional,
      args_restore = args_restore
    )

    # Read lockfile only if not already provided
    lock_packages <- lockfile_packages
    if (is.null(lock_packages)) {
      lock_packages <- .renv_optional_records()
    }

    tryCatch(
      .provision_attempt(report, pkg_names, library, "renv", "restore",
                         do.call(renv::restore, call_args)),
      error = function(e) {
        missing <- .get_missing_pkgs(
          pkg_names, lockfile_packages = lock_packages, library = library
        )
        if (length(missing) > 0L) {
          cli::cli_alert_danger("Failed to restore {pkg_type} packages: {.pkg {missing}}.")
          message("Error: ", .condition_message(e))
        } else {
          cli::cli_alert_warning("renv reported an error, but packages were successfully restored.")
        }
      }
    )
    cli::cli_alert_info("Checking for packages that failed to restore.")
    
    restore_incomplete <- .renv_restore_remaining(
      pkg,
      skip_if_dep_unavailable = skip_if_dep_unavailable,
      lockfile_deps = lockfile_deps,
      lockfile_packages = lock_packages,
      prompt = prompt,
      transactional = transactional,
      args_restore = args_restore,
      report = report
    )
    if (!isTRUE(restore_incomplete)) {
      return(invisible(TRUE))
    }
    if (isTRUE(exact)) {
      # An exact restore never installs an unpinned version into the target
      # library; what renv could not restore stays missing and is reported.
      still_missing <- .get_missing_pkgs(pkg, lockfile_packages = lock_packages,
                                         library = args_restore$library)
      cli::cli_alert_danger(
        "Not installing unpinned versions in an exact restore; not restored: {.pkg {still_missing}}"
      )
      return(invisible(TRUE))
    }
  } else {
    if (pkg_type == "CRAN") {
      pkg_to_install <- .filter_outdated_cran_pkgs(
        pkg, library = library, report = report,
        args = c(args_update, args_install)
      )
      n_skipped <- length(pkg) - length(pkg_to_install)
      if (n_skipped > 0L) {
        cli::cli_alert_info(
          "Skipping {n_skipped} already up-to-date CRAN package(s)."
        )
      }
      if (length(pkg_to_install) == 0L) {
        cli::cli_alert_success("All CRAN packages are already up to date.")
        return(invisible(TRUE))
      }
      pkg <- pkg_to_install
      pkg_names <- vapply(pkg, .extract_pkg_name, character(1))
    }
    cli::cli_alert_info(
      "Installing latest {pkg_type} packages: {.pkg {pkg_names}}"
    )
    .renv_install(pkg, biocmanager_install, is_bioc, prompt, args_install,
                  args_update, report = report)
  }

  cli::cli_alert_info("Checking for packages that are still not installed.")
  .renv_install_remaining(
    pkg,
    biocmanager_install,
    is_bioc,
    skip_if_dep_unavailable = skip_if_dep_unavailable,
    lockfile_deps = lockfile_deps,
    prompt = prompt,
    args_install = args_install,
    args_update = args_update,
    report = report
  )
  invisible(TRUE)
}

.renv_restore_remaining <- function(pkg,
                                    skip_if_dep_unavailable = TRUE,
                                    lockfile_deps = list(),
                                    lockfile_packages = NULL,
                                    prompt = FALSE,
                                    transactional = FALSE,
                                    args_restore = list(),
                                    report = NULL) {
  .ensure_cli()

  lock_packages <- lockfile_packages
  if (is.null(lock_packages)) {
    lock_packages <- .renv_optional_records()
  }

  pkg_names <- vapply(pkg, .extract_pkg_name, character(1))
  library <- args_restore$library
  missing_pkgs <- .get_missing_pkgs(
    pkg, lockfile_packages = lock_packages, library = library
  )

  idx_missing <- pkg %in% missing_pkgs
  pkg_remaining <- pkg[idx_missing]
  pkg_names_remaining <- pkg_names[idx_missing]

  if (length(pkg_remaining) == 0L) {
    cli::cli_alert_success("All packages restored successfully.")
    return(invisible(FALSE))
  }

  dep_levels <- .group_by_dep_levels(pkg_names_remaining, lockfile_deps)
  dep_order <- unlist(dep_levels, use.names = FALSE)
  pkg_remaining <- pkg_remaining[dep_order]
  pkg_names_remaining <- pkg_names_remaining[dep_order]

  cli::cli_alert_warning(
    "Packages that failed to restore: {.pkg {pkg_names_remaining}}"
  )
  cli::cli_alert_info("Attempting to restore packages individually.")

  failed_pkgs <- character(0)
  installed_now <- pkg_names[
    !is.na(vapply(pkg_names, .pkg_installed_version, character(1),
                  library = library))
  ]

  n_total <- length(pkg_remaining)
  pos <- 1L
  for (lvl in dep_levels) {
    lvl_len <- length(lvl)
    lvl_idx <- seq.int(pos, pos + lvl_len - 1L)
    pos <- pos + lvl_len

    lvl_pkgs <- pkg_remaining[lvl_idx]
    lvl_pnames <- pkg_names_remaining[lvl_idx]

    # Try batching this dependency level if it is a smaller subset than total
    if (lvl_len > 1L && lvl_len < n_total) {
      unblocked <- vapply(lvl_pnames, function(pn) {
        is.character(pn) && !is.na(pn) && nzchar(pn) &&
          !.is_blocked_by_failed_deps(
            pkg_name = pn,
            failed_pkgs = failed_pkgs,
            installed_now = installed_now,
            skip_if_dep_unavailable = skip_if_dep_unavailable,
            lockfile_deps = lockfile_deps
          )
      }, logical(1))
      batch_pnames <- lvl_pnames[unblocked]
      if (length(batch_pnames) > 1L) {
        batch_args <- .renv_restore_args(
          packages = batch_pnames,
          prompt = prompt,
          transactional = transactional,
          args_restore = args_restore
        )
        tryCatch(
          .provision_attempt(report, batch_pnames, library, "renv", "restore",
                             do.call(renv::restore, batch_args)),
          error = function(e) NULL
        )
        restored_batch <- batch_pnames[
          vapply(batch_pnames, function(pn) {
            length(.get_missing_pkgs(
              pn, lockfile_packages = lock_packages, library = library
            )) == 0L
          }, logical(1))
        ]
        installed_now <- unique(c(installed_now, restored_batch))
      }
    }

    for (j in seq_along(lvl_pkgs)) {
      x <- lvl_pkgs[j]
      pname <- lvl_pnames[j]

      if (!is.character(pname) || is.na(pname) || pname == "") {
        failed_pkgs <- c(failed_pkgs, pname)
        next
      }

      if (length(.get_missing_pkgs(
        pname, lockfile_packages = lock_packages, library = library
      )) > 0L) {
        if (.is_blocked_by_failed_deps(
          pkg_name = pname,
          failed_pkgs = failed_pkgs,
          installed_now = installed_now,
          skip_if_dep_unavailable = skip_if_dep_unavailable,
          lockfile_deps = lockfile_deps,
          report = report
        )) {
          failed_pkgs <- c(failed_pkgs, pname)
          next
        }

        call_args <- .renv_restore_args(
          packages = pname,
          prompt = prompt,
          transactional = transactional,
          args_restore = args_restore
        )

        tryCatch(
          .provision_attempt(report, pname, library, "renv", "restore",
                             do.call(renv::restore, call_args)),
          error = function(e) {
            missing_loop <- .get_missing_pkgs(
              pname,
              lockfile_packages = lock_packages,
              library = library
            )
            if (length(missing_loop) > 0L) {
              safe_x <- gsub("[{}]", "", x)
              cli::cli_alert_danger(
                "Failed to restore package: {.pkg {safe_x}}."
              )
              message("Error: ", .condition_message(e))
            }
          }
        )
        if (length(.get_missing_pkgs(
          pname, lockfile_packages = lock_packages, library = library
        )) > 0L) {
          failed_pkgs <- c(failed_pkgs, pname)
        } else {
          installed_now <- c(installed_now, pname)
        }
      }
    }
  }
  invisible(length(failed_pkgs) > 0L)
}

.renv_restore_args <- function(packages,
                               prompt,
                               transactional,
                               args_restore,
                               restore_fn = renv::restore) {
  call_args <- c(
    list(
      packages = packages,
      prompt = prompt,
      transactional = transactional
    ),
    args_restore
  )
  call_args <- call_args[!duplicated(names(call_args))]
  # Only the old isolated worker needs this read-only inventory. Keep the
  # project library first and leave verification scoped to args_restore.
  inventory <- getOption("renvvv.provision.base_inventory")
  if (length(call_args$library) && length(inventory)) {
    call_args$library <- unique(c(call_args$library, inventory))
  }
  if (!("transactional" %in% names(formals(restore_fn)))) {
    call_args$transactional <- NULL
  }
  call_args
}

.check_cache_options <- function(transactional = FALSE, args_restore = list(),
                                 args_install = list(), args_update = list()) {
  conflict <- vapply(list(args_restore, args_install, args_update), function(x) {
    supplied <- !vapply(x, is.null, logical(1))
    length(x) > 0L && (is.null(names(x)) ||
      any(!names(x)[supplied] %in% "library"))
  }, logical(1))
  if (isTRUE(transactional) || any(conflict)) {
    stop(paste(
      "prefer_cache cannot be combined with transactional operations",
      "or extra arguments other than library."
    ))
  }
  libraries <- Filter(Negate(is.null), list(
    args_restore$library, args_install$library, args_update$library
  ))
  if (length(unique(unlist(libraries))) > 1L) {
    stop("prefer_cache requires the same target library for all operations.")
  }
}

.cache_valid <- function(packages, libraries, on_error = NULL) {
  if (length(packages) == 0L) return(logical())
  installed <- utils::installed.packages(
    lib.loc = unique(libraries), noCache = TRUE
  )
  deps <- tools::package_dependencies(packages, db = installed, recursive = TRUE)
  validate <- function(pkg) {
    required <- unique(c(pkg, deps[[pkg]]))
    if (!all(required %in% rownames(installed))) return(FALSE)
    for (dep in required) {
      desc <- file.path(installed[dep, "LibPath"], dep, "DESCRIPTION")
      requirements <- renv::dependencies(
        desc, quiet = TRUE, progress = FALSE, errors = "fatal"
      )
      requirements <- requirements[
        requirements$Type %in% c("Depends", "Imports", "LinkingTo") &
          nzchar(requirements$Require),
      ]
      for (i in seq_len(nrow(requirements))) {
        cmp <- utils::compareVersion(
          installed[requirements$Package[i], "Version"],
          requirements$Version[i]
        )
        satisfied <- switch(
          requirements$Require[i],
          ">=" = cmp >= 0L, ">" = cmp > 0L,
          "<=" = cmp <= 0L, "<" = cmp < 0L,
          "==" = cmp == 0L, "!=" = cmp != 0L,
          FALSE
        )
        if (!satisfied) return(FALSE)
      }
    }
    TRUE
  }
  if (is.null(on_error)) return(vapply(packages, validate, logical(1)))
  vapply(packages, function(pkg) {
    tryCatch({
      if (!pkg %in% rownames(installed)) {
        stop("Installed package metadata is unavailable.")
      }
      validate(pkg)
    }, error = function(e) on_error(pkg, e))
  }, logical(1))
}

.cache_source_label <- function(record) {
  remote_type <- record$RemoteType
  username <- record$RemoteUsername
  repo <- record$RemoteRepo
  if (is.null(remote_type) && identical(tolower(record$Source), "github")) {
    remote_type <- "github"
  }
  if (!is.null(remote_type) && !is.null(username) && !is.null(repo)) {
    return(paste(tolower(remote_type), paste(username, repo, sep = "/")))
  }
  if (!is.null(record$Repository)) return(as.character(record$Repository))
  if (!is.null(record$Source)) return(as.character(record$Source))
  NULL
}

.cache_substitution_summary <- function(packages, lockfile_packages,
                                        library = NULL) {
  packages <- intersect(unique(packages), names(lockfile_packages))
  if (!length(packages)) return(invisible(NULL))
  if (is.null(library)) library <- .libPaths()[1L]
  substitutions <- character(0)
  for (package in packages) {
    requested <- lockfile_packages[[package]]
    installed <- tryCatch(
      as.list(read.dcf(file.path(library, package, "DESCRIPTION"))[1L, ]),
      error = function(e) NULL
    )
    if (is.null(installed)) next

    requested_version <- requested$Version
    installed_version <- installed$Version
    requested_source <- .cache_source_label(requested)
    installed_source <- .cache_source_label(installed)

    changes <- character(0)
    if (!is.null(requested_version) && !is.null(installed_version) &&
        !identical(as.character(requested_version), installed_version)) {
      changes <- c(
        changes,
        paste0("version ", requested_version, " -> ", installed_version)
      )
    }
    if (!is.null(requested_source) && !is.null(installed_source) &&
        !identical(tolower(requested_source), tolower(installed_source))) {
      changes <- c(
        changes,
        paste0("source ", requested_source, " -> ", installed_source)
      )
    }
    if (length(changes)) {
      substitutions <- c(
        substitutions,
        paste0(package, ": ", paste(changes, collapse = "; "))
      )
    }
  }

  if (length(substitutions)) {
    cli::cli_alert_warning(
      paste0("Cached substitutions (requested -> installed); ",
             "{.file renv.lock} was not changed:")
    )
    for (substitution in substitutions) {
      cli::cli_alert_info("{substitution}")
    }
  }
  invisible(substitutions)
}

.check_cache_final <- function(packages, library = NULL, report = NULL,
                               cached = character()) {
  if (!is.null(report)) return(invisible(NULL))
  packages <- unique(packages)
  explicit <- !is.null(library)
  # Dependencies must be satisfied in the target library itself.
  libraries <- if (explicit) c(library, .Library) else .libPaths()
  if (!explicit) library <- .libPaths()[1L]
  valid <- .cache_valid(packages, libraries)
  if (explicit) {
    valid <- valid & !is.na(vapply(
      packages, .pkg_installed_version, character(1), library = library
    ))
  }
  probe <- intersect(intersect(cached, packages), names(valid)[valid])
  if (length(probe)) valid[probe] <- .cache_usable(probe, libraries)[probe]
  if (any(!valid)) {
    stop("Incompatible or missing packages after cache preference: ",
         paste(names(valid)[!valid], collapse = ", "))
  }
  invisible(TRUE)
}

# Compatible hard dependencies (present, satisfying version constraints) in
# `libraries`, and a namespace that loads from them in a fresh R process.
.cache_usable <- function(packages, libraries) {
  packages <- unique(packages)
  if (!length(packages)) return(logical())
  usable <- .cache_valid(packages, libraries, on_error = function(pkg, e) FALSE)
  if (!any(usable)) return(usable)
  dir <- tempfile("renvvv-probe-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  script <- .recovery_probe_script(dir)
  path <- paste(unique(libraries), collapse = .Platform$path.sep)
  usable[usable] <- vapply(names(usable)[usable], function(pkg) {
    tryCatch(.recovery_loadable(pkg, path, script), error = function(e) FALSE)
  }, logical(1))
  usable
}

.renv_install_cached <- function(packages, library = NULL, prompt = FALSE,
                                 report = NULL) {
  if (length(packages) == 0L) return(character())

  pkg_names <- unique(vapply(packages, .extract_pkg_name, character(1)))
  pkg_names <- pkg_names[!is.na(pkg_names) & nzchar(pkg_names)]
  if (isTRUE(prompt) && interactive()) {
    cli::cli_alert_info("Prefer cached versions of {.pkg {pkg_names}}.")
    if (!isTRUE(utils::askYesNo("Install from the cache?"))) {
      stop("Cache installation cancelled.")
    }
  }
  .provision_check_library_globs(c(library, .provision_library(library)))
  constraints <- attr(packages, "init_constraints")
  cached <- .renv_install_cached_attempt(pkg_names, library, report, constraints)
  if (is.null(cached)) {
    cached <- if (length(pkg_names) < 2L) character() else {
      unique(c(character(), unlist(lapply(pkg_names, function(pkg) {
        .renv_install_cached_attempt(pkg, library, report, constraints)
      }), use.names = FALSE)))
    }
  }
  .provision_cached(report, cached, .provision_library(library))
  cached
}

.renv_cache_rename <- function(from, to) file.rename(from, to)


.renv_install_cached_attempt <- function(pkg_names, library = NULL, report = NULL,
                                         constraints = NULL) {
  if (is.null(library)) library <- .libPaths()[1L]
  old_libpaths <- .libPaths()
  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  stage <- tempfile(".renvvv-stage-", tmpdir = library)
  if (!dir.create(stage)) stop("Unable to create cache staging library.")
  preserve_stage <- FALSE
  on.exit({
    .libPaths(old_libpaths)
    if (!preserve_stage) unlink(stage, recursive = TRUE)
  }, add = TRUE)

  # The newest cached version of each package and of its cached hard
  # dependencies, requested explicitly so renv installs them from the cache
  # without querying repositories (works with any renv version).
  versions <- .cache_closure(pkg_names, constraints)
  if (!length(versions)) return(character())
  linked <- tryCatch(
    .provision_attempt(report, pkg_names, library, "renv-cache", "cache", {
      # Link rather than copy, as for a project library.
      opts <- list(renv.cache.linkable = TRUE)
      args <- list(paste0(names(versions), "@", versions), library = stage,
                   project = constraints$project, prompt = FALSE)
      if (!is.null(constraints$allowed)) {
        # The selected closure already contains every permitted dependency.
        args$dependencies <- FALSE
        opts$renv.config.install.remotes <- FALSE
      }
      old_options <- options(opts)
      tryCatch(
        do.call(renv::install, args),
        finally = options(old_options)
      )
      stats::setNames(as.list(versions), names(versions))
    }),
    error = function(e) {
      cli::cli_alert_warning("Cache installation failed: {(.condition_message(e))}")
      NULL
    }
  )
  if (is.null(linked)) return(NULL)
  # An implicit install in the stage must not satisfy validation for a subset.
  if (!is.null(constraints$allowed) && length(setdiff(list.files(stage), names(linked)))) {
    return(NULL)
  }

  installed <- vapply(pkg_names, function(pkg) {
    length(find.package(pkg, lib.loc = stage, quiet = TRUE)) > 0L
  }, logical(1))
  cached <- pkg_names[installed]
  if (length(cached) == 0L) return(character())

  valid <- tryCatch(
    all(.cache_valid(cached, c(stage, library, old_libpaths))),
    error = function(e) FALSE
  )
  if (!valid) {
    cli::cli_alert_warning("Some cache dependencies are unavailable.")
    return(NULL)
  }

  changes <- intersect(names(linked), list.files(stage))
  for (pkg in changes) {
    target <- file.path(library, pkg)
    if (!.recovery_absent(target) && !.recovery_package_destination(target, pkg, repair = TRUE)) {
      stop("Refusing to replace an unrecognized library entry: ", target, call. = FALSE)
    }
  }
  existing <- rownames(utils::installed.packages(
    lib.loc = library, noCache = TRUE
  ))
  valid <- tryCatch({
    before <- .cache_valid(existing, c(library, old_libpaths))
    after <- .cache_valid(existing[before], c(stage, library, old_libpaths))
    all(after)
  }, error = function(e) FALSE)
  if (!valid) {
    cli::cli_alert_warning("Cached packages would break the target library.")
    return(NULL)
  }
  backup <- file.path(stage, ".backup")
  dir.create(backup)
  moved <- character()
  replaced <- character()
  committed <- FALSE
  on.exit({
    if (!committed) {
      preserve_stage <- TRUE
      failed <- character()
      for (pkg in rev(moved)) {
        target <- file.path(library, pkg)
        removed <- tryCatch(
          unlink(target, recursive = TRUE), error = function(e) 1L
        )
        if (removed != 0L) {
          failed <- c(failed, target)
        }
      }
      for (pkg in rev(replaced)) {
        restored <- tryCatch(
          .renv_cache_rename(file.path(backup, pkg), file.path(library, pkg)),
          error = function(e) FALSE
        )
        if (!isTRUE(restored)) {
          failed <- c(failed, file.path(backup, pkg))
        }
      }
      if (length(failed)) {
        stop("Cache rollback failed; recovery paths: ",
             paste(failed, collapse = ", "), ". Staging directory: ", stage)
      }
      preserve_stage <- FALSE
    }
  }, add = TRUE, after = FALSE)
  for (pkg in changes) {
    target <- file.path(library, pkg)
    if (file.exists(target) || dir.exists(target)) {
      if (!.renv_cache_rename(target, file.path(backup, pkg))) {
        stop("Unable to back up installed package: ", pkg)
      }
      replaced <- c(replaced, pkg)
    }
    if (!.renv_cache_rename(file.path(stage, pkg), target)) {
      stop("Unable to install staged cache package: ", pkg)
    }
    moved <- c(moved, pkg)
  }
  committed <- TRUE
  cached
}

.renv_install <- function(pkg, biocmanager_install, is_bioc, prompt = FALSE,
                          args_install = list(), args_update = list(),
                          report = NULL) {
  if (!length(pkg)) return(invisible(NULL))
  .ensure_cli()
  library <- args_update$library
  if (is.null(library)) library <- args_install$library
  .provision_ensure_library(library)

  if (is_bioc) {
    if (biocmanager_install) {
      if (!requireNamespace("BiocManager", quietly = TRUE)) {
        cli::cli_alert_warning(
          "BiocManager not installed. Installing Bioconductor packages using renv instead."
        )
        cli::cli_alert_info(
          "Installing Bioconductor packages using renv: {.pkg {pkg}}"
        )
        
        call_args <- c(list(packages = paste0("bioc::", pkg), prompt = prompt), args_update, args_install)
        call_args <- call_args[!duplicated(names(call_args))]

        tryCatch(
          .provision_attempt(report, pkg, library, "renv", "install",
                             do.call(renv::install, call_args)),
          error = function(e) {
            missing <- .get_missing_pkgs(pkg, library = library)
            if (length(missing) > 0L) {
              cli::cli_alert_danger("Failed to install Bioconductor packages using BiocManager fallback: {.pkg {missing}}.")
              message("Error: ", .condition_message(e))
            }
          }
        )
      } else {
        cli::cli_alert_info(
          "Installing Bioconductor packages using BiocManager: {.pkg {pkg}}"
        )
        call_args <- list(pkgs = pkg, update = TRUE, ask = prompt)
        if (!is.null(library)) call_args$lib <- library
        tryCatch(
          .provision_attempt(report, pkg, library, "BiocManager", "install",
                             do.call(BiocManager::install, call_args)),
          error = function(e) {
            missing <- .get_missing_pkgs(pkg, library = library)
            if (length(missing) > 0L) {
              cli::cli_alert_danger("Failed to install Bioconductor packages using BiocManager: {.pkg {missing}}.")
              message("Error: ", .condition_message(e))
            }
          }
        )
      }
    } else {
      cli::cli_alert_info(
        "Installing Bioconductor packages using renv: {.pkg {pkg}}"
      )
      
      call_args <- c(list(packages = paste0("bioc::", pkg), prompt = prompt), args_update, args_install)
      call_args <- call_args[!duplicated(names(call_args))]

      tryCatch(
        .provision_attempt(report, pkg, library, "renv", "install",
                           do.call(renv::install, call_args)),
        error = function(e) {
          missing <- .get_missing_pkgs(pkg, library = library)
          if (length(missing) > 0L) {
            cli::cli_alert_danger("Failed to install Bioconductor packages via renv: {.pkg {missing}}.")
            message("Error: ", .condition_message(e))
          }
        }
      )
    }
  } else {
    cli::cli_alert_info("Installing packages: {.pkg {pkg}}")
    
    call_args <- c(list(packages = pkg, prompt = prompt), args_update, args_install)
    call_args <- call_args[!duplicated(names(call_args))]

    tryCatch(
      .provision_attempt(report, pkg, library, "renv", "install",
                         do.call(renv::install, call_args)),
      error = function(e) {
        missing <- .get_missing_pkgs(pkg, library = library)
        if (length(missing) > 0L) {
          safe_pkg <- gsub("[{}]", "", missing)
          cli::cli_alert_danger("Failed to install packages: {.pkg {safe_pkg}}.")
          message("Error: ", .condition_message(e))
        }
      }
    )
  }
}

.renv_install_remaining <- function(pkg, biocmanager_install, is_bioc,
                                    skip_if_dep_unavailable = TRUE,
                                    lockfile_deps = list(),
                                    prompt = FALSE,
                                    args_install = list(),
                                    args_update = list(),
                                    report = NULL) {
  .ensure_cli()

  library <- args_update$library
  if (is.null(library)) library <- args_install$library
  pkg_names <- vapply(pkg, .extract_pkg_name, character(1))
  installed_pkgs <- pkg_names[
    !is.na(vapply(pkg_names, .pkg_installed_version, character(1),
                  library = library))
  ]

  idx_missing <- !pkg_names %in% installed_pkgs
  pkg_remaining <- pkg[idx_missing]
  pkg_names_remaining <- pkg_names[idx_missing]

  if (length(pkg_remaining) == 0L) {
    cli::cli_alert_success("All packages are installed.")
    return(invisible(FALSE))
  }

  cli::cli_alert_warning(
    "Packages that are still missing: {.pkg {pkg_names_remaining}}"
  )
  cli::cli_alert_info("Attempting to install remaining packages.")

  .renv_install(pkg_remaining, biocmanager_install, is_bioc, prompt,
                args_install, args_update, report = report)

  pkg_still_missing <- .get_missing_pkgs(pkg_remaining, library = library)
  
  idx_still_missing <- pkg_remaining %in% pkg_still_missing
  pkg_still_missing_final <- pkg_remaining[idx_still_missing]
  pkg_names_still_missing <- pkg_names_remaining[idx_still_missing]

  if (length(pkg_still_missing_final) == 0L) {
    cli::cli_alert_success("All remaining packages installed successfully.")
    return(invisible(TRUE))
  }

  dep_levels <- .group_by_dep_levels(pkg_names_still_missing, lockfile_deps)
  dep_order <- unlist(dep_levels, use.names = FALSE)
  pkg_still_missing_final <- pkg_still_missing_final[dep_order]
  pkg_names_still_missing <- pkg_names_still_missing[dep_order]

  cli::cli_alert_warning(
    "Packages that failed to install: {.pkg {pkg_names_still_missing}}"
  )
  cli::cli_alert_info("Attempting to install missing packages individually.")

  failed_pkgs <- character(0)
  installed_now <- pkg_names_remaining[
    !is.na(vapply(pkg_names_remaining, .pkg_installed_version, character(1),
                  library = library))
  ]

  n_total <- length(pkg_still_missing_final)
  pos <- 1L
  for (lvl in dep_levels) {
    lvl_len <- length(lvl)
    lvl_idx <- seq.int(pos, pos + lvl_len - 1L)
    pos <- pos + lvl_len

    lvl_pkgs <- pkg_still_missing_final[lvl_idx]
    lvl_pnames <- pkg_names_still_missing[lvl_idx]

    if (lvl_len > 1L && lvl_len < n_total) {
      unblocked <- vapply(lvl_pnames, function(pn) {
        is.character(pn) && !is.na(pn) && nzchar(pn) &&
          !.is_blocked_by_failed_deps(
            pkg_name = pn,
            failed_pkgs = failed_pkgs,
            installed_now = installed_now,
            skip_if_dep_unavailable = skip_if_dep_unavailable,
            lockfile_deps = lockfile_deps
          )
      }, logical(1))
      batch_pkgs <- lvl_pkgs[unblocked]
      batch_pnames <- lvl_pnames[unblocked]
      if (length(batch_pkgs) > 1L) {
        .renv_install(
          batch_pkgs, biocmanager_install, is_bioc, prompt,
          args_install, args_update, report = report
        )
        installed_batch <- batch_pnames[
          !is.na(vapply(batch_pnames, .pkg_installed_version, character(1),
                        library = library))
        ]
        installed_now <- unique(c(installed_now, installed_batch))
      }
    }

    for (j in seq_along(lvl_pkgs)) {
      x <- lvl_pkgs[j]
      pname <- lvl_pnames[j]

      if (!is.character(pname) || is.na(pname) || pname == "") {
        failed_pkgs <- c(failed_pkgs, pname)
        next
      }

      installed <- function() {
        if (is.null(library)) requireNamespace(pname, quietly = TRUE) else
          !is.na(.pkg_installed_version(pname, library))
      }
      if (!installed()) {
        if (.is_blocked_by_failed_deps(
          pkg_name = pname,
          failed_pkgs = failed_pkgs,
          installed_now = installed_now,
          skip_if_dep_unavailable = skip_if_dep_unavailable,
          lockfile_deps = lockfile_deps,
          report = report
        )) {
          failed_pkgs <- c(failed_pkgs, pname)
          next
        }
        .renv_install(
          x, biocmanager_install, is_bioc, prompt, args_install, args_update,
          report = report
        )
        if (!installed()) {
          failed_pkgs <- c(failed_pkgs, pname)
        } else {
          installed_now <- c(installed_now, pname)
        }
      }
    }
  }

  pkg_final_missing <- .get_missing_pkgs(
    pkg_still_missing_final, library = library
  )

  if (length(pkg_final_missing) == 0L) {
    cli::cli_alert_success(
      "All packages installed successfully after individual attempts."
    )
  } else {
    cli::cli_alert_danger(
      "Some packages failed to install: {.pkg {pkg_final_missing}}"
    )
  }
}

# Helper function to ensure the cli package is available
.ensure_cli <- function() {
  if (!requireNamespace("cli", quietly = TRUE)) {
    try(renv::install("cli", prompt = FALSE))
  }
}

# Helper function to check if renv is available
.check_renv <- function() {
  if (!requireNamespace("renv", quietly = TRUE)) {
    stop("The 'renv' package is required but not installed.")
  }
}

# Helper function to check and activate renv project if needed
.check_renv_activation <- function() {
  lockfile_path <- .renv_paths_lockfile()
  # An override selects package records and can refer to another project.
  project_lockfile <- .renv_paths_lockfile(override = NA_character_)
  if (!all(utils::file_test("-f", c(project_lockfile, lockfile_path)))) {
    return(invisible(NULL))
  }

  current_project <- renv::project(default = NULL)
  project_dir <- getwd()

  if (!is.null(current_project)) {
    current_project <- normalizePath(current_project, mustWork = FALSE)
  }
  project_dir <- normalizePath(project_dir, mustWork = FALSE)

  if (!is.null(current_project) && current_project == project_dir) {
    return(invisible(NULL))
  }

  .ensure_cli()

  if (interactive()) {
    cli::cli_alert_warning(
      "The renv project at {.path {project_dir}} is not currently active."
    )
    response <- readline(
      prompt = "Would you like to activate it now? (y/n): "
    )
    if (tolower(trimws(response)) %in% c("y", "yes")) {
      cli::cli_alert_info("Activating renv project...")
      renv::activate(project = project_dir)
      cli::cli_alert_success("renv project activated.")
    } else {
      cli::cli_alert_info("Proceeding without activation.")
      cli::cli_alert_warning(
        "Note: Operations may not work as expected without activation."
      )
    }
  } else {
    cli::cli_alert_info(
      "Activating renv project at {.path {project_dir}}..."
    )
    renv::activate(project = project_dir)
    cli::cli_alert_success("renv project activated.")
  }

  invisible(NULL)
}

# A best-effort restore can start without a project lockfile. Avoid
# asking renv to open a nonexistent file just to obtain optional metadata.
.renv_optional_records <- function() {
  tryCatch({
    path <- .renv_paths_lockfile()
    if (file.exists(path)) renv::lockfile_read(path)$Packages
  }, error = function(e) NULL)
}

.renv_paths_lockfile <- function(project = NULL,
                                override = Sys.getenv("RENV_PATHS_LOCKFILE", unset = NA_character_)) {
  if (!is.na(override)) {
    last <- substr(override, nchar(override), nchar(override))
    if (last %in% c("/", "\\")) {
      override <- paste0(override, "renv.lock")
    }
    return(override)
  }

  if (is.null(project)) {
    project <- getwd()
  }

  profile <- Sys.getenv("RENV_PROFILE", unset = "")
  if (!profile %in% c("", "default")) {
    lockfile_path <- file.path(
      project, "renv", "profiles", profile, "renv.lock"
    )
  } else {
    lockfile_path <- file.path(project, "renv.lock")
  }

  return(lockfile_path)
}

# Native renv resolves explicit paths in the caller's working directory.
# An unqualified owner/repo remains a GitHub reference even if it exists.
.install_local_record <- function(reference) {
  spec <- sub("^[A-Za-z][A-Za-z0-9.]*=", "", reference)
  if (!grepl("^([./~]|[A-Za-z]:[/\\\\]|local::)|[.](tar[.]gz|tgz|zip)$", spec)) return(NULL)
  path <- sub("/+$", "", sub("^local::", "", spec))
  if (!file.exists(path)) return(NULL)
  record <- list(Package = basename(path), RemoteType = "local", RemoteUrl = path)
  if (dir.exists(path)) {
    desc <- file.path(path, "DESCRIPTION")
    if (file.exists(desc)) {
      fields <- tryCatch(read.dcf(desc, c("Package", "Version"))[1L, ], error = function(e) NULL)
      if (!is.null(fields) && !anyNA(fields)) record[names(fields)] <- as.list(fields)
    }
  } else {
    pattern <- "^([A-Za-z][A-Za-z0-9.]*)_([0-9]+([.-][0-9]+)*)[.](tar[.]gz|tgz|zip)$"
    parts <- regmatches(record$Package, regexec(pattern, record$Package))[[1L]]
    if (length(parts)) {
      record$Package <- parts[2L]
      record$Version <- parts[3L]
    }
  }
  record
}

# Robust package name extraction
.extract_pkg_name <- function(x) {
  if (!is.character(x) || length(x) == 0 || is.na(x)) return("")
  local <- .install_local_record(x)
  if (!is.null(local)) return(local$Package)
  x <- sub("^[[:alnum:]]+::", "", x)
  # Remove trailing slashes and branches
  x <- sub("/+$", "", x)
  x <- sub("[@#].*$", "", x)
  pkg <- sub("^.*/", "", x)
  if (!nzchar(pkg)) return(x)
  pkg
}

# Fast O(1) installed package version lookup without scanning the whole library
.pkg_installed_version <- function(pkg, library = NULL) {
  if (!is.character(pkg) || length(pkg) != 1L || is.na(pkg) || !nzchar(pkg)) {
    return(NA_character_)
  }
  pkg_path <- find.package(pkg, lib.loc = library, quiet = TRUE)
  if (length(pkg_path) == 0L) {
    return(NA_character_)
  }
  desc_path <- file.path(pkg_path[1L], "DESCRIPTION")
  if (!file.exists(desc_path)) {
    return(NA_character_)
  }
  ver <- tryCatch(
    as.character(read.dcf(desc_path, fields = "Version")[1L, 1L]),
    error = function(e) NA_character_
  )
  if (length(ver) == 0L || is.na(ver) || !nzchar(ver)) NA_character_ else ver
}

# Check for missing packages
.get_missing_pkgs <- function(pkgs, lockfile_packages = NULL, library = NULL) {
  if (length(pkgs) == 0L) return(character(0))
  pkg_names <- vapply(pkgs, .extract_pkg_name, character(1))

  is_missing <- vapply(seq_along(pkg_names), function(i) {
    p <- pkg_names[i]
    if (!is.character(p) || length(p) == 0L || is.na(p) || !nzchar(p)) {
      return(TRUE)
    }

    actual <- .pkg_installed_version(p, library)
    if (is.na(actual)) {
      return(TRUE)
    }

    # Strict Version Verification (Scenario A protection)
    if (!is.null(lockfile_packages) && p %in% names(lockfile_packages)) {
      expected <- lockfile_packages[[p]]$Version
      if (!is.null(expected) && !identical(expected, actual)) {
        return(TRUE)
      }
    }

    FALSE
  }, logical(1))

  pkgs[is_missing]
}

# Group packages into topological dependency levels (leaves first)
.group_by_dep_levels <- function(pkg_names, lockfile_deps) {
  n <- length(pkg_names)
  if (n == 0L) return(list())
  if (n == 1L || length(lockfile_deps) == 0L) {
    return(list(seq_len(n)))
  }

  dependents <- vector("list", n)
  in_degree <- integer(n)

  for (i in seq_len(n)) {
    p <- pkg_names[i]
    deps <- lockfile_deps[[p]]
    if (length(deps) == 0L) next
    dep_idx <- unique(match(deps, pkg_names, nomatch = 0L))
    dep_idx <- dep_idx[dep_idx > 0L & dep_idx != i]
    if (length(dep_idx) == 0L) next
    in_degree[i] <- length(dep_idx)
    for (d in dep_idx) {
      dependents[[d]] <- c(dependents[[d]], i)
    }
  }

  levels <- list()
  visited <- logical(n)
  current <- which(in_degree == 0L)

  while (length(current) > 0L) {
    levels[[length(levels) + 1L]] <- current
    visited[current] <- TRUE
    next_level <- integer(0)
    for (curr in current) {
      for (nxt in dependents[[curr]]) {
        in_degree[nxt] <- in_degree[nxt] - 1L
        if (in_degree[nxt] == 0L) {
          next_level <- c(next_level, nxt)
        }
      }
    }
    current <- next_level
  }

  remaining <- which(!visited)
  if (length(remaining) > 0L) {
    levels[[length(levels) + 1L]] <- remaining
  }
  levels
}

# Order packages so lockfile dependencies are processed before dependents
.order_by_deps <- function(pkg_names, lockfile_deps) {
  levels <- .group_by_dep_levels(pkg_names, lockfile_deps)
  if (length(levels) == 0L) return(integer(0))
  unlist(levels, use.names = FALSE)
}

# Detect Posit Package Manager Linux binary codename from /etc/os-release
.detect_linux_p3m_codename <- function(os_release_path = "/etc/os-release") {
  if (!file.exists(os_release_path)) return(NULL)
  lines <- tryCatch(
    readLines(os_release_path, warn = FALSE),
    error = function(e) character(0)
  )
  if (length(lines) == 0L) return(NULL)

  get_val <- function(key) {
    prefix <- paste0(key, "=")
    hit <- lines[startsWith(lines, prefix)]
    if (length(hit) == 0L) return("")
    val <- sub(paste0("^", prefix), "", hit[1L])
    gsub('^"|"$', "", trimws(val))
  }

  id <- tolower(get_val("ID"))
  codename <- tolower(get_val("VERSION_CODENAME"))
  ver_id <- get_val("VERSION_ID")

  if (id %in% c("ubuntu", "debian")) {
    supported <- c("focal", "jammy", "noble", "resolute", "bullseye", "bookworm", "trixie")
    if (codename %in% supported) return(codename)
  } else if (id %in% c("rhel", "rocky", "almalinux", "centos", "ol")) {
    major <- sub("\\..*$", "", ver_id)
    if (major %in% c("8", "9")) return(paste0("rhel", major))
  }
  NULL
}

# Build scoped options for preferring binary packages
.binary_options <- function(sysname = Sys.info()[["sysname"]],
                            os_release_path = "/etc/os-release",
                            repos = getOption("repos"),
                            user_agent = getOption("HTTPUserAgent")) {
  opts <- list()
  if (identical(getOption("renvvv.provider.type", .provider_type(os = sysname)), "source")) {
    return(opts)
  }
  override <- .repository_override()
  if (!is.null(override)) repos <- opts$repos <- override
  if (identical(sysname, "Linux")) {
    agent <- .provider_agent(user_agent)
    if (!identical(agent, user_agent)) opts$HTTPUserAgent <- agent
  }
  if (!isTRUE(getOption("renvvv.provision.keep_repos"))) {
    platform <- .provider_platform(NULL, repos, sysname, os_release_path)
    plan <- .binary_providers(repos, explicit = !is.null(override), platform = platform)
    if ((length(plan$indexes) || "extraSource" %in% names(plan$repos)) &&
        !identical(plan$repos, repos)) opts$repos <- plan$repos
  }

  opts
}

# Resolve safe Ncpus value (respecting existing option and HPC schedulers)
.resolve_ncpus <- function(ncpus = NULL,
                           current_opt = getOption("Ncpus"),
                           env_vars = c(
                             "SLURM_CPUS_PER_TASK",
                             "PBS_NP",
                             "NSLOTS",
                             "MC_CORES"
                           )) {
  check_limit <- tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_"))
  limit <- if (nzchar(check_limit) && check_limit != "false") 2L else .Machine$integer.max
  if (limit == 2L && is.null(ncpus)) ncpus <- current_opt
  if (!is.null(ncpus)) {
    val <- suppressWarnings(as.integer(ncpus[1L]))
    if (!is.na(val) && val >= 1L) return(min(val, limit))
    return(1L)
  }
  if (!is.null(current_opt)) {
    return(NULL)
  }
  for (v in env_vars) {
    raw <- Sys.getenv(v, unset = "")
    if (nzchar(raw)) {
      val <- suppressWarnings(as.integer(raw))
      if (!is.na(val) && val >= 1L) return(min(val, limit))
    }
  }
  detected <- tryCatch(
    parallel::detectCores(logical = FALSE),
    error = function(e) NA_integer_
  )
  if (is.na(detected) || detected < 1L) {
    detected <- tryCatch(
      parallel::detectCores(),
      error = function(e) 1L
    )
  }
  if (is.na(detected) || detected < 1L) return(1L)
  min(limit, 4L, max(1L, as.integer(detected) - 1L))
}

# Execute code with scoped speed options (restored automatically on exit)
.with_fast_options <- function(prefer_binaries = TRUE,
                               ncpus = NULL,
                               use_pak = FALSE,
                               code) {
  opts_new <- list()

  if (isTRUE(prefer_binaries)) {
    opts_new <- c(opts_new, .binary_options())
  }

  resolved_ncpus <- .resolve_ncpus(ncpus)
  if (!is.null(resolved_ncpus)) {
    opts_new$Ncpus <- resolved_ncpus
  }

  if (isTRUE(use_pak)) {
    if (requireNamespace("pak", quietly = TRUE)) {
      opts_new$renv.config.pak.enabled <- TRUE
    } else {
      cli::cli_alert_warning(
        "use_pak = TRUE requested, but {.pkg pak} is not installed."
      )
    }
  }

  if (length(opts_new) > 0L) {
    old_opts <- do.call(options, opts_new)
    on.exit(options(old_opts), add = TRUE)
  }

  force(code)
}

# Filter CRAN packages to only those missing or older than latest available
.filter_outdated_cran_pkgs <- function(pkgs, avail = NULL, library = NULL,
                                       report = NULL, args = list(),
                                       with_candidates = FALSE) {
  if (length(pkgs) == 0L) return(character(0))
  if (is.null(avail)) {
    query <- args[intersect(c("repos", "type"), names(args))]
    # Query the repositories renv will use, with or without a report.
    if (is.null(query$repos)) query$repos <- renv::config$repos.override()
    avail <- .update_available(query)
  }
  index_ok <- !isTRUE(attr(avail, "incomplete"))
  if (is.null(avail) || !("Version" %in% colnames(avail))) {
    if (!with_candidates) return(pkgs)
    return(structure(pkgs, candidates = stats::setNames(
      rep(NA_character_, length(pkgs)), vapply(pkgs, .extract_pkg_name, character(1))
    )))
  }

  avail_versions <- avail[, "Version"]
  if (anyDuplicated(names(avail_versions))) {
    avail_versions <- vapply(split(avail_versions, names(avail_versions)), function(v) {
      v[order(numeric_version(v, strict = FALSE), decreasing = TRUE)][[1L]]
    }, character(1))
  }
  keep <- vapply(pkgs, function(p) {
    pname <- .extract_pkg_name(p)
    inst_ver <- .pkg_installed_version(pname, library)
    if (!(pname %in% names(avail_versions))) {
      if (index_ok && nrow(avail) > 0L) {
        .provision_note(report, pname, "unavailable", TRUE)
      }
      return(TRUE)
    }
    .provision_note(report, pname, "candidate", avail_versions[[pname]])
    if (is.na(inst_ver)) return(TRUE)
    older <- tryCatch(
      utils::compareVersion(inst_ver, avail_versions[[pname]]) < 0L,
      error = function(e) TRUE
    )
    if (!older) .provision_note(report, pname, "current", TRUE)
    older
  }, logical(1))

  if (!with_candidates) return(pkgs[keep])
  names <- vapply(pkgs, .extract_pkg_name, character(1))
  structure(pkgs[keep], candidates = stats::setNames(unname(avail_versions[names]), names),
            index_ok = index_ok && nrow(avail) > 0L)
}

.parse_dep_field <- function(field_val) {
  .recovery_hard_deps(field_val)$package
}

.locked_requirements <- function(record) {
  reqs <- record$Requirements
  if (is.character(reqs) && !is.null(names(reqs))) as.list(reqs) else reqs
}

.deps_from_requirements_pkg <- function(pkg_info) {
  reqs <- .locked_requirements(pkg_info)
  if (!is.character(reqs) && !is.list(reqs)) return(character())
  if (is.character(reqs) && all(grepl("^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$|^[A-Za-z]$", reqs))) {
    return(unique(unname(reqs)))
  }
  unique(.parse_dep_field(reqs))
}

.deps_from_requirements <- function(lockfile_list_pkg) {
  has_requirements <- any(
    vapply(lockfile_list_pkg, function(x) !is.null(x$Requirements), logical(1))
  )
  if (!has_requirements) return(NULL)
  lapply(lockfile_list_pkg, function(record) {
    if (is.null(record$Requirements)) .extract_pkg_deps(record) else .deps_from_requirements_pkg(record)
  })
}

.deps_from_description_fields <- function(lockfile_list_pkg) {
  dep_fields <- c("Depends", "Imports", "LinkingTo")
  has_fields <- any(vapply(lockfile_list_pkg, function(x) {
    any(dep_fields %in% names(x))
  }, logical(1)))
  if (!has_fields) return(NULL)
  lapply(lockfile_list_pkg, .extract_pkg_deps)
}

.extract_pkg_deps <- function(pkg_info) {
  setdiff(.policy_deps(pkg_info)$package, "R")
}

.renv_lockfile_read_pkgs <- function() {
  tryCatch({
    lockfile_path <- renv::paths$lockfile()
    if (!file.exists(lockfile_path)) {
      return(list())
    }
    lockfile_list_pkg <- renv::lockfile_read(file = lockfile_path)$Packages
    if (is.null(lockfile_list_pkg)) {
      return(list())
    }
    lockfile_list_pkg
  }, error = function(e) {
    list()
  })
}

.renv_lockfile_deps_get <- function(lockfile_list_pkg = NULL) {
  if (is.null(lockfile_list_pkg)) {
    lockfile_list_pkg <- tryCatch({
      .renv_lockfile_read_pkgs()
    }, error = function(e) {
      cli::cli_alert_warning(
        paste0("Could not read lockfile Packages ",
               "(skip_if_dep_unavailable ignored): {e$message}")
      )
      NULL
    })
  }

  if (is.null(lockfile_list_pkg) || length(lockfile_list_pkg) == 0) {
    return(list())
  }

  deps <- .deps_from_requirements(lockfile_list_pkg)
  if (!is.null(deps)) return(deps)

  deps <- .deps_from_description_fields(lockfile_list_pkg)
  if (!is.null(deps)) return(deps)

  cli::cli_alert_warning(
    paste0("Could not extract package dependencies from lockfile; ",
           "skip_if_dep_unavailable will be ignored.")
  )
  list()
}

.renv_lockfile_pkg_get <- function(lockfile_list_pkg = NULL) {
  if (is.null(lockfile_list_pkg)) {
    lockfile_list_pkg <- .renv_lockfile_read_pkgs()
  }

  if (length(lockfile_list_pkg) == 0L) {
    return(list(
      regular = character(),
      bioc = character(),
      gh = character()
    ))
  }

  pkg_names <- names(lockfile_list_pkg)

  remote_usernames <- vapply(
    lockfile_list_pkg,
    function(x) if (is.null(x$RemoteUsername)) "" else x$RemoteUsername,
    character(1),
    USE.NAMES = FALSE
  )

  sources <- vapply(
    lockfile_list_pkg,
    function(x) if (is.null(x$Source)) "" else tolower(x$Source),
    character(1),
    USE.NAMES = FALSE
  )

  is_gh <- remote_usernames != ""
  is_bioc <- !is_gh & grepl("bioc", sources)
  is_regular <- !is_gh & !is_bioc

  list(
    regular = pkg_names[is_regular],
    bioc = pkg_names[is_bioc],
    gh = if (any(is_gh)) paste0(remote_usernames[is_gh], "/", pkg_names[is_gh]) else character()
  )
}

.is_blocked_by_failed_deps <- function(pkg_name,
                                       failed_pkgs,
                                       installed_now,
                                       skip_if_dep_unavailable,
                                       lockfile_deps,
                                       report = NULL) {
  if (skip_if_dep_unavailable && length(failed_pkgs) > 0L) {
    x_deps <- lockfile_deps[[pkg_name]]
    if (!is.null(x_deps) && length(x_deps) > 0L) {
      blocking <- failed_pkgs[
        failed_pkgs %in% x_deps & !failed_pkgs %in% installed_now
      ]
      if (length(blocking) > 0L) {
        .provision_note(report, pkg_name, "blocked", blocking)
        cli::cli_alert_warning(
          paste0(
            "Skipping {.pkg {pkg_name}}: dep ",
            "{.pkg {blocking}} failed and is not installed."
          )
        )
        return(TRUE)
      }
    }
  }
  FALSE
}
