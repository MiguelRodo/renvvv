#' @title Update renv Lockfile Packages
#'
#' @description
#' Updates packages to their latest available versions, ignoring the lockfile
#' versions. When individual packages fail, continues with the remaining
#' packages and retries failures individually.
#'
#' Unless a project or lockfile is supplied, the function activates an
#' inactive renv project detected in the working directory. Interactive
#' sessions prompt for confirmation before activation.
#'
#' @param biocmanager_install Logical.
#'   If `TRUE`, Bioconductor packages will be installed using
#'   `BiocManager::install`; otherwise,
#'   `renv::install("bioc::<package_name>")` will be used.
#'   Default is `FALSE`.
#' @param skip_if_dep_unavailable Logical. If `TRUE`, skip installing a
#'   package when one of its lockfile-listed dependencies previously failed
#'   to install and is not currently available. Default is `TRUE`.
#' @param prompt Logical. Whether to prompt for user confirmation during renv
#'   operations. Default is `FALSE`.
#' @param transactional Must be `FALSE`. Independent update retries cannot
#'   provide one transaction for the entire library.
#' @param args_update List. Arguments for the update operation. Use `project`
#'   to target another project and `lockfile` to select packages from an
#'   explicit lockfile path or a lockfile read with [renv::lockfile_read()].
#'   Package names in `exclude` are added to `skip` for the update, including
#'   retries. Use `skip` directly with `prefer_cache` or automatic worker
#'   delegation. Only staged updates protect skipped packages from changes
#'   as dependencies. The wrappers reject `check = TRUE` inside either argument
#'   list before starting work. Use the top-level `check` argument instead.
#'   In renv 1.3.1, `renv::update(check = TRUE)` can install packages through
#'   pak before processing the preview request. Even with pak disabled, renv
#'   can install a missing BiocManager to find Bioconductor repositories.
#'   To avoid changes to your working project, inspect updates in a disposable
#'   project copy with a separate library.
#' @param check If `TRUE`, return a read-only preview using installed package
#'   metadata and source repository indexes. Does not activate the project,
#'   invoke an installer, start a worker, probe namespaces or write the
#'   project, library or lockfile. Repository metadata may be downloaded.
#'   Does not simulate builds, cache selection or solver decisions.
#'   If a worker might target a different library, supply an explicit
#'   `args_update$library`. Conflicting repository candidates are unverified.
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
#' @inheritParams renv3_install
#'
#' @section Binary holds:
#' The `update.filter` project setting requires staged updates. The updater
#' checks Windows and macOS indexes for `"binary"` or the listed package
#' types for explicit filters. It holds a compiled repository update when
#' its exact candidate version is unverified on a required platform. A client
#' is also held when the installed dependency cannot satisfy the new constraint.
#' A package with `NeedsCompilation: no` is exempt. Filtered updates run in
#' this session so that retries respect settings supplied in memory. They
#' reject `lock = TRUE` in either argument list before installation. On
#' renv 1.3.1, reading a saved filter requires the optional jsonlite package.
#'
#' @section Update recovery:
#' Updates hold local, cellar, URL and other unsupported lock sources. To
#' protect these packages from dependency changes, the legacy installer
#' switches to staged updates for these locks, generic Git remotes and
#' GitHub records that need more than `owner/package` to identify the
#' source. For example, a package under `owner/mono/R/pkg` keeps its
#' repository, subdirectory and requested ref during recovery.
#' This requires `prefer_cache`, `biocmanager_install`, `prompt` and `lock`
#' to be false on that path.
#'
#' With an explicit `backend` (and without `prefer_cache` or
#' `biocmanager_install`), every lockfile identity is a request, including
#' packages absent from the target library, and:
#'
#' 1. `renv::update()` runs once for outstanding requests with the selected
#'    backend. Outstanding means absent, or a repository package older than
#'    the candidate advertised by the queried repositories. Already-current or
#'    newer repository packages are not requested. Remotes are checked
#'    against the recorded source, including same-version commit changes.
#' 2. With pak, still-outstanding requests are retried as bounded halves
#'    (`split_depth`), keeping each successful update.
#' 3. Native `renv::update()` retries what remains, then package by package.
#' 4. Absent identities are installed with native `renv::install()` from their
#'    recorded reference, so GitHub and Bioconductor records keep their
#'    source. A failed upgrade of a present package is not repeated.
#'
#' Updates run in a staging library that links to the installed packages, so
#' the target library is unchanged until publication. Before publication,
#' every changed package and every previously usable package depending on
#' one must still have compatible hard dependencies and a loadable namespace;
#' changes that would break them are held back (outcome `held_back`). Skipped
#' packages and the renv pin are never changed, even as dependencies. Every
#' final change, requested or transitive, that would downgrade an installed
#' package or change its source (remote identity, Bioconductor or repository)
#' is held back too. Ordinary package repositories (CRAN, mirrors, RSPM,
#' r-universe, local repositories) count as one source: a package may move
#' between them, because installs do not record their repository
#' consistently.
#' Publication replaces entries with backup and rollback; if the rollback
#' itself fails, the backups are moved beside the library and named in the
#' error. A failed upgrade
#' retains the previous installation (`failed_retained`).
#'
#' For GitHub, pak uses the recorded owner, repository, subdirectory and
#' ref on api.github.com. Branches may advance without a version change.
#' Tags and commits are requested by their recorded ref. Other hosts and
#' incomplete records use native renv. For Bioconductor, pak runs in an
#' isolated process with the lockfile release and a `bioc::` reference.
#' The staged source must match the resolution and the requested target.
#' Unverified results are discarded before native retry. Without a project
#' lockfile, the staged updater uses native renv on installed records only.
#' An explicitly supplied lockfile path must exist.
#'
#' Native updates check installed Git locations against the lock before
#' lookup. A different GitHub default host cannot redirect a locked public
#' request. For a missing GitHub Enterprise package on a custom HTTPS
#' port, the staged updater resolves the lock reference with [renv::record()]
#' using that host and port for this lookup alone. A private unqualified
#' branch requires Git access on the same host and port before lookup.
#' Git must confirm a changed commit as the branch tip with no same-name
#' tag or the update is held back. An expanded commit prefix or a resolved
#' default branch can match the original pin at the full locked commit.
#'
#' The project's renv pin is never updated, a lockfile pinning pak uses native
#' renv and no automatic snapshot is taken. Staged updates and updates
#' with package holds reject `lock = TRUE` in either argument list. Snapshot
#' the verified library separately. With `details = TRUE`,
#' installed packages also have their namespace loadability checked in a
#' fresh R process.
#'
#' @return With `check = TRUE`, a list with `preview = TRUE`, `status` and
#'   `packages`. Each row reports the installed version, candidate, outcome
#'   and any reason for a hold or uncertainty. Unresolved sources including
#'   Git and Bioconductor make the preview `partial`. Otherwise `complete`
#'   means the review finished, even if updates are proposed or held.
#'   Actual updates invisibly return `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results].
#'
#' @export
#' @rdname renvvv_update
#' @inheritParams renv3_policy
#' @aliases renvvv_update
renv3_update <- function(packages = NULL, exclude = NULL, skip = NULL,
                          biocmanager_install = FALSE,
                          skip_if_dep_unavailable = TRUE,
                          prompt = FALSE,
                          transactional = FALSE,
                          args_update = list(),
                          args_install = list(),
                          prefer_binaries = TRUE,
                          ncpus = NULL,
                          use_pak = FALSE,
                          prefer_cache = FALSE,
                          details = FALSE,
                          backend = NULL,
                          split_depth = 3L,
                          check = FALSE,
                          policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  if (!isTRUE(check) && !isFALSE(check)) stop("check must be TRUE or FALSE.", call. = FALSE)
  args_update <- .update_args(args_update)
  args_install <- .update_args(args_install)
  if (is.null(packages)) packages <- args_update[["packages"]]
  # Preserve the low-level renv exclude contract for pass-through arguments.
  skip <- unique(c(skip, args_update[["exclude"]], args_install[["exclude"]]))
  if (missing(backend) && missing(use_pak)) backend <- "auto"
  backend <- .backend_args(backend, use_pak, !missing(use_pak))
  .check_operation_controls("update", transactional, args_update = args_update,
                            args_install = args_install)

  if (!check && isTRUE(prefer_cache)) {
    # Like restore, allow the project to select the lock and default library.
    cache_args <- args_update
    cache_args$project <- NULL
    .check_cache_options(
      transactional = transactional,
      args_install = args_install,
      args_update = cache_args
    )
  }

  # Sanitize to prevent overriding core arguments
  args_update[c("packages", "prompt", "transactional")] <- NULL
  args_install[c("packages", "prompt")] <- NULL
  if (is.null(args_update$project)) args_update$project <- args_install$project
  if (is.null(args_update$library)) args_update$library <- args_install$library
  .scope_profile(args_update$project)
  settings <- .update_settings(args_update$project)
  types <- settings$types
  skip <- union(skip, settings$ignored)
  .check_update_controls(settings, args_update, args_install, backend,
                         prefer_cache, biocmanager_install, skip, check)
  # The lockfile specifies which packages to update.
  lock_args <- list(project = args_update$project, lockfile = args_update$lockfile)

  .check_renv()
  if (!check) .ensure_cli()
  # An explicitly supplied project or lockfile is used as given, not the
  # project in the working directory.
  explicit <- !is.null(lock_args$project) || !is.null(lock_args$lockfile)
  path <- lock_args$lockfile
  if (is.null(path)) path <- renv::paths$lockfile(project = settings$root)
  missing_lock <- (check || !is.null(backend)) && is.null(lock_args$lockfile) &&
    !nzchar(Sys.getenv("RENV_PATHS_LOCKFILE")) && !file.exists(path)
  if (missing_lock && is.null(args_update$library)) {
    args_update$project <- settings$project
    if (is.null(args_update$project)) {
      stop("No lockfile or active project. Specify a project or target library.", call. = FALSE)
    }
  }
  target_lock <- if (is.list(path)) path else if (file.exists(path)) renv::lockfile_read(path)
  rules <- .operation_policy("update", settings$root, args_update$library, target_lock,
                             policy, packages, exclude, skip, limit, pins, limits)
  old_rules <- options(renvvv.package.policy = rules)
  on.exit(options(old_rules), add = TRUE)
  skip <- union(skip, rules$skip)
  if (.policy_restricted(rules)) {
    if (prefer_cache || biocmanager_install || transactional) stop("Package constraints require staged update.")
    if (is.null(backend)) backend <- "native"
  }
  if (!is.null(target_lock)) lock_args$lockfile <- .policy_apply_pins(target_lock)
  if (!check && !explicit) .check_renv_activation()
  if (check) {
    args <- .update_target_args(args_update, args_install)
    worker_repos <- NULL
    if (missing_lock) {
      records <- .update_installed_records(args)
    } else {
      lock_args$lockfile <- .recovery_lock(lock_args)
      records <- .update_lock_records(lock_args)
      # A worker may use the lock repositories instead of this session's.
      # Do not load pak or start a provisioner to decide eligibility.
      project <- settings$project
      if (!length(types) && !prompt && !biocmanager_install &&
          !length(setdiff(names(args), c("project", "library"))) &&
          !is.null(project) &&
          !isTRUE(getOption("renvvv.provision.keep_repos")) &&
          (identical(backend, "pak") || (identical(backend, "auto") && !prefer_cache &&
           !.backend_opted_out() && !identical(.backend_opt_in(), FALSE))) &&
          !.backend_requires_session(.provider_settings(args_update$project))) {
        if (is.null(args$project) && is.null(args$library)) {
          target <- .provision_library(renv::paths$library(project = project))
          if (!identical(.provision_library(NULL), target)) {
            stop("The worker and session target different libraries. Specify args_update$library.",
                 call. = FALSE)
          }
        }
        worker_repos <- unlist(lock_args$lockfile$R$Repositories)
      }
    }
    return(.update_preview(.policy_records(records, rules), args, skip, types, TRUE, TRUE, worker_repos))
  }
  # Check the merged target before replacing the explicit lockfile path with records.
  if (is.character(args_update$lockfile)) args_update <- .provision_target_args(args_update)
  use_cache <- isTRUE(prefer_cache) && .recovery_cache_enabled(args_update$project)
  provider_opts <- .provider_options(c(args_update, args_install))
  on.exit(options(provider_opts), add = TRUE)
  .strategy_start("Update", args_update$project, args_update$library, path,
    if (missing_lock) "No lockfile. Update installed packages." else
      "Use lockfile sources to look for newer versions.",
    if (use_cache) " Try cached versions first.",
    .strategy_package_type(prefer_binaries),
    if (isTRUE(args_update[["lock"]]) || isTRUE(args_install[["lock"]]))
      " Allow renv to update the lockfile." else " No snapshot requested.")
  # A session-only project filter cannot be reconstructed in the worker.
  if (!is.null(backend) && !missing_lock && !length(types)) {
    delegated <- .backend_delegate("update", backend, environment())
    if (!is.null(delegated)) return(invisible(delegated))
  }
  args_update$lockfile <- NULL
  lock_packages <- if (missing_lock) {
    .update_installed_records(args_update)
  } else if (!is.null(backend) || isTRUE(details) || explicit || !is.null(target_lock)) {
    .update_lock_records(lock_args)
  } else {
    .renv_lockfile_read_pkgs()
  }

  lock_packages <- .policy_records(lock_packages, rules)
  if (.update_requires_staging(lock_packages, backend, prefer_cache, biocmanager_install,
                               prompt, args_update, args_install)) {
    backend <- if (isTRUE(use_pak)) "pak" else "native"
  }
  selection <- NULL
  if (!is.null(backend)) {
    .recovery_check_args(split_depth, "exact", FALSE)
    selection <- if (missing_lock) {
      reason <- "no project lockfile, using installed package records"
      .strategy("Using native renv for installed package records.")
      list(requested = backend, selected = "native", reason = reason)
    } else .backend_select(backend, names(lock_packages))
    if (selection$selected == "pak" && "pak" %in% names(lock_packages)) {
      selection$selected <- "native"
      selection$reason <- "the project pins pak, which must not replace the provisioning tool"
      .strategy_backend(selection)
    }
    if (!isTRUE(prefer_cache) && !isTRUE(biocmanager_install)) {
      return(invisible(.renv_update_recover(
        lock_packages = lock_packages, selection = selection, split_depth = split_depth,
        github = TRUE, lock = target_lock,
        non_github = TRUE, skip = skip, args_update = args_update,
        args_install = args_install, prefer_binaries = prefer_binaries,
        ncpus = ncpus, details = details, types = types
      )))
    }
  }

  prefer_cache <- use_cache
  args_update <- .provision_target_args(args_update)
  if (identical(selection$selected, "pak") && !isTRUE(prefer_cache)) {
    tools <- tempfile("renvvv-tools-")
    on.exit(.recovery_cleanup(tools), add = TRUE)
    args_update$library <- .backend_pak_libraries(args_update$library, TRUE, tools)
  }

  result <- .with_backend(selection$selected, .with_fast_options(
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    use_pak = use_pak,
    {
      .strategy("Updating by package source with separate retries for failures.")

      package_list <- .renv_lockfile_pkg_get(lock_packages)
      report <- if (isTRUE(details)) {
        .provision_begin(
          "update", unlist(package_list, use.names = FALSE), lock_packages,
          library = args_update$library, fallback = args_update$library,
          use_pak = use_pak, input = lock_args$lockfile
        )
      }
      selected <- c(package_list$regular, package_list$bioc,
                    vapply(package_list$gh, .extract_pkg_name, ""))
      held <- .update_held(lock_packages, setdiff(selected, skip), report, lock_args$lockfile)
      if (length(held)) {
        package_list <- lapply(package_list, function(refs) {
          refs[!vapply(refs, .extract_pkg_name, "") %in% held]
        })
      }
      .renv_restore_or_update_impl(
        package_list = package_list,
        non_github = TRUE,
        github = TRUE,
        restore = FALSE,
        biocmanager_install = biocmanager_install,
        skip = skip,
        skip_if_dep_unavailable = skip_if_dep_unavailable,
        lockfile_list_pkg = lock_packages,
        prompt = prompt,
        transactional = transactional,
        args_restore = list(),
        args_install = args_install,
        args_update = args_update,
        prefer_cache = prefer_cache,
        report = report
      )
      if (is.null(report)) .strategy("Update attempts finished. Reviewed ", length(lock_packages), " records.")
      if (is.null(report)) TRUE else .recovery_probe_rows(.provision_result(report), report$libraries)
    }
  ))
  invisible(.backend_record(result, selection))
}

#' @export
renvvv_update <- renv3_update


# Both argument lists feed renv::update(). Check every spelling before
# deduplication, and keep update-only check arguments out of install retries.
.update_args <- function(args) {
  check <- which(names(args) %in% c("c", "ch", "che", "chec", "check"))
  if (length(check)) {
    if (length(check) > 1L || !(is.null(args[[check]]) || isFALSE(args[[check]]))) {
      stop("Use renv3_update(check = TRUE) directly for a metadata preview. In renv 1.3.1, ",
           "renv::update(check = TRUE) can install packages through pak or ",
           "install BiocManager even with pak disabled. Inspect updates in a ",
           "disposable project copy with a separate library.",
           call. = FALSE)
    }
    args[check] <- NULL
  }
  if (any(names(args) %in% c("l", "lo", "loc", "e", "ex", "exc", "excl", "exclu", "exclud"))) {
    stop("Spell out lock and exclude in update arguments.", call. = FALSE)
  }
  if (sum(names(args) %in% "exclude") > 1L) {
    stop("Supply exclude only once per argument list.", call. = FALSE)
  }
  if (!is.null(args[["exclude"]])) .unify_validate_strings(args[["exclude"]], "exclude")
  args
}

# The renv reference for a lockfile record: a bare name for repository
# records, bioc::name, user/repo[/subdir][@ref] for GitHub, git::url[:subdir][@ref]
# for git, and the URL for url remotes.
.recovery_update_reference <- function(record, name, native = TRUE) {
  field <- function(x) {
    value <- record[[x]]
    if (length(value) != 1L || is.na(value) || !nzchar(value)) NULL else value
  }
  ref <- field("RemoteRef")
  at <- if (!is.null(ref) && ref != "HEAD") paste0("@", ref) else ""
  type <- tolower(c(field("RemoteType"), field("Source"), "")[[1L]])
  if (!is.null(field("RemoteUsername"))) {
    repo <- c(field("RemoteRepo"), name)[[1L]]
    subdir <- field("RemoteSubdir")
    host <- field("RemoteHost")
    # Bare pak references always mean public GitHub. Native renv uses its
    # configured host and resolves an omitted ref to the default branch.
    if (native && identical(ref, "HEAD")) at <- "@HEAD"
    prefix <- if (!is.null(host) && (host != "api.github.com" ||
      (native && !identical(renv::config$github.host(), host)))) paste0("github@", host, "::")
    return(paste0(prefix, field("RemoteUsername"), "/", repo, if (!is.null(subdir)) paste0("/", subdir), at))
  }
  if (grepl("bioc", tolower(c(field("Source"), "")[[1L]]))) return(paste0("bioc::", name))
  if (type == "git" && .update_supported(record)) {
    subdir <- field("RemoteSubdir")
    return(paste0("git::", field("RemoteUrl"), if (!is.null(subdir)) paste0(":", subdir), at))
  }
  if (type == "url" && !is.null(field("RemoteUrl"))) return(field("RemoteUrl"))
  name
}

.update_git_location_matches <- function(record, d) {
  identical(d$RemoteType, "git") &&
    (is.null(record$RemoteType) || identical(record$RemoteType, "git")) &&
    !is.null(record$RemoteUrl) && identical(d$RemoteUrl, record$RemoteUrl) &&
    identical(d$RemoteSubdir, record$RemoteSubdir)
}

.update_github_location_matches <- function(record, d) {
  keys <- c("RemoteHost", "RemoteUsername", "RemoteRepo")
  identical(d$RemoteType, "github") &&
    (is.null(record$RemoteType) || identical(record$RemoteType, "github")) &&
    all(vapply(keys, function(k) !is.null(d[[k]]) && identical(d[[k]], record[[k]]), TRUE)) &&
    identical(d$RemoteSubdir, record$RemoteSubdir)
}

.update_target_args <- function(args_update, args_install) {
  args <- c(args_update, args_install)
  args[!duplicated(names(args))]
}

# The legacy installer reduces GitHub references to owner/package and
# cannot express generic Git references from an update lock.
.update_supported <- function(rec, staged = TRUE) {
  if (!is.null(rec$Path)) return(FALSE)
  if (identical(rec$Source, "GitHub")) {
    if (staged) return(TRUE)
    return(identical(renv::config$github.host(), "api.github.com") &&
             .update_scalar(rec$RemoteUsername, "^[A-Za-z0-9-]+$") &&
             !is.null(rec$RemoteRepo) && identical(rec$RemoteRepo, rec$Package) &&
             (is.null(rec$RemoteType) || identical(rec$RemoteType, "github")) &&
             (is.null(rec$RemoteHost) || identical(rec$RemoteHost, "api.github.com")) &&
             (is.null(rec$RemoteRef) || identical(rec$RemoteRef, "HEAD")) &&
             is.null(rec$RemoteSubdir) && is.null(rec$RemoteUrl) &&
             (is.null(rec$RemotePkgRef) ||
                identical(rec$RemotePkgRef, paste0(rec$RemoteUsername, "/", rec$Package))))
  }
  if (!is.null(rec$RemoteUsername)) return(FALSE)
  if (isTRUE(rec$Source %in% c("git", "Git"))) {
    return(staged && (is.null(rec$RemoteType) || identical(rec$RemoteType, "git")) &&
             .update_git_valid(rec))
  }
  if (!is.null(rec$RemoteUrl)) return(FALSE)
  if (identical(rec$Source, "Bioconductor")) return(TRUE)
  identical(rec$Source, "Repository") &&
    (is.null(rec$RemoteType) || isTRUE(rec$RemoteType %in% c("standard", "cran")))
}

.update_held <- function(records, selected, report, lock, staged = FALSE) {
  if (identical(getOption("renvvv.provider.type"), "binary")) {
    # renv builds source remotes even with type = "binary".
    supported <- vapply(records, function(rec) {
      identical(rec$Source, "Repository") && .update_supported(rec)
    }, FALSE)
    blocked <- names(records)[!supported]
    reason <- "Binary-only update requires a repository binary."
  } else {
    if (is.null(lock)) return(character())
    bioc <- lock$Bioconductor$Version
    repositories <- .policy_repositories(lock)
    blocked <- names(Filter(function(rec) {
      identical(rec$Source, "Bioconductor") &&
        (!isTRUE(grepl("^[0-9]+[.][0-9]+$", bioc)) ||
         is.na(.policy_record_repository(rec, repositories, bioc)))
    }, records))
    reason <- "Cannot verify the locked Bioconductor release or repository."
    unsupported <- names(records)[!vapply(records, .update_supported, FALSE, staged)]
    if (length(unsupported)) {
      blocked <- union(blocked, unsupported)
      reason <- "Cannot verify the locked package or dependency source for update."
    }
  }
  if (!length(blocked)) return(character())
  deps <- lapply(records, .policy_deps)
  held <- Filter(function(pkg) {
    any(.policy_pending(records, setdiff(names(records), pkg), deps) %in% blocked)
  }, selected)
  if (length(held)) {
    .strategy(reason, " Holding ", paste(held, collapse = ", "), ".")
    .provision_note(report, held, "held_back", reason)
  }
  if (staged) union(held, blocked) else held
}

.renv_update_recover <- function(lock_packages, selection, split_depth, github, non_github,
                                 skip, args_update, args_install, prefer_binaries, ncpus,
                                 details, lock = NULL, types = character()) {
  bioc <- lock$Bioconductor$Version
  args <- .update_target_args(args_update, args_install)
  args$lock <- FALSE
  # Resolve the target identically with or without details.
  args <- .provision_target_args(args)
  library <- args$library
  package_list <- .renv_lockfile_pkg_get(lock_packages)
  gh_names <- vapply(package_list$gh, .extract_pkg_name, character(1))
  selected <- c(if (non_github) c(package_list$regular, package_list$bioc), if (github) gh_names)
  # References keep each record's source and ref, so an absent remote is
  # installed from its recorded remote rather than resolved by name.
  references <- vapply(selected, function(name) {
    .recovery_update_reference(lock_packages[[name]], name, native = FALSE)
  }, character(1), USE.NAMES = FALSE)
  names(references) <- selected
  all_references <- c(package_list$regular, package_list$bioc, package_list$gh)
  report <- if (isTRUE(details)) {
    .provision_begin("update", all_references, lock_packages, library = library,
                     fallback = library, use_pak = selection$selected == "pak", input = lock)
  }
  names <- names(references)
  .provision_note(report, intersect(skip, names), "skipped", "Skipped, excluded or ignored.")
  disabled <- setdiff(vapply(all_references, .extract_pkg_name, character(1)), names)
  .provision_note(report, disabled, "skipped", "Source disabled.")
  .provision_note(report, intersect("renv", names), "skipped",
                  "The project renv pin is not updated.")
  active <- setdiff(names, c(skip, "renv"))
  held <- .update_held(lock_packages, active, report, lock, staged = TRUE)
  skip <- union(skip, held)
  review <- NULL
  if (length(types) || .policy_restricted()) {
    review <- .update_review(lock_packages, args, union(skip, c(disabled, "renv")), types)
    for (pkg in names(review$held)) {
      .provision_note(report, pkg, "held_back", review$held[[pkg]])
      .strategy("Holding ", pkg, ". ", review$held[[pkg]], ".")
    }
    skip <- union(skip, names(review$held))
  }
  references <- references[!names %in% skip]
  if (!is.null(report)) .provision_ensure_library(library)
  old <- options(renv.config.auto.snapshot = FALSE)
  if (!is.null(bioc)) {
    release <- options(renv.settings.bioconductor.version = bioc, renv.bioconductor.version = bioc)
    on.exit(options(release), add = TRUE)
  }
  on.exit(options(old), add = TRUE)
  .strategy("Stage updates and check sources and loadability before replacing installed packages.")
  remaining <- .with_fast_options(
    prefer_binaries = prefer_binaries, ncpus = ncpus,
    code = .recovery_update(references, selection, split_depth, library = library, args = args,
                     report = report, lockfile_packages = lock_packages, skip = skip, bioc = bioc,
                     review = review)
  )
  # Holds and unchanged packages bypass staged checks. Verify the final target.
  # A missing package fails usability. A cap alone cannot be violated
  # without an installation, whereas a required pin still needs evidence.
  library <- .provision_library(library)
  rules <- getOption("renvvv.package.policy")
  pinned <- names(rules$identities)
  # A retained newer client may import packages absent from its locked closure.
  deps <- character()
  if (length(setdiff(c(pinned, names(rules$limits)), active)) || isTRUE(rules$explicit_limit)) {
    deps <- .recovery_dependents_of(library, active, include_missing = TRUE)
    deps <- deps[!deps %in% rules$skip | deps %in% pinned]
  }
  inspect <- union(active, deps)
  inspect <- inspect[inspect %in% pinned | file.exists(file.path(library, inspect, "DESCRIPTION"))]
  failed <- inspect[!vapply(inspect, .policy_installed_ok, FALSE, library = library)]
  violations <- intersect(active, failed)
  if (any(failed %in% deps)) {
    for (pkg in setdiff(active, violations)) {
      blocked <- intersect(failed, .recovery_dependents_of(library, pkg, include_missing = TRUE))
      if (!length(blocked)) next
      violations <- c(violations, pkg)
      .provision_note(report, pkg, "policy_failure",
                      paste("Dependency violates package policy:", paste(blocked, collapse = ", ")))
    }
  }
  if (length(violations)) {
    remaining <- union(remaining, violations)
    unexplained <- Filter(function(pkg) is.null(report$notes[[pkg]]$policy_failure), violations)
    .provision_note(report, unexplained, "policy_failure",
                    "Installed package does not satisfy the required identity or movement limit.")
    cli::cli_alert_danger("Package policy not satisfied: {.pkg {violations}}")
  } else if (length(references) && !length(remaining)) {
    cli::cli_alert_success("All requested packages are installed and current.")
  }
  if (is.null(report)) {
    .strategy("Update finished. ", length(remaining), " requests still outstanding.")
    return(TRUE)
  }
  result <- .recovery_probe_rows(.provision_result(report), report$libraries)
  # Keep the usability assessment separate from a retained copy's policy failure.
  if (length(violations) || length(review$policy_failures)) {
    result$packages <- lapply(result$packages, function(row) {
      # A blocked candidate can leave a usable client satisfying all mandatory rules.
      blocked <- review$policy_failures[[row$package]]
      if (!is.null(blocked) && (row$package %in% violations ||
                                !identical(row$usability$loadability, "loadable"))) {
        row$policy_failure <- blocked
      }
      if (row$package %in% violations && row$outcome %in% c("already_current", "update_unavailable")) {
        row$outcome <- if (is.null(row$after)) "missing" else "failed_retained"
        row$reason <- row$policy_failure
      }
      row
    })
  }
  if (length(types) && result$status == "failed" &&
      all(vapply(result$packages, function(row) row$outcome %in% c("held_back", "skipped"), FALSE))) {
    result$status <- "partial"
  }
  if (length(report$native_reasons)) result$native_reasons <- report$native_reasons
  .backend_record(result, selection)
}
