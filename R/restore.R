.restore_closure <- function(roots, edges) {
  repeat {
    deps <- intersect(unique(unlist(edges[roots])), names(edges))
    next_roots <- union(roots, deps)
    if (identical(next_roots, roots)) return(roots)
    roots <- next_roots
  }
}

.restore_subset <- function(lock, packages, exclude) {
  if (!is.character(packages) || anyNA(packages) || any(!nzchar(packages)) ||
      (length(exclude) && (!is.character(exclude) || anyNA(exclude) || any(!nzchar(exclude))))) {
    stop("Supply non-empty package names as character vectors.", call. = FALSE)
  }
  missing <- setdiff(packages, names(lock$Packages))
  if (length(missing)) {
    stop("Packages absent from the lockfile: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if ("renv" %in% packages) stop("Use renv3_upgrade() to change the project renv pin.")
  roots <- setdiff(packages, exclude)
  edges <- lapply(lock$Packages, function(record) {
    required <- .deps_from_requirements_pkg(record)
    union(required, .extract_pkg_deps(record))
  })
  selected <- .restore_closure(roots, edges)
  # The worker and CLI always protect the project renv pin separately.
  exclude <- setdiff(exclude, "renv")
  list(type = "subset", requested = I(unique(packages)), roots = I(roots),
       dependencies = I(setdiff(selected, roots)), excluded = I(setdiff(exclude, selected)),
       required_exclusions = I(intersect(exclude, selected)))
}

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
#' @param git_sources Optional named character vector mapping Git packages to
#'   local checkout directories, relative to the selected project or absolute.
#'   The origin must match and the full locked commit must be available.
#'   Only the committed tree is used. No sibling directories are searched.
#' @param biocmanager_install Logical.
#'   If `TRUE`, Bioconductor packages will be installed using
#'   `BiocManager::install`; otherwise,
#'   `renv::install("bioc::<package_name>")` will be used.
#'   Default is `FALSE`.
#' @param prompt Logical. Whether to prompt for user confirmation during renv
#'   operations. Default is `FALSE`.
#' @param transactional Logical. `TRUE` requests a native transaction for
#'   each restore call. A later retry can succeed independently. For one
#'   transaction across the entire request, use [renv::restore()] directly.
#' @param args_restore List of arguments for `renv::restore()`. Use the
#'   top-level `prompt` and `transactional` arguments. Use `skip` to exclude
#'   packages. An `exclude` entry keeps independent packages out of retries,
#'   subject to renv's recursive dependency rules. Set `packages` to locked
#'   root names to restore just those roots and their transitive locked
#'   dependencies. Missing names are errors and `character()` selects nothing.
#'   Both `exclude` and `skip` remove roots. A dependency still required by
#'   another root is restored and listed in `scope$required_exclusions`.
#'   With `details = TRUE`, `scope` identifies the subset. A complete result
#'   covers only that subset. The project renv pin is checked separately
#'   when required and cannot be selected as a root.
#' @param args_install List. Arbitrary arguments to pass down to `renv::install()`
#'   when fallback installations occur. A `type` of `"source"` or `"binary"`
#'   also constrains staged acquisition. A binary-only miss stays unresolved.
#' @param prefer_binaries Logical. If `TRUE` (default), look for compatible
#'   binaries within the caller's repository and package type settings.
#'   On Linux, use `args_install = list(type = "source")` to request source,
#'   since the default `pkgType = "source"` also serves Linux binaries.
#' @param binary_policy Staged policy. The default `"exact_then_newer"` first
#'   attempts the locked set with normal splitting and recovery. Unresolved
#'   packages may then use compatible newer versions from the same origin.
#'   When a client needs a higher prerequisite version, recovery stages them
#'   together and checks working dependants before accepting the change.
#'   Substitutions include the requested and installed versions and the
#'   reason for upgrading a prerequisite. `"exact"` requires
#'   locked versions. `"exact_or_newer"` permits compatible newer installed,
#'   cached or binary versions from the same origin. Git pins remain exact.
#'   With these policies, `prefer_binaries = FALSE` skips binary discovery.
#'   The policy takes precedence over `prefer_cache` and `relaxed`. Leave
#'   `NULL` to preserve the original restore routes and their defaults.
#'   Requires renv with `restore(strict, retry)`. For both exact-first and
#'   exact-only restores the automatic backend can use cache-aware pak for
#'   eligible repository packages in the project lockfile. Native renv
#'   handles pinned archives, retries and compatible alternatives.
#' @param ncpus Integer or `NULL`. Number of CPUs for parallel source builds.
#'   When `NULL` (default), respects any existing `getOption("Ncpus")`,
#'   otherwise uses scheduler environment variables (`SLURM_CPUS_PER_TASK`,
#'   `PBS_NP`, `NSLOTS`, `MC_CORES`) or caps at `min(4L, cores - 1L)`.
#' @param use_pak Logical. If `TRUE` and the `pak` package is installed,
#'   temporarily enables `renv.config.pak.enabled`. Default is `FALSE`.
#'   Superseded by `backend`; supply one or the other.
#' @param relaxed Logical. If `TRUE`, run the staged restore in relaxed mode:
#'   also accept usable same-repository alternatives (cached or built in a
#'   disposable library) for records that cannot be restored exactly. Existing
#'   packages are never replaced. Substitutions and installed but incompatible
#'   packages are reported separately. Verified substitutions count as
#'   successes. Requires a lockfile in the staged restore's scope (see
#'   Details). Default is `FALSE`.
#' @param skip_incompatible Logical. With `relaxed = TRUE`, do not link an
#'   absent cached package whose hard dependencies are incompatible in the
#'   final library. This changes publication only, not what is built or
#'   cached, and never removes existing packages. Default is `FALSE`.
#' @param retain_installed Logical. Staged exact restore only. If `FALSE`
#'   (default), installed packages that are not exact (wrong version or
#'   repository, incompatible dependencies or not loadable) are replaced
#'   through staging, verification and rollback. If `TRUE`, they are kept and
#'   reported, as in a best-effort development environment. A relaxed restore
#'   always keeps installed packages.
#' @param split_depth Integer from 0 to 3. Maximum splits per branch after
#'   a recoverable native or pak batch failure. Default is `3`. Set to `0`
#'   to skip splitting and use individual native recovery.
#' @param prefer_cache Logical. If `TRUE`, avoid downloads by using the renv
#'   cache: a locked version that is in the cache (with the locked hash, when
#'   recorded) is restored as usual, linked from the cache; for a package
#'   whose locked version is not cached, the newest cached version is
#'   installed instead, as described in [renv3_install()]; packages with no
#'   cached version are restored as usual. The lockfile is not changed and
#'   substitutions are reported. Git pins stay with locked restore.
#'   Use `args_restore$project` to select a different project and its
#'   default library, or include `args_restore$library` to override that
#'   library. The restrictions in [renv3_install()] apply. Default is `FALSE`.
#' @inheritParams renv3_install
#'
#' @section Development defaults:
#' The newer-version policies check candidates against the versions selected
#' for their dependencies. For example, a newer cached vctrs can use a newer
#' rlang selected in the same pass. The planner revisits candidates when a
#' prerequisite changes. Publication still requires a compatible, loadable
#' dependency set. The second pass keeps Git pins and can move a verified
#' prerequisite only when needed to repair a blocked request. Strict restoration
#' keeps every locked identity.
#' Verified, permitted substitutions count toward `complete` and change
#' `lockfile_fidelity` to `different` when all pins can be assessed.
#'
#' Set `options(renvvv.restore_policy = "prefer_cache")` or set
#' `RENVVV_RESTORE_POLICY=prefer_cache` before starting R. The option wins.
#' Choose `"exact_then_newer"` (default), `"exact"`, `"exact_or_newer"` or `"prefer_cache"`.
#' Explicit `binary_policy`, `relaxed` or `prefer_cache` arguments override
#' these defaults. Applies to ordinary restores only. Neither prewarming nor
#' `renv::restore()` reads this setting.
#'
#' Lockfiles with versioned binary URLs from
#' [renv3_install_github_release_binary()] use native staged recovery.
#' These URLs remain exact even under the newer-version policy. Other
#' packages retain the selected policy. Use `binary_policy` instead
#' of `prefer_cache` or `relaxed` with these pins. This requires a compatible
#' machine and a trusted release host, as with native `renv::restore()`.
#' The catalogue and archive checksum are not rechecked.
#'
#' Repository records with a locked `SHA256` or `MD5sum` require staged
#' verification, even if a project cellar archive has since been removed.
#' Reuse requires evidence for every locked checksum. Keep the source
#' archive available to rebuild older installations. Use `binary_policy`
#' to select the restore policy for these records. The legacy `prefer_cache`
#' and `relaxed` switches and native transactions are unavailable here.
#'
#' @section Staged restore:
#' Supplying `backend` (or `relaxed = TRUE`) selects the staged restore when
#' every lockfile record is a repository package from a repository named in the
#' lockfile, with its locked dependencies also locked. Otherwise the standard
#' restore runs with the selected backend. Supplying a backend makes that
#' standard restore exact as well: packages renv could not restore are not
#' installed by name (which would give an unpinned version), and with
#' `details = TRUE` the status is `complete` only if every non-skipped locked
#' record is installed at its locked version and, where locked, commit,
#' except for verified repository alternatives allowed by `prefer_cache`.
#' Repository labels are not compared (the same build may be recorded as
#' `CRAN` or `RSPM`). Without a backend the legacy best-effort behaviour is
#' unchanged. The staged restore:
#'
#' * attempts the locked records in bulk in a staging library. Native recovery
#'   defers named failures and their dependents and retries independent work
#'   together. Pak can partition by repository metadata after solver failure.
#'   Otherwise unfinished batches are bisected up to `split_depth` times per
#'   branch before individual native recovery.
#' * publishes packages whose staged closure meets the selected
#'   version policy, comes from the locked repository and is dependency-compatible and loadable
#'   in a fresh R process, dependencies first, rolling back on failure;
#' * in exact mode (unless `retain_installed = TRUE`) also replaces installed
#'   packages that are not exact: the old entry is backed up, and the
#'   publication is rolled back unless the replaced packages, and every
#'   previously usable package depending on them, are usable afterwards;
#' * under a newer-version policy, allows a compatible prerequisite upgrade
#'   when needed by a requested client and verified with working dependants.
#' * preserves the lockfile and excludes unpinned fallbacks in exact mode.
#' * with `details = TRUE`, reports per package the final `recovery$state`,
#'   `publication` (`installed`, `replaced`, `retained`, `skipped`, `missing`), `origin`,
#'   cached versions, and `usability` with separate dependency compatibility,
#'   dependency provenance, namespace loadability and named issues.
#'
#' Staged attempts use `args_restore$repos`, then the effective
#' `renv::config$repos.override()`, then the lockfile repositories.
#' Supply named mirrors matching the lockfile. A conflicting pinned private
#' URL stops the operation before retrieval. Overrides apply in memory only.
#'
#' @return Invisibly returns `TRUE` by default, even after recoverable package
#'   failures. With `details = TRUE`, returns a [provisioning result][provisioning_results].
#'
#' @examples
#' \dontrun{
#' # Try exact pins before compatible newer versions
#' report <- renv3_restore(details = TRUE)
#' report$status
#' report$effective_backends
#' # Require the locked versions and skip dependency discovery
#' renv3_restore_exact()
#'
#' # Only restore non-GitHub packages
#' renv3_restore(skip = "myData")
#'
#' # Pass clean = FALSE to renv::restore
#' renv3_restore(args_restore = list(clean = FALSE))
#'
#' # Avoid downloads: use cached versions, the locked ones where available
#' renv3_restore(prefer_cache = TRUE)
#' }
#'
#' @export
#' @rdname renvvv_restore
#' @inheritParams renv3_policy
#' @aliases renvvv_restore
renv3_restore <- function(packages = NULL, exclude = NULL, skip = NULL,
                           biocmanager_install = FALSE,
                           prompt = FALSE,
                           transactional = FALSE,
                           args_restore = list(),
                           args_install = list(),
                           prefer_binaries = TRUE,
                           ncpus = NULL,
                           use_pak = FALSE,
                           prefer_cache = FALSE,
                           details = FALSE,
                           backend = NULL,
                           relaxed = FALSE,
                           skip_incompatible = FALSE,
                           split_depth = 3L,
                           retain_installed = FALSE,
                           binary_policy = NULL, git_sources = NULL,
                           policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  if (is.null(packages)) packages <- args_restore[["packages"]]
  nested <- !is.null(getOption("renvvv.package.policy"))
  scope <- NULL
  defaults <- missing(binary_policy) && missing(prefer_cache) && missing(relaxed) &&
      !isTRUE(skip_incompatible) && missing(use_pak) && !isTRUE(transactional) && !isTRUE(biocmanager_install) &&
      (missing(backend) || !is.null(backend))
  if (defaults) {
    preference <- getOption("renvvv.restore_policy", Sys.getenv("RENVVV_RESTORE_POLICY", "exact_then_newer"))
    if (identical(preference, "prefer_cache")) {
      prefer_cache <- TRUE
    } else if (identical(preference, "exact_then_newer")) {
      if (!length(setdiff(names(args_restore), c("project", "library", "lockfile", "repos",
                                                 "packages", if (!is.null(packages)) "exclude"))))
        binary_policy <- preference
    } else if (identical(preference, "exact_or_newer")) {
      binary_policy <- preference
    } else if (!identical(preference, "exact")) {
      stop("renvvv.restore_policy / RENVVV_RESTORE_POLICY must be exact_then_newer, exact, exact_or_newer or prefer_cache.")
    }
  }
  first <- identical(binary_policy, "exact_then_newer")
  if (!first) .policy_validate(binary_policy)
  if (!is.null(binary_policy)) {
    prefer_cache <- relaxed <- skip_incompatible <- FALSE
  }
  if (missing(backend) && missing(use_pak)) backend <- "auto"
  backend <- .backend_args(backend, use_pak, !missing(use_pak))
  control_reason <- .check_operation_controls("restore", transactional, args_restore,
    args_install = args_install, backend = backend, use_pak = use_pak)
  if (!is.null(control_reason) && is.null(backend)) backend <- "native"
  if ((isTRUE(relaxed) || !is.null(binary_policy)) && is.null(backend)) backend <- if (isTRUE(use_pak)) "pak" else "native"
  .scope_profile(args_restore$project)
  # Check the caller's path before replacing it with a disposable mirror or
  # release plan. An unreadable explicit lock must never select the default.
  if (is.character(args_restore$lockfile)) args_restore <- .provision_target_args(args_restore)
  lock <- if (!is.null(packages) || !is.null(args_restore$lockfile)) .recovery_lock(args_restore) else
    tryCatch(.recovery_lock(args_restore), error = function(e) NULL)
  rules <- .operation_policy("restore", args_restore$project, args_restore$library, lock,
                             policy, packages, exclude, skip, limit, pins, limits,
                             strict = identical(binary_policy, "exact"))
  old_rules <- options(renvvv.package.policy = rules)
  on.exit(options(old_rules), add = TRUE)
  if (!nested) {
    packages <- rules$packages
    if (is.null(packages) && length(rules$exclude)) packages <- setdiff(names(lock$Packages), "renv")
    exclude <- rules$exclude
  }
  skip <- union(skip, rules$skip)
  # Both ordinary exact recovery and cache-first restore retain project renv.
  # Its skip alone need not force the binary planner.
  retained <- if (isTRUE(prefer_cache) || (defaults && identical(preference, "exact"))) "renv"
  if (.policy_restricted(rules, retained)) {
    if (isTRUE(transactional) || isTRUE(prefer_cache) || isTRUE(biocmanager_install)) {
      stop("Package constraints require staged restoration.")
    }
    if (is.null(binary_policy)) binary_policy <- "exact"
    if (is.null(backend)) backend <- "native"
  }
  exclude <- union(exclude, args_restore[["exclude"]])
  if (is.null(packages)) skip <- union(skip, exclude)
  if (!is.null(packages)) {
    scope <- .restore_subset(lock, packages, union(skip, exclude))
    selected <- c(scope$roots, scope$dependencies)
    lock$Packages <- lock$Packages[selected]
    .strategy("Restoring a subset only. ", length(scope$roots), " roots and ",
              length(scope$dependencies), " locked dependencies.")
    if (length(scope$required_exclusions)) {
      .strategy("Still required as dependencies: ", paste(scope$required_exclusions, collapse = ", "), ".")
    }
    if (!length(selected)) {
      args_restore <- .provision_target_args(args_restore)
      if (!isTRUE(details)) return(invisible(TRUE))
      result <- .provision_result(.provision_begin("restore", character(),
        library = args_restore$library, use_pak = use_pak, input = lock))
      result$scope <- scope
      return(invisible(.provision_assess(result)))
    }
    # Keep optional fields and DESCRIPTION Remotes outside the selected lock closure.
    old_scope <- options(renv.settings.package.dependency.fields = .strong_fields,
                         renv.config.install.remotes = FALSE)
    on.exit(options(old_scope), add = TRUE)
  }
  if (!is.null(scope)) skip <- union(rules$skip, setdiff(skip, scope$required_exclusions))
  input <- lock
  lock <- .policy_apply_pins(lock)
  lock <- .restore_repositories(lock, .repository_override(args_restore$repos), skip)
  if (length(rules$identities)) .policy_check_repositories(lock, setdiff(names(lock$Packages), skip))
  local <- .local_sources(args_restore$project, lock, git_sources)
  if (length(local)) {
    if (isTRUE(prefer_cache) || isTRUE(relaxed) || isTRUE(skip_incompatible)) {
      stop("Local sources require staged exact or exact_or_newer restoration.")
    }
    if (is.null(binary_policy)) binary_policy <- "exact"
    if (is.null(backend)) backend <- "native"
    # Keep the original arguments until activation and target validation.
    attr(lock, "renvvv.local") <- local
  }
  # Keep native support for other original renv sources
  # outside the binary planner. Explicit policies retain their own checks.
  configured_exact <- defaults && identical(preference, "exact") && identical(backend, "auto")
  supported <- length(local) > 0L || !any(vapply(lock$Packages, function(rec) {
    !is.null(rec$Path) || !(isTRUE(rec$Source %in% c("Repository", "Bioconductor")) ||
                            .policy_git(rec) || .policy_release_url(rec))
  }, FALSE))
  if (defaults && (first || configured_exact) && !supported && !.policy_restricted(rules)) {
    binary_policy <- NULL
    first <- configured_exact <- FALSE
  }
  active <- setdiff(names(lock$Packages), skip)
  release_urls <- any(vapply(lock$Packages[active], .policy_release_url, FALSE))
  pinned <- names(Filter(.policy_archive_pinned, lock$Packages))
  checksums <- length(pinned) > 0L &&
    any(pinned %in% .policy_pending(lock$Packages, skip))
  if (checksums || release_urls) {
    if (isTRUE(prefer_cache) || isTRUE(relaxed) || isTRUE(skip_incompatible)) {
      stop(if (checksums) "Locked repository checksums" else "Locked binary release URLs",
           " require staged restoration. Use binary_policy instead of prefer_cache, relaxed or skip_incompatible.",
           call. = FALSE)
    }
    if (is.null(binary_policy)) binary_policy <- "exact"
    if (is.null(backend)) backend <- if (isTRUE(use_pak)) "pak" else "native"
    if (checksums) args_restore$exclude <- NULL
  }
  # Keep ordinary exact-only restores on the verified route when an
  # override or type constraint prevents native archive resolution.
  if (is.null(binary_policy) && !is.null(backend) && !isTRUE(transactional) &&
      !isTRUE(relaxed) && !isTRUE(prefer_cache) && !isTRUE(biocmanager_install) &&
      !is.null(lock) &&
      !length(setdiff(names(args_restore), c("project", "library", "lockfile", "repos",
                                           "packages", "exclude"))) &&
      (!is.null(.repository_override(args_restore$repos)) || !is.null(.provider_type(args_install$type))) &&
      supported && is.null(.recovery_blocker(lock, "exact"))) {
    binary_policy <- "exact"
    args_restore$exclude <- NULL
  }
  use_cache <- isTRUE(prefer_cache) && .recovery_cache_enabled(args_restore$project)
  count <- length(setdiff(names(lock$Packages), c("renv", skip)))
  provider_opts <- .provider_options(c(args_restore, args_install["type"]),
                                     staged = !is.null(binary_policy) && !isTRUE(transactional),
                                     locked = TRUE)
  on.exit(options(provider_opts), add = TRUE)
  .strategy_start(
    if (is.null(lock)) "Restoring packages" else
      paste("Restoring", count, if (count == 1L) "package" else "packages"),
    args_restore$project, args_restore$library, args_restore$lockfile,
    if (first) "Exact first. Retry unresolved requests with compatible prerequisites." else
      if (identical(binary_policy, "exact_or_newer")) "Compatible newer versions allowed immediately." else
      if (use_cache) "Prefer cached versions, including older alternatives." else
      if (isTRUE(relaxed)) "Allow compatible alternatives and keep installed packages." else
      if (!is.null(backend)) "Exact versions only. No substitutions." else
        "Try locked versions, then retry individual failures.",
    if (is.null(binary_policy)) .strategy_package_type(),
    " Preserve the lockfile.", lock = lock
  )
  # Population builds an in-memory lock including discovered dependencies.
  pak_population <- identical(binary_policy, "exact_or_newer") &&
    !is.null(attr(lock, "renvvv.population", exact = TRUE))
  # Exact restores still require the project's own lock for delegation. The
  # project pak pin itself is restored by native renv, never by the tool.
  pak_exact <- (first || identical(binary_policy, "exact") || configured_exact) &&
    is.null(args_restore$lockfile) &&
    any(vapply(lock$Packages[setdiff(active, c("R", "renv", "pak"))], function(rec) {
      identical(rec$Source, "Repository") && is.null(rec$Path) && !.policy_git(rec)
    }, FALSE))
  native_reason <- if (!is.null(control_reason)) {
    control_reason
  } else if (length(local)) {
    "the project supplies local sources or cellar archives"
  } else if (checksums) {
    "locked archive checksums require verification"
  } else if (release_urls) {
    "preserve locked binary release URLs"
  } else if (identical(backend, "auto")) {
    if (!.recovery_cache_enabled(args_restore$project)) {
      "the renv cache is disabled"
    } else if (.recovery_copy_cache(args_restore$library)) {
      "renv cache links are disabled"
    } else .backend_session_reason(prefer_binaries)
  }
  if (pak_population && !is.null(native_reason)) {
    .strategy("Skipping isolated renv because ", native_reason, ".")
  }
  if (!is.null(backend) && is.null(native_reason)) {
    delegated <- .backend_delegate("restore", backend, environment())
    if (!is.null(delegated)) {
      if (is.list(delegated) && !is.null(scope)) delegated$scope <- scope
      return(invisible(delegated))
    }
  }
  if (!is.null(scope)) args_restore[c("packages", "exclude")] <- NULL
  if (isTRUE(prefer_cache)) {
    if (identical(backend, "auto") && use_cache) native_reason <- "prefer_cache uses its own cache installer"
    args_restore <- .provision_target_args(args_restore)
    # The project selects the lock and default library. Validate all other options.
    cache_args <- args_restore
    cache_args$project <- NULL
    .check_cache_options(
      transactional = transactional,
      args_restore = cache_args,
      args_install = args_install
    )
    if (!is.null(args_install$library) && is.null(args_restore$library)) {
      stop("Specify args_restore$library when setting args_install$library.")
    }
    args_install$project <- args_restore$project
    args_install$library <- args_restore$library
  }

  # Sanitize to prevent overriding core arguments
  args_restore[c("packages", "prompt", "transactional")] <- NULL
  args_install[c("packages", "prompt")] <- NULL

  .check_renv()
  .ensure_cli()
  # An explicitly supplied project or lockfile is used as given, not the
  # project in the working directory.
  explicit <- !is.null(args_restore$project) || !is.null(args_restore$lockfile)
  if (!explicit) .check_renv_activation()
  if (is.null(scope) && !length(local) && (release_urls || !is.null(.repository_override()))) args_restore$lockfile <- lock

  # Native renv can rewrite the shared bootstrap using the active profile's pin.
  # Keep the script selected by init or an explicit upgrade, even on an error.
  project <- args_restore$project
  if (is.null(project)) project <- renv::project(default = getwd())
  root <- .project_renv_root(project)
  activate <- file.path(root, "activate.R")
  if (file.exists(activate)) {
    read_script <- function() {
      if (.recovery_is_link(root) || .recovery_is_link(activate) || dir.exists(activate)) {
        stop("Unsafe linked project activation path.")
      }
      if (file.exists(activate)) readBin(activate, "raw", file.size(activate))
    }
    original <- read_script()
    on.exit(if (!identical(original, read_script())) writeBin(original, activate), add = TRUE)
  }

  selection <- NULL
  if (!is.null(backend)) {
    args_restore <- .provision_target_args(args_restore)
    if (is.null(scope) && !length(local)) lock <- .policy_apply_pins(.recovery_lock(args_restore))
    lock_packages <- names(lock$Packages)
    selection <- if (!is.null(native_reason)) {
      list(requested = backend, selected = "native", reason = native_reason)
    } else .backend_select(backend, lock_packages)
    if (!is.null(native_reason)) .strategy_backend(selection)
    if (!is.null(binary_policy)) {
      if (!(first || pak_exact || pak_population) || !is.null(getOption("renvvv.provider.type")) ||
          !is.null(.recovery_blocker(lock, "exact"))) {
        selection <- .policy_backend(selection)
      }
    }
    staged <- .recovery_restore(
      selection, relaxed = relaxed, skip_incompatible = skip_incompatible,
      split_depth = split_depth, skip = skip, non_github = TRUE,
      prefer_cache = prefer_cache, transactional = transactional,
      args_restore = args_restore, ncpus = ncpus, details = details,
      retain_installed = retain_installed, binary_policy = binary_policy,
      prefer_binaries = prefer_binaries, lock = lock, input = input
    )
    if (!is.null(staged)) {
      if (is.list(staged)) staged$scope <- scope
      return(invisible(staged))
    }
    if (selection$selected == "pak" && "pak" %in% lock_packages) {
      selection$selected <- "native"
      selection$reason <- "the project pins pak, which renv's pak backend does not restore"
      .strategy_backend(selection)
    }
  }

  if (checksums) stop("Locked repository checksums require staged restoration.", call. = FALSE)
  .check_standard_pin(lock)
  # Also protect transitive requests on cache misses and native retries.
  if ("renv" %in% rules$skip) args_restore$exclude <- union(args_restore$exclude, "renv")
  # Keep the ordinary cache-miss fallback even when renv disables cache lookups.
  prefer_cache <- use_cache
  # Resolve targets the same way with or without details.
  args_restore <- .provision_target_args(args_restore)
  if (!is.null(scope)) {
    explicit <- TRUE
    args_restore$lockfile <- lock
  }
  if (is.null(args_install$library) && is.null(args_install$project)) {
    args_install$library <- args_restore$library
    args_install$project <- args_restore$project
  }
  args_install <- .provision_target_args(args_install)
  if (identical(selection$selected, "pak") && !isTRUE(prefer_cache)) {
    tools <- tempfile("renvvv-tools-")
    on.exit(.recovery_cleanup(tools), add = TRUE)
    args_restore$library <- .backend_pak_libraries(args_restore$library, TRUE, tools)
    args_install$library <- .backend_pak_libraries(args_install$library, TRUE, tools)
  }

  result <- .with_backend(selection$selected, .with_fast_options(
    prefer_binaries = prefer_binaries,
    ncpus = ncpus,
    use_pak = use_pak,
    {
      cli::cli_h1("Starting renv environment restoration")

      lockfile_list_pkg <- if (isTRUE(details) || explicit) {
        .provision_lockfile(args_restore)
      } else {
        .renv_lockfile_read_pkgs()
      }
      package_list <- .renv_lockfile_pkg_get(lockfile_list_pkg)
      report <- if (isTRUE(details)) {
        .provision_begin(
          "restore", unlist(package_list, use.names = FALSE), lockfile_list_pkg,
          library = args_restore$library,
          fallback = args_install$library, use_pak = use_pak,
          repositories = unlist(lock$R$Repositories), input = input
        )
      }
      .renv_restore_or_update_impl(
        package_list = package_list,
        non_github = TRUE,
        github = TRUE,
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
        cache_allowed = if (!is.null(scope)) selected,
        report = report,
        exact = !is.null(selection) || !is.null(scope)
      )
      cli::cli_h1("renv environment restoration completed")
      if (is.null(report)) {
        TRUE
      } else {
        checked <- .recovery_probe_rows(.provision_result(report), report$libraries)
        if (is.null(selection)) checked else .provision_exact_status(checked, prefer_cache)
      }
    }
  ))
  if (is.list(result)) result$scope <- scope
  invisible(.backend_record(result, selection))
}

#' @export
renvvv_restore <- renv3_restore
