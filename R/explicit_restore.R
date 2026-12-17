#' Populate a project library or restore exact pins
#'
#' Use `renv3_populate()` for a new or already initialised project. It
#' restores any lockfile with `exact_or_newer`, allowing compatible upgrades
#' and refusing downgrades. It then scans the project for dependencies
#' missing from a stale lockfile. `renv3_restore_relaxed()` is an alias.
#' All three functions are also available with the `renvvv_` prefix.
#'
#' `renv3_restore_exact()` requires a lockfile, skips discovery and requests
#' the staged `exact` policy. It tries cache-aware pak for eligible repository
#' packages in the project lockfile and uses native renv for pinned archives,
#' unsupported records and recovery. An explicit `lockfile` uses native renv.
#' It can replace existing versions to restore the pins. Both policies
#' preserve Git pins and leave lockfiles alone.
#'
#' With no project lockfile, relaxed restoration calls [renvvv_init()] with
#' `snapshot = FALSE`. This initialises the project and may add renv startup
#' files. An explicitly requested lockfile must always exist.
#'
#' @param project Project directory. Defaults to the working directory.
#' @param library Optional target library. Initialisation without a lockfile
#'   requires the default project library.
#' @param lockfile Optional lockfile path or parsed lockfile. Defaults to
#'   the project's active profile.
#' @param packages Optional locked root names for exact restore. See
#'   [renv3_restore()] for subset scope and dependency handling.
#' @param exclude Root names to omit from exact restore. Required dependencies
#'   can still be restored.
#' @param scan Check DESCRIPTION version requirements, including the active
#'   profile's `Config/renv/profiles/<profile>/dependencies` field, and
#'   discover dependencies absent from the lockfile using
#'   [renv::dependencies()]. Discovery respects the project's ignored
#'   packages. If renv reports a parse problem, readable files still
#'   contribute requests and the report records an incomplete scan.
#'   Use `FALSE` to limit restoration to the lockfile
#'   or initialise a bare project when there is none. Newly discovered
#'   repository packages and their hard dependencies are considered in memory
#'   using installed packages, the renv cache and the lockfile's repository
#'   indexes. Named Git Remotes are resolved individually with [renv::record()]
#'   in memory. A failed source blocks its hard dependents. The additional
#'   pass may upgrade a repository prerequisite to meet a project or
#'   client minimum. A failed replacement leaves working packages intact.
#' @param bioc Optional Bioconductor release, for example `"3.20"`. Only
#'   population and its relaxed alias can request an in-memory migration.
#'   By default the locked release is preserved. An explicit change requires
#'   an existing lockfile and a compatible release. Git pins stay fixed.
#' @inheritParams renv3_restore
#' @inheritParams renv3_init
#' @return Invisibly, a provisioning result by default. `scan$selected` lists
#'   the DESCRIPTION fields, source files or explicit extras responsible for
#'   each direct discovery. For a scanned
#'   lockfile, `scan$requested` lists additional direct dependencies,
#'   `scan$planned` lists provisional records including transitive dependencies
#'   and `scan$unresolved` explains discovery failures. `scan$stale` reports
#'   locked versions outside the project's DESCRIPTION requirements. The
#'   `bioconductor` report records explicit release changes. See `packages` for
#'   actual outcomes. A required missing project renv pin is recovered only
#'   at its exact identity, into an empty destination. `renv_pin` describes
#'   that attempt. If DESCRIPTION requires renv directly, the scan also
#'   checks that it loads from the target library, even without a lockfile.
#'   `scan$discovery_issues` keeps failures found before version checks.
#'   `scan$version_only` is true when only version checks prevented completion.
#'   Additions make the result a development environment,
#'   never an exact restore. With `details = FALSE`, invisibly returns
#'   `TRUE` after the attempt, even on partial success.
#' @examples
#' \dontrun{
#' result <- renv3_populate()
#' result$status
#' renv3_restore_exact()
#' renv3_restore_relaxed(scan = FALSE)
#' }
#' @inheritParams renv3_policy
#' @export
renv3_populate <- function(project = getwd(), library = NULL, lockfile = NULL,
                            prefer_binaries = TRUE, ncpus = NULL, details = TRUE,
                            scan = TRUE, bioc = NULL, dev = FALSE, extra = character(),
                            packages = NULL, exclude = NULL, skip = NULL,
                            policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  .provision_project(project)
  .scope_profile(project)
  if (!is.logical(scan) || length(scan) != 1L || is.na(scan)) {
    stop("scan must be TRUE or FALSE.", call. = FALSE)
  }
  .check_discovery(dev, extra, scan)
  path <- if (is.null(lockfile)) renv::paths$lockfile(project = project) else lockfile
  input <- if (is.list(path)) path else if (file.exists(path)) renv::lockfile_read(path)
  rules <- .operation_policy("populate", project, library, input, policy, packages,
                             exclude, skip, limit, pins, limits)
  old_rules <- options(renvvv.package.policy = rules)
  on.exit(options(old_rules), add = TRUE)
  if (is.null(lockfile) && is.null(input)) {
    if (!is.null(bioc)) stop("Bioconductor migration requires a lockfile.")
    if (!is.null(library)) stop("Initialisation requires the default project library.")
    .strategy("No lockfile. Initialising project infrastructure without taking a snapshot.")
    result <- renvvv_init(project = project, packages = if (!scan) character(),
                          snapshot = FALSE, dev = dev, extra = extra, prefer_binaries = prefer_binaries,
                          ncpus = ncpus, details = details)
    if (!scan || (isTRUE(details) && !is.null(result$scan$stale))) return(invisible(result))
    return(.populate_finish(result, details, .populate_requirements(project, NULL, dev),
                            renv::paths$library(project = project)))
  }
  args <- .provision_target_args(list(project = project, library = library, lockfile = lockfile))
  input <- .recovery_lock(args)
  args$lockfile <- .restore_repositories(input)
  .strategy_start("Populating the project", project, args$library, lockfile,
                  "Allow compatible newer versions immediately. Preserve Git pins and the lockfile.",
                  if (scan) " Then scan for missing dependencies.", lock = args$lockfile)
  .populate_locked(args, prefer_binaries, ncpus, details, scan, bioc, dev, extra, input = input)
}

.populate_locked <- function(args, prefer_binaries, ncpus, details, scan, bioc, dev, extra,
                             backend = "auto", input = args$lockfile) {
  force(input)
  project <- args$project
  old <- options(renvvv.strategy.started = TRUE)
  on.exit(options(old), add = TRUE)
  rules <- getOption("renvvv.package.policy")
  available <- args$lockfile$Packages
  missing <- setdiff(names(input$Packages), names(available))
  if (length(missing)) available <- c(available, input$Packages[missing])
  requirements <- if (scan) .populate_requirements(project, input, dev, resolve_remotes = TRUE)
  args$lockfile$Packages <- .policy_records(args$lockfile$Packages, rules)
  if ("renv" %in% names(requirements$remotes$specs)) attr(args$lockfile, "renvvv.lockless") <- NULL
  release <- .populate_bioc(args$lockfile, bioc)
  unavailable <- release$report$unavailable
  original <- args$lockfile$Packages[c(names(release$report$substitutions), names(unavailable))]
  args$lockfile <- release$lock
  pin <- .populate_renv(args$lockfile, args$library, project,
                        skip = union(rules$skip, requirements$remotes$held),
                        project_requires = isTRUE(requirements$renv))
  # Carry the original requests into the shared reporter, never into renv.
  if (!isTRUE(details) || identical(input, args$lockfile)) input <- NULL
  attr(args$lockfile, "renvvv.population") <- list(original = original, pin = pin, input = input,
                                                   unavailable = unavailable)
  if (scan) {
    attr(args$lockfile, "renvvv.discovery") <- list(locked = TRUE, constraints = requirements$constraints)
  }
  result <- renvvv_restore(
    args_restore = args, binary_policy = "exact_or_newer", skip = requirements$remotes$held,
    backend = backend, prefer_binaries = prefer_binaries, ncpus = ncpus, details = details
  )
  if (isTRUE(details) && !is.null(release$report)) result$bioconductor <- release$report
  if (!scan) return(invisible(result))
  args$lockfile <- release$lock
  remaining <- setdiff(names(available), names(args$lockfile$Packages))
  if (length(remaining)) args$lockfile$Packages <- c(args$lockfile$Packages, available[remaining])
  .populate_discover(args, requirements, pin, result, prefer_binaries, ncpus, details, dev, extra, backend)
}

.populate_discover <- function(args, requirements, pin, result, prefer_binaries, ncpus, details,
                               dev = FALSE, extra = character(), backend = "auto",
                               init_plan = NULL, split_depth = 3L) {
  # Isolate the locked restore from solver repairs triggered by new packages.
  # Only a verified minimum can authorise a prerequisite replacement.
  project <- args$project
  lock <- args$lockfile
  restored <- names(.policy_records(lock$Packages, getOption("renvvv.package.policy")))
  if (!.recovery_cache_enabled(project)) {
    old <- options(renv.config.cache.enabled = FALSE)
    on.exit(options(old), add = TRUE)
  }
  .strategy("Scanning for missing dependencies and unmet version requirements.")
  scan <- function(resolve = FALSE, discovered = NULL) {
    tryCatch(.restore_scan(project, lock, args$library, dev, extra, requirements$remotes,
                           resolve, discovered, restored),
             error = function(e) list(unresolved = c(scan = conditionMessage(e))))
  }
  worker <- NULL
  if (.policy_restricted()) .strategy("Checking package constraints before acquiring discovery requests.")
  plan <- if (is.null(init_plan)) scan(identical(backend, "auto") && !.policy_restricted()) else init_plan
  if (!is.null(plan$discovered)) {
    worker_requests <- plan$requested
    stage <- tempfile("renvvv-discovery-")
    on.exit(.recovery_cleanup(stage), add = TRUE)
    worker <- .backend_delegate("install", "auto", list(init_misses = TRUE, lock = lock), list(
      packages = plan$requested, repos = plan$repos, details = TRUE, ncpus = ncpus,
      split_depth = split_depth,
      prefer_binaries = prefer_binaries, args_install = list(project = project, library = stage)
    ))
    if (is.null(worker) && !is.null(init_plan)) return(NULL)
    if (!is.null(worker)) {
      backend <- "native"
      if (!isTRUE(worker$pin_rollback) && length(plan$repos) == 1L) {
        plan$records <- .scan_staged(stage, plan, lock, args$library)
      }
      if (!length(plan$records)) {
        .strategy("Checking incomplete or incompatible worker results with native discovery.")
      }
    }
    if (!length(plan$records)) plan <- scan(discovered = plan$discovered)
  }
  extra <- plan
  upgrades <- extra$upgrades
  deps <- requirements$constraints
  for (i in which(deps$operator %in% c(">=", ">"))) {
    pkg <- deps$package[i]
    record <- lock$Packages[[pkg]]
    have <- .pkg_installed_version(pkg, args$library)
    if (is.null(record) && !is.na(have)) record <- extra$records[[pkg]]
    if (pkg %in% requirements$remotes$held || !.upgradeable(record)) next
    if (is.na(have) || !.recovery_version_ok(have, deps$operator[i], deps$version[i])) {
      upgrades[[pkg]] <- .upgrade_bound(upgrades[[pkg]], list(
        package = pkg, client = "DESCRIPTION", operator = deps$operator[i], version = deps$version[i]))
    }
  }
  if (length(extra$records) || length(upgrades)) {
    .strategy("Adding ", length(extra$records), " development requests without snapshotting.")
    # Reach through the full lock only from accepted discoveries. A locked
    # dependency may have been outside the initial root selection.
    args$lockfile$Packages <- c(lock$Packages, extra$records)
    reached <- character()
    if (length(extra$records) && length(setdiff(names(lock$Packages), restored))) {
      closure <- .restore_subset(args$lockfile, names(extra$records), character())
      reached <- setdiff(closure$dependencies, restored)
    }
    args$lockfile$Packages <- args$lockfile$Packages[c(restored, reached, names(extra$records))]
    # A newly discovered client can be the first package to require project renv.
    added <- c(reached, names(extra$records))
    clients <- .populate_renv_clients(args$lockfile$Packages[added])
    if (length(clients)) {
      if (is.null(pin)) {
        pin <- .populate_renv(args$lockfile, args$library, project,
                              skip = restored)
      } else {
        pin$dependents <- union(pin$dependents, clients)
      }
      if (isTRUE(details)) result$renv_pin <- pin
    }
    attr(args$lockfile, "renvvv.population") <- list(pin = pin, attempts = worker$attempt_log)
    # A selected client can introduce another minimum during planning.
    attr(args$lockfile, "renvvv.discovery") <- list(
      roots = names(extra$records), constraints = deps,
      restored = setdiff(restored, requirements$remotes$held))
    attr(args$lockfile, "renvvv.upgrades") <- upgrades
    additions <- renvvv_restore(
      args_restore = args, binary_policy = "exact_or_newer",
      skip = union(setdiff(restored, names(upgrades)), requirements$remotes$held),
      backend = backend, retain_installed = TRUE,
      prefer_binaries = prefer_binaries, ncpus = ncpus, details = details
    )
    if (isTRUE(details)) {
      if (!is.null(worker)) {
        fields <- c("selected_backend", "requested_backend", "backend_reason", "provisioner", "versions")
        additions[fields] <- worker[fields]
        additions$elapsed <- additions$elapsed + worker$elapsed
      }
      additions$packages <- Filter(function(row) {
        row$package %in% added ||
          (row$outcome == "substituted" && row$recovery$publication %in% c("installed", "replaced"))
      }, additions$packages)
      changed <- intersect(restored, vapply(additions$packages, `[[`, "", "package"))
      result$packages <- Filter(function(row) !row$package %in% changed, result$packages)
      # Provisional requests are not lockfile matches. Keep their attempt
      # identifiers distinct from those of the locked restore.
      additions$packages <- lapply(additions$packages, function(row) {
        if (row$package %in% names(extra$records)) {
          row[c("lockfile", "lockfile_match", "fidelity")] <- list(NULL)
        }
        if (length(row$attempt_ids)) row$attempt_ids <- I(paste0("scan:", row$attempt_ids))
        row
      })
      additions$attempt_log <- lapply(additions$attempt_log, function(event) {
        event$id <- paste0("scan:", event$id)
        event
      })
      result <- .init_merge(result, additions)
      # The additions pass saw the latest target, including any new dependencies.
      attr(result, "target_checks") <- attr(additions, "target_checks")
      if (!is.null(additions$timings)) {
        for (key in names(additions$timings)) {
          result$timings[[key]] <- sum(result$timings[[key]], additions$timings[[key]])
        }
      }
      if (length(changed) && result$status == "failed") result$status <- "partial"
    }
  }
  if (isTRUE(details) && !length(extra$records) && !length(upgrades) && !is.null(worker)) {
    worker$packages <- list()
    result <- .init_merge(result, worker)
  }
  if (isTRUE(details)) {
    # A worker's rows describe its disposable library. Report unresolved
    # requests against the target so later merges and load checks see them.
    if (!is.null(worker)) extra$missing <- setdiff(worker_requests, names(extra$records))
    result <- .remote_failures(result, extra, args$library)
  }
  if (identical(pin$action, "blocked") &&
      (requirements$renv || !is.null(getOption("renvvv.package.policy")$identities[["renv"]]))) {
    extra$unresolved["renv"] <- pin$reason
  }
  .populate_finish(result, details, requirements, args$library, extra)
}

.populate_versions <- function(requirements, library, base = .recovery_base_packages(),
                               unresolved = NULL) {
  stale <- requirements$stale
  deps <- requirements$constraints
  for (i in seq_len(nrow(deps))) {
    pkg <- deps$package[i]
    have <- if (pkg == "R") as.character(getRversion()) else
      .pkg_installed_version(pkg, c(library, if (pkg %in% base) .Library))
    if (!is.null(stale[[pkg]])) stale[[pkg]]$installed <- have
    if (is.na(have) || !isTRUE(.recovery_version_ok(have, deps$operator[i], deps$version[i]))) {
      actual <- if (is.na(have)) "it is missing" else paste("the installed version is", have)
      reason <- paste("DESCRIPTION requires", pkg, deps$operator[i], deps$version[i], "but", actual)
      if (pkg %in% names(unresolved)) reason <- paste(reason, unresolved[[pkg]], sep = ". ")
      unresolved[pkg] <- reason
    }
  }
  list(stale = stale, unresolved = unresolved)
}

.populate_finish <- function(result, details, requirements, library, extra = NULL) {
  issues <- extra$unresolved
  if (is.null(extra) && isTRUE(details)) issues <- unlist(result$scan$discovery_issues)
  if (!is.null(requirements$description_issue)) issues["DESCRIPTION"] <- requirements$description_issue
  # Without a lockfile, initialisation leaves renv to the project bootstrap.
  if (is.null(extra) && requirements$renv && !.populate_renv_usable(library)) {
    issues["renv"] <- "Missing or unusable in the final library."
  }
  # Retained project renv has no ordinary package row, even when explicitly pinned.
  rules <- getOption("renvvv.package.policy")
  pins <- setdiff(names(rules$identities), rules$skip)
  if ("renv" %in% pins && !"renv" %in% names(issues) &&
      dir.exists(file.path(library, "renv")) && !.policy_snapshot_ok("renv", library)) {
    issues["renv"] <- "Project renv does not satisfy the required identity."
  }
  remotes <- unique(names(requirements$remotes$specs))
  scan <- .populate_versions(requirements, library, .populate_base(remotes), issues)
  for (pkg in names(scan$unresolved)) {
    cli::cli_alert_warning("Unresolved {pkg}: {scan$unresolved[[pkg]]}")
  }
  if (isTRUE(details)) {
    if (!is.null(extra)) scan <- c(list(requested = extra$requested, planned = names(extra$records)), scan)
    if (length(remotes)) scan$remote_packages <- remotes
    scan$selected <- if (is.null(extra)) result$scan$selected else extra$selected
    if (length(issues)) scan$discovery_issues <- as.list(issues)
    if (length(scan$unresolved) && identical(result$status, "complete")) {
      if (!length(issues)) scan$version_only <- TRUE
      result$status <- "partial"
    }
    for (pkg in intersect(names(scan$unresolved), pins)) {
      if (!.policy_snapshot_ok(pkg, library)) {
        result$policy_failures[[pkg]] <- "Could not verify the required package identity."
      }
    }
    result$scan <- scan
    result <- .provision_assess(result)
    # Install failures live in the package rows, outside the discovery report.
    .strategy("Population ", result$status, ".",
              if (length(scan$planned)) paste0(" Additional packages planned: ", length(scan$planned), "."),
              if (length(scan$unresolved)) paste0(" Discovery or version issues: ", length(scan$unresolved), "."))
  }
  invisible(result)
}

#' @rdname renv3_populate
#' @export
renv3_restore_relaxed <- renv3_populate

#' @rdname renv3_populate
#' @export
renv3_restore_exact <- function(project = getwd(), library = NULL, lockfile = NULL,
                                 prefer_binaries = TRUE, ncpus = NULL, details = TRUE,
                                 packages = NULL, exclude = NULL, skip = NULL,
                                 git_sources = NULL, policy = NULL, limit = NULL,
                                 limits = NULL, pins = NULL) {
  args <- list(project = project, library = library)
  args$packages <- packages
  args$lockfile <- lockfile
  renvvv_restore(
    args_restore = args, git_sources = git_sources,
    packages = packages, exclude = exclude, skip = skip,
    policy = policy, limit = limit, limits = limits, pins = pins,
    binary_policy = "exact", prefer_binaries = prefer_binaries,
    ncpus = ncpus, details = details
  )
}

#' @rdname renv3_populate
#' @export
renvvv_populate <- renv3_populate

#' @rdname renv3_populate
#' @export
renvvv_restore_relaxed <- renv3_restore_relaxed

#' @rdname renv3_populate
#' @export
renvvv_restore_exact <- renv3_restore_exact

# The active profile can impose a higher minimum than the root DESCRIPTION.
# A locked Git commit can be exact and still be too old for the project.
.populate_requirements <- function(project, lock, dev = FALSE, resolve_remotes = FALSE) {
  desc <- tryCatch(.snapshot_description(project, "explicit"), error = identity)
  description_issue <- NULL
  unreadable <- inherits(desc, "error")
  if (unreadable) {
    description_issue <- "Could not read a single valid project DESCRIPTION record."
    desc <- NULL
  }
  deps <- .project_description_deps(desc, Sys.getenv("RENV_PROFILE"), dev)
  malformed <- anyNA(deps$package)
  direct <- deps[deps$package %in% .policy_roots(deps$package[!is.na(deps$package)]), , drop = FALSE]
  renv <- "renv" %in% direct$package
  deps <- direct[!is.na(direct$operator) & nzchar(direct$operator), ]
  invalid <- is.na(numeric_version(deps$version, strict = FALSE))
  if (malformed || any(invalid)) {
    description_issue <- "Invalid dependency declaration in project DESCRIPTION."
    deps <- deps[!invalid, ]
  }
  stale <- list()
  for (i in seq_len(nrow(deps))) {
    pkg <- deps$package[i]
    version <- lock$Packages[[pkg]]$Version
    if (length(version) != 1L) next
    if (isTRUE(.recovery_version_ok(version, deps$operator[i], deps$version[i]))) next
    stale[[pkg]] <- list(locked = version, operator = deps$operator[i], required = deps$version[i])
    .strategy("Stale lockfile. ", pkg, " ", version, " does not meet the DESCRIPTION requirement ",
              if (deps$operator[i] == ">=") "of at least " else "for version ", deps$version[i], ".")
  }
  # Status and version-only checks must not resolve remote metadata.
  remotes <- if (resolve_remotes) {
    if (unreadable) list(ambiguous = TRUE) else .remote_plan(project, desc, lock)
  }
  list(renv = renv, direct = direct, constraints = deps, stale = stale,
       description_issue = description_issue, remotes = remotes)
}

.restore_scan <- function(project, lock, library, dev = FALSE, extra = character(),
                          remotes = .remote_plan(project, .snapshot_description(project, "explicit"), lock),
                          resolve = FALSE, discovered = NULL, restored = names(lock$Packages)) {
  library <- .provision_library(library)
  scan <- if (is.null(discovered)) {
    .discover_dependencies(project, library = library, dev = dev, extra = extra)
  } else discovered
  deps <- scan$deps
  issues <- if (!is.null(scan$issue)) c(scan = scan$issue)
  # A bundled recommendation can only satisfy a compatible project bound.
  if (is.null(scan$project_packages)) {
    bounded <- deps[nzchar(deps$Require), , drop = FALSE]
    scan$project_packages <- Filter(function(pkg) {
      !.init_satisfies(.pkg_installed_version(pkg, .Library),
                       bounded[bounded$Package == pkg, , drop = FALSE])
    }, intersect(bounded$Package, .snapshot_recommended()))
  }
  base <- .populate_base(c(names(remotes$specs), scan$project_packages))
  protected <- c(names(lock$Packages), base, "renv", "R")
  requested <- setdiff(deps$Package, protected)
  # Seed unresolved names before walking the graph. A client cannot turn
  # a rejected direct constraint into an unconstrained transitive request.
  rejected <- setdiff(scan$rejected, protected)
  reached <- intersect(remotes$held, restored)
  failed <- remotes$conflicts
  blocked <- setdiff(remotes$held, failed)
  unresolved <- character()
  unresolved[remotes$conflicts] <- .remote_guidance
  unresolved[rejected] <- "Invalid version requirement."
  unresolved[blocked] <- "Unresolved hard dependency."
  finish <- function(records = list()) {
    # Keep every conflict available to block newly discovered clients, but
    # report only the affected part of the selected dependency graph.
    outside <- setdiff(remotes$held, reached)
    if (length(outside)) {
      held <- lock$Packages[remotes$held]
      outside <- setdiff(outside, .policy_pending(held, outside))
      unresolved <- unresolved[!names(unresolved) %in% outside]
      failed <- setdiff(failed, outside)
      blocked <- setdiff(blocked, outside)
    }
    list(requested = requested, records = records, unresolved = c(issues, unresolved),
         selected = scan$selected, failed = failed, blocked = blocked)
  }
  if (isTRUE(remotes$ambiguous)) issues["Remotes"] <- .remote_guidance
  if (!length(requested) || isTRUE(remotes$ambiguous)) return(finish())
  repos <- .recovery_scope(list(R = lock$R), required = TRUE)
  repos <- repos[!grepl("/container-binaries/|/__linux__/", repos)]
  if (!length(repos)) stop("No source repository in the lockfile.")
  # Let the worker solve a cold batch before reading a source index. Local
  # candidates and special sources need the existing identity-aware planner.
  if (resolve && !length(rejected) && !length(remotes$specs) && !length(unresolved) &&
      length(repos) == 1L && !identical(.recovery_scope(lock), FALSE) &&
      !"pak" %in% c(requested, names(lock$Packages)) &&
      all(grepl("^[A-Za-z][A-Za-z0-9.]*$", requested)) &&
      all(deps$Require %in% c("", ">=", ">")) &&
      .recovery_cache_enabled(project) && !.recovery_copy_cache(library) &&
      is.null(.backend_session_reason(TRUE)) &&
      all(.recovery_absent(file.path(library, requested))) &&
      !any(vapply(renv::paths$cache(), function(cache) {
        any(dir.exists(file.path(cache, requested)))
      }, FALSE))) {
    return(c(finish(), list(discovered = scan, repos = repos)))
  }
  # The isolated worker cannot see configured archives. Keep them local
  # through the same staged restore that protects the project renv.
  cellar <- NULL
  if (isTRUE(attr(lock, "renvvv.lockless")) && !.policy_restricted() &&
      !length(remotes$specs) && any(nzchar(Sys.getenv(c("RENV_PATHS_CELLAR", "RENV_PATHS_LOCAL"))))) {
    database <- get0("renv_cellar_database", asNamespace("renv"), inherits = FALSE)
    if (is.function(database)) cellar <- tryCatch(database(project), error = function(e) NULL)
  }
  index <- NULL
  records <- list()
  pending <- requested
  checked <- setdiff(union(restored, remotes$held), "renv")
  upgrades <- list()
  while (length(pending)) {
    pkg <- pending[1L]
    pending <- pending[-1L]
    if (!grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg)) stop("Invalid scanned package name.")
    constraints <- which(deps$Package == pkg & nzchar(deps$Require))
    acceptable <- function(version) {
      grepl("^[0-9]+([.-][0-9]+)+$", version) &&
        all(vapply(constraints, function(i) {
          isTRUE(.recovery_version_ok(version, deps$Require[i], deps$Version[i]))
        }, FALSE))
    }
    remote <- pkg %in% names(remotes$specs)
    if (remote) {
      specs <- remotes$specs[names(remotes$specs) == pkg]
      record <- remotes$resolved[[pkg]]
      if (is.null(record)) record <- .remote_record(project, specs, pkg)
      if (length(specs) != 1L || is.null(record)) {
        failed <- c(failed, pkg)
        unresolved[pkg] <- .remote_guidance
        next
      }
      candidate <- list(desc = record)
    } else {
      candidate <- .scan_cached(pkg, library, repos, lock$Bioconductor$Version, acceptable)
      if (is.null(candidate) && pkg %in% cellar$Package) {
        candidate <- .scan_cellar(pkg, cellar, acceptable)
      }
    }
    if (is.null(candidate)) {
      if (is.null(index)) {
        index <- tryCatch(utils::available.packages(repos = repos, type = "source"),
                          error = function(e) {
                            .strategy("Source index unavailable. Continuing with local candidates.")
                            matrix(character(), 0L, 0L)
                          })
      }
      if (pkg %in% rownames(index)) {
        row <- index[pkg, ]
        pos <- match(row["Repository"], utils::contrib.url(repos, type = "source"))
        if (!is.na(pos)) candidate <- list(desc = row, repo = names(repos)[pos])
      }
    }
    if (is.null(candidate)) {
      unresolved[pkg] <- "No verified local candidate or matching repository entry."
      next
    }
    desc <- candidate$desc
    version <- desc[["Version"]]
    if (!acceptable(version)) {
      if (remote) failed <- c(failed, pkg)
      unresolved[pkg] <- "Candidate does not satisfy the project version requirement."
      next
    }
    hard <- .policy_deps(desc)
    required <- hard$package
    if (anyNA(required)) {
      unresolved[pkg] <- "Invalid hard dependency declaration."
      next
    }
    # A malformed declaration alone is an incomplete scan. Only report a
    # failed package when another request actually needs that dependency.
    failed <- union(failed, intersect(required, rejected))
    reached <- union(reached, intersect(required, remotes$held))
    conflicts <- Filter(function(i) {
      have <- .pkg_installed_version(required[i], library)
      is.na(have) || (nzchar(hard$operator[i]) &&
        !.recovery_version_ok(have, hard$operator[i], hard$version[i]))
    }, which(required %in% checked))
    # A resolved Git client keeps its verified commit. Only its repository
    # prerequisites may move, and publication still requires the staged client.
    if (length(conflicts) && all(vapply(conflicts, function(i) {
      hard$operator[i] %in% c(">=", ">") && .upgradeable(lock$Packages[[required[i]]]) &&
        !required[i] %in% remotes$held
    }, FALSE))) {
      for (i in conflicts) {
        upgrades[[length(upgrades) + 1L]] <- list(
          package = required[i], client = pkg, candidate = version,
          operator = hard$operator[i], version = hard$version[i])
      }
    } else if (length(conflicts)) {
      if (any(required[conflicts] %in% remotes$held)) blocked <- union(blocked, pkg)
      unresolved[pkg] <- paste("Incompatible or missing locked dependency", required[conflicts[1L]])
      next
    }
    if (!is.null(candidate$path)) {
      record <- list(Package = pkg, Version = version, Source = "Local", Path = candidate$path)
    } else if (!remote) {
      record <- list(Package = pkg, Version = version, Source = "Repository", Repository = candidate$repo)
    }
    record$Requirements <- required
    records[[pkg]] <- record
    pending <- union(pending, setdiff(required, c(protected, names(records), names(unresolved))))
  }
  repeat {
    clients <- names(Filter(function(record) any(record$Requirements %in% names(unresolved)), records))
    if (!length(clients)) break
    if (length(failed)) blocked <- union(blocked, clients)
    unresolved[clients] <- "Unresolved hard dependency."
    records[clients] <- NULL
  }
  result <- finish(records)
  for (request in upgrades) {
    if (!request$client %in% names(records)) next
    pkg <- request$package
    result$upgrades[[pkg]] <- .upgrade_bound(result$upgrades[[pkg]], request)
  }
  result
}

.scan_cellar <- function(pkg, cellar, acceptable) {
  entries <- cellar[cellar$Package == pkg & endsWith(cellar$Path, ".tar.gz"), , drop = FALSE]
  versions <- numeric_version(entries$Version, strict = FALSE)
  for (i in order(versions, decreasing = TRUE, na.last = NA)) {
    if (!acceptable(entries$Version[i])) next
    tmp <- tempfile("renvvv-cellar-")
    if (!dir.create(tmp, mode = "0700")) stop("Cannot stage cellar metadata.")
    path <- normalizePath(entries$Path[i], winslash = "/")
    desc <- tryCatch(.source_description(path, pkg, tmp), error = function(e) NULL,
                     finally = unlink(tmp, recursive = TRUE))
    if (identical(unname(desc["Version"]), entries$Version[i])) return(list(desc = desc, path = path))
  }
}

.scan_cached <- function(pkg, library, repos, bioc, acceptable) {
  record <- list(Package = pkg, Version = "0.0", Source = "Repository")
  installed <- file.path(library, pkg)
  installed_desc <- .recovery_description(installed, pkg)
  cached <- NULL
  for (name in names(repos)) {
    matches <- function(desc, path) {
      acceptable(unname(desc["Version"])) && .policy_origin(desc, record, repos[[name]], bioc, path)
    }
    if (!is.null(installed_desc) && matches(installed_desc, installed)) {
      return(list(desc = installed_desc, repo = name))
    }
    if (is.null(cached)) cached <- .recovery_cache_candidates(record)
    for (entry in cached) {
      if (matches(entry$desc, entry$path)) return(list(desc = entry$desc, repo = name))
    }
  }
}

# Treat installed metadata as a proposal. Native recovery checks the actual
# cache entries, dependency versions and loadability before publication.
.scan_staged <- function(stage, plan, lock, library) {
  # pak also creates _cache inside the installation library.
  packages <- list.files(stage, pattern = "^[A-Za-z][A-Za-z0-9.]*$")
  if (!all(plan$requested %in% packages) ||
      any(packages %in% c("pak", "renv", names(lock$Packages))) ||
      any(!.recovery_absent(file.path(library, packages)))) return(NULL)
  deps <- plan$discovered$deps
  allowed <- c(packages, setdiff(.recovery_base_packages(), names(lock$Packages)), "R")
  records <- list()
  for (pkg in packages) {
    path <- file.path(stage, pkg)
    if (!.recovery_package_destination(path, pkg)) return(NULL)
    desc <- read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
    version <- unname(desc["Version"])
    record <- list(Package = pkg, Version = version, Source = "Repository",
                   Repository = names(plan$repos)[1L], Requirements = .policy_deps(desc)$package)
    if (!isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", version)) ||
        !.init_satisfies(version, deps[deps$Package == pkg & nzchar(deps$Require), ]) ||
        !.policy_origin(desc, record, plan$repos[[1L]], NULL, path) ||
        any(!record$Requirements %in% allowed)) return(NULL)
    records[[pkg]] <- record
  }
  records[.restore_closure(plan$requested, lapply(records, `[[`, "Requirements"))]
}
