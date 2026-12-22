#' Set up a development project and snapshot verified packages
#'
#' Initialise a new project if needed, optionally upgrade its renv pin,
#' restore locked packages with exact-first recovery, discover missing
#' dependencies, optionally update packages and verify the resulting library.
#' The exact and development phases share their work. Verified installs
#' do not need a second restore. The project renv is separate from the
#' provisioning worker used for cache-aware pak.
#'
#' @param project Project directory. Defaults to the working directory.
#' @param library Optional target library for an existing lockfile. Initialising
#'   and upgrading use the project's default library.
#' @param upgrade Leave the project pin alone by default. Use `TRUE` or
#'   `"stable"` for the latest released renv, `"main"` for rstudio/renv on
#'   GitHub, or a release version. Only this step may change an existing renv pin.
#' @param update If `TRUE`, run [renv3_update()] after population.
#' @param snapshot Write verified project packages to the selected lockfile by default.
#'   Setup installs and verifies `dev` and `extra` requests. New records follow
#'   the project's renv snapshot type and `snapshot.dev` setting. An implicit
#'   snapshot includes project dependencies and their required dependencies.
#'   A tool requested only as an extra stays out of that snapshot.
#'   Preserve unresolved records and report outstanding requirements even
#'   when a partial setup writes a lockfile. A partial result does not
#'   guarantee a reproducible restore. Set to `FALSE` to skip this step.
#' @param repos Optional named repositories for initialisation, upgrade and
#'   update. Restoration uses the project's recorded origins.
#' @inheritParams renv3_populate
#' @inheritParams renv3_restore
#' @return Invisibly, the overall status, selected paths, named `phases` and
#'   effective backends. Check `phases$verify` for outstanding requirements.
#'   If an update resolves the only version shortfall, the population phase
#'   retains that history and setup can finish with status `"complete"`.
#'   Permitted substitutions can succeed. `environment_status` reflects final
#'   verification. `lockfile_fidelity` compares with the input pins before
#'   any upgrade or snapshot. See [provisioning_results] for `policy_compliance`
#'   and `snapshot_outcome`.
#'   `snapshot` indicates that verified records were written or already
#'   current. See `phases$snapshot` for the write flag and reason.
#'   With `details = FALSE`, returns invisible `TRUE` after the attempt
#'   and raises an error if snapshot publication fails.
#' @examples
#' \dontrun{
#' renv3_setup()
#' renv3_setup(upgrade = "main", update = TRUE)
#' }
#' @export
#' @rdname renvvv_setup
#' @inheritParams renv3_policy
#' @aliases renvvv_setup
renv3_setup <- function(project = getwd(), library = NULL, upgrade = NULL, update = FALSE,
                        repos = NULL, details = TRUE, prefer_binaries = TRUE, ncpus = NULL,
                        dev = FALSE, extra = character(), snapshot = TRUE,
                         packages = NULL, exclude = NULL, skip = NULL,
                         policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  .check_discovery(dev, extra)
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  if (!is.logical(update) || length(update) != 1L || is.na(update)) stop("update must be TRUE or FALSE.")
  if (!is.logical(snapshot) || length(snapshot) != 1L || is.na(snapshot)) stop("snapshot must be TRUE or FALSE.")
  if (isTRUE(upgrade)) upgrade <- "stable"
  if (identical(upgrade, FALSE)) upgrade <- NULL
  if (!is.null(upgrade)) {
    .upgrade_version(upgrade)
    if (!is.null(library)) stop("Upgrade requires the default project library.")
  }
  .upgrade_repos(repos)
  profile <- .scope_profile(project)
  path <- renv::paths$lockfile(project = project)
  if (snapshot) baseline <- .setup_lock_state(path)
  if (!file.exists(path) && !is.null(library)) stop("Initialisation requires the default project library.")
  if (!is.null(upgrade)) .upgrade_check(project)
  allow_system <- is.null(library)
  recommended <- .snapshot_recommended()
  target <- .provision_target_args(list(project = project, library = library))
  library <- target$library <- .provision_library(target$library)
  .strategy_start("Setting up the project", project, library, path,
    if (!file.exists(path)) "Initialise as needed. ",
    if (!is.null(upgrade)) paste0("Upgrade project renv to ", upgrade, ". "),
    "Try exact pins before compatible alternatives. Discover missing dependencies. ",
    if (update) "Update packages. ", "Verify the final library. ",
    if (snapshot) "Snapshot verified packages and retain outstanding pins." else "Skip the final snapshot.")
  opts <- options(renv.config.auto.snapshot = FALSE, renvvv.restore_policy = "exact_then_newer",
                  renvvv.strategy.started = TRUE)
  on.exit(options(opts), add = TRUE)
  if (!is.null(repos)) {
    previous <- options(repos = repos)
    on.exit(options(previous), add = TRUE)
  }
  input <- if (file.exists(path)) renv::lockfile_read(path)
  # Check every requested phase before the first project write. Keep limits
  # anchored to the same original state throughout this setup.
  init <- !file.exists(path) && !file.exists(file.path(.project_renv_root(project), "activate.R"))
  operations <- c(if (init) "init", if (!is.null(upgrade)) "upgrade", "restore", "populate",
                  if (update) "update", if (snapshot) "snapshot")
  anchors <- .policy_anchors(input, library)
  rules <- stats::setNames(lapply(operations, function(phase) {
    .operation_policy(c("setup", phase), project, library, input, policy, packages,
                      exclude, skip, limit, pins, limits, anchors = anchors)
  }), operations)
  if (!is.null(upgrade)) {
    # Retain the tightest explicit renv protection across the requested phases.
    caps <- vapply(rules, function(rule) {
      .upgrade_protection(rule, upgrade)
      if ("renv" %in% names(rule$limits)) rule$limits[["renv"]] else
        if (rule$explicit_limit) rule$limit else "major"
    }, "")
    upgrade_rules <- rules[[which.min(match(caps, .rule_caps))]]
    if (init && !is.null(anchors$renv) && upgrade %in% c("stable", "main")) {
      upgrade_rules$upgrade_record <- .upgrade_resolve(project, upgrade, repos, upgrade_rules)
    }
  }
  old_rules <- options(renvvv.package.policy = rules$restore)
  on.exit(options(old_rules), add = TRUE)
  phases <- list()
  if (init) {
    options(renvvv.package.policy = rules$init)
    phases$init <- renv3_init(project, packages = character(), snapshot = FALSE, details = TRUE)
  }
  if (!is.null(upgrade)) {
    .strategy("Upgrading project renv to ", upgrade, " before installing packages.")
    options(renvvv.package.policy = upgrade_rules)
    phases$upgrade <- renv3_upgrade(project, upgrade, repos)
    if (snapshot) baseline <- .setup_lock_state(path)
  }
  original <- if (!is.null(upgrade) && file.exists(path)) renv::lockfile_read(path) else input
  lock <- .restore_repositories(original)
  options(renvvv.package.policy = rules$populate)
  requirements <- .populate_requirements(project, lock, dev, resolve_remotes = !is.null(lock))
  # Compare locally without sending environment values to workers or results.
  same_context <- if (!update) .setup_context()
  verify_opts <- options(renvvv.setup.verify = same_context,
                         renvvv.setup.recommended = if (allow_system) recommended else character())
  on.exit(options(verify_opts), add = TRUE)
  if (!is.null(lock)) {
    # A locked runtime dependency on renv must be met by the project, never by the worker.
    options(renvvv.package.policy = rules$restore)
    selected <- setdiff(names(.policy_records(lock$Packages, rules$restore)), rules$restore$skip)
    pin <- .populate_renv(lock, library, project, project_requires = requirements$renv,
                          skip = setdiff(names(lock$Packages), selected))
    .strategy("Restoring locked packages. Retry unresolved requests with compatible prerequisites.")
    roots <- if (.policy_scoped(rules$restore)) {
      setdiff(.policy_roots(names(lock$Packages), rules$restore), "renv")
    }
    phases$restore <- renv3_restore(args_restore = target, packages = roots, skip = c("renv", requirements$remotes$held),
                                   details = TRUE,
                                   prefer_binaries = prefer_binaries, ncpus = ncpus)
    if (!is.null(pin)) phases$restore$renv_pin <- pin
    if (isTRUE(pin$native_attempted)) {
      phases$restore$effective_backends <- I(union("renv", phases$restore$effective_backends))
    }
    options(renvvv.package.policy = rules$populate)
    # Discovery excludes locked names, including roots selected only for population.
    population <- .policy_records(lock$Packages, rules$populate)
    # A restore can establish loadability without satisfying a more specific
    # population rule. Reuse a shared root only if that rule is met.
    shared <- intersect(selected, names(population))
    recheck <- shared[!vapply(shared, .policy_snapshot_ok, FALSE, library = library)]
    pending <- setdiff(names(population), c(setdiff(selected, recheck), "renv",
                                            rules$populate$skip, requirements$remotes$held))
    initial <- if (length(pending)) {
      if (is.null(pin)) {
        pin <- .populate_renv(lock, library, project, skip = setdiff(names(lock$Packages), pending))
      }
      plan <- lock
      plan$Packages <- population
      attr(plan, "renvvv.population") <- list(pin = pin)
      renv3_restore(args_restore = c(target, list(lockfile = plan)), binary_policy = "exact_or_newer",
                    skip = setdiff(names(population), pending), retain_installed = !length(recheck),
                    prefer_binaries = prefer_binaries, ncpus = ncpus, details = TRUE)
    } else {
      .provision_result(.provision_begin("populate", character(), library = library, use_pak = FALSE))
    }
    initial$operation <- "populate"
    phases$populate <- .populate_discover(c(target, list(lockfile = lock)), requirements, pin,
                                         initial, prefer_binaries, ncpus, TRUE, dev, extra)
  }
  if (!is.null(repos) && (is.null(lock) || update)) {
    # Apply explicit repositories only after locked restoration and discovery.
    repo_opts <- options(renv.config.repos.override = repos, renvvv.provision.keep_repos = TRUE)
    on.exit(options(repo_opts), add = TRUE)
  }
  if (is.null(lock)) {
    phases$populate <- renv3_populate(project, prefer_binaries = prefer_binaries, ncpus = ncpus,
                                      dev = dev, extra = extra)
    phases$populate$operation <- "populate"
  }
  evidence <- attr(phases$populate, "target_checks")
  attr(phases$populate, "target_checks") <- NULL
  if (!is.null(phases$restore)) {
    if (!length(phases$populate$scan$planned) && !length(phases$populate$packages)) {
      evidence <- attr(phases$restore, "target_checks")
    }
    attr(phases$restore, "target_checks") <- NULL
  }
  if (update) {
    options(renvvv.package.policy = rules$update)
    .strategy("Updating project packages without changing the renv pin or taking a snapshot.")
    args <- target
    added <- phases$populate$scan$planned
    missing_override <- is.null(lock) && nzchar(Sys.getenv("RENV_PATHS_LOCKFILE"))
    if (missing_override) {
      # Setup permits an absent override. Standalone update requires explicit locks to exist.
      lock <- args$lockfile <- list(Packages = .update_installed_records(target))
    } else if (length(added)) {
      installed <- .update_installed_records(target)
      lock$Packages <- c(lock$Packages, installed[intersect(added, names(installed))])
      args$lockfile <- lock
    }
    if (!is.null(lock) && !length(setdiff(names(lock$Packages), "renv"))) {
      .strategy("No project packages to update. Skipping the provisioning worker.")
      phases$update <- .provision_result(.provision_begin("update", character(), library = library,
                                                         use_pak = FALSE))
    } else {
      if (!is.null(repos)) {
        .strategy("Use the supplied update repositories in the current session.")
      }
      phases$update <- renv3_update(args_update = args, args_install = target,
                                   skip = c("renv", phases$populate$scan$remote_packages, requirements$remotes$held),
                                   backend = if (missing_override) "native" else "auto",
                                   prefer_binaries = prefer_binaries, ncpus = ncpus, details = TRUE)
    }
  }
  # Snapshot settings may select installed tools outside this run's install requests.
  inventory <- character()
  snapshot_roots <- NULL
  type <- renv::settings$snapshot.type(project = project)
  snapshot_dev <- is.function(renv::settings$snapshot.dev) && renv::settings$snapshot.dev(project = project)
  if (dir.exists(library) && (snapshot_dev || type %in% c("all", "custom"))) {
    snapshot_roots <- tryCatch(.setup_snapshot_roots(project, library, type, snapshot_dev), error = identity)
    # A selection error belongs to publication. Still verify the requested environment.
    if (!inherits(snapshot_roots, "error")) {
      installed <- if (type == "all") snapshot_roots else {
        intersect(snapshot_roots, .snapshot_requests(project, library, NULL, "all", FALSE))
      }
      desc <- if (is.null(requirements$description_issue)) .snapshot_description(project, "all")
      ignored <- c(renv::settings$ignored.packages(project = project), .snapshot_self(project, desc))
      inventory <- .policy_roots(setdiff(installed, c("renv", ignored)), rules$populate)
    }
  }
  phases$verify <- .setup_verify(phases, library, requirements, evidence,
                                 is.null(original) && dir.exists(file.path(library, "renv")),
                                 recommended, allow_system, inventory)
  if (!is.null(input)) {
    # A late discovery can reach a locked dependency outside the original
    # restore scope. Update-only requests also have an input identity.
    compared <- c(selected, pending)
    for (phase in phases[c("populate", "update")]) for (row in phase$packages) {
      if (!identical(row$outcome, "skipped")) compared <- c(compared, row$package)
    }
    input$Packages <- input$Packages[intersect(names(input$Packages), compared)]
  }
  fidelity <- .setup_fidelity(input, phases, library)
  if (snapshot) {
    options(renvvv.package.policy = rules$snapshot)
    sources <- if (!is.null(repos) && update) repos else .policy_repositories(lock)
    phases$snapshot <- .setup_snapshot(project, library, path, baseline, original, phases$verify,
                                       sources, snapshot_roots)
    .strategy(phases$snapshot$reason)
    if (phases$snapshot$status == "failed" && !isTRUE(details)) stop(phases$snapshot$reason)
  }
  status <- vapply(phases, `[[`, "", "status")
  # Population can repair restore requests, and update can repair either phase.
  # Final verification rechecks DESCRIPTION bounds and preserves discovery failures.
  if (phases$verify$status == "complete") {
    for (phase in c("restore", if (update) "populate")) {
      prior <- phases[[phase]]
      if (is.null(prior) || prior$status == "complete") next
      rows <- Filter(function(row) row$outcome != "skipped", prior$packages)
      requests <- vapply(rows, `[[`, "", "package")
      if ((length(requests) || isTRUE(prior$scan$version_only)) &&
          all(requests %in% phases$verify$packages_verified)) {
        status[phase] <- "complete"
      }
    }
  }
  status <- if (all(status == "complete")) "complete" else if (phases$verify$status == "failed") "failed" else "partial"
  if (identical(phases$snapshot$status, "failed")) status <- "failed"
  publication <- phases$snapshot
  outcome <- if (is.null(publication)) "skipped" else if (publication$status != "complete") {
    publication$status
  } else if (publication$written) "written" else "unchanged"
  result <- .provision_assess(list(operation = "setup", status = status, phases = phases,
                                   fidelity = fidelity$report),
                              phases$verify$status, fidelity$summary, outcome)
  result$policy_sources <- lapply(rules, `[[`, "sources")
  status <- result$status
  used <- unique(as.character(unlist(lapply(phases, `[[`, "effective_backends"))))
  .strategy("Setup ", status, ". Verified ", phases$verify$verified, " of ", phases$verify$checked,
            " packages.", if (status != "complete") " Review outstanding requirements before relying on this lockfile.")
  if (length(phases$verify$unresolved)) {
    .strategy("Outstanding requirements:")
    for (pkg in names(phases$verify$unresolved)) {
      reason <- phases$verify$unresolved[[pkg]]
      # Keep the strategy protocol free of raw installer messages and URLs.
      .strategy(pkg, ": ", gsub(">=", "at least", reason, fixed = TRUE))
    }
  }
  if (interactive() && !identical(normalizePath(library, mustWork = FALSE), .libPaths()[1L])) {
    .strategy("The setup library is not first in .libPaths(). This session may use different packages.",
              if (allow_system) " Run renv::load() in the target project and profile before checking status.")
  }
  invisible(if (isTRUE(details)) c(result, list(project = project,
    library = library, lockfile = path, profile = profile,
    effective_backends = I(used), snapshot = isTRUE(publication$current))) else TRUE)
}

#' @export
renvvv_setup <- renv3_setup

# Use the input lock even when setup explicitly upgrades renv or snapshots
# the final library. Only compare pins in scope for this setup.
.setup_fidelity <- function(input, phases, library) {
  pins <- input$Packages
  if (!"renv" %in% c(phases$verify$packages_verified, names(phases$verify$unresolved))) {
    pins$renv <- NULL
  }
  rows <- list()
  for (phase in phases) for (row in phase[["packages"]]) {
    if (!identical(row$outcome, "skipped")) rows[[row$package]] <- row
  }
  evidence <- lapply(pins, function(pin) {
    pkg <- pin$Package
    row <- rows[[pkg]]
    if (!is.null(row$fidelity) && identical(row$lockfile, .provision_identity(pin))) return(row$fidelity)
    .fidelity_package(pin, .provision_description(pkg, library), file.path(library, pkg), input)
  })
  report <- .fidelity_report(evidence, input$R$Version, input$Bioconductor$Version)
  extra <- setdiff(phases$verify$packages_verified, names(pins))
  summary <- if (is.null(input)) "not_applicable" else if (length(extra)) "different" else
    .fidelity_label(report$package_identity)
  list(summary = summary, report = report)
}

.setup_context <- function() {
  current <- function() {
    env <- Sys.getenv()
    list(directory = getwd(), variables = env[order(names(env))])
  }
  initial <- current()
  pak <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  function(restore_backend = FALSE) {
    # .with_backend() also scopes the choice outside .recovery_run().
    if (restore_backend) {
      if (is.na(pak)) Sys.unsetenv("RENV_CONFIG_PAK_ENABLED") else Sys.setenv(RENV_CONFIG_PAK_ENABLED = pak)
    }
    identical(initial, current())
  }
}

# Only bridge a read-only discovery scan. Include the entire target because
# even a package outside the lock can affect namespace resolution.
.setup_identity <- function(library, base) {
  tryCatch({
    if (file.access(library, 4L) != 0L) return(NULL)
    paths <- list.files(library, full.names = TRUE)
    paths <- paths[file.exists(file.path(paths, "DESCRIPTION"))]
    if (!length(paths)) return(NULL)
    paths <- c(paths, file.path(.Library, base))
    description <- file.path(paths, "DESCRIPTION")
    hashes <- tools::md5sum(description)
    if (!requireNamespace("fs", quietly = TRUE)) return(NULL)
    # Follow the verified package root only. Links below it could point to
    # mutable files outside the tree, so use fresh probes in that case.
    roots <- normalizePath(paths, winslash = "/", mustWork = TRUE)
    children <- fs::dir_ls(roots, recurse = TRUE, all = TRUE)
    if (any(fs::is_link(children))) return(NULL)
    files <- c(roots, children)
    info <- file.info(files, extra_cols = FALSE)[c("size", "mtime", "ctime")]
    if (anyNA(hashes) || anyNA(info)) return(NULL)
    list(paths = roots,
         hashes = hashes, files = info)
  }, error = function(e) NULL, warning = function(w) NULL)
}

.setup_verify <- function(phases, library, requirements, evidence = NULL,
                          include_renv = FALSE, recommended = .snapshot_recommended(), allow_system = FALSE,
                          inventory = character()) {
  start <- proc.time()[["elapsed"]]
  rows <- list()
  failures <- c("failed", "failed_retained", "unverified", "missing", "dependency_blocked", "skipped_incompatible")
  for (phase in phases) for (row in phase[["packages"]]) {
    if (identical(row$outcome, "skipped")) next
    previous <- rows[[row$package]]
    if (row$outcome %in% c("already_current", "update_unavailable", "held_back") &&
        !is.null(previous) && previous$outcome %in% failures) next
    rows[[row$package]] <- row
  }
  pin <- phases$populate$renv_pin
  if (is.null(pin)) pin <- phases$restore$renv_pin
  deps <- requirements$direct
  remotes <- phases$populate$scan$remote_packages
  base <- .populate_base(remotes)
  packages <- union(names(rows), setdiff(deps$package, c("R", base)))
  if (include_renv || !is.null(phases$upgrade) || !is.null(pin)) packages <- union(packages, "renv")
  # A native install can bring in dependencies without a separate result row.
  recommended <- intersect(recommended, base)
  selected <- intersect(recommended, c(deps$package, names(phases$populate$scan$selected)))
  packages <- union(packages, c(selected, inventory))
  if (length(packages)) {
    paths <- c(library, if (allow_system) .Library)
    # Verify unreadable entries below without losing other roots' dependencies.
    transitive <- .recovery_dependents_of(paths, packages, include_missing = TRUE,
                                          on_error = function(e) character())
    packages <- union(packages, setdiff(transitive, c(setdiff(base, recommended), "renv")))
  }
  system <- if (allow_system) intersect(packages, recommended) else character()
  system <- system[.recovery_absent(file.path(library, system))]
  progress <- .strategy_timer()
  reusable <- character()
  context <- getOption("renvvv.setup.verify")
  if (!is.null(evidence$identity) && is.null(phases$update) &&
      (is.null(context) || context()) &&
      identical(evidence$identity, .setup_identity(library, base))) {
    reusable <- evidence$packages
  }
  reused <- 0L
  # Keep discovery failures and recheck versions against the final library.
  issues <- as.list(phases$populate$scan$discovery_issues)
  dir <- tempfile("renvvv-verify-")
  if (!dir.create(dir, mode = "0700")) stop("Could not create a verification directory.")
  on.exit(unlink(dir, recursive = TRUE))
  probe <- .recovery_probe_script(dir)
  available <- if (allow_system) base else setdiff(base, recommended)
  # Earlier probes may have resolved recommendations from the system library.
  recheck <- !allow_system && any(packages %in% recommended)
  for (i in seq_along(packages)) {
    progress("Verifying the target library and project requirements. Checked ", i - 1L,
             " of ", length(packages), ", reused ", reused)
    pkg <- packages[[i]]
    row <- rows[[pkg]]
    source <- if (pkg %in% system) .Library else library
    reuse <- pkg %in% reusable && identical(row$usability$loadability, "loadable")
    if (pkg == "renv" && identical(pin$action, "blocked")) {
      issues[[pkg]] <- pin$reason
    } else if (!is.null(row) && row$outcome %in% failures) {
      cause <- row$recovery$error
      issues[[pkg]] <- if (!is.null(cause)) cause else if (!is.null(row$reason)) row$reason else
        "Could not verify the package."
    } else if (pkg %in% remotes && (!isTRUE(grepl("^[[:xdigit:]]{40}$", row$requested$commit)) ||
                                    !identical(.provision_installed(pkg, library)$commit, row$requested$commit))) {
      issues[[pkg]] <- "Could not verify the declared Git commit in the final library."
    } else if ((!reuse || recheck) && !tryCatch(
      isTRUE(as.vector(.recovery_deps_ok(pkg, source, NULL, available))),
      error = function(e) FALSE
    )) {
      issues[[pkg]] <- "Missing or unusable in the final library."
    } else if (reuse) {
      reused <- reused + 1L
    } else if (!.recovery_loadable(pkg, source, probe)) {
      issues[[pkg]] <- "Missing or unusable in the final library."
    }
  }
  issues <- .populate_versions(requirements, library, base, issues)$unresolved
  verified <- setdiff(packages, names(issues))
  progress("Checked ", length(packages), " of ", length(packages),
           " final packages, reused ", reused, force = TRUE)
  list(operation = "verify", status = if (!length(issues)) "complete" else if (length(verified)) "partial" else "failed",
       elapsed = proc.time()[["elapsed"]] - start, reused = reused,
       checked = length(packages), verified = length(verified),
       packages_verified = I(as.character(verified)), system = I(as.character(system)), unresolved = issues)
}

.setup_lock_state <- function(path) {
  parent <- dirname(gsub("/([.]/)+", "/", path))
  while (dirname(parent) != parent) {
    if (isTRUE(nzchar(Sys.readlink(parent), keepNA = TRUE)) ||
        (dir.exists(parent) && normalizePath(parent, winslash = "/") != parent)) {
      stop("Unsafe linked lockfile directory.")
    }
    parent <- dirname(parent)
  }
  if (.recovery_absent(path)) return(NULL)
  if (.recovery_is_link(path) || !utils::file_test("-f", path)) stop("Unsafe lockfile destination.")
  hash <- tools::md5sum(path)
  if (is.na(hash)) stop("Cannot read the project lockfile.")
  hash
}

.setup_snapshot_roots <- function(project, library,
                                  type = renv::settings$snapshot.type(project = project),
                                  dev = is.function(renv::settings$snapshot.dev) &&
                                    renv::settings$snapshot.dev(project = project)) {
  if (type %in% c("implicit", "packrat")) {
    # Keep readable dependencies when another script failed to parse.
    # Select actual uses first. The preceding phase may have unrelated roots or skips.
    .discover_dependencies(project, library = library, dev = dev, rules = NULL)$deps$Package
  } else {
    .snapshot_requests(project, library, NULL, type, dev)
  }
}

.setup_snapshot <- function(project, library, path, baseline, original, verify, repos, selected = NULL) {
  failures <- omitted <- character()
  result <- function(status, reason, written = FALSE, current = FALSE) {
    if (length(omitted)) {
      reason <- paste(reason, "Could not safely snapshot", paste(omitted, collapse = ", "),
                      "and retained any previous pins.")
      if (status == "complete") status <- "partial"
    }
    list(operation = "snapshot", status = status, reason = reason, lockfile = path,
         written = written, current = current && !length(omitted), omitted = I(omitted),
         policy_failures = I(failures))
  }
  tryCatch({
    if (inherits(selected, "error")) stop(selected)
    packages <- as.character(verify$packages_verified)
    if (!is.null(original)) packages <- setdiff(packages, "renv")
    rules <- getOption("renvvv.package.policy")
    packages <- setdiff(packages, rules$skip)
    paths <- c(library, if (length(verify$system)) .Library)
    retained <- c(names(original$Packages), "renv")
    roots <- packages
    if (length(setdiff(packages, retained))) {
      if (is.null(selected)) selected <- .setup_snapshot_roots(project, library)
      roots <- intersect(packages, c(retained, selected))
    }
    if (.policy_scoped(rules)) roots <- .policy_roots(roots, rules)
    if (length(roots) != length(packages)) {
      deps <- if (length(roots)) .recovery_dependents_of(paths, roots)
      packages <- intersect(packages, union(roots, deps))
    }
    if (!length(packages)) {
      return(result(if (length(verify$unresolved)) "partial" else "complete",
                    "No verified package records to snapshot. Lockfile unchanged."))
    }
    source <- function(pkg) if (pkg %in% verify$system) .Library else library
    # A snapshot-only requirement applies even when the installed version
    # looks unchanged. Verify it before reusing the old record.
    failures <- Filter(function(pkg) !.policy_snapshot_ok(pkg, source(pkg)), packages)
    omitted <- failures
    packages <- setdiff(packages, failures)
    changed <- Filter(function(pkg) {
      old <- original$Packages[[pkg]]
      if (is.null(old) || pkg %in% rules$replacements ||
          !identical(.snapshot_checksums(old, rules$identities[[pkg]]), old)) return(TRUE)
      desc <- .provision_description(pkg, source(pkg))
      if (!identical(old$Version, desc$Version)) return(TRUE)
      if (.policy_git(old) &&
          !identical(.provision_identity(old)$commit, .provision_identity(desc)$commit)) return(TRUE)
      .status_source(file.path(source(pkg), pkg), old, original, unlist(desc),
                     identity_only = TRUE) == "different"
    }, packages)
    if (!identical(.setup_lock_state(path), baseline)) stop("Lockfile changed during setup.")
    status <- if (length(verify$unresolved)) "partial" else "complete"
    if (!length(changed)) {
      if (length(failures)) return(result("partial", "Required snapshot identities could not be verified."))
      return(result(status, "Verified records already current.", current = TRUE))
    }

    # A file snapshot may rewrite activation files and omit unresolved pins.
    take <- function(pkgs) renv::snapshot(project = project, library = paths, lockfile = NULL,
                                          packages = pkgs, repos = repos, prompt = FALSE)
    fresh <- .snapshot_recover(take, changed)$snapshot
    if (is.null(fresh)) stop("Cannot read any installed snapshot records.")
    for (pkg in intersect(changed, verify$system)) {
      fresh <- .snapshot_bundled(fresh, pkg, original)
    }
    # Moving a branch alone cannot release a lock pin. Require a deliberate
    # replacement and verify its evidence against the final installation.
    safe <- Filter(function(pkg) {
      record <- fresh$Packages[[pkg]]
      installed <- .provision_installed(pkg, source(pkg))
      old <- original$Packages[[pkg]]
      if (is.null(record) || is.null(installed) || !identical(record$Version, installed$version) ||
          length(record$Source) != 1L || is.na(record$Source) ||
          tolower(trimws(record$Source)) %in% c("", "unknown") ||
          .policy_release_url(old)) return(FALSE)
      pin <- rules$identities[[pkg]]
      if (.policy_git(old) && (!pkg %in% rules$replacements || is.null(pin$commit))) return(FALSE)
      if (.policy_archive_pinned(old) && (!pkg %in% rules$replacements || is.null(pin$sha256))) return(FALSE)
      if (.policy_git(record) || isTRUE(grepl("^[[:xdigit:]]{40}$", installed$commit))) {
        return(.policy_git(record) && isTRUE(grepl("^[[:xdigit:]]{40}$", installed$commit)) &&
                 identical(.provision_identity(record)$commit, installed$commit))
      }
      TRUE
    }, changed)
    # A snapshot-only skip or an omitted identity must not leave a new client
    # with a missing or incompatible prerequisite in the resulting lock.
    if (length(safe)) {
      edges <- stats::setNames(lapply(safe, function(pkg) {
        .snapshot_dependencies(pkg, fresh$Packages[[pkg]], paths)
      }), safe)
      base <- c(R = as.character(getRversion()),
                utils::installed.packages(lib.loc = .Library, priority = "base")[, "Version"])
      # A retained client's recorded upper bound can also rule out a
      # replacement. Recheck after every removal from the safe set.
      retained <- lapply(original$Packages, .snapshot_locked_deps)
      repeat {
        final <- original$Packages
        final[safe] <- fresh$Packages[safe]
        versions <- c(base, vapply(final, `[[`, "", "Version"))
        viable <- Filter(function(pkg) !length(.snapshot_unresolved(edges[[pkg]], versions, NULL)), safe)
        for (client in setdiff(names(retained), safe)) {
          deps <- retained[[client]]
          for (i in which(deps$package %in% viable & nzchar(deps$operator))) {
            pkg <- deps$package[i]
            if (!.recovery_version_ok(versions[pkg], deps$operator[i], deps$version[i])) {
              viable <- setdiff(viable, pkg)
            }
          }
        }
        if (length(viable) == length(safe)) break
        safe <- viable
        if (!length(safe)) break
      }
    }
    omitted <- union(failures, setdiff(changed, safe))
    if (!length(safe)) return(result("partial", "Lockfile unchanged."))
    fresh$Packages <- fresh$Packages[safe]
    fresh <- .snapshot_origins(fresh, library, verify$system)
    candidate <- if (is.null(original)) fresh else original
    for (pkg in safe) {
      record <- .snapshot_checksums(fresh$Packages[[pkg]], rules$identities[[pkg]])
      # A new mirror must not redirect a retained record sharing its label.
      if (identical(record$Source, "Repository")) {
        url <- .recovery_record_repository(record, unlist(fresh$R$Repositories))
        if (!is.na(url)) {
          existing <- unlist(candidate$R$Repositories)
          if (!url %in% existing) {
            label <- make.unique(c(names(existing), record$Repository))[length(existing) + 1L]
            candidate$R$Repositories[[label]] <- url
          }
          record$Repository <- names(candidate$R$Repositories)[match(url, unlist(candidate$R$Repositories))]
        }
      }
      candidate$Packages[[pkg]] <- record
    }
    .recovery_scope(list(R = candidate$R), required = TRUE)
    if (!dir.exists(dirname(path)) && !dir.create(dirname(path), recursive = TRUE)) {
      stop("Cannot create the lockfile directory.")
    }
    # Serialise competing setup writers for this destination only.
    stage <- paste0(path, ".renvvv-stage")
    if (!dir.create(stage, mode = "0700", showWarnings = FALSE)) stop("Cannot stage the project lockfile.")
    on.exit(unlink(stage, recursive = TRUE))
    file <- file.path(stage, "renv.lock")
    renv::lockfile_write(candidate, file)
    records <- .snapshot_validate(file, candidate$Packages)
    for (pkg in names(candidate$Packages)) {
      expected <- candidate$Packages[[pkg]]
      keys <- if (pkg %in% safe) grep("^(Remote|Hash|Repository|SHA256|MD5sum)", names(expected),
                                         value = TRUE) else names(expected)
      if (!all(vapply(keys, function(key) identical(records[[pkg]][[key]], expected[[key]]), TRUE))) {
        stop("Snapshot changed metadata for ", pkg, ".")
      }
    }
    if (!identical(.setup_lock_state(path), baseline)) stop("Lockfile changed during setup.")
    if (!file.rename(file, path)) stop("Cannot replace the project lockfile.")
    result(status, paste("Wrote", length(safe), "verified package records to", path), TRUE, TRUE)
  }, error = function(e) result("failed", paste("Snapshot failed.", conditionMessage(e))))
}
