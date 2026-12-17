#' Initialise an renv Project from the Cache
#'
#' Sets up an renv project, installs the packages it uses into the project
#' library, preferring versions already in the renv cache, and records them in
#' the lockfile. Package installation is best-effort, as with
#' [renv3_install()]: check the result (or the warnings) before relying on the
#' lockfile.
#'
#' If the project has neither a lockfile nor `renv/activate.R`, it is set up
#' with `renv::init(bare = TRUE)`. A new library receives a copy of the
#' loaded renv. Bare initialisation stops before writing startup files if
#' the required copy is skipped or the selected renv cannot satisfy its pin.
#' If a working project renv is already installed, initialisation
#' preserves it and configures activation for that version. Initialisation
#' stops if the existing installation cannot be verified. An existing project, including
#' its lockfile and renv version, is used as it is. The current session's
#' library paths and working directory are not changed and the project is not
#' loaded. Dependencies that are installed only in the session's other
#' libraries are also installed into the project library.
#'
#' @param project Project directory. Defaults to the current working directory.
#' @param packages Character vector of packages to install, with the references
#'   accepted by [renv3_install()]. `NULL` (default) installs the packages
#'   that `renv::dependencies()` finds in the project, other than base
#'   packages, renv and the project's ignored packages. An incomplete scan
#'   retains readable discoveries and prevents a snapshot.
#'   Discovery keeps installed versions satisfying hard
#'   DESCRIPTION requirements and uses existing lockfile versions as minimums.
#'   For Git Remotes, discovery uses the staged [renv3_populate()] policy,
#'   with `prefer_binaries` and `ncpus` from `...`. The staged policy handles
#'   cache selection and backend choice. A failed source prevents snapshotting.
#'   For exact versions and source identities use [renvvv_restore()].
#'   `character(0)` installs nothing.
#' @param dev Include development dependencies discovered by
#'   [renv::dependencies()], including DESCRIPTION Suggests.
#' @param extra Additional package names to request during discovery, for
#'   example helpers loaded dynamically. Project exclusions still apply.
#' @param prefer_cache Logical. Prefer the newest cached version of each
#'   package, downloading only on a cache miss; see [renv3_install()].
#'   Default is `TRUE`. Disabling renv's installed-package cache disables
#'   this preference.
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
#' @inheritParams renv3_policy
#' @aliases renvvv_init
renv3_init <- function(project = NULL, packages = NULL, prefer_cache = TRUE,
                        snapshot = TRUE, details = FALSE, ..., dev = FALSE, extra = character(),
                        exclude = NULL, skip = NULL,
                        policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  started <- proc.time()[["elapsed"]]
  .check_discovery(dev, extra, is.null(packages))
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

  .scope_profile(project)
  old <- options(renv.config.auto.snapshot = FALSE)
  on.exit(options(old), add = TRUE)
  lockfile <- renv::paths$lockfile(project = project)
  library <- renv::paths$library(project = project)
  roots <- if (!is.null(packages)) unname(vapply(packages, .extract_pkg_name, ""))
  rules <- .operation_policy("init", project, library, NULL, policy, roots,
                             exclude, skip, limit, pins, limits)
  old_rules <- options(renvvv.package.policy = rules)
  on.exit(options(old_rules), add = TRUE)
  # Explicit requests already select the roots. Keep their install references
  # and cache options unless we need a staged plan to enforce constraints.
  constrained <- (.policy_restricted() || (is.null(packages) && .policy_scoped(rules))) &&
    (is.null(packages) || length(packages))
  if (constrained && !is.null(packages) && any(packages != roots)) {
    stop("Constrained initialisation requires package names. Supply identities as pins.")
  }
  prefer_cache <- isTRUE(prefer_cache) && .recovery_cache_enabled(project)
  .strategy_start("Initialise", project, NULL, lockfile,
    if (is.null(packages)) "Discover dependencies and retain versions meeting project requirements." else
      "Use the supplied package list.",
    if (isTRUE(prefer_cache)) " Prefer cached versions.",
    if (isTRUE(snapshot)) " Snapshot the project afterwards." else " Skip the snapshot.")
  root <- .project_renv_root(project)
  if (!file.exists(lockfile) && !file.exists(file.path(root, "activate.R"))) {
    .project_infrastructure_check(project)
    .strategy("No lockfile or activation script found. Creating a bare renv project.")
    old_libpaths <- .libPaths()
    on.exit(.libPaths(old_libpaths), add = TRUE)
    # renv 1.3.1 can remove the saved profile while writing bare infrastructure.
    selector <- file.path(root, "profile")
    if (file.exists(selector)) {
      saved <- readBin(selector, "raw", file.size(selector))
      on.exit(if (.recovery_absent(selector)) writeBin(saved, selector), add = TRUE)
    }
    .init_bare(project, root)
  }
  library <- renv::paths$library(project = project)
  dir.create(library, recursive = TRUE, showWarnings = FALSE)

  discovery <- is.null(packages) && !file.exists(lockfile)
  planned_result <- NULL
  desc <- if (is.null(packages)) tryCatch(.snapshot_description(project, "explicit"), error = identity)
  needs_plan <- constrained || inherits(desc, "error") || length(.project_remotes(desc))
  if (is.null(packages) && !needs_plan) {
    scan <- .discover_dependencies(project, dev = dev, extra = extra)
    # A transitive renv install must be rolled back in a disposable library.
    needs_plan <- length(scan$rejected) > 0L ||
      (discovery && file.exists(file.path(root, "activate.R")) &&
       is.na(.pkg_installed_version("renv", library)) &&
       (any(scan$deps$Package != "renv") || file.exists(file.path(library, "renv", "DESCRIPTION"))))
  }
  if (needs_plan) {
    # Native dependency resolution by name could select a public namesake
    # or pull a rejected requirement back in through an otherwise valid client.
    args <- list(...)
    lock <- if (file.exists(lockfile)) renv::lockfile_read(lockfile) else {
      plan <- .init_empty_lock()
      # Only this synthetic discovery plan may use an unpinned bootstrap.
      attr(plan, "renvvv.lockless") <- .recovery_absent(lockfile)
      plan
    }
    # Discovery uses this same lock again after restore. Select the mirror
    # before either phase so the scan cannot query a superseded repository.
    target <- list(project = project, library = library, lockfile = .restore_repositories(lock))
    planned_result <- .populate_locked(target, !identical(args$prefer_binaries, FALSE),
                                      args$ncpus, TRUE, TRUE, NULL, dev, extra,
                                      backend = if ("backend" %in% names(args)) args$backend else "auto",
                                      input = lock)
    packages <- character()
  }
  selected <- NULL
  check_dependencies <- is.null(packages) || length(packages) > 0L
  scan_issue <- NULL
  bounds <- NULL
  retained <- character()
  if (is.null(packages)) {
    selected <- scan$selected
    deps <- scan$deps
    scan_issue <- scan$issue
    if (!is.null(scan_issue)) .strategy(scan_issue, " Continuing with discovered packages.")
    base <- rownames(utils::installed.packages(priority = "base"))
    packages <- setdiff(unique(deps$Package), c("renv", base))
    bounds <- .init_bounds(deps, lockfile, dev)
    bundled <- intersect(packages, getOption("renvvv.setup.recommended"))
    satisfied <- Filter(function(pkg) {
      .recovery_absent(file.path(library, pkg)) &&
        .init_satisfies(.pkg_installed_version(pkg, .Library), bounds[[pkg]])
    }, bundled)
    packages <- setdiff(packages, satisfied)
    retained <- packages[vapply(packages, function(pkg) {
      .init_satisfies(.pkg_installed_version(pkg, library), bounds[[pkg]])
    }, logical(1))]
    packages <- setdiff(packages, retained)
    if (length(retained) && isTRUE(details)) {
      existing <- .provision_begin("install", retained, library = library, use_pak = FALSE)
    }
  }
  args_install <- list(library = library)
  if (!isTRUE(prefer_cache)) args_install$project <- project
  install <- function(packages) {
    if (isTRUE(prefer_cache)) {
      # A cached dependency must not replace the renv used for activation.
      if (!is.na(.pkg_installed_version("renv", library)) &&
          !"renv" %in% vapply(packages, .extract_pkg_name, character(1))) {
        retained <- c(retained, "renv")
      }
      attr(packages, "init_constraints") <- list(
        project = project, bounds = bounds, retained = retained, discovery = discovery, dev = dev
      )
    }
    previous <- options(renvvv.strategy.started = TRUE)
    on.exit(options(previous))
    renvvv_install(packages, args_install = args_install, prefer_cache = prefer_cache,
                   details = details, ...)
  }
  result <- if (!is.null(planned_result)) {
    if (!identical(planned_result$status, "complete")) scan_issue <- "Dependency population was incomplete."
    planned_result
  } else if (length(packages)) {
    .strategy("Retaining ", length(retained), " packages. Requesting ", length(packages), ".")
    install(packages)
  } else {
    .strategy("No direct installs needed. Retaining ", length(retained), " packages.")
    if (isTRUE(details)) .provision_result(.provision_begin("init", character(), library = library, use_pak = FALSE))
  }
  # Dependencies satisfied only by the caller's libraries must also be in the
  # project library, or the project cannot load them and the snapshot fails.
  attempted <- character()
  while (check_dependencies) {
    missing <- setdiff(.init_missing_deps(library, rules), attempted)
    if (!length(missing)) break
    attempted <- c(attempted, missing)
    .strategy("Adding ", length(missing), " dependencies missing from the project library.")
    # A root selection must not filter out those roots' required dependencies.
    deps_policy <- rules
    deps_policy$packages <- deps_policy$exclude <- NULL
    opts <- options(renvvv.package.policy = deps_policy)
    addition <- tryCatch(install(missing), finally = options(opts))
    result <- .init_merge(result, addition)
  }

  if (length(retained) && isTRUE(details)) {
    # Discovery may already have verified a retained root as a dependency.
    reported <- vapply(result$packages, `[[`, "", "package")
    existing$packages <- Filter(function(row) !row$package %in% reported, existing$packages)
    if (length(existing$packages)) result <- .init_merge(result, .provision_result(existing))
  }
  if (discovery && is.null(planned_result) && isTRUE(details)) {
    result <- .recovery_probe_rows(result, c(library, .Library))
  }
  invalid <- intersect(names(bounds), c(packages, retained, attempted))
  invalid <- intersect(invalid, list.files(library))
  invalid <- invalid[!vapply(invalid, function(pkg) {
    .init_satisfies(.pkg_installed_version(pkg, library), bounds[[pkg]])
  }, logical(1))]
  if (length(invalid)) {
    cli::cli_alert_danger("Project version requirements are unmet for {.pkg {invalid}}.")
    if (isTRUE(details)) {
      result$packages <- lapply(result$packages, function(row) {
        if (row$package %in% invalid) {
          limits <- bounds[[row$package]]
          row$request_match <- "different"
          row$outcome <- "failed"
          row$reason <- paste("Required", paste(limits$Require, limits$Version, collapse = ", "))
        }
        row
      })
      result$status <- .provision_status(result$packages)
    }
  }

  if (isTRUE(details) && is.null(planned_result)) {
    if (!is.null(scan_issue)) result$scan$discovery_issues$scan <- scan_issue
    # Merging retained successes recomputes status from package rows alone.
    if (length(result$scan$unresolved)) scan_issue <- "Dependency population was incomplete."
    if (!is.null(scan_issue) && identical(result$status, "complete")) result$status <- "partial"
  }
  environment <- if (isTRUE(details)) result$status
  written <- FALSE
  snapshot_error <- NULL
  if (isTRUE(snapshot)) {
    written <- tryCatch({
      if (!is.null(scan_issue)) stop(scan_issue, call. = FALSE)
      if (length(invalid)) stop("Unmet version requirements for ", paste(invalid, collapse = ", "))
      if (.policy_restricted() || .policy_scoped(rules)) {
        published <- renv3_snapshot(project, library)
        if (!identical(published$status, "complete")) stop("Incomplete constrained snapshot.")
      } else renv::snapshot(project = project, library = library, prompt = FALSE)
      TRUE
    }, error = function(e) {
      snapshot_error <<- .condition_message(e)
      FALSE
    })
  }
  if (!is.null(snapshot_error)) {
    .strategy("Snapshot failed. The project lockfile was not written.")
    if (!isTRUE(details)) {
      stop("renvvv_init() did not complete: the lockfile was not written: ",
           snapshot_error, call. = FALSE)
    }
    cli::cli_alert_danger("The lockfile was not written: {snapshot_error}")
    if (identical(result$status, "complete")) result$status <- "partial"
  }
  .strategy("Initialisation ", if (isTRUE(details)) result$status else "attempts finished",
            ". Retained ", length(retained), ", requested ", length(packages) + length(attempted),
            if (written) ". Snapshot completed." else ". No snapshot written.")
  if (!isTRUE(details)) return(invisible(TRUE))
  if (!is.null(selected)) result$scan$selected <- selected
  result$operation <- "init"
  result$elapsed <- proc.time()[["elapsed"]] - started
  result$project <- project
  result$lockfile <- lockfile
  result$snapshot <- written
  result["snapshot_error"] <- list(snapshot_error)
  invisible(.provision_assess(result, environment, snapshot = if (written) "written" else
    if (is.null(snapshot_error)) "skipped" else "failed"))
}

.init_empty_lock <- function() {
  repos <- getOption("repos")
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  list(R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
       Packages = list())
}

# Only delegate cache misses. Even a working renv can be replaced by a
# transitive upgrade, so validate the worker's proposal outside the target.
.init_worker <- function(packages, args, constraints, prefer_binaries, ncpus, split_depth) {
  args$lockfile <- .init_empty_lock()
  attr(args$lockfile, "renvvv.lockless") <- .recovery_absent(renv::paths$lockfile(project = args$project))
  repos <- .recovery_scope(args$lockfile)
  if (identical(repos, FALSE)) return(NULL)
  deps <- data.frame(Package = packages, Require = "", Version = "", stringsAsFactors = FALSE)
  bounds <- constraints$bounds
  for (pkg in intersect(packages, names(bounds))) deps <- rbind(deps, bounds[[pkg]])
  # Initialisation has already removed compatible system recommendations when allowed.
  plan <- list(requested = packages, repos = repos,
               discovered = list(deps = deps, project_packages = packages))
  requirements <- .populate_requirements(args$project, NULL, constraints$dev)
  empty <- .provision_result(.provision_begin("install", character(), library = args$library, use_pak = FALSE))
  empty$renv_pin <- .populate_renv(args$lockfile, args$library, args$project,
                                  project_requires = requirements$renv)
  .populate_discover(args, requirements, empty$renv_pin, empty, prefer_binaries, ncpus, TRUE,
                     init_plan = plan, split_depth = split_depth)
}

.init_bounds <- function(deps, lockfile, dev = FALSE) {
  fields <- .project_description_fields(Sys.getenv("RENV_PROFILE"), dev)
  bounds <- deps[deps$Type %in% fields &
                   nzchar(deps$Require), c("Package", "Require", "Version")]
  if (file.exists(lockfile)) {
    records <- renv::lockfile_read(lockfile)$Packages
    records <- Filter(function(record) !is.null(record$Version), records)
    if (length(records)) {
      bounds <- rbind(bounds, data.frame(Package = names(records), Require = ">=",
                                         Version = vapply(records, `[[`, "", "Version"),
                                         stringsAsFactors = FALSE))
    }
  }
  split(bounds, bounds$Package)
}

.init_satisfies <- function(version, bounds) {
  if (is.na(version)) return(FALSE)
  if (is.null(bounds)) return(TRUE)
  all(vapply(seq_len(nrow(bounds)), function(i) {
    isTRUE(.recovery_version_ok(version, bounds$Require[i], bounds$Version[i]))
  }, logical(1)))
}
#' @export
renvvv_init <- renv3_init

# Hard dependencies of the packages in `library` that it does not contain,
# except base packages and recommendations provided by setup.
.init_missing_deps <- function(library, rules = NULL) {
  installed <- list.files(library)
  installed <- installed[file.exists(file.path(library, installed, "DESCRIPTION"))]
  roots <- .policy_roots(installed, rules)
  deps <- .recovery_dependents_of(library, roots, include_missing = TRUE)
  base <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
  setdiff(deps, c(installed, base, getOption("renvvv.setup.recommended")))
}

# Combine the results of successive installations into one.
.init_merge <- function(result, extra) {
  if (!is.list(result) || !is.list(extra)) return(result)
  if (!is.null(extra$provisioner) || is.null(result$selected_backend)) {
    fields <- c("provisioner", "selected_backend", "requested_backend", "backend_reason", "versions")
    fields <- intersect(fields, names(extra))
    result[fields] <- extra[fields]
  }
  result$policy_failures <- c(result$policy_failures, extra$policy_failures)
  result$packages <- c(result$packages, extra$packages)
  result$attempt_log <- c(result$attempt_log, extra$attempt_log)
  result$attempts <- result$attempts + extra$attempts
  result$effective_backends <- I(union(result$effective_backends, extra$effective_backends))
  result$status <- .provision_status(result$packages)
  result$elapsed <- result$elapsed + extra$elapsed
  result
}

.init_bare <- function(project, root) {
  args <- list(project = project, bare = TRUE, restart = FALSE)
  if ("load" %in% names(formals(renv::init))) args$load <- FALSE
  library <- renv::paths$library(project = project)
  path <- file.path(library, "renv")
  missing <- .recovery_absent(path)
  rules <- getOption("renvvv.package.policy")
  if (missing && "renv" %in% rules$skip) {
    stop("Bare initialisation requires project renv, but package policy prohibits installing it.",
         call. = FALSE)
  }
  # Bare init copies the loaded namespace, which may be outside .libPaths().
  candidate <- if (missing) getNamespaceInfo("renv", "path") else path
  file <- file.path(candidate, "DESCRIPTION")
  desc <- if (file.exists(file)) tryCatch(read.dcf(file)[1L, ], error = function(e) NULL)
  if (!.policy_pin_matches(list(Package = "renv"), desc, candidate)) {
    stop("Cannot verify the renv pin before bare initialisation.", call. = FALSE)
  }
  if (missing) {
    do.call(renv::init, args)
    if (!is.null(rules$identities[["renv"]]) && !.policy_snapshot_ok("renv", library)) {
      stop("Cannot verify the installed project renv against its pin.", call. = FALSE)
    }
    return(invisible(project))
  }

  # Redirect the bootstrap copy and keep the existing project installation.
  version <- unname(desc["Version"])
  sha <- if (isTRUE(grepl("^[[:xdigit:]]{40}$", desc["RemoteSha"]))) unname(desc["RemoteSha"])
  if (!identical(unname(desc["Package"]), "renv") ||
      !isTRUE(grepl("^[0-9]+([.][0-9]+)+$", version)) || !.populate_renv_usable(library)) {
    stop("Cannot verify the existing project renv. Initialisation stopped.")
  }
  scratch <- tempfile("renvvv-init-")
  if (!dir.create(scratch, mode = "0700")) stop("Cannot isolate bare initialisation.")
  scratch <- normalizePath(scratch, winslash = "/", mustWork = TRUE)
  on.exit(.recovery_release(scratch), add = TRUE)
  old <- Sys.getenv("RENV_PATHS_LIBRARY", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PATHS_LIBRARY") else
    Sys.setenv(RENV_PATHS_LIBRARY = old), add = TRUE)
  Sys.setenv(RENV_PATHS_LIBRARY = scratch)
  if (!startsWith(renv::paths$library(project = project), paste0(scratch, "/"))) {
    stop("Cannot isolate the existing project renv.")
  }
  .strategy("Keeping the existing project renv ", version, " during initialisation.")
  do.call(renv::init, args)
  activate <- file.path(root, "activate.R")
  if (!.upgrade_activation_matches(activate, version, sha)) {
    lock <- file.path(scratch, "renv.lock")
    renv::lockfile_write(list(R = list(Version = as.character(getRversion())), Packages = list()), lock)
    pin <- list(Package = "renv", Version = version)
    attr(pin$Version, "sha") <- sha
    renv::record(list(renv = pin), lockfile = lock, project = project)
    if (!.upgrade_activation_matches(activate, version, sha)) {
      stop("Cannot activate the existing project renv.")
    }
  }
  invisible(project)
}

.project_renv_root <- function(project) {
  root <- Sys.getenv("RENV_PATHS_RENV", "renv")
  if (grepl("^([~/\\\\]|[[:alpha:]]:[/\\\\])", root)) path.expand(root) else file.path(project, root)
}

.scan_dependencies <- function(path, ..., root = NULL, library = NULL) {
  if (length(library)) {
    project <- normalizePath(path, winslash = "/")
    library <- unique(library[startsWith(library, paste0(project, "/"))])
  }
  if (length(library)) {
    # Keep renv's project root and user patterns, including custom roots and raw regexes.
    find_root <- get0("renv_dependencies_root", asNamespace("renv"), inherits = FALSE)
    patterns <- get0("renv_renvignore_pattern_extra", asNamespace("renv"), inherits = FALSE)
    if (is.null(root) && is.function(find_root)) root <- find_root(path)
    if (is.null(root)) root <- project
    if (is.function(patterns)) {
      exclude <- c(patterns("exclude", root), paste0("^\\Q", library, "/\\E$"))
      previous <- options(renv.renvignore.exclude = structure(exclude, asis = TRUE))
      on.exit(options(previous), add = TRUE)
    }
  }
  # Cached file results omit parse problems on subsequent scans in this session.
  old <- options(renv.config.filebacked.cache = FALSE)
  on.exit(options(old), add = TRUE)
  # renv prints source excerpts before signalling discovery problems.
  utils::capture.output(deps <- renv::dependencies(path, root = root, progress = FALSE, ...))
  deps
}

.valid_dependency_name <- function(x) {
  !is.na(x) & grepl("^[A-Za-z]([A-Za-z0-9.]*[A-Za-z0-9])?$", x)
}

.check_discovery <- function(dev, extra, scan = TRUE) {
  if (!is.logical(dev) || length(dev) != 1L || is.na(dev)) stop("dev must be TRUE or FALSE.")
  if (!is.character(extra) || !all(.valid_dependency_name(extra))) {
    stop("extra must contain plain package names.")
  }
  if (!scan && (dev || length(extra))) stop("dev and extra require dependency discovery.")
  if (dev && !"dev" %in% names(formals(renv::dependencies))) {
    stop("Development dependency discovery requires renv::dependencies(dev).")
  }
}

.discover_dependencies <- function(project, ..., rules = getOption("renvvv.package.policy")) {
  progress <- .strategy_timer()
  progress("Discovering project dependencies")
  issue <- NULL
  deps <- withCallingHandlers(.project_dependencies(project, errors = "reported", ...),
    renv.dependencies.problems = function(cnd) {
      issue <<- "Dependency discovery was incomplete."
    }
  )
  if (.policy_scoped(rules) || length(rules$skip)) {
    selected <- .policy_roots(union(deps$Package, rules$packages), rules)
    deps <- deps[deps$Package %in% selected, , drop = FALSE]
    add <- setdiff(selected, deps$Package)
    if (length(add)) deps <- rbind(deps, data.frame(Type = "packages", Source = "", Package = add,
                                                     Require = "", Version = "", Dev = FALSE))
  }
  # Native discovery can return a malformed DESCRIPTION operator verbatim.
  # Never turn a rejected constraint into an unconstrained install.
  bounded <- !is.na(deps$Require) & nzchar(deps$Require)
  invalid <- bounded & (!deps$Require %in% c(">=", "<=", "==", "!=", ">", "<") |
                          is.na(numeric_version(deps$Version, strict = FALSE)))
  # renv can include an attached operator in the package name.
  packages <- sub("[<>=!].*$", "", deps$Package)
  valid <- .valid_dependency_name(packages)
  rejected <- union(packages[valid & (invalid | packages != deps$Package)], attr(deps, "rejected"))
  if (length(rejected) || any(!valid)) {
    deps <- deps[valid & !packages %in% rejected, , drop = FALSE]
    # Invalid names can contain paths or credentials. Report only their count.
    issue <- paste0("Dependency discovery was incomplete.",
                    if (length(rejected)) " Invalid version requirement.",
                    if (any(!valid)) paste0(" Invalid package names rejected: ", sum(!valid), "."))
  }
  reason <- ifelse(is.na(deps$Type), basename(deps$Source), deps$Type)
  selected <- lapply(split(reason, deps$Package), unique)
  progress("Discovered ", length(selected), " project dependencies", force = TRUE)
  list(deps = deps, issue = issue, selected = selected, rejected = rejected)
}

.project_dependencies <- function(project, ..., root = NULL, dev = FALSE, extra = character()) {
  path <- file.path(project, "DESCRIPTION")
  explicit <- identical(renv::settings$snapshot.type(project = project), "explicit")
  if (explicit && !file.exists(path)) stop("Missing project DESCRIPTION.")
  args <- list(path = if (explicit) path else project, root = if (explicit) project else root, ...)
  if (dev) args$dev <- TRUE
  deps <- do.call(.scan_dependencies, args)
  # renv 1.3.1 omits Type for scans without DESCRIPTION dependencies.
  if (!"Type" %in% names(deps)) deps$Type <- rep(NA_character_, nrow(deps))
  if (length(extra)) {
    deps <- rbind(deps, data.frame(Type = "extra", Source = "", Package = unique(unname(extra)),
                                  Require = "", Version = "", Dev = FALSE))
  }
  desc <- if (file.exists(path)) tryCatch(read.dcf(path)[1L, ], error = function(e) NULL)
  ignored <- c(renv::settings$ignored.packages(project = project), .snapshot_self(project, desc))
  if (length(ignored)) deps <- deps[!deps$Package %in% ignored, , drop = FALSE]
  # A custom renv directory may expose the bootstrap's own imports to discovery.
  activate <- file.path(.project_renv_root(project), "activate.R")
  if (file.exists(activate)) {
    deps <- deps[!deps$Source %in% normalizePath(activate, winslash = "/"), , drop = FALSE]
  }
  # renv may drop a malformed bound while retaining the bare package name.
  declared <- .project_description_deps(desc, Sys.getenv("RENV_PROFILE"), dev)
  rejected <- setdiff(attr(declared, "rejected"), ignored)
  if (length(rejected)) attr(deps, "rejected") <- rejected
  deps
}

.project_infrastructure_check <- function(project, upgrade = FALSE) {
  root <- .project_renv_root(project)
  settings <- path.expand(renv::paths$settings(project = project))
  files <- c(file.path(project, c(".Rprofile", ".Rbuildignore")),
             file.path(root, c("profile", "activate.R", ".gitignore")),
             settings, file.path(dirname(settings), ".gitignore"))
  if (upgrade) {
    lock <- renv::paths$lockfile(project = project)
    files <- c(files, gsub("/([.]/)+", "/", lock))
  }
  if (any(dir.exists(files))) stop("Expected project infrastructure files.")
  library <- renv::paths$library(project = project)
  paths <- c(files, if (upgrade || startsWith(library, paste0(project, "/"))) library)
  while (length(paths)) {
    existing <- paths[file.exists(paths)]
    if (any(nzchar(Sys.readlink(paths), keepNA = TRUE), na.rm = TRUE) ||
        any(normalizePath(existing, winslash = "/", mustWork = TRUE) != existing)) {
      stop("Unsafe linked project infrastructure path.")
    }
    paths <- unique(dirname(paths[dirname(paths) != paths]))
    paths <- paths[paths != project]
  }
}
