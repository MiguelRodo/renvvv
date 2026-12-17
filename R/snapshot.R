#' Snapshot an existing project without publishing incomplete records
#'
#' Only a complete snapshot replaces the active lockfile. Inspect partial
#' candidates before use. They can contain records with missing dependencies
#' and do not guarantee a reproducible restore. Remove them when no longer needed.
#' This operation enables renv validation for the snapshot and restores the
#' caller's setting afterwards. It does not install packages or initialise a library.
#'
#' @param project Existing project directory.
#' @param library Existing libraries in search order. Defaults to the selected
#'   renv library, then R's system library for required recommended packages.
#'   Explicit paths restrict the search. Ordinary projects use `.libPaths()`.
#'   A lockfile alone does not initialise renv. A configured project with a
#'   missing library requires an explicit library. The startup check recognises
#'   standard activation calls and literal renv activation paths without running
#'   `.Rprofile`. For custom startup code, supply the intended library explicitly.
#' @param packages Optional character vector of package names to snapshot
#'   with their dependencies. Defaults to the project's snapshot strategy.
#' @inheritParams renv3_provision
#' @return Invisibly, a list with `status` (`complete`, `partial` or `failed`),
#'   `lockfile` (target), `candidate` (published path, separate incomplete
#'   file or NULL), `packages` (renv records including Version and Source),
#'   `libraries` (search order), `locations` (library, installed version,
#'   loaded version and path, and attachment status for selected packages
#'   and other attached non-base packages), `omitted` (named reasons),
#'   `unresolved` (missing or incompatible dependencies by package
#'   or under `DESCRIPTION` for the project)
#'   and `snapshot_error` (NULL or diagnostic). `policy_sources` records the
#'   effective rules and their origins. `policy_compliance` is `violated` when
#'   any required identity or movement check fails, otherwise `compliant`.
#'   `policy_failures` gives the reason for each affected package.
#' @examples
#' \dontrun{
#' result <- renv3_snapshot()
#' result$status
#' result$packages$cli$Version
#' result$locations$cli
#' }
#' @inheritParams renv3_policy
#' @export
renv3_snapshot <- function(project = getwd(), library = NULL, packages = NULL,
                           profile = NULL,
                            exclude = NULL, skip = NULL,
                            policy = NULL, limit = NULL, limits = NULL, pins = NULL) {
  loaded <- loadedNamespaces()
  attached <- sub("^package:", "", grep("^package:", search(), value = TRUE))
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  profile <- .scope_profile(project, profile)
  target <- renv::paths$lockfile(project = project)
  default <- renv::paths$library(project = project)
  managed <- .project_managed(project, profile, default)
  use_system <- managed && is.null(library)
  if (is.null(library)) library <- if (managed) default else .libPaths()
  .unify_validate_strings(library, "Library")
  if (!length(library) || any(!dir.exists(library))) stop("Expected existing snapshot libraries.")
  library <- unique(normalizePath(library, winslash = "/", mustWork = TRUE))
  original <- .setup_lock_state(target)
  baseline <- if (file.exists(target)) renv::lockfile_read(target)
  rules <- .operation_policy("snapshot", project, library, baseline, policy, packages,
                             exclude, skip, limit, pins, limits)
  old_rules <- options(renvvv.package.policy = rules)
  on.exit(options(old_rules), add = TRUE)
  packages <- rules$packages
  guarded <- length(rules$exclude) > 0L || .policy_restricted(rules)
  .strategy_start("Snapshot", project, library, target, profile = profile,
    "Validate a staged snapshot before replacing the lockfile.",
    if (!managed) " Use a temporary project to avoid creating renv infrastructure.")
  result <- list(status = "failed", lockfile = target, candidate = NULL,
                 libraries = library, locations = list(),
                 packages = list(), omitted = character(), unresolved = list(),
                 policy_sources = rules$sources, policy_compliance = "compliant",
                 policy_failures = list(), snapshot_error = NULL)
  path <- tempfile("renv-incomplete-", dirname(target), ".lock")
  on.exit(if (is.null(result$candidate)) unlink(path), add = TRUE)
  tryCatch({
    base <- utils::installed.packages(lib.loc = .Library, priority = "base")[, "Version"]
    base <- c(base, R = as.character(getRversion()))
    type <- if (is.null(packages)) renv::settings$snapshot.type(project = project) else "packages"
    desc <- .snapshot_description(project, type)
    ignored <- c(renv::settings$ignored.packages(project = project), .snapshot_self(project, desc))
    dev <- is.function(renv::settings$snapshot.dev) && renv::settings$snapshot.dev(project = project)
    requested <- .snapshot_requests(project, library, packages, type, dev)
    if (is.null(packages) && managed && any(dir.exists(file.path(library, "renv")))) {
      requested <- c(requested, "renv")
    }
    requested <- .policy_roots(setdiff(requested, c(names(base), ignored)))
    # "all" selects project packages only. Resolve their dependencies afterwards.
    if (use_system) {
      library <- result$libraries <- unique(c(library, .Library))
      remotes <- .project_remotes(desc, profile)
      # Unnamed remotes may supply a package unrelated to the repository
      # name. A read-only snapshot cannot resolve that identity online.
      recommended <- if (!any(names(remotes) == "")) setdiff(.snapshot_recommended(), names(remotes))
    }
    dependencies <- list()
    if (type %in% c("explicit", "implicit", "packrat") && length(desc)) {
      direct <- .project_description_deps(desc, profile, dev)
      dependencies$DESCRIPTION <- direct[!direct$package %in% c(rules$exclude, rules$skip), , drop = FALSE]
    }
    # renv preserves platform-specific records from the previous lockfile.
    if (file.exists(target) && !file.copy(target, path, copy.mode = FALSE)) {
      stop("Cannot stage the existing lockfile.")
    }
    # A file snapshot can rewrite .Rbuildignore. Discover against the real
    # project, but keep renv's infrastructure writes out of ordinary projects.
    destination <- project
    if (!managed) {
      destination <- tempfile("renvvv-snapshot-")
      if (!dir.create(destination)) stop("Cannot create temporary snapshot project.")
      on.exit(unlink(destination, recursive = TRUE), add = TRUE)
      if (length(ignored)) {
        renv::settings$ignored.packages(ignored, project = destination, persist = FALSE)
      }
    }
    take <- function(pkgs, file = NULL) {
      renv::snapshot(project = destination, library = library, packages = pkgs,
                     lockfile = file, prompt = FALSE)
    }
    previous <- options(renv.config.snapshot.validate = TRUE)
    on.exit(options(previous), add = TRUE)
    snapshot <- tryCatch(take(requested, path), error = identity)
    if (inherits(snapshot, "error")) {
      result$snapshot_error <- conditionMessage(snapshot)
      .strategy("File snapshot failed. Retrying in memory to recover readable records.")
      recovery <- .snapshot_recover(take, requested)
      result$omitted <- recovery$omitted
      snapshot <- recovery$snapshot
    }
    reported <- union(union(requested, names(snapshot$Packages)), setdiff(attached, names(base)))
    bundled <- FALSE
    for (pkg in reported) {
      location <- .snapshot_location(pkg, library, loaded, attached)
      result$locations[[pkg]] <- location
      if (pkg %in% rules$skip) next
      if (is.null(snapshot$Packages[[pkg]]) && !pkg %in% requested) next
      if (!.policy_snapshot_ok(pkg, location$library)) {
        result$policy_compliance <- "violated"
        result$policy_failures[[pkg]] <- "Installed identity does not satisfy the package policy."
        result$omitted[pkg] <- result$policy_failures[[pkg]]
        next
      }
      if (is.null(snapshot$Packages[[pkg]])) next
      if (use_system && identical(location$library, .Library) && !.Library %in% default) {
        bundled <- TRUE
        if (pkg %in% recommended) snapshot <- .snapshot_bundled(snapshot, pkg, baseline)
        if (!pkg %in% recommended || is.null(snapshot$Packages[[pkg]])) {
          result$omitted[pkg] <- "System package cannot supply the requested source."
          next
        }
      }
      snapshot$Packages[[pkg]] <- .snapshot_checksums(snapshot$Packages[[pkg]], rules$identities[[pkg]])
      deps <- tryCatch(.snapshot_dependencies(pkg, snapshot$Packages[[pkg]], library),
                       error = identity)
      if (inherits(deps, "error")) {
        result$omitted[pkg] <- conditionMessage(deps)
      } else {
        dependencies[[pkg]] <- deps
      }
    }
    snapshot$Packages[names(result$omitted)] <- NULL
    keep <- character()
    if (guarded) {
      snapshot$Packages[rules$skip] <- NULL
      protected <- union(c(rules$skip, rules$exclude), names(rules$pins))
      # A freshly selected dependency brings its own closure. For the rest,
      # follow the locked records, even if they are absent from the library.
      absent <- setdiff(names(baseline$Packages), names(snapshot$Packages))
      keep <- .policy_pending(baseline$Packages[absent], setdiff(absent, protected))
      if (length(keep)) {
        snapshot <- .snapshot_retain(snapshot, baseline, keep)
        for (pkg in keep) {
          record <- baseline$Packages[[pkg]]
          dependencies[[pkg]] <- .snapshot_locked_deps(record)
        }
      }
    }
    records <- snapshot$Packages
    missing <- setdiff(requested, c(names(records), names(result$omitted)))
    if (length(missing)) result$omitted[missing] <- "No installed record found"
    versions <- c(base, vapply(records, `[[`, character(1), "Version"))
    for (pkg in names(dependencies)) {
      problems <- .snapshot_unresolved(dependencies[[pkg]], versions, if (!pkg %in% keep) ignored)
      if (length(problems)) result$unresolved[[pkg]] <- problems
    }
    incomplete <- length(result$omitted) || length(result$unresolved) ||
      !is.null(result$snapshot_error)
    if (incomplete && !length(records)) {
      .strategy("Snapshot failed. No usable records found. Lockfile unchanged.")
      return(invisible(result))
    }

    if (incomplete || guarded || bundled) renv::lockfile_write(snapshot, path)
    result$packages <- .snapshot_validate(path, records)
    if (incomplete) {
      result$status <- "partial"
      result$candidate <- path
      .strategy("Partial snapshot saved separately. Lockfile unchanged. Omitted ",
                length(result$omitted), ", unresolved dependency groups ", length(result$unresolved), ".")
    } else {
      # Serialize the final comparison and replacement with setup writers.
      stage <- paste0(target, ".renvvv-stage")
      if (!dir.create(stage, mode = "0700", showWarnings = FALSE)) stop("Cannot stage the project lockfile.")
      on.exit(unlink(stage, recursive = TRUE), add = TRUE)
      if (!identical(.setup_lock_state(target), original)) stop("Lockfile changed during snapshot.")
      if (!file.rename(path, target)) stop("Cannot replace the project lockfile.")
      result$status <- "complete"
      result$candidate <- target
      .strategy("Snapshot complete. Updated the lockfile with ", length(records),
                if (length(records) == 1L) " package record." else " package records.")
    }
    invisible(result)
  }, error = function(e) {
    .strategy("Snapshot failed. Lockfile unchanged.")
    result$snapshot_error <- conditionMessage(e)
    invisible(result)
  })
}

#' @rdname renv3_snapshot
#' @export
renvvv_snapshot <- renv3_snapshot

# Keep protected records verbatim. When repository names collide, give
# the fresh records a distinct label for their own repository.
.snapshot_retain <- function(snapshot, baseline, keep) {
  retained <- baseline$Packages[keep]
  locked <- vapply(unlist(baseline$R$Repositories), .recovery_url, "")
  fresh <- vapply(unlist(snapshot$R$Repositories), .recovery_url, "")
  is_bioc <- function(record) identical(record$Source, "Bioconductor")
  bioc <- Filter(is_bioc, retained)
  if (length(bioc)) {
    release <- baseline$Bioconductor$Version
    if (is.null(release) || (!is.null(snapshot$Bioconductor$Version) &&
        !identical(snapshot$Bioconductor$Version, release))) {
      stop("Cannot preserve the locked Bioconductor release.")
    }
    # Release labels resolve through channel names such as BioCsoft.
    # Renaming a channel would silently redirect a retained record.
    channels <- intersect(names(.policy_bioc_repos(release)), names(locked))
    common <- intersect(channels, names(fresh))
    if (any(fresh[common] != locked[common])) stop("Conflicting Bioconductor repositories.")
    fresh[channels] <- locked[channels]
    snapshot$Bioconductor <- baseline$Bioconductor
  }
  for (record in retained) {
    if (!identical(record$Source, "Repository")) next
    url <- .recovery_record_repository(record, locked)
    if (is.na(url) || (!is.null(record$RemoteRepos) &&
        !identical(.recovery_url(record$RemoteRepos), url))) {
      stop("Cannot preserve the locked repository for ", record$Package, ".")
    }
    label <- record$Repository
    if (!label %in% names(locked)) label <- names(locked)[match(url, locked)]
    if (label %in% names(fresh) && !identical(fresh[[label]], url)) {
      alias <- utils::tail(make.unique(c(names(fresh), names(locked), label)), 1L)
      fresh[alias] <- fresh[[label]]
      for (pkg in names(snapshot$Packages)) {
        if (identical(snapshot$Packages[[pkg]]$Repository, label)) {
          snapshot$Packages[[pkg]]$Repository <- alias
        }
      }
    }
    fresh[label] <- url
  }
  if (length(bioc)) {
    # Also protect implicit public defaults on either side of the merge.
    check_origin <- function(record, repos) {
      origin <- .policy_record_repository(record, repos, release)
      if (is.na(origin) || !identical(origin, .policy_record_repository(record, fresh, release))) {
        stop("Cannot preserve the Bioconductor repository for ", record$Package, ".")
      }
    }
    for (record in bioc) check_origin(record, locked)
    for (record in Filter(is_bioc, snapshot$Packages)) {
      check_origin(record, unlist(snapshot$R$Repositories))
    }
  }
  snapshot$R$Repositories <- as.list(fresh)
  if (length(fresh)) .recovery_scope(list(R = snapshot$R), required = TRUE)
  snapshot$Packages[keep] <- retained
  snapshot
}

# A checkout may retain the startup hook but lack its renv directory.
# Never source project code to decide which library to use.
# A standalone lock and shared container storage defaults do not activate a project.
.project_managed <- function(project, profile, default) {
  nzchar(profile) || identical(project, renv::project()) ||
    nzchar(Sys.getenv("RENV_PATHS_LIBRARY")) || !.recovery_absent(default) ||
    !.recovery_absent(dirname(renv::paths$settings(project = project))) ||
    .snapshot_activation(project)
}

.snapshot_activation <- function(project) {
  path <- file.path(project, ".Rprofile")
  if (!file.exists(path)) return(FALSE)
  activates <- function(expr) {
    if (is.character(expr)) return(grepl("(^|/)renv/activate[.]R$", chartr("\\", "/", expr)))
    if (is.pairlist(expr)) return(any(vapply(as.list(expr), activates, logical(1))))
    if (!is.call(expr)) return(FALSE)
    fun <- expr[[1L]]
    if (identical(fun, quote(renv::load)) || identical(fun, quote(renv::activate))) return(TRUE)
    # Recognise literal suffixes even when the prefix is dynamic or the
    # activation path is assigned to a variable before source() is called.
    if (identical(fun, quote(file.path)) || identical(fun, quote(base::file.path))) {
      args <- as.list(expr)[-1L]
      args$fsep <- NULL
      if (identical(unname(utils::tail(args, 2L)), list("renv", "activate.R"))) return(TRUE)
    }
    any(vapply(as.list(expr), activates, logical(1)))
  }
  any(vapply(parse(file = path, keep.source = FALSE), activates, logical(1)))
}

# renv can silently skip malformed DESCRIPTION lines during discovery.
# Validate the file and mirror its exclusion of the package under development.
.snapshot_description <- function(project, type) {
  path <- file.path(project, "DESCRIPTION")
  if (!file.exists(path)) return(NULL)
  # dependencies() reports no source row for an R-only DESCRIPTION. Use
  # renv's own ignore matcher rather than guessing from the returned rows.
  if (type %in% c("implicit", "packrat") &&
      any(file.exists(file.path(project, c(".renvignore", ".gitignore"))))) {
    ignored <- get0("renv_renvignore_exec", asNamespace("renv"), inherits = FALSE)
    if (!is.function(ignored)) stop("Cannot determine whether renv ignores DESCRIPTION.")
    if (ignored(project, project, path)) {
      # Self exclusion still applies when dependencies are out of scope.
      fields <- c("Package", "Type", "Config/renv/snapshot/include-self")
      return(tryCatch({
        identity <- read.dcf(path, fields = fields)[1L, ]
        identity[!is.na(identity)]
      }, error = function(e) NULL))
    }
  }
  dcf <- read.dcf(path)
  if (nrow(dcf) != 1L) stop("Expected one project DESCRIPTION record.")
  dcf[1L, ]
}

.snapshot_self <- function(project, desc) {
  desc <- as.list(desc)
  pkg <- desc[["Package"]]
  type <- desc[["Type"]]
  if (is.null(pkg) || (!is.null(type) && tolower(type) != "package")) return(NULL)
  ignore <- getOption("renv.snapshot.ignore.self")
  if (!is.null(ignore)) return(if (isTRUE(ignore)) pkg)
  include <- desc[["Config/renv/snapshot/include-self"]]
  if (!is.null(include)) return(if (!include %in% c("TRUE", "True", "true", "T", "1")) pkg)
  if (pkg != "renv" && !file.exists(file.path(project, "inst", "golem-config.yml"))) pkg
}

.snapshot_requests <- function(project, library, packages, type, dev) {
  if (is.null(packages)) {
    packages <- switch(type,
      all = unlist(lapply(library, function(lib) {
        # list.files() can silently return an empty vector on access failure.
        mode <- if (.Platform$OS.type == "windows") 4L else 5L
        if (file.access(lib, mode) != 0L) stop("Cannot read the snapshot library.")
        entries <- list.files(lib, pattern = "^[A-Za-z][A-Za-z0-9.]*$")
        paths <- file.path(lib, entries)
        installed <- file.exists(file.path(paths, "DESCRIPTION")) |
          file.exists(file.path(paths, "Meta", "package.rds"))
        # On Windows even a dangling link can satisfy file.exists().
        broken <- !file.exists(paths)
        if (.Platform$OS.type == "windows" && any(!installed)) {
          broken[!installed] <- if (requireNamespace("fs", quietly = TRUE)) {
            broken[!installed] | fs::is_link(paths[!installed])
          } else {
            TRUE
          }
        }
        entries[installed | broken]
      }), use.names = FALSE),
      custom = {
        filter <- getOption("renv.snapshot.filter")
        if (is.character(filter)) filter <- eval(parse(text = filter), envir = baseenv())
        if (!is.function(filter)) stop("Expected a function in renv.snapshot.filter.")
        filter(project)
      },
      implicit = , packrat = , explicit = {
        path <- if (type == "explicit") file.path(project, "DESCRIPTION") else project
        if (!file.exists(path)) stop("Missing project DESCRIPTION.")
        deps <- .scan_dependencies(path, root = project, library = library, errors = "fatal", dev = dev)
        # A lockfile itself adds a synthetic renv dependency on a second scan.
        # Keep explicit uses and avoid dropping an existing project pin.
        synthetic <- deps$Package == "renv" & basename(deps$Source) == "renv.lock"
        if (any(synthetic)) {
          lock <- renv::paths$lockfile(project = project)
          if (!file.exists(lock) || is.null(renv::lockfile_read(lock)$Packages$renv)) {
            deps <- deps[!synthetic, ]
          }
        }
        deps$Package
      },
      stop("Unsupported snapshot type: ", type)
    )
    if (is.null(packages)) stop("Could not determine the requested packages.")
  }
  .unify_validate_strings(packages, "Packages")
  packages
}

.snapshot_recover <- function(take, requested) {
  # A missing dependency can fail renv's file validation even when every
  # record is readable. Only isolate individual roots if that batch fails.
  snapshot <- tryCatch(take(requested), error = function(e) NULL)
  omitted <- character()
  if (is.null(snapshot)) {
    .strategy("Batch snapshot failed. Trying each requested package separately.")
    for (pkg in requested) {
      part <- tryCatch(take(pkg), error = identity)
      if (inherits(part, "error")) {
        omitted[pkg] <- conditionMessage(part)
      } else {
        if (is.null(snapshot)) snapshot <- part
        snapshot$Packages[names(part$Packages)] <- part$Packages
      }
    }
  }
  list(snapshot = snapshot, omitted = omitted)
}

# Keep session state separate from the records used to restore the project.
.snapshot_location <- function(pkg, library, loaded, attached) {
  installed <- find.package(pkg, lib.loc = library, quiet = TRUE)
  selected <- if (length(installed)) dirname(installed[1L]) else NA_character_
  list(
    library = selected,
    version = if (is.na(selected)) NA_character_ else .pkg_installed_version(pkg, selected),
    attached = pkg %in% attached,
    loaded_version = if (pkg %in% loaded) as.character(getNamespaceVersion(pkg)),
    loaded_path = if (pkg %in% loaded) getNamespaceInfo(pkg, "path")
  )
}

.project_description_fields <- function(profile, dev = FALSE) {
  c("Depends", "Imports", "LinkingTo", if (dev) "Suggests",
    if (!profile %in% c("", "default")) paste0("Config/renv/profiles/", profile, "/dependencies"))
}

.project_description_deps <- function(desc, profile, dev = FALSE) {
  .recovery_hard_deps(desc[.project_description_fields(profile, dev)])
}

.snapshot_dependencies <- function(pkg, record, library) {
  if (!identical(pkg, record$Package) || !grepl("^[A-Za-z]([A-Za-z0-9.]*[A-Za-z0-9])?$", pkg)) {
    stop("Invalid or mismatched package name")
  }
  if (length(record$Version) != 1L || is.na(package_version(record$Version, strict = FALSE))) {
    stop("Invalid package version")
  }
  # Platform-specific records preserved by renv may have no local installation.
  # renv stops at the first entry, including a damaged cache link. R's
  # find.package() can skip that entry when reporting available versions.
  paths <- file.path(library, pkg)
  first <- paths[!.recovery_absent(paths)][1L]
  if (is.na(first)) return(NULL)
  path <- file.path(first, "DESCRIPTION")
  if (!file.exists(path)) stop("Missing DESCRIPTION")
  fields <- read.dcf(path, fields = c("Depends", "Imports", "LinkingTo"))
  .recovery_hard_deps(fields[1L, ])
}

.snapshot_locked_deps <- function(record) {
  rbind(.policy_deps(record), .recovery_hard_deps(.locked_requirements(record)))
}

.snapshot_unresolved <- function(deps, versions, ignored) {
  problems <- character()
  for (i in seq_len(nrow(deps))) {
    name <- deps$package[i]
    if (is.na(name)) {
      problems <- c(problems, "Invalid dependency declaration")
    } else if (!name %in% ignored) {
      actual <- versions[name]
      if (is.na(actual)) {
        problems <- c(problems, name)
      } else if (nzchar(deps$operator[i]) &&
                 !.recovery_version_ok(actual, deps$operator[i], deps$version[i])) {
        problems <- c(problems, sprintf("%s %s %s (found %s)", name, deps$operator[i],
                                        deps$version[i], actual))
      }
    }
  }
  unique(problems)
}

# renv can omit verified archive evidence when regenerating a record.
.snapshot_checksums <- function(record, pin) {
  if (!is.null(pin$sha256)) record$SHA256 <- pin$sha256
  if (!is.null(pin$md5)) record$MD5sum <- pin$md5
  record
}

.snapshot_validate <- function(path, records) {
  candidate <- renv::lockfile_read(path)
  valid <- function(pkg) {
    row <- candidate$Packages[[pkg]]
    identical(row$Package, pkg) && is.character(row$Version) &&
      nzchar(row$Version) && identical(row$Version, records[[pkg]]$Version) &&
      identical(row$Source, records[[pkg]]$Source) &&
      identical(row$SHA256, records[[pkg]]$SHA256) &&
      identical(row$MD5sum, records[[pkg]]$MD5sum)
  }
  if (!is.character(candidate$R$Version) || !nzchar(candidate$R$Version) ||
      !is.list(candidate$Packages) || !setequal(names(candidate$Packages), names(records)) ||
      !all(vapply(names(records), valid, logical(1)))) {
    stop("Invalid snapshot candidate.")
  }
  candidate$Packages
}

.snapshot_recommended <- function() {
  rownames(utils::installed.packages(lib.loc = .Library, priority = "recommended"))
}

.snapshot_bundled <- function(snapshot, pkg, previous) {
  record <- snapshot$Packages[[pkg]]
  if (is.null(record)) return(snapshot)
  locked <- previous$Packages[[pkg]]
  repositories <- unlist(snapshot$R$Repositories)
  url <- .policy_record_repository(record, repositories)
  # A local repository can occupy the CRAN label. Only R's verified
  # recommendation may use the public release stream in its place.
  if (!.policy_cran_mirror(url) && identical(record$Repository, "CRAN") &&
      !any(startsWith(names(record), "Remote"))) url <- "https://cloud.r-project.org"
  path <- file.path(.Library, pkg)
  desc <- read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
  if (!.policy_cran_mirror(url) || .policy_git(locked) || .policy_archive_pinned(locked) ||
      (!is.null(locked) && !.policy_cran_mirror(
        .policy_record_repository(locked, .policy_repositories(previous)))) ||
      !identical(record$Source, "Repository") || !identical(record$Package, pkg) ||
      !.policy_origin(desc, record, url, NULL, path)) {
    snapshot$Packages[[pkg]] <- NULL
    return(snapshot)
  }
  if (!url %in% repositories) {
    label <- make.unique(c(names(repositories), "CRAN"))[length(repositories) + 1L]
    snapshot$R$Repositories[[label]] <- url
  }
  snapshot$Packages[[pkg]]$Repository <- names(snapshot$R$Repositories)[
    match(url, unlist(snapshot$R$Repositories))]
  snapshot
}
