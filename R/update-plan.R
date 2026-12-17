# Resolve settings against the active project even from a subdirectory.
# Keep this lookup separate from the caller's choice of target library.
.update_settings <- function(project) {
  if (is.null(project)) {
    project <- renv::project(default = NULL)
    if (!is.null(project) && !dir.exists(project)) project <- NULL
  }
  root <- if (is.null(project)) getwd() else project
  list(project = project, root = root, types = .update_filter(root),
       ignored = renv::settings$ignored.packages(project = root))
}

# Use the native project setting when available. Released renv 1.3.1
# otherwise ignores the setting saved by a newer collaborator.
.update_filter <- function(project) {
  if (is.function(renv::settings$update.filter)) {
    types <- renv::settings$update.filter(project = project)
  } else {
    path <- renv::paths$settings(project = project)
    types <- getOption("renv.settings.update.filter")
    if (is.null(types) && file.exists(path) &&
        any(grepl("update.filter", readLines(path, warn = FALSE), fixed = TRUE))) {
      if (!requireNamespace("jsonlite", quietly = TRUE)) {
        stop("Reading update.filter with this renv requires jsonlite.", call. = FALSE)
      }
      types <- jsonlite::read_json(path, simplifyVector = TRUE)[["update.filter"]]
    }
  }
  if (!length(types)) return(character())
  if (!is.character(types) || anyNA(types) ||
      any(!grepl("^binary$|^[a-z]+[.]binary([.][[:alnum:]_-]+)?$", types))) {
    stop("Invalid update.filter binary package type.", call. = FALSE)
  }
  if ("binary" %in% types) {
    # CRAN binary layouts used by renv for the running R series.
    mac <- if (getRversion() >= "4.6") {
      c("mac.binary.sonoma-arm64", "mac.binary.big-sur-x86_64")
    } else if (getRversion() >= "4.3") {
      c("mac.binary.big-sur-arm64", "mac.binary.big-sur-x86_64")
    } else if (getRversion() >= "4.1") {
      c("mac.binary.big-sur-arm64", "mac.binary")
    } else "mac.binary"
    types <- union(setdiff(types, "binary"), c("win.binary", mac))
  }
  unique(types)
}

.update_index <- function(repos, type) {
  if (!length(repos) || "@CRAN@" %in% repos) return(NULL)
  # Host architecture and OS filters would hide foreign binary packages.
  filters <- if (type == "source") c("R_version", "OS_type", "duplicates") else "R_version"
  suppressWarnings(.update_available(list(
    repos = repos, type = type, filters = filters, fields = c("NeedsCompilation", "OS_type")
  )))
}

.update_available <- function(query) {
  old <- options(warn = max(0L, getOption("warn")))
  on.exit(options(old), add = TRUE)
  incomplete <- FALSE
  index <- tryCatch(withCallingHandlers(
    do.call(utils::available.packages, query),
    warning = function(w) {
      # R temporarily silences intermediate PACKAGES.rds and .gz failures.
      # Only a final warning means the returned index may be incomplete.
      if (getOption("warn") >= 0L) incomplete <<- TRUE
      if (old$warn < 0L) invokeRestart("muffleWarning")
    }
  ), error = function(e) NULL)
  if (incomplete && !is.null(index)) attr(index, "incomplete") <- TRUE
  index
}

.update_binary_hold <- function(pkg, version, indexes, fields) {
  if (!length(indexes) || isTRUE(fields["NeedsCompilation"] == "no")) return(NULL)
  types <- names(indexes)
  os <- fields["OS_type"]
  if (!is.na(os) && nzchar(os)) types <- types[startsWith(types, "win.") == (os == "windows")]
  missing <- Filter(function(type) {
    db <- indexes[[type]]
    is.null(db) || !any(db[, "Package"] == pkg & db[, "Version"] == version, na.rm = TRUE)
  }, types)
  if (length(missing)) paste("Binary not verified for", paste(missing, collapse = ", "))
}

# Classify once so preview, update references and staged dependency checks
# all use the same source, including when the lock lacks a release.
.update_lock_records <- function(args) {
  records <- .provision_lockfile(args)
  lock <- args$lockfile
  locked <- .policy_repositories(lock)
  channels <- .policy_bioc_repos(lock$Bioconductor$Version, locked)
  lapply(records, function(rec) {
    if (!identical(rec$Source, "Repository") || !is.null(rec$RemoteUsername) ||
        !is.null(rec$Path)) return(rec)
    origin <- .recovery_record_repository(rec, locked)
    if (is.na(origin) && !is.null(rec$Repository)) origin <- rec$Repository
    if (isTRUE(rec$Repository %in% names(channels)) ||
        isTRUE(grepl("^Bioconductor( |$)", rec$Repository)) ||
        .policy_bioc_origin(origin, channels)) {
      rec$Source <- "Bioconductor"
      if (is.null(rec$RemoteType)) rec$RemoteType <- "bioc"
    }
    rec
  })
}

# Both staged and retained clients can import dependencies absent from the lock.
# Changed packages and selected roots are checked directly by the caller.
.update_dependency_failures <- function(roots, library) {
  rules <- getOption("renvvv.package.policy")
  pinned <- names(rules$identities)
  constrained <- setdiff(c(pinned, names(rules$limits)), roots)
  if (!length(constrained) && !isTRUE(rules$explicit_limit)) return(list())
  deps <- .recovery_dependents_of(library, roots, include_missing = TRUE)
  # A pin needs evidence. Movement caps only apply to installed, mutable copies.
  inspect <- deps[deps %in% pinned | (!deps %in% rules$skip &
                  file.exists(file.path(library, deps, "DESCRIPTION")))]
  failed <- inspect[!vapply(inspect, .policy_installed_ok, FALSE, library = library)]
  blocked <- list()
  if (length(failed)) for (pkg in roots) {
    bad <- intersect(failed, .recovery_dependents_of(library, pkg, include_missing = TRUE))
    if (length(bad)) {
      blocked[[pkg]] <- paste("Dependency violates package policy:", paste(bad, collapse = ", "))
    }
  }
  blocked
}

# Inspect only metadata. Native update(check = TRUE) can initialise pak
# or install BiocManager before processing the check flag.
.update_review <- function(records, args, skip, types) {
  library <- .provision_library(args$library)
  repos <- args$repos
  if (is.null(repos)) repos <- renv::config$repos.override()
  if (is.null(repos)) repos <- getOption("repos")
  rules <- getOption("renvvv.package.policy")
  skip <- union(skip, rules$skip)
  roots <- setdiff(names(records), skip)
  plain <- Filter(function(pkg) {
    rec <- records[[pkg]]
    identical(rec$Source, "Repository") && is.null(rec$RemoteUsername) && is.null(rec$Path)
  }, roots)
  source <- if (length(plain)) .update_index(repos, "source")
  binaries <- if (length(roots)) {
    stats::setNames(lapply(types, function(type) .update_index(repos, type)), types)
  }
  candidates <- intersect(plain, rownames(source))
  if (length(candidates)) {
    deps <- tools::package_dependencies(candidates, db = source, recursive = TRUE)
    # A locked dependency already has a source, possibly a Git branch.
    extra <- setdiff(unlist(deps), names(records))
    candidates <- union(candidates, intersect(extra, rownames(source)))
  }
  current <- vapply(union(names(records), candidates), .pkg_installed_version, "", library = library)
  updates <- Filter(function(pkg) {
    is.na(current[pkg]) || utils::compareVersion(current[pkg], source[pkg, "Version"]) < 0L
  }, setdiff(candidates, skip))
  held <- policy_failures <- list()
  # Missing index rows can otherwise fall through to a fresh installer lookup.
  review <- union(updates, setdiff(plain, candidates))
  for (pkg in intersect(review, names(rules$identities))) {
    origin <- rules$identities[[pkg]]$origin
    if (!is.null(origin) && (!pkg %in% candidates || !"Repository" %in% colnames(source) ||
        !isTRUE(source[pkg, "Repository"] == utils::contrib.url(origin, type = "source")))) {
      held[[pkg]] <- policy_failures[[pkg]] <- "Candidate repository does not verify the source pin."
    }
  }
  for (pkg in setdiff(updates, names(held))) {
    rec <- records[[pkg]]
    if (is.null(rec)) rec <- list(Package = pkg)
    if (!.policy_allows(rec, source[pkg, "Version"])) {
      held[[pkg]] <- "Candidate exceeds the movement limit or conflicts with the pinned version."
      next
    }
    held[[pkg]] <- .update_binary_hold(pkg, source[pkg, "Version"], binaries, source[pkg, ])
  }
  # An already-current dependency may still violate its pin or movement cap.
  retained <- setdiff(candidates, updates)
  invalid <- Filter(function(pkg) !.policy_installed_ok(pkg, library), retained)
  # Propagate holds only when the installed dependency cannot satisfy a client.
  repeat {
    before <- length(held)
    for (pkg in setdiff(updates, names(held))) {
      deps <- .recovery_hard_deps(source[pkg, c("Depends", "Imports", "LinkingTo")])
      for (i in which(deps$package %in% c(names(held), skip, invalid))) {
        dep <- deps$package[i]
        installed <- .pkg_installed_version(dep, library)
        if (is.na(installed) || !.policy_installed_ok(dep, library) ||
            (nzchar(deps$operator[i]) &&
             !.recovery_version_ok(installed, deps$operator[i], deps$version[i]))) {
          held[[pkg]] <- trimws(paste("Requires held dependency", dep, deps$condition[i]))
          if (dep %in% c(rules$skip, invalid, names(policy_failures))) {
            policy_failures[[pkg]] <- held[[pkg]]
          }
          break
        }
      }
    }
    if (length(held) == before) break
  }
  list(source = source, repos = repos, binaries = binaries, held = held, installed = current,
       updates = updates, plain = plain, invalid = invalid, policy_failures = policy_failures)
}

.update_preview <- function(records, args, skip, types, github, non_github, worker_repos) {
  args <- .provision_target_args(args)
  gh <- names(Filter(function(rec) !is.null(rec$RemoteUsername), records))
  skip <- union(skip, c("renv", if (!github) gh, if (!non_github) setdiff(names(records), gh)))
  plan <- .update_review(records, args, skip, types)
  compare <- length(plan$plain) && length(worker_repos) &&
    !identical(unname(worker_repos), unname(unlist(plan$repos)))
  if (compare) worker <- .update_index(worker_repos, "source")
  rows <- lapply(names(records), function(pkg) {
    installed <- unname(plan$installed[pkg])
    candidate <- if (pkg %in% plan$plain && pkg %in% rownames(plan$source)) {
      unname(plan$source[pkg, "Version"])
    }
    reason <- plan$held[[pkg]]
    outcome <- if (pkg %in% skip) {
      "skipped"
    } else if (is.null(candidate)) {
      reason <- if (pkg %in% plan$plain) "No verified repository candidate." else
        "This source requires resolution outside a metadata preview."
      "unverified"
    } else if (compare && (!pkg %in% rownames(worker) ||
                           !identical(candidate, unname(worker[pkg, "Version"])))) {
      reason <- "The worker repositories do not confirm the session candidate."
      candidate <- NULL
      "unverified"
    } else if (!is.null(reason)) {
      "held_back"
    } else if (is.na(installed)) "would_install" else if (pkg %in% plan$updates) {
      "would_update"
    } else if (!.policy_allows(records[[pkg]], installed)) {
      reason <- "Installed version exceeds the movement limit or conflicts with the pinned version."
      "held_back"
    } else if (pkg %in% plan$invalid) {
      reason <- "Installed package does not verify the pinned identity."
      "held_back"
    } else "already_current"
    list(package = pkg, actual_version = installed, candidate = candidate,
         outcome = outcome, reason = reason, attempts = 0L)
  })
  unknown <- any(vapply(rows, function(row) row$outcome == "unverified", FALSE))
  list(operation = "update", preview = TRUE, policy_sources = getOption("renvvv.package.policy")$sources,
       status = if (unknown) "partial" else "complete",
       library = .provision_library(args$library), packages = rows, attempts = 0L,
       effective_backends = I(character()), attempt_log = list())
}
