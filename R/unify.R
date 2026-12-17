#' Unify renv Lockfiles into One Environment
#'
#' Restore packages into a disposable library and snapshot the packages that
#' can be used together. The input lockfiles, their renv pins, and other
#' libraries are kept intact. Unification may populate the configured renv
#' cache. Cache purging is a separate operation.
#'
#' @param lockfiles Ordered character vector of local lockfile paths.
#' @param lockfile Destination for the restore snapshot.
#' @param packages Additional package references as accepted by [renv3_install()].
#'   Lockfile records take precedence over extra requests of the same package.
#' @param exclude Package names to omit, including when pulled in as
#'   dependencies. The provisioning copy of renv is always excluded.
#' @param strategy With `"last-lockfile-wins"`, restore in input order,
#'   retaining earlier installations if replacing them would break the
#'   environment. With `"latest-package-version-wins"`, attempt one set of
#'   the highest requested versions, with ties resolved by the later input.
#'   If a package is still missing, try the original inputs in reverse order
#'   without replacing usable packages for an alternative. Version selection
#'   uses only the input lockfiles.
#' @param update_lockfile Optional destination for a separate updated snapshot.
#'   Updates start from the unified restore records and also attempt eligible
#'   packages that are still missing.
#' @param repos Named repositories for extra installs, updates and snapshots.
#'   By default these are collected from the inputs, in reverse input order,
#'   or inherited from the caller when the inputs have no repositories.
#'   Restores use the repositories recorded by their inputs.
#' @param backend Backend for extra installs and updates. One of `"auto"`,
#'   `"native"` or `"pak"`, as in [renv3_install()].
#' @param restore_backend Backend for exact restores.
#' @param split_depth Bisection depth for the selected provisioning backends.
#'
#' @details
#' Output directories must exist and the destination files must be new. The
#' snapshots record the running R version. Differences in input R major/minor
#' versions are reported. Inputs must agree on any recorded Bioconductor
#' version. Python environments and project-relative package sources cannot be
#' unified. Each published package must have compatible hard dependencies and
#' a namespace that loads in a fresh R session using the unified library.
#'
#' @return Invisibly, a list with overall `status` (`"complete"`, `"partial"`
#'   or `"failed"`), the `strategy`, and `restore` and optional `update`
#'   results. Each phase reports its `status`, exported `lockfile` path
#'   (if written), and `packages`. Restore package rows include the input
#'   records, which input was preferred, identity conflicts, the actual
#'   snapshotted record, usability, and any deviation. The update phase also
#'   includes the underlying [renv3_update()] result.
#'
#' @examples
#' \dontrun{
#' renv3_unify(c("project-a/renv.lock", "project-b/renv.lock"),
#'              lockfile = "unified.lock", update_lockfile = "unified-updated.lock")
#' }
#' @export
#' @rdname renvvv_unify
#' @aliases renvvv_unify
renv3_unify <- function(lockfiles = character(), lockfile, packages = character(),
                         exclude = character(),
                         strategy = c("last-lockfile-wins", "latest-package-version-wins"),
                         update_lockfile = NULL, repos = NULL, backend = "auto",
                         restore_backend = backend, split_depth = 3L) {
  strategy <- match.arg(strategy)
  .backend_args(backend, FALSE, FALSE)
  .backend_args(restore_backend, FALSE, FALSE)
  .recovery_check_args(split_depth, "exact", FALSE)
  .unify_validate_strings(lockfiles, "lockfiles")
  .unify_validate_strings(packages, "packages")
  .unify_validate_strings(exclude, "exclude")
  if (!length(lockfiles) && !length(packages)) stop("Supply lockfiles or packages.", call. = FALSE)

  lockfiles <- normalizePath(lockfiles, winslash = "/", mustWork = TRUE)
  destination <- .unify_destination(lockfile, lockfiles)
  updated_destination <- if (!is.null(update_lockfile)) .unify_destination(update_lockfile, lockfiles)
  if (anyDuplicated(.unify_path_key(c(destination, updated_destination)))) {
    stop("Use distinct snapshot paths.", call. = FALSE)
  }

  locks <- lapply(lockfiles, function(file) {
    lock <- .recovery_lock(list(lockfile = file))
    if (length(lock$Python)) stop("Cannot unify a Python environment: ", file, call. = FALSE)
    records <- .provision_lockfile(list(lockfile = lock))
    names <- names(records)
    if (anyNA(names) || anyDuplicated(names) ||
        any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", names))) {
      stop("Invalid package names in ", file, call. = FALSE)
    }
    for (name in names) {
      record <- records[[name]]
      if (!is.list(record) || !identical(record$Package, name) ||
          !is.character(record$Version) || length(record$Version) != 1L ||
          anyNA(numeric_version(record$Version, strict = FALSE))) {
        stop("Invalid lockfile record for ", name, " in ", file, call. = FALSE)
      }
    }
    lock$Packages <- records[!names %in% c(exclude, "renv")]
    .provision_check_sources(lock)
    lock
  })

  r_versions <- unique(unlist(lapply(locks, function(lock) lock$R$Version)))
  r_series <- function(versions) sub("^([0-9]+\\.[0-9]+).*$", "\\1", versions)
  if (any(r_series(r_versions) != r_series(as.character(getRversion())))) {
    warning("Unifying with R ", getRversion(), " while inputs record R ",
            paste(r_versions, collapse = ", "), ".", call. = FALSE)
  }
  bioc <- unique(unlist(lapply(locks, function(lock) lock$Bioconductor$Version)))
  if (length(bioc) > 1L) stop("The inputs record different Bioconductor versions.", call. = FALSE)

  input_repos <- lapply(locks, function(lock) unlist(lock$R$Repositories))
  merged_repos <- .unify_repos(do.call(c, rev(input_repos)))
  if (!length(merged_repos)) merged_repos <- .unify_repos(getOption("repos"))
  if (is.null(repos)) repos <- merged_repos
  repos <- .unify_repos(repos)
  blocked <- union(exclude, "renv")
  requested <- unique(unlist(lapply(locks, function(lock) names(lock$Packages))))
  extras <- stats::setNames(packages, vapply(packages, .extract_pkg_name, ""))
  if (any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", names(extras))) ||
      anyDuplicated(names(extras)[!names(extras) %in% c(blocked, requested)])) {
    stop("Supply at most one identifiable extra reference per package.", call. = FALSE)
  }
  extras <- extras[!names(extras) %in% c(blocked, requested)]

  choices <- stats::setNames(lapply(requested, function(pkg) {
    indices <- which(vapply(locks, function(lock) pkg %in% names(lock$Packages), FALSE))
    records <- lapply(indices, function(i) locks[[i]]$Packages[[pkg]])
    ids <- Map(.unify_identity, records, input_repos[indices])
    chosen <- if (strategy == "last-lockfile-wins") length(indices) else {
      versions <- numeric_version(vapply(records, `[[`, "", "Version"))
      order(versions, seq_along(versions), decreasing = TRUE)[1L]
    }
    list(requested = Map(function(i, record) list(lockfile = lockfiles[[i]], record = record),
                         indices, records),
         conflict = length(unique(ids)) > 1L,
         preferred = indices[[chosen]], selected = records[[chosen]])
  }), requested)
  preferred <- lapply(choices, function(choice) {
    record <- choice$selected
    url <- .recovery_record_repository(record, input_repos[[choice$preferred]])
    if (!is.na(url)) record$Repository <- names(merged_repos)[match(url, merged_repos)]
    record
  })

  project <- tempfile("renvvv-unify-")
  if (!dir.create(project, mode = "0700")) stop("Cannot create the unification project.")
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  on.exit(.recovery_release(project), add = TRUE)
  library <- file.path(project, "library")
  if (!dir.create(library)) stop("Cannot create the unification library.")
  request_file <- file.path(project, "renv.lock")
  probe <- .recovery_probe_script(project)
  # renv 1.0.0 inventories site and recommended packages in its internal
  # restore snapshot. Include their read-only locations so that inventory
  # can resolve them. The staging library remains the sole install target.
  legacy_libraries <- if (utils::packageVersion("renv") <= "1.0.0") {
    unique(c(.Library.site, .Library))
  }
  env <- c(RENV_PATHS_LOCKFILE = request_file, RENV_PATHS_RENV = "renv")
  previous <- Sys.getenv(names(env), unset = NA)
  do.call(Sys.setenv, as.list(env))
  on.exit({
    Sys.unsetenv(names(previous)[is.na(previous)])
    if (any(!is.na(previous))) do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
  }, add = TRUE)
  old <- options(renv.config.auto.snapshot = FALSE, renv.config.activate.prompt = FALSE,
                 repos = repos, renv.config.repos.override = repos)
  on.exit(options(old), add = TRUE)
  if (length(bioc)) renv::settings$bioconductor.version(bioc, project = project)
  context <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(merged_repos)))
  if (length(bioc)) context$Bioconductor <- list(Version = bioc)

  attempts <- list()
  retained <- list()
  write_request <- function(lock) {
    if (file.exists(request_file)) unlink(request_file)
    renv::lockfile_write(lock, file = request_file)
  }
  restore <- function(lock, label, keep = character()) {
    pending <- setdiff(names(lock$Packages), keep)
    if (!length(pending)) return(invisible())
    write_request(lock)
    # renv's standard path also consults the repos override, including under
    # R CMD check. Scope it to the repositories for this exact request.
    source_repos <- unlist(lock$R$Repositories)
    if (!length(source_repos)) source_repos <- repos
    old <- options(repos = source_repos, renv.config.repos.override = source_repos)
    on.exit(options(old))
    run <- .unify_stage(library, project, probe, union(blocked, keep), function(stage) {
      renvvv_restore(skip = union(blocked, keep), backend = restore_backend,
                     split_depth = split_depth, prefer_binaries = FALSE, details = TRUE,
                     args_restore = list(project = project, library = c(stage, legacy_libraries)))
    }, locked = lock$Packages[pending], repos = source_repos)
    attempts[[label]] <<- run$result
    retained[names(run$retained)] <<- run$retained
  }
  if (strategy == "latest-package-version-wins") {
    restore(c(context, list(Packages = preferred)), "preferred")
  }
  input_order <- seq_along(locks)
  if (strategy == "latest-package-version-wins") input_order <- rev(input_order)
  for (i in input_order) {
    keep <- if (strategy == "latest-package-version-wins") .unify_installed(library) else character()
    restore(locks[[i]], paste0("input_", i), keep)
  }

  install <- function(refs) {
    request <- context
    request$R$Repositories <- as.list(repos)
    write_request(c(request, list(Packages = list())))
    .unify_stage(library, project, probe, blocked, function(stage) {
      renvvv_install(unname(refs), backend = backend, split_depth = split_depth,
                     prefer_binaries = FALSE, details = TRUE,
                     args_install = list(project = project, library = stage))
    })
  }
  if (length(extras)) {
    run <- install(extras)
    attempts$extras <- run$result
    retained[names(run$retained)] <- run$retained
  }
  original <- .unify_snapshot(project, library, repos, destination, "restore")
  packages <- c(choices, lapply(extras, function(ref) list(reference = ref)))
  installed <- .unify_installed(library)
  report <- lapply(names(packages), function(pkg) {
    row <- packages[[pkg]]
    row["actual"] <- list(original$records[[pkg]])
    present <- pkg %in% installed
    row$usability <- if (present) "loadable" else "not-installed"
    actual <- .unify_identity(row$actual, original$repos)
    selected <- if (is.null(row$selected)) {
      extra <- .provision_request(row$reference)
      if (.provision_repository_source(extra$source)) extra$source <- NA_character_
      extra
    } else {
      .unify_identity(row$selected, input_repos[[row$preferred]])
    }
    matches <- .unify_matches(selected, actual)
    row$status <- if (matches) "selected" else if (present) "retained" else "missing"
    row["reason"] <- list(if (!matches) {
      why <- retained[[pkg]]
      if (!is.null(why)) why else if (present) {
        "The preferred record was not restored; the available installation was kept."
      } else {
        "No requested record could be installed and used together with the unified library."
      }
    })
    row
  })
  names(report) <- names(packages)
  restore_status <- if (is.null(original$lockfile) || (length(report) && !length(original$records))) {
    "failed"
  } else if (any(vapply(report, function(row) row$status != "selected", FALSE))) {
    "partial"
  } else {
    "complete"
  }
  original$status <- restore_status
  original$packages <- report
  original$attempts <- attempts

  updated <- NULL
  if (!is.null(updated_destination) && !is.null(original$lockfile)) {
    # An absent extra still gets its original reference attempted even when
    # it could not be resolved to a record during the restore phase.
    missing_extras <- extras[!names(extras) %in% .unify_installed(library)]
    retry <- if (length(missing_extras)) install(missing_extras)
    start <- if (length(missing_extras)) {
      .unify_read_snapshot(project, library, repos, file.path(project, "update-start.lock"))
    } else {
      renv::lockfile_read(file.path(project, "restore-snapshot.lock"))
    }
    start$Packages <- c(start$Packages, preferred[!names(preferred) %in% names(start$Packages)])
    write_request(start)

    # Explicit target from #80. The private renv.lock also lets isolated
    # provisioners use the same request set.
    run <- .unify_stage(library, project, probe, blocked, function(stage) {
      renvvv_update(skip = blocked, backend = backend, split_depth = split_depth,
                    prefer_binaries = FALSE, details = TRUE,
                    args_update = list(project = project, library = stage))
    })
    updated <- .unify_snapshot(project, library, repos, updated_destination, "updated")
    updated$result <- run$result
    updated$extra_retry <- retry$result
    updated$retained <- run$retained
    updated$status <- if (is.null(updated$lockfile)) "failed" else if (
      run$result$status == "complete" && !length(run$retained) &&
      all(c(requested, names(extras)) %in% names(updated$records))
    ) "complete" else if (length(updated$records)) "partial" else "failed"
    updated$packages <- lapply(run$result$packages, function(row) {
      row["actual"] <- list(updated$records[[row$package]])
      if (row$package %in% names(run$retained)) {
        row$outcome <- "held_back"
        row$reason <- run$retained[[row$package]]
      }
      row
    })
  }
  statuses <- c(original$status, updated$status)
  status <- if (all(statuses == "complete")) "complete" else if (all(statuses == "failed")) "failed" else "partial"
  invisible(list(status = status, strategy = strategy, input_lockfiles = lockfiles,
                 input_r_versions = r_versions,
                 restore = original, update = updated))
}

#' @export
renvvv_unify <- renv3_unify

.unify_validate_strings <- function(x, argument) {
  if (!is.character(x) || anyNA(x) || any(!nzchar(x))) {
    stop(argument, " must contain non-empty strings.", call. = FALSE)
  }
}

.unify_path_key <- function(path) {
  if (.Platform$OS.type == "windows") tolower(path) else path
}

.unify_destination <- function(path, inputs) {
  .unify_validate_strings(path, "Snapshot path")
  if (length(path) != 1L || !dir.exists(dirname(path))) {
    stop("Supply one snapshot path in an existing directory.", call. = FALSE)
  }
  path <- file.path(normalizePath(dirname(path), winslash = "/", mustWork = TRUE), basename(path))
  target <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (.unify_path_key(target) %in% .unify_path_key(inputs)) {
    stop("Snapshot destination aliases an input lockfile: ", path, call. = FALSE)
  }
  if (!.recovery_absent(path)) stop("Snapshot destination already exists: ", path, call. = FALSE)
  path
}

.unify_repos <- function(repos) {
  repos <- unlist(repos)
  if (!length(repos)) return(character())
  if (is.null(names(repos)) && length(repos) == 1L) names(repos) <- "CRAN"
  if (is.null(names(repos)) || any(!nzchar(names(repos))) || anyNA(repos) || any(!nzchar(repos))) {
    stop("Repositories must have names and URLs.", call. = FALSE)
  }
  repos <- vapply(repos, .recovery_url, "")
  repos <- repos[!duplicated(repos)]
  names(repos) <- make.unique(names(repos))
  repos
}

.unify_identity <- function(record, repos) {
  if (is.null(record)) return(NULL)
  identity <- .provision_identity(record)
  url <- .recovery_record_repository(record, repos)
  if (!is.null(record$RemoteRepos)) url <- .recovery_url(record$RemoteRepos)
  if (!is.na(url) && identical(record$Source, "Repository")) identity$source <- url
  c(identity, list(ref = record$RemoteRef, hash = record$Hash))
}

.unify_matches <- function(expected, actual) {
  !is.null(actual) && (is.na(expected$version) || identical(expected$version, actual$version)) &&
    (is.na(expected$source) || identical(expected$source, actual$source)) &&
    (is.na(expected$commit) || identical(expected$commit, actual$commit)) &&
    (is.null(expected$hash) || identical(expected$hash, actual$hash))
}

.unify_installed <- function(library) {
  packages <- list.files(library)
  packages[file.exists(file.path(library, packages, "DESCRIPTION"))]
}

# The standard restore and explicit installs may change packages already in
# the library. Keep the same publication checks even when a selected backend
# falls outside the staged engine's scope (for example, older renv or remotes).
.unify_stage <- function(library, project, probe, blocked, operation,
                         locked = list(), repos = character()) {
  guard <- tempfile("stage-", tmpdir = project)
  stage <- file.path(guard, "library")
  if (!dir.create(stage, recursive = TRUE)) stop("Cannot create the staging library.")
  on.exit(.recovery_release(guard), add = TRUE)
  installed <- .unify_installed(library)
  link <- function(names) {
    if (length(names) &&
        !all(.recovery_link(file.path(library, names), file.path(stage, names)))) {
      stop("Cannot stage the previously installed packages.", call. = FALSE)
    }
  }
  link(installed)
  result <- operation(stage)
  changes <- function() {
    packages <- .unify_installed(stage)
    old <- file.path(library, packages)
    new <- file.path(stage, packages)
    packages[!file.exists(old) | normalizePath(old, winslash = "/", mustWork = FALSE) !=
                                   normalizePath(new, winslash = "/", mustWork = TRUE)]
  }
  retained <- list()
  revert <- function(packages, reason) {
    for (pkg in packages) {
      if (!.recovery_remove(file.path(stage, pkg))) stop("Cannot hold back ", pkg, call. = FALSE)
      link(intersect(pkg, installed))
      retained[[pkg]] <<- reason
    }
  }
  # Check the final library rather than relying on renv's result alone.
  # Remove changes that fail verification, including changes that make a
  # previously usable dependent fail. No alternate dependency solver is used.
  link(setdiff(installed, .unify_installed(stage)))
  revert(intersect(changes(), blocked), "The package is excluded or already retained in the unified library.")
  # Older renv can reuse an equal version from another repository. Discard
  # changes that conflict with the locked version, commit, or known origin.
  wrong <- Filter(function(pkg) {
    record <- locked[[pkg]]
    desc <- as.list(read.dcf(file.path(stage, pkg, "DESCRIPTION"))[1L, ])
    expected <- .unify_identity(record, repos)
    actual <- .provision_identity(desc)
    url <- .recovery_record_repository(record, repos)
    !identical(actual$version, expected$version) ||
      (!is.na(expected$commit) && !identical(actual$commit, expected$commit)) ||
      (!is.na(url) && length(desc$RemoteRepos) &&
         !identical(.recovery_url(desc$RemoteRepos), url))
  }, intersect(changes(), names(locked)))
  revert(wrong, "The installed build does not match the locked version or source.")
  usable <- function(pkg) .recovery_usable(pkg, stage, character(), probe)
  repeat {
    changed <- changes()
    if (!length(changed)) break
    unusable <- changed[!vapply(changed, usable, FALSE)]
    if (length(unusable)) {
      revert(unusable, "The candidate does not have compatible dependencies or could not load.")
      next
    }
    dependents <- intersect(installed, .recovery_dependents(stage, changed))
    broken <- dependents[!vapply(dependents, usable, FALSE)]
    if (!length(broken)) break
    for (pkg in broken) {
      culprits <- intersect(changes(), .recovery_dependents_of(stage, pkg))
      revert(culprits, paste("The candidate would break", pkg))
    }
  }
  .recovery_swap(changes(), stage, library, file.path(guard, "backup"))
  list(result = result, retained = retained)
}

.unify_read_snapshot <- function(project, library, repos, path) {
  renv::snapshot(project = project, library = library, lockfile = path, repos = repos,
                 packages = .unify_installed(library), force = FALSE, prompt = FALSE)
  .snapshot_origins(renv::lockfile_read(path), library)
}

.snapshot_origins <- function(snapshot, library, system = character()) {
  repositories <- unlist(snapshot$R$Repositories)
  caches <- renv::paths$cache()
  cache_prefixes <- paste0(normalizePath(caches[dir.exists(caches)], winslash = "/"), "/",
                           recycle0 = TRUE)
  # The same repository label in different inputs can refer to different
  # URLs. Rebind each snapshot record to its installed repository using
  # renv's install metadata, before exporting the lockfile.
  for (pkg in names(snapshot$Packages)) {
    record <- snapshot$Packages[[pkg]]
    package_path <- file.path(if (pkg %in% system) .Library else library, pkg)
    # Newer renv snapshot formats omit the Hash for ordinary repository
    # records. A cache link provides the hash of the actual installed build.
    real <- .recovery_link_target(package_path)
    if (is.null(record$Hash) && !is.null(real) &&
        any(startsWith(real, cache_prefixes))) {
      hash <- basename(dirname(real))
      if (grepl("^[0-9a-f]{32}$", hash)) snapshot$Packages[[pkg]]$Hash <- hash
    }
    if (!identical(record$Source, "Repository")) next
    description <- read.dcf(file.path(package_path, "DESCRIPTION"), fields = "RemoteRepos")
    url <- .recovery_url(description[1L, 1L])
    if (is.na(url) || !nzchar(url)) next
    if (!url %in% repositories && grepl("^(https?://|file:///)", url) &&
        !grepl("://[^/]*@|[?#]", url)) {
      repositories <- .unify_repos(c(repositories, stats::setNames(url, record$Repository)))
    }
    if (url %in% repositories) {
      snapshot$Packages[[pkg]]$Repository <- names(repositories)[match(url, repositories)]
    }
  }
  snapshot$R$Repositories <- as.list(repositories)
  snapshot
}

.unify_snapshot <- function(project, library, repos, destination, phase) {
  path <- file.path(project, paste0(phase, "-snapshot.lock"))
  snapshot <- tryCatch(.unify_read_snapshot(project, library, repos, path), error = identity)
  if (inherits(snapshot, "error")) {
    warning("Could not snapshot the ", phase, " environment: ", conditionMessage(snapshot),
            call. = FALSE)
    return(list(lockfile = NULL, records = list(), snapshot_error = conditionMessage(snapshot)))
  }
  unlink(path)
  renv::lockfile_write(snapshot, path)
  if (!file.copy(path, destination, overwrite = FALSE)) {
    stop("Could not export the ", phase, " snapshot: ", destination, call. = FALSE)
  }
  list(lockfile = destination, records = snapshot$Packages, repos = unlist(snapshot$R$Repositories))
}
