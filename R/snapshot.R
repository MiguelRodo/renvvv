#' Snapshot an existing project without publishing incomplete records
#'
#' Only a complete snapshot replaces the active lockfile. Inspect partial
#' candidates before use. They can contain records with missing dependencies
#' and do not guarantee a reproducible restore. Remove them when no longer needed.
#' This operation does not install packages or initialise a library.
#'
#' @param project Existing project directory.
#' @param library Existing library to inspect. Defaults to the profile library.
#' @param packages Optional character vector of package names to snapshot
#'   with their dependencies. Defaults to the project's snapshot strategy.
#' @inheritParams renv3_provision
#' @return Invisibly, a list with `status` (`complete`, `partial` or `failed`),
#'   `lockfile` (target), `candidate` (published path, separate incomplete
#'   file or NULL), `packages` (recorded package metadata), `omitted` (named
#'   reasons), `unresolved` (missing dependencies by package) and
#'   `snapshot_error` (NULL or diagnostic).
#' @examples
#' \dontrun{
#' result <- renv3_snapshot()
#' result$status
#' }
#' @export
renv3_snapshot <- function(project = getwd(), library = NULL, packages = NULL,
                           profile = NULL) {
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  profile <- .provision_profile(project, profile)
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old))
  Sys.setenv(RENV_PROFILE = profile)
  target <- renv::paths$lockfile(project = project)
  library <- .provision_target_args(list(project = project, library = library))$library
  if (length(library) != 1L || !dir.exists(library)) stop("Expected one existing library: ", library)
  library <- .provision_library(library)
  if (dir.exists(target) || .recovery_is_link(target)) stop("Unsafe lockfile destination.")
  result <- list(status = "failed", lockfile = target, candidate = NULL,
                 packages = list(), omitted = character(), unresolved = list(),
                 snapshot_error = NULL)
  path <- tempfile("renv-incomplete-", dirname(target), ".lock")
  on.exit(if (is.null(result$candidate)) unlink(path), add = TRUE)
  tryCatch({
    ignored <- c("R", rownames(utils::installed.packages(lib.loc = .Library, priority = "base")),
                 renv::settings$ignored.packages(project = project))
    requested <- setdiff(.snapshot_requests(project, library, packages), ignored)
    # renv preserves platform-specific records from the previous lockfile.
    if (file.exists(target) && !file.copy(target, path, copy.mode = FALSE)) {
      stop("Cannot stage the existing lockfile.")
    }
    take <- function(pkgs, file = NULL) {
      renv::snapshot(project = project, library = library, packages = pkgs,
                     lockfile = file, prompt = FALSE)
    }
    snapshot <- tryCatch(take(requested, path), error = identity)
    if (inherits(snapshot, "error")) {
      result$snapshot_error <- conditionMessage(snapshot)
      recovery <- .snapshot_recover(take, requested)
      result$omitted <- recovery$omitted
      snapshot <- recovery$snapshot
      if (length(snapshot$Packages)) renv::lockfile_write(snapshot, path)
    }
    records <- snapshot$Packages
    missing <- setdiff(requested, c(names(records), names(result$omitted)))
    if (length(missing)) result$omitted[missing] <- "No installed record found"
    for (pkg in names(records)) {
      deps <- .recovery_dep_names(file.path(library, pkg))
      missing <- setdiff(deps, c(names(records), ignored))
      if (length(missing)) result$unresolved[[pkg]] <- missing
    }
    incomplete <- length(result$omitted) || length(result$unresolved) ||
      !is.null(result$snapshot_error)
    if (incomplete && !length(records)) return(invisible(result))

    result$packages <- .snapshot_validate(path, records)
    if (incomplete) {
      result$status <- "partial"
      result$candidate <- path
    } else {
      if (!file.rename(path, target)) stop("Cannot replace the project lockfile.")
      result$status <- "complete"
      result$candidate <- target
    }
    invisible(result)
  }, error = function(e) {
    result$snapshot_error <- conditionMessage(e)
    invisible(result)
  })
}

#' @rdname renv3_snapshot
#' @export
renvvv_snapshot <- renv3_snapshot

.snapshot_requests <- function(project, library, packages) {
  if (is.null(packages)) {
    type <- renv::settings$snapshot.type(project = project)
    packages <- switch(type,
      all = .unify_installed(library),
      custom = getOption("renv.snapshot.filter")(project),
      implicit = , packrat = , explicit = {
        path <- if (type == "explicit") file.path(project, "DESCRIPTION") else project
        if (!file.exists(path)) stop("Missing project DESCRIPTION.")
        renv::dependencies(path, root = project, errors = "fatal", progress = FALSE,
                           dev = is.function(renv::settings$snapshot.dev) &&
                             renv::settings$snapshot.dev(project = project))$Package
      },
      stop("Unsupported snapshot type: ", type)
    )
    if (is.null(packages)) stop("Could not determine the requested packages.")
    if (dir.exists(file.path(library, "renv"))) packages <- c(packages, "renv")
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

.snapshot_validate <- function(path, records) {
  candidate <- renv::lockfile_read(path)
  valid <- function(pkg) {
    row <- candidate$Packages[[pkg]]
    identical(row$Package, pkg) && is.character(row$Version) &&
      nzchar(row$Version) && identical(row$Version, records[[pkg]]$Version) &&
      identical(row$Source, records[[pkg]]$Source)
  }
  if (!is.character(candidate$R$Version) || !nzchar(candidate$R$Version) ||
      !is.list(candidate$Packages) || !setequal(names(candidate$Packages), names(records)) ||
      !all(vapply(names(records), valid, logical(1)))) {
    stop("Invalid snapshot candidate.")
  }
  candidate$Packages
}
