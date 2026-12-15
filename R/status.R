#' Inspect project requirements and installed packages without restoring
#'
#' Compare the selected lockfile, installed metadata and project dependencies.
#' Ordinary inspection is offline. A successful inspection does not prove
#' that archives are available or that a project can be reproduced.
#'
#' @inheritParams renv3_snapshot
#' @param library Existing library directories in search order. By default,
#'   inspect the renv restore target even if absent, including for a standalone
#'   lockfile. Use \code{.libPaths()} by default only when there is no lockfile,
#'   profile, library path configuration, target directory or renv directory.
#' @param check_load If TRUE, probe installed locked or discovered packages
#'   in separate R processes. Use this only with trusted packages. Their load
#'   hooks can execute arbitrary code. Defaults to FALSE.
#' @return Invisibly a list with inspection status, R versions, comparison
#'   evidence per package and unresolved issues. Source availability is
#'   untested. The overall comparison can be unverified, incomplete or no_lock.
#' @examples
#' \dontrun{
#' report <- renv3_status()
#' report$comparison
#' report$packages
#' }
#' @export
renv3_status <- function(project = getwd(), library = NULL, profile = NULL,
                         check_load = FALSE) {
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  profile <- .provision_profile(project, profile)
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old))
  Sys.setenv(RENV_PROFILE = profile)
  if (!isTRUE(check_load) && !isFALSE(check_load)) stop("check_load must be TRUE or FALSE.")
  file <- renv::paths$lockfile(project = project)
  lock <- if (file.exists(file)) renv::lockfile_read(file)
  target <- renv::paths$library(project = project)
  if (is.null(library)) {
    configured <- any(nzchar(Sys.getenv(c("RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT",
                                          "RENV_PATHS_RENV"))))
    library <- if (!configured && !nzchar(profile) && is.null(lock) && !dir.exists(target) &&
                   !dir.exists(file.path(project, "renv"))) .libPaths() else target
  } else {
    .unify_validate_strings(library, "library")
    if (!length(library) || any(!dir.exists(library))) stop("Expected existing status libraries.")
    library <- unique(normalizePath(library, winslash = "/", mustWork = TRUE))
  }
  installed <- utils::installed.packages(lib.loc = library, noCache = TRUE)
  in_inventory <- function(desc, pkg, path) {
    i <- match(pkg, rownames(installed))
    !is.na(i) && identical(path, file.path(installed[i, "LibPath"], pkg)) &&
      identical(unname(desc["Package"]), pkg) &&
      identical(unname(desc["Version"]), unname(installed[i, "Version"])) &&
      !is.na(numeric_version(desc["Version"], strict = FALSE))
  }
  deps <- .project_dependencies(project, errors = "fatal")
  for (lib in unique(c(library, target))) {
    deps <- deps[!startsWith(deps$Source, paste0(lib, "/")), , drop = FALSE]
  }
  records <- lock$Packages
  if (is.null(records[["renv"]])) {
    # As in .snapshot_requests(), keep explicit imports but ignore the lockfile itself.
    synthetic <- deps$Package == "renv" & basename(deps$Source) == "renv.lock"
    deps <- deps[!synthetic, , drop = FALSE]
  }
  requirements <- .populate_requirements(project, lock)
  discovered <- setdiff(union(deps$Package, requirements$direct$package), "R")
  base <- .recovery_base_packages()
  issues <- .populate_versions(requirements, library, base)$unresolved
  if (!is.null(requirements$description_issue)) issues["DESCRIPTION"] <- requirements$description_issue
  pinned <- c(names(records), base, "R")
  for (pkg in names(records)) {
    record <- records[[pkg]]
    hard <- .policy_deps(record)
    required <- union(unlist(record$Requirements, use.names = FALSE), hard$package)
    missing <- setdiff(required[!is.na(required)], pinned)
    conflicts <- .status_bounds(pkg, hard, lock, installed, base)
    if (!length(conflicts) && !length(missing) && !anyNA(required)) next
    issues[pkg] <- paste(c(
      if (pkg %in% names(issues)) issues[[pkg]],
      conflicts,
      if (anyNA(required)) paste(pkg, "has an invalid lockfile dependency declaration"),
      if (length(missing)) paste(pkg, "requires missing lockfile records for",
                                 paste(missing, collapse = ", "))
    ), collapse = ". ")
  }
  packages <- sort(unique(c(rownames(installed), names(records), discovered)))
  if (check_load) {
    tmp <- tempfile("renvvv-status-")
    stopifnot(dir.create(tmp, mode = "0700"))
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
    probe <- .recovery_probe_script(tmp)
  }
  rows <- lapply(packages, function(pkg) {
    rec <- records[[pkg]]
    index <- match(pkg, rownames(installed))
    version <- unname(installed[index, "Version"])
    path <- if (!is.na(index)) file.path(installed[index, "LibPath"], pkg)
    if (is.null(path) && pkg %in% base) {
      path <- file.path(.Library, pkg)
      version <- .pkg_installed_version(pkg, .Library)
    }
    source <- "not_checked"
    blockers <- character()
    load <- "not_checked"
    dependencies <- "not_checked"
    relevant <- !is.null(rec) || pkg %in% discovered
    if (relevant && !is.null(path)) {
      if (!is.null(rec)) source <- .status_source(path, rec, lock)
      ok <- tryCatch(.recovery_deps_ok(pkg, library, NULL, base, path = path,
        origin = in_inventory,
        problem = function(name, version, dep, ...) blockers <<- union(blockers, dep)),
        error = function(e) NA)
      if (length(blockers)) ok <- FALSE
      dependencies <- if (is.na(ok)) "unknown" else if (ok) "satisfied" else "blocked"
      if (check_load && isTRUE(ok) && grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg)) {
        location <- paste(unique(c(library, dirname(path))), collapse = .Platform$path.sep)
        loaded <- tryCatch(.recovery_loadable(pkg, location, probe), error = function(e) FALSE)
        load <- if (loaded) "loadable" else "failed"
      }
    }
    list(package = pkg, installed = version, locked = rec$Version,
         discovered = pkg %in% discovered,
         version_match = .status_version(version, rec$Version, !is.null(rec)),
         source_match = source, requirements = dependencies, blocked_by = I(blockers),
         loadability = load, source_availability = "not_checked",
         stale = requirements$stale[[pkg]])
  })
  current <- as.character(getRversion())
  r <- lock$R$Version
  failed <- vapply(rows, function(row) {
    row$version_match %in% c("older", "newer", "equivalent", "missing", "invalid") ||
      (row$discovered && row$version_match == "unlocked" && !row$package %in% base) ||
      row$source_match == "different" || row$requirements == "blocked" ||
      row$loadability == "failed" || !is.null(row$stale)
  }, FALSE)
  comparison <- if (is.null(lock)) "no_lock" else if (length(issues) || any(failed) ||
    (!is.null(r) && !identical(r, current))) "incomplete" else "unverified"
  invisible(list(status = "complete", comparison = comparison, libraries = I(library),
                 lockfile = if (!is.null(lock)) file, profile = profile, packages = rows,
                 r = list(current = current, locked = r), issues = issues))
}

.status_bounds <- function(pkg, hard, lock, installed, base) {
  conflicts <- character()
  for (i in which(!is.na(hard$package) & nzchar(hard$operator))) {
    dep <- hard$package[i]
    locked <- if (dep == "R") lock$R$Version else lock$Packages[[dep]]$Version
    actual <- if (dep == "R") as.character(getRversion()) else
      installed[match(dep, rownames(installed)), "Version"]
    if (is.na(actual) && dep %in% base) actual <- .pkg_installed_version(dep, .Library)
    versions <- list(locked = locked, installed = unname(actual))
    for (source in names(versions)) {
      version <- versions[[source]]
      if (is.null(version)) next
      if (is.character(version) && length(version) == 1L &&
          .recovery_version_ok(version, hard$operator[i], hard$version[i])) next
      found <- if (length(version) != 1L || is.na(version)) "missing or invalid" else version
      conflicts <- c(conflicts, sprintf("%s requires %s %s %s (%s %s)", pkg, dep,
                                       hard$operator[i], hard$version[i], source, found))
    }
  }
  unique(conflicts)
}

.status_version <- function(installed, locked, pinned = !is.null(locked)) {
  if (is.na(installed)) return("missing")
  if (!pinned) return("unlocked")
  if (!is.character(locked) || length(locked) != 1L) return("invalid")
  versions <- numeric_version(c(installed, locked), strict = FALSE)
  if (anyNA(versions)) return("invalid")
  if (identical(installed, locked)) return("match")
  if (versions[1L] == versions[2L]) return("equivalent")
  if (versions[1L] > versions[2L]) "newer" else "older"
}

.status_source <- function(path, rec, lock) {
  tryCatch({
    desc <- read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
    bioc <- lock$Bioconductor$Version
    repositories <- vapply(unlist(lock$R$Repositories), .recovery_url, "")
    repo <- .policy_record_repository(rec, repositories, bioc)
    type <- tolower(unname(desc["RemoteType"]))
    git <- .policy_git(rec)
    if (git) {
      providers <- c("github", "gitlab", "bitbucket")
      pinned <- intersect(tolower(c(rec$Source, rec$RemoteType)), providers)
      if (!is.na(type) && !type %in% c("git", providers)) return("different")
      if (type %in% providers && any(pinned != type)) return("different")
      if (is.null(rec$RemoteSubdir) && !is.na(desc["RemoteSubdir"]) &&
          nzchar(desc["RemoteSubdir"])) return("different")
    }
    release <- identical(rec$Source, "URL")
    binary <- c("X-Binary-Source", "X-Binary-Revision", "X-Binary-Source-SHA256")
    if (release && !is.na(type) && type != "url") return("different")
    if (release || git) {
      fields <- if (release) c("RemoteUrl", "RemotePkgRef", binary) else
        c("RemoteSha", "RemoteUrl", "RemoteHost", "RemoteRepo", "RemoteUsername", "RemoteSubdir")
      if (any(vapply(fields, function(key) {
        !is.null(rec[[key]]) && !is.na(desc[key]) && !identical(unname(desc[key]), rec[[key]])
      }, FALSE))) return("different")
      if (release && any(vapply(rec[binary], is.null, FALSE))) return("unverified")
    }
    revision_known <- TRUE
    if (identical(rec$Source, "Bioconductor") ||
        (!is.null(bioc) && repo %in% .policy_bioc_repos(bioc, repositories))) {
      if (!is.null(bioc) && isTRUE(startsWith(desc["Repository"], "Bioconductor ")) &&
          desc["Repository"] != paste("Bioconductor", bioc)) return("different")
      for (field in c("git_url", "git_branch")) {
        if (!is.null(rec[[field]]) && !is.na(desc[field]) &&
            !identical(rec[[field]], unname(desc[field]))) return("different")
      }
      if (!is.null(rec$git_last_commit)) {
        expected <- tolower(rec$git_last_commit)
        actual <- tolower(unname(desc["git_last_commit"]))
        revision_known <- length(expected) == 1L &&
          all(grepl("^[[:xdigit:]]{7,40}$", c(expected, actual)))
        if (revision_known && !startsWith(expected, actual) &&
            !startsWith(actual, expected)) return("different")
      }
    }
    if (revision_known && .policy_origin(desc, rec, repo, bioc, path, repositories)) return("match")
    repository <- isTRUE(rec$Source %in% c("Repository", "Bioconductor"))
    if (repository && !is.na(type) && !type %in% c("standard", "cran", "bioc")) return("different")
    origin <- unname(desc["RemoteRepos"])
    if (is.na(origin) && grepl("^[A-Za-z][A-Za-z0-9+.-]*://", desc["Repository"])) {
      origin <- unname(desc["Repository"])
    }
    if (!is.na(repo) && !is.na(origin) && !identical(.recovery_url(origin), repo) &&
        !(.policy_cran_mirror(repo) && .policy_cran_mirror(origin))) return("different")
    "unverified"
  }, error = function(e) "unverified")
}

#' @rdname renv3_status
#' @export
renvvv_status <- renv3_status
