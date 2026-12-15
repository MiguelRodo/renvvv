#' Upgrade the project's renv installation
#'
#' Changes the selected profile's project library and renv lock record and
#' refreshes the activation script. The main branch upgrade can also update
#' startup files. An initialised bare project gets a lock with only renv.
#' Restart R to use the new version. This does not update a provisioning engine.
#'
#' @param project Existing renv project directory.
#' @param version `"stable"` for the latest repository release, `"main"` for
#'   rstudio/renv on GitHub, or an exact repository release such as `"1.3.1"`.
#'   Only an explicit version requests a downgrade.
#' @param repos Named package repository URLs. Defaults to the session repositories.
#' @param details Return the upgrade result instead of `TRUE`.
#' @return Invisibly, the operation, status, previous lock version, installed
#'   version, change flag, library and lockfile paths, or `TRUE`. Errors propagate.
#' @export
#' @rdname renvvv_upgrade
#' @aliases renvvv_upgrade
renv3_upgrade <- function(project = getwd(), version = "stable", repos = NULL, details = TRUE) {
  version <- .upgrade_version(version)
  .upgrade_repos(repos)
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  profile <- .provision_profile(project, NULL)
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old))
  Sys.setenv(RENV_PROFILE = profile)
  .upgrade_check(project)
  library <- renv::paths$library(project = project)
  lockfile <- renv::paths$lockfile(project = project)
  if (!file.exists(lockfile) && !file.exists(file.path(project, "renv/activate.R"))) {
    stop("Upgrade requires an existing renv project.")
  }
  lock <- if (file.exists(lockfile)) renv::lockfile_read(lockfile)
  before <- lock$Packages[["renv"]]
  .strategy_start("Upgrading project renv", project, library, lockfile,
    "Select ", version, ". Update the renv pin and activation script. Startup files may change.",
    lock = lock)
  # Package projects can keep their library outside the profile directory.
  if (!dir.exists(dirname(lockfile)) &&
      !dir.create(dirname(lockfile), recursive = TRUE, showWarnings = FALSE)) {
    stop("Cannot create project lockfile directory.")
  }
  if (!dir.exists(library) && !dir.create(library, recursive = TRUE)) {
    stop("Cannot create project library.")
  }
  paths <- .libPaths()
  on.exit(.libPaths(paths), add = TRUE)
  .libPaths(c(library, paths))
  if (!identical(.libPaths()[1L], library)) stop("Cannot select project library.")
  if (is.null(repos)) repos <- getOption("repos")
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  opts <- options(repos = repos, renv.config.repos.override = repos,
                  renv.config.auto.snapshot = FALSE, renv.config.pak.enabled = FALSE,
                  renv.config.ppm.enabled = FALSE, renv.config.crandb.enabled = FALSE,
                  renv.verbose = FALSE)
  on.exit(options(opts), add = TRUE)
  if (version == "main") {
    if (is.null(lock) && file.exists(file.path(project, "manifest.json"))) {
      stop("Native upgrade would import manifest.json. Create a project lockfile first.")
    }
    if (renv::config$github.host() != "api.github.com") stop("Expected GitHub for main.")
    selector <- file.path(project, "renv/profile")
    if (file.exists(selector)) {
      saved <- readBin(selector, "raw", file.size(selector))
      on.exit(if (!file.exists(selector)) writeBin(saved, selector), add = TRUE)
    }
    changed <- renv::upgrade(project = project, version = "main", prompt = FALSE, reload = FALSE)
    record <- renv::lockfile_read(lockfile)$Packages[["renv"]]
    if (!identical(record$RemoteUsername, "rstudio") || !identical(record$RemoteRepo, "renv") ||
        !identical(record$RemoteRef, "main") || !isTRUE(grepl("^[[:xdigit:]]{40}$", record$RemoteSha))) {
      stop("Expected a verified rstudio/renv main commit.")
    }
  } else {
    # renv 1.3.1 upgrade() may fall back to GitHub and treats versions as Git refs.
    allowed <- paste0(sub("/+$", "", repos), "/")
    override <- options(renv.download.override = function(url, ...) {
      if (!any(startsWith(url, allowed))) stop("Upgrade requires renv in the configured repositories.")
      utils::download.file(url, ...)
    })
    on.exit(options(override), add = TRUE)
    if (version == "stable") {
      record <- renv::record("renv", lockfile = list(), project = project,
                             enrich = FALSE)$Packages$renv
      installed <- .pkg_installed_version("renv", library)
      current <- stats::na.omit(c(installed, before$Version))
      if (length(current) && any(package_version(record$Version) < package_version(current))) {
        stop("The repository release is older than the installed or locked project renv.")
      }
    } else {
      record <- list(Package = "renv", Version = version, Source = "Repository",
                     Repository = names(repos)[1L])
    }
    if (identical(before$Source, "Repository") && identical(before$Version, record$Version) &&
        identical(before$Repository, record$Repository)) record <- before
    name <- record$Repository
    selected <- .recovery_url(repos[name])
    .recovery_scope(list(R = list(Repositories = selected)), required = TRUE)
    existing <- lock$R$Repositories[[name]]
    if (!is.null(existing) && .recovery_url(existing) != .recovery_url(selected) &&
        !(.policy_cran_mirror(existing) && .policy_cran_mirror(selected))) {
      stop("Repository name already maps to another URL in the lockfile. Supply a distinct name.")
    }
    if (is.null(lock)) {
      lock <- list(R = list(Version = as.character(getRversion()), Repositories = repos))
    }
    if (is.null(existing)) lock$R$Repositories[[name]] <- unname(selected)
    write_lock <- is.null(existing) || !identical(before, record)
    changed <- write_lock
  }
  # Native upgrade skips installation when the lock record already matches.
  sources <- if (version == "main") repos else selected
  probe <- tempfile("renvvv-upgrade-")
  dir.create(probe)
  on.exit(unlink(probe, recursive = TRUE), add = TRUE)
  matches <- function(lib) !is.null(.policy_project_renv(record, lib, sources))
  loadable <- function(lib) {
    .recovery_loadable("renv", lib, .recovery_probe_script(probe))
  }
  if (!matches(library)) {
    # A version-only cache hit may be from another repository. Verify before replacing anything.
    guard <- file.path(library, ".renvvv-recovery")
    if (!dir.create(guard, showWarnings = FALSE)) stop("Cannot lock the project library for upgrade.")
    on.exit(.recovery_release(guard), add = TRUE)
    stage <- file.path(guard, "stage")
    if (!dir.create(stage)) stop("Cannot stage the project renv upgrade.")
    renv::install(list(record), project = project, library = stage, prompt = FALSE,
                  repos = sources, transactional = TRUE, dependencies = FALSE)
    if (!matches(stage) || !loadable(stage) ||
        !.recovery_swap("renv", stage, library, file.path(guard, "backup"),
                        verify = function() matches(library))) {
      stop("Cannot verify the requested renv in the project library.")
    }
    changed <- TRUE
  } else if (!loadable(library)) {
    stop("Cannot verify the requested renv in the project library.")
  }
  activate <- file.path(project, "renv/activate.R")
  sha <- if (version == "main") record$RemoteSha
  if (version != "main" && write_lock) {
    lock$Packages$renv <- record
    renv::lockfile_write(lock, lockfile)
  }
  if (!.upgrade_activation_matches(activate, record$Version, sha)) {
    # record() refreshes activate.R even when targeting a private copy of the lock.
    scratch <- file.path(probe, "renv.lock")
    if (!file.copy(lockfile, scratch)) stop("Cannot stage the lockfile for activation.")
    # renv 1.3.1 passes the version's sha attribute to its activation template.
    attr(record$Version, "sha") <- sha
    renv::record(list(renv = record), lockfile = scratch, project = project)
    attr(record$Version, "sha") <- NULL
    changed <- TRUE
  }
  if (!.upgrade_activation_matches(activate, record$Version, sha)) {
    stop("Project activation script does not request the selected renv.")
  }
  locked <- renv::lockfile_read(lockfile)$Packages[["renv"]]
  if (!identical(locked$Version, record$Version)) stop("Project renv does not match the lockfile.")
  .strategy("Project renv ", record$Version,
            if (version == "main") paste0(" at rstudio/renv commit ", record$RemoteSha),
            " verified. Restart R to use it.")
  invisible(if (details) list(operation = "upgrade", status = "complete", changed = changed,
    library = library, lockfile = lockfile, before = before$Version, installed = record$Version,
    requested = version, commit = if (version == "main") record$RemoteSha) else TRUE)
}

#' @export
renvvv_upgrade <- renv3_upgrade

.upgrade_repos <- function(repos) {
  if (!is.null(repos) && (!is.character(repos) || !length(repos) || is.null(names(repos)) ||
                          anyNA(repos) || anyNA(names(repos)) || any(!nzchar(names(repos))) ||
                          any(!nzchar(repos)))) {
    stop("Supply named repository URLs.")
  }
  repos
}

.upgrade_version <- function(version) {
  if (!is.character(version) || length(version) != 1L || is.na(version) ||
      !grepl("^(stable|main|[0-9]+[.][0-9]+[.][0-9]+)$", version)) {
    stop("Expected stable, main or an exact renv version.")
  }
  version
}

.upgrade_activation_matches <- function(path, version, sha) {
  if (!file.exists(path)) return(FALSE)
  # Inspect the generated header without executing project code.
  header <- trimws(readLines(path, n = 20L, warn = FALSE))
  pin <- header[startsWith(header, "version <- ")]
  commit <- header[startsWith(header, 'attr(version, "sha") <- ')]
  identical(pin, sprintf('version <- "%s"', version)) &&
    if (is.null(sha)) !length(commit) || identical(commit, 'attr(version, "sha") <- NULL') else
      identical(commit, sprintf('attr(version, "sha") <- "%s"', sha))
}

.upgrade_check <- function(project) {
  library <- renv::paths$library(project = project)
  settings <- renv::paths$settings(project = project)
  files <- c(file.path(project, c("renv/profile", "renv/activate.R", ".Rprofile",
                                  ".Rbuildignore", "renv/.gitignore")),
             renv::paths$lockfile(project = project), settings, file.path(dirname(settings), ".gitignore"))
  # For R packages renv defaults to a per-project directory in its user library.
  segments <- strsplit(library, "/", fixed = TRUE)[[1L]]
  prefix <- paste0(basename(project), "-")
  hashed <- any(startsWith(segments, prefix) &
                  grepl("^[[:xdigit:]]{8}$", substring(segments, nchar(prefix) + 1L)))
  if (any(nzchar(Sys.getenv(c("RENV_PATHS_LOCKFILE", "RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT")))) ||
      Sys.getenv("RENV_PATHS_RENV", "renv") != "renv" || any(dir.exists(files)) ||
      !(startsWith(library, file.path(project, "renv/")) ||
        (hashed && file.exists(file.path(project, "DESCRIPTION"))))) {
    stop("Upgrade requires safe project-local paths.")
  }
  paths <- c(files, library)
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
