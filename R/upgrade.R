#' Upgrade the project's renv installation
#'
#' Changes the selected profile's project library and renv lock record and
#' refreshes the activation script. The previous files and installation are
#' restored if verification fails. A bare project gets a lock with only renv.
#' Restart R to use the new version. This does not update a provisioning engine.
#'
#' A skip or identity pin for renv protects it from upgrade. Explicit movement
#' limits apply to the requested release or resolved stable or main version,
#' relative to the original lock or, without a pin, the installed project copy.
#'
#' @inheritParams renv3_policy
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
renv3_upgrade <- function(project = getwd(), version = "stable", repos = NULL, details = TRUE,
                          policy = NULL, skip = NULL, limit = NULL, limits = NULL, pins = NULL) {
  version <- .upgrade_version(version)
  .upgrade_repos(repos)
  .provision_project(project)
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  .scope_profile(project)
  .upgrade_check(project)
  library <- renv::paths$library(project = project)
  lockfile <- renv::paths$lockfile(project = project)
  if (!file.exists(lockfile) && !file.exists(file.path(project, "renv/activate.R"))) {
    stop("Upgrade requires an existing renv project.")
  }
  # Profiles share activate.R. Keep the file backups on the project filesystem.
  work <- file.path(project, ".renvvv-upgrade")
  if (!dir.create(work, mode = "0700", showWarnings = FALSE)) stop("Cannot lock the project for upgrade.")
  on.exit(.recovery_release(work), add = TRUE)
  baseline <- .setup_lock_state(lockfile)
  lock <- if (!is.null(baseline)) renv::lockfile_read(lockfile)
  before <- lock$Packages[["renv"]]
  rules <- .operation_policy("upgrade", project, library, lock, policy, skip = skip,
                             limit = limit, limits = limits, pins = pins)
  .upgrade_protection(rules, version)
  .strategy_start("Upgrading project renv", project, library, lockfile,
    "Select ", version, ". Stage and verify the project renv, lockfile and activation script together.",
    lock = lock)
  record <- rules$upgrade_record
  if (is.null(record) && version %in% c("stable", "main")) {
    record <- .upgrade_resolve(project, version, repos, rules)
  }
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
  if (version != "main" || is.null(lock)) {
    .recovery_scope(list(R = list(Repositories = repos)), required = TRUE)
  }
  use_cache <- .recovery_cache_enabled(project)
  opts <- options(repos = repos, renv.config.repos.override = repos,
                  renv.config.cache.enabled = use_cache,
                  renv.config.auto.snapshot = FALSE, renv.config.pak.enabled = FALSE,
                  renv.config.ppm.enabled = FALSE, renv.config.crandb.enabled = FALSE,
                  renv.verbose = FALSE)
  on.exit(options(opts), add = TRUE)
  release <- NULL
  if (version == "main") {
    if (is.null(lock)) {
      lock <- list(R = list(Version = as.character(getRversion()), Repositories = repos))
    }
    write_lock <- !identical(before, record)
  } else {
    # renv 1.3.1 upgrade() may fall back to GitHub and treats versions as Git refs.
    override <- options(renv.download.override = .upgrade_download(repos))
    on.exit(options(override), add = TRUE)
    if (version != "stable") {
      release <- .upgrade_release(work, library, version, repos, use_cache)
      record <- release$record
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
  }
  if (version %in% c("stable", "main")) {
    installed <- .pkg_installed_version("renv", library)
    current <- stats::na.omit(c(installed, before$Version))
    if (length(current) && any(package_version(record$Version) < package_version(current))) {
      stop("The selected renv is older than the installed or locked project renv.")
    }
  }
  activate <- file.path(project, "renv/activate.R")
  sha <- if (version == "main") record$RemoteSha
  write_activate <- !.upgrade_activation_matches(activate, record$Version, sha)
  if (write_activate && !dir.exists(dirname(activate)) && !dir.create(dirname(activate))) {
    stop("Cannot create the project activation directory.")
  }
  change <- c(write_lock, write_activate)
  targets <- c(lockfile, activate)[change]
  existing <- targets[file.exists(targets)]
  if (any(file.access(existing, 2L) != 0L)) stop("Cannot update read-only project files.")
  scratch <- file.path(work, "renv.lock")
  staged <- c(scratch, file.path(work, "renv/activate.R"))[change]
  if (length(targets)) {
    lock$Packages$renv <- record
    renv::lockfile_write(lock, scratch)
    if (write_activate) {
      # record() creates activate.R in the scratch project, including the main SHA.
      pin <- record
      attr(pin$Version, "sha") <- sha
      renv::record(list(renv = pin), lockfile = scratch, project = work)
    }
    for (i in which(file.exists(targets))) {
      if (!Sys.chmod(staged[i], file.mode(targets[i]))) stop("Cannot retain project file permissions.")
    }
  }
  sources <- if (version == "main") repos else selected
  matches <- function(lib) !is.null(.policy_project_renv(record, lib, sources))
  loadable <- function(lib) .recovery_loadable("renv", lib, .recovery_probe_script(work))
  verify <- function() {
    if (!.upgrade_activation_matches(activate, record$Version, sha)) {
      stop("Project activation script does not request the selected renv.")
    }
    locked <- renv::lockfile_read(lockfile)$Packages[["renv"]]
    if (!identical(locked$Version, record$Version) || !identical(locked$RemoteSha, record$RemoteSha) ||
        !identical(locked$Repository, record$Repository)) {
      stop("Project renv does not match the lockfile.")
    }
    TRUE
  }
  # Publish within the library swap. Both operations roll back on a failed write or check.
  publish <- function() {
    # Serialize the final comparison and write with setup and snapshot.
    destination <- paste0(lockfile, ".renvvv-stage")
    if (!dir.create(destination, mode = "0700", showWarnings = FALSE)) {
      stop("Cannot stage the project lockfile.")
    }
    on.exit(unlink(destination, recursive = TRUE))
    if (!identical(.setup_lock_state(lockfile), baseline)) stop("Lockfile changed during upgrade.")
    if (!length(targets)) return(verify())
    backup <- file.path(work, "backup")
    if (!dir.create(backup)) stop("Cannot prepare project file backups.")
    .recovery_publish(staged, targets, file.rename, backup, verify)
  }
  changed <- any(change)
  guard <- file.path(library, ".renvvv-recovery")
  if (!dir.create(guard, showWarnings = FALSE)) stop("Cannot lock the project library for upgrade.")
  on.exit(.recovery_release(guard), add = TRUE)
  if (!matches(library)) {
    stage <- file.path(guard, "stage")
    if (!dir.create(stage)) stop("Cannot stage the project renv upgrade.")
    if (!is.null(release$cached)) {
      if (!file.copy(release$cached, stage, recursive = TRUE)) stop("Cannot stage cached renv.")
    } else {
      install <- if (is.null(release$install)) record else release$install
      renv::install(list(install), project = work, library = stage, prompt = FALSE,
                    repos = sources, transactional = TRUE, dependencies = FALSE)
    }
    .upgrade_destination_check(library)
    if (!matches(stage) || !loadable(stage) ||
        !.recovery_swap("renv", stage, library, file.path(guard, "backup"),
                        verify = function() matches(library) && publish())) {
      stop("Cannot verify the requested renv in the project library.")
    }
    changed <- TRUE
  } else {
    if (!loadable(library)) stop("Cannot verify the requested renv in the project library.")
    publish()
  }
  .strategy("Project renv ", record$Version,
            if (version == "main") paste0(" at rstudio/renv commit ", record$RemoteSha),
            " verified. Restart R to use it.")
  invisible(if (details) list(operation = "upgrade", status = "complete", changed = changed,
    library = library, lockfile = lockfile, before = before$Version, installed = record$Version,
    policy_sources = rules$sources, requested = version,
    commit = if (version == "main") record$RemoteSha) else TRUE)
}

#' @export
renvvv_upgrade <- renv3_upgrade

# Setup checks protections before bare init can write an activation script.
.upgrade_protection <- function(rules, version) {
  if ("renv" %in% c(rules$skip, names(rules$pins))) {
    stop("The package policy protects project renv from upgrade.")
  }
  # An explicit upgrade may cross implicit defaults from other setup phases.
  if (!version %in% c("stable", "main") &&
      !.policy_allows(list(Package = "renv"), version, required = TRUE, policy = rules)) {
    stop("The project renv upgrade to ", version, " exceeds the explicit movement limit.")
  }
}

.upgrade_download <- function(repos) {
  allowed <- paste0(sub("/+$", "", repos), "/")
  function(url, ...) {
    if (!any(startsWith(url, allowed))) stop("Upgrade requires renv in the configured repositories.")
    utils::download.file(url, ...)
  }
}

.upgrade_resolve <- function(project, version, repos, rules) {
  if (is.null(repos)) repos <- getOption("repos")
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  opts <- options(repos = repos, renv.config.repos.override = repos,
                  renv.config.ppm.enabled = FALSE, renv.config.crandb.enabled = FALSE,
                  renv.verbose = FALSE)
  on.exit(options(opts))
  if (version == "main") {
    if (renv::config$github.host() != "api.github.com") stop("Expected GitHub for main.")
  } else {
    .recovery_scope(list(R = list(Repositories = repos)), required = TRUE)
    override <- options(renv.download.override = .upgrade_download(repos))
    on.exit(options(override), add = TRUE)
  }
  # A list lockfile resolves the target without writing activate.R.
  spec <- if (version == "main") "rstudio/renv@main" else "renv"
  record <- renv::record(spec, lockfile = list(), project = project, enrich = FALSE)$Packages$renv
  if (version == "main") {
    if (!identical(record$RemoteUsername, "rstudio") || !identical(record$RemoteRepo, "renv") ||
        !identical(record$RemoteRef, "main") || !isTRUE(grepl("^[[:xdigit:]]{40}$", record$RemoteSha))) {
      stop("Expected a verified rstudio/renv main commit.")
    }
  }
  .upgrade_protection(rules, record$Version)
  record
}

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
  # A truncated script can still have a matching header.
  lines <- readLines(path, warn = FALSE)
  if (is.null(tryCatch(parse(text = lines, keep.source = FALSE), error = function(e) NULL))) {
    return(FALSE)
  }
  header <- trimws(utils::head(lines, 20L))
  pin <- header[startsWith(header, "version <- ")]
  commit <- header[startsWith(header, 'attr(version, "sha") <- ')]
  identical(pin, sprintf('version <- "%s"', version)) &&
    if (is.null(sha)) !length(commit) || identical(commit, 'attr(version, "sha") <- NULL') else
      identical(commit, sprintf('attr(version, "sha") <- "%s"', sha))
}

.upgrade_check <- function(project) {
  library <- renv::paths$library(project = project)
  # For R packages renv defaults to a per-project directory in its user library.
  segments <- strsplit(library, "/", fixed = TRUE)[[1L]]
  prefix <- paste0(basename(project), "-")
  hashed <- any(startsWith(segments, prefix) &
                  grepl("^[[:xdigit:]]{8}$", substring(segments, nchar(prefix) + 1L)))
  if (any(nzchar(Sys.getenv(c("RENV_PATHS_LOCKFILE", "RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT")))) ||
      Sys.getenv("RENV_PATHS_RENV", "renv") != "renv" ||
      !(startsWith(library, file.path(project, "renv/")) ||
        (hashed && file.exists(file.path(project, "DESCRIPTION"))))) {
    stop("Upgrade requires safe project-local paths.")
  }
  .project_infrastructure_check(project, upgrade = TRUE)
  .upgrade_destination_check(library)
}

.upgrade_destination_check <- function(library) {
  path <- file.path(library, "renv")
  if (!.recovery_absent(path) && !.recovery_package_destination(path, "renv")) {
    stop("Cannot verify the existing project renv. Upgrade stopped: ", path)
  }
}

.upgrade_release <- function(work, library, version, repos, use_cache) {
  # record() may return metadata for a newer release when an exact archive is absent.
  old <- options("repos", "renv.config.repos.override", "renv.config.install.shortcuts",
                 "renv.download.override")
  on.exit(options(old))
  for (i in seq_along(repos)) {
    source <- .recovery_url(repos[i])
    name <- names(source)
    record <- list(Package = "renv", Version = version, Source = "Repository", Repository = name)
    matches <- function(lib) !is.null(.policy_project_renv(record, lib, source))
    if (matches(library)) return(list(record = record))
    if (use_cache) {
      cached <- .recovery_cache_entries(record, NULL, function(desc, pkg, path) matches(dirname(path)))
      if (length(cached) && !is.null(.policy_installed_files(cached[1L]))) {
        return(list(record = record, cached = unname(cached[1L])))
      }
    }
    dir <- tempfile("retrieve-", tmpdir = work)
    if (!dir.create(dir)) stop("Cannot stage the requested renv release.")
    # On Windows tempfile() uses backslashes but dirname() returns forward slashes.
    dir <- normalizePath(dir, winslash = "/", mustWork = TRUE)
    options(repos = source, renv.config.repos.override = source, renv.config.install.shortcuts = FALSE,
            renv.download.override = function(url, ...) {
              if (!startsWith(url, paste0(source, "/"))) stop("Unexpected renv repository.")
              utils::download.file(url, ...)
            })
    path <- tryCatch(
      suppressWarnings(renv::retrieve(paste0("renv@", version), project = work, destdir = dir)),
      error = function(e) {
        if (.recovery_fatal(e) || i == length(repos)) stop(e)
        NULL
      }
    )
    if (!length(path) || !file.exists(path[1L]) || dirname(path[1L]) != dir) next
    # Install the exact retrieved artifact, preserving the repository even for archived versions.
    install <- record
    install$Source <- "Local"
    install$Path <- unname(path[1L])
    install$Cacheable <- FALSE
    install$RemoteType <- "standard"
    install$RemoteRepos <- unname(source)
    install$RemoteReposName <- name
    return(list(record = record, install = install))
  }
  stop("Cannot locate the requested renv release in the configured repositories.")
}
