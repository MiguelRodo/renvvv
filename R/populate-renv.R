.populate_renv_usable <- function(library) {
  dir <- tempfile("renvvv-verify-")
  if (!dir.create(dir, mode = "0700")) stop("Could not create a verification directory.")
  on.exit(unlink(dir, recursive = TRUE))
  .recovery_usable("renv", library, character(), .recovery_probe_script(dir))
}

.populate_renv_clients <- function(records) {
  names(Filter(function(rec) {
    "renv" %in% .deps_from_requirements_pkg(rec) || "renv" %in% .policy_deps(rec)$package
  }, records))
}

# The project pin is a runtime dependency, separate from the provisioning tool.
# Only population may add it, and only to an empty destination.
.populate_renv <- function(lock, library, project, recover = TRUE, skip = character(),
                           project_requires = FALSE) {
  library <- .provision_library(library)
  records <- lock$Packages[setdiff(names(lock$Packages), c("renv", skip))]
  dependents <- .populate_renv_clients(records)
  if (project_requires) dependents <- c(dependents, "project DESCRIPTION")
  if (!length(dependents)) return(NULL)

  pin <- lock$Packages[["renv"]]
  version <- pin$Version
  native_attempted <- FALSE
  result <- function(action, reason) {
    if (action == "blocked") {
      cli::cli_alert_warning("Project renv required by {dependents}: {reason}")
    }
    list(locked = version, action = action, reason = reason, dependents = dependents,
         native_attempted = native_attempted)
  }
  if (recover && isTRUE(attr(lock, "renvvv.lockless", exact = TRUE)) &&
      !"renv" %in% names(lock$Packages)) {
    version <- NA_character_
    path <- file.path(library, "renv")
    installed <- .pkg_installed_version("renv", library)
    desc <- if (.recovery_package_destination(path, "renv")) {
      read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
    }
    if (!.policy_pin_matches(list(Package = "renv"), desc, path)) {
      return(result("blocked", "Project renv does not satisfy the required identity."))
    }
    if (is.null(desc) || !isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", installed)) ||
        !.policy_built(desc, .policy_installed_files(path)) ||
        !.populate_renv_usable(library)) {
      return(result("blocked", "Missing or unusable unpinned renv in the project library."))
    }
    return(c(result("present", "Using unpinned project renv."),
             list(installed = installed, path = normalizePath(path, winslash = "/"))))
  }
  if (!identical(pin$Package, "renv") || !is.character(version) ||
      !isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", version))) {
    version <- NA_character_
    return(result("blocked", "Supply a lockfile with an explicit renv pin."))
  }
  rules <- getOption("renvvv.package.policy")
  if (recover && "renv" %in% rules$replacements) {
    return(result("blocked", "The required identity conflicts with the locked project renv."))
  }
  repos <- .policy_repositories(lock)
  match_pin <- function(lib) .policy_project_renv(pin, lib, repos)

  sha <- isTRUE(grepl("^[[:xdigit:]]{40}$", pin$RemoteSha))
  id <- paste0("renv ", version, if (.policy_git(pin) && sha) paste0(" (", pin$RemoteSha, ")"))
  blocked <- function(reason) {
    result("blocked", paste(reason, "Provide the exact", id, "in the target library and retry."))
  }
  if (!is.null(match_pin(library))) {
    if (!.populate_renv_usable(library)) return(blocked("Existing renv is unusable and was left unchanged."))
    return(result("present", "Project pin already present."))
  }
  if ("renv" %in% rules$skip) {
    return(blocked("Package policy prohibits installing project renv."))
  }
  target <- file.path(library, "renv")
  if (!.recovery_absent(target)) return(blocked("Existing renv left unchanged."))
  if (!recover) return(blocked("Restore leaves a missing project pin unchanged."))

  # The CLI removes the tool library from .libPaths() after loading renv.
  tool <- getNamespaceInfo("renv", "path")
  libraries <- setdiff(c(.libPaths(), dirname(tool)), library)
  protected <- c(.Library, vapply(renv::paths$cache(), .provision_library, ""),
                 file.path(libraries, "renv"), .provision_library(tool))
  if (.provision_overlaps(library, protected) || identical(library, .provision_library(project))) {
    stop("Unsafe project renv destination.", call. = FALSE)
  }
  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  guard <- file.path(library, ".renvvv-recovery")
  if (!dir.create(guard, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot lock the target library for recovery: ", guard, call. = FALSE)
  }
  on.exit(.recovery_release(guard))
  probe <- .recovery_probe_script(guard)
  stage <- file.path(guard, "library")
  if (!dir.create(stage)) stop("Cannot stage the project renv pin.")
  publish <- function(action, reason) {
    path <- file.path(stage, "renv")
    if (.recovery_is_link(path) || is.null(match_pin(stage)) ||
        !.recovery_usable("renv", stage, character(), probe)) return(NULL)
    if (!.recovery_absent(target) || !file.rename(path, target)) {
      stop("Cannot publish the verified project renv pin: ", target, call. = FALSE)
    }
    .strategy(reason, " ", id, " required by ", paste(dependents, collapse = ", "), ".")
    result(action, reason)
  }

  candidates <- character()
  if (renv::config$cache.enabled() && renv::settings$use.cache(project = project)) {
    candidates <- tryCatch(.recovery_cache_entries(pin, NULL, function(desc, pkg, path) {
      !is.null(match_pin(dirname(path)))
    }), error = function(e) {
      if (.recovery_fatal(e)) stop(e)
      .strategy("Cannot verify the cached renv pin. Checking other exact sources.")
      character()
    })
  }
  installed <- unlist(lapply(libraries, match_pin), use.names = FALSE)
  for (path in union(candidates, installed)) {
    if (basename(path) != "renv" || is.null(.policy_installed_files(path))) next
    if (!file.copy(path, stage, recursive = TRUE)) stop("Cannot copy the project renv pin.")
    copied <- publish("copied", "Copied verified local pin")
    if (!is.null(copied)) return(copied)
    if (!.recovery_cleanup(file.path(stage, "renv"))) stop("Cannot clear unusable staged renv.")
  }

  url <- .policy_record_repository(pin, repos)
  ref <- if (identical(pin$Source, "GitHub") && identical(pin$RemoteUsername, "rstudio") &&
             identical(pin$RemoteRepo, "renv") && identical(pin$RemoteHost, "api.github.com") &&
             is.null(pin$RemoteSubdir) && sha) {
    paste0("rstudio/renv@", pin$RemoteSha)
  } else if (.policy_cran_mirror(url)) {
    paste0("renv@", version)
  } else {
    return(blocked("No verified local copy or supported exact download."))
  }
  if (!all(c("dependencies", "project", "library", "repos") %in% names(formals(renv::install)))) {
    return(blocked("This renv cannot isolate the exact installation."))
  }
  scratch <- file.path(guard, "project")
  if (!dir.create(scratch)) stop("Cannot create the scratch project for renv.")
  old <- options(renv.config.github.host = "api.github.com",
                 renv.config.cache.enabled = FALSE, renv.config.auto.snapshot = FALSE,
                 renv.config.install.shortcuts = FALSE)
  on.exit(options(old), add = TRUE)
  .strategy("Trying exact project pin ", id, " in a private library.")
  native_attempted <- TRUE
  log <- file.path(guard, "install.log")
  failure <- tryCatch({
    .recovery_install_log(.with_backend("native", {
      suppressWarnings(suppressMessages(
        renv::install(ref, project = scratch, library = stage, prompt = FALSE,
                      dependencies = FALSE, repos = if (.policy_cran_mirror(url)) c(CRAN = url))
      ))
    }), log)
    NULL
  }, error = function(e) {
    lines <- c(conditionMessage(e), readLines(log, warn = FALSE))
    if (.recovery_fatal(simpleError(paste(lines, collapse = "\n")))) {
      stop("Infrastructure failure installing the project renv pin.", call. = FALSE)
    }
    diagnostic <- .recovery_diagnostic("renv", lines, lines)
    if (is.null(diagnostic)) "Native renv could not install the exact pin." else diagnostic
  })
  if (!is.null(failure)) return(blocked(failure))
  installed <- publish("installed", "Installed verified project pin")
  if (is.null(installed)) return(blocked("Downloaded renv failed pin or load verification."))
  installed
}
