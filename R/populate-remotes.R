# A remote is a source constraint, not an extra request. Resolve named
# references lazily so unused Suggests and existing pins need no network.
.project_remotes <- function(desc, profile = Sys.getenv("RENV_PROFILE")) {
  fields <- c("Remotes", if (!profile %in% c("", "default")) paste0("Config/renv/profiles/", profile, "/remotes"))
  specs <- character()
  for (field in intersect(fields, names(desc))) {
    entries <- trimws(strsplit(desc[[field]], ",", fixed = TRUE)[[1L]])
    named <- grepl("^[A-Za-z][A-Za-z0-9.]*[[:space:]]*=", entries)
    names(entries) <- ifelse(named, trimws(sub("=.*", "", entries)), "")
    entries[named] <- trimws(sub("^[^=]*=", "", entries[named]))
    # The active profile can replace a root declaration for the same name.
    specs <- c(specs[!names(specs) %in% names(entries)[named]], entries)
  }
  specs
}

.remote_matches <- function(record, remote) {
  if (!.policy_git(record) || !isTRUE(grepl("^[[:xdigit:]]{40}$", record$RemoteSha)) ||
      !identical(record$RemoteSubdir, remote$subdir)) return(FALSE)
  ref <- remote$ref
  if (isTRUE(grepl("^[[:xdigit:]]{7,40}$", ref))) {
    if (!startsWith(tolower(record$RemoteSha), tolower(ref))) return(FALSE)
  } else if (!is.null(ref) && !identical(record$RemoteRef, ref)) {
    return(FALSE)
  }
  if (identical(remote$type, "git")) {
    return(!is.null(remote$url) && identical(record$RemoteUrl, remote$url))
  }
  identical(remote$type, "github") && identical(record$RemoteType, "github") &&
    identical(record$RemoteUsername, remote$user) && identical(record$RemoteRepo, remote$repo) &&
    identical(record$RemoteHost, if (is.null(remote$host)) renv::config$github.host() else remote$host)
}

.remote_record <- function(project, spec, package = NULL, locked = NULL) {
  # Never echo private specifications or native errors in diagnostics.
  if (length(spec) != 1L || !grepl("^[A-Za-z0-9._@:/-]+$", spec) ||
      grepl("://[^/]*@|(^|/)[.][.](/|$)", spec)) return(NULL)
  parse <- get0("renv_remotes_parse", asNamespace("renv"), inherits = FALSE)
  if (!is.function(parse)) return(NULL)
  tryCatch(suppressWarnings(suppressMessages({
    remote <- parse(unname(spec))
    if (!remote$type %in% c("github", "git")) return(NULL)
    if (is.null(locked)) {
      if (!"enrich" %in% names(formals(renv::record))) return(NULL)
      utils::capture.output(lock <- renv::record(unname(spec), project = project,
                                               lockfile = list(Packages = list()), enrich = TRUE))
      record <- lock$Packages[[1L]]
    } else {
      record <- locked
    }
    if (!is.null(package) && !identical(package, record$Package)) return(NULL)
    if (.remote_matches(record, remote)) record
  })), error = function(e) NULL)
}

.remote_guidance <- paste("Cannot verify the declared Git source.",
                          "Use Remotes: package=owner/repository/subdir@<40-character-commit>",
                          "or supply a matching Git lockfile pin. Configure credentials outside DESCRIPTION.")

.remote_plan <- function(project, desc, lock) {
  specs <- .project_remotes(desc)
  if (!length(specs)) return(NULL)
  resolved <- list()
  for (i in which(!nzchar(names(specs)))) {
    record <- .remote_record(project, specs[i])
    if (is.null(record)) next
    names(specs)[i] <- record$Package
    resolved[[record$Package]] <- record
  }
  ambiguous <- any(!nzchar(names(specs)))
  specs <- specs[nzchar(names(specs))]
  # Withhold conflicting locked sources and their consumers before restore.
  conflicts <- Filter(function(pkg) {
    is.null(.remote_record(project, specs[names(specs) == pkg], pkg, lock$Packages[[pkg]]))
  }, intersect(names(specs), names(lock$Packages)))
  held <- conflicts
  while (length(held)) {
    clients <- names(Filter(function(rec) {
      any(c(.deps_from_requirements_pkg(rec), .policy_deps(rec)$package) %in% held)
    }, lock$Packages))
    if (all(clients %in% held)) break
    held <- union(held, clients)
  }
  list(specs = specs, resolved = resolved, conflicts = conflicts, held = held, ambiguous = ambiguous)
}

.remote_failures <- function(result, scan, library) {
  packages <- union(union(scan$failed, scan$blocked), scan$missing)
  if (!length(packages)) return(result)
  report <- .provision_begin("install", packages, library = library, use_pak = FALSE)
  report$events <- result$attempt_log
  rows <- lapply(.provision_result(report)$packages, function(row) {
    if (row$package %in% scan$blocked) {
      row$outcome <- "dependency_blocked"
    } else if (!row$package %in% scan$missing || !is.null(row$after)) {
      row$outcome <- "failed"
    }
    if (row$package %in% names(scan$unresolved)) row$reason <- scan$unresolved[[row$package]]
    row
  })
  retained <- Filter(function(row) !row$package %in% packages, result$packages)
  result$packages <- c(retained, rows)
  result$status <- .provision_status(result$packages)
  result
}

# A bundled recommended package cannot satisfy a project Git pin.
.populate_base <- function(remotes) {
  base <- .recovery_base_packages()
  if (!any(remotes %in% base)) return(base)
  recommended <- rownames(utils::installed.packages(lib.loc = .Library, priority = "recommended"))
  setdiff(base, intersect(remotes, recommended))
}
