# One --vanilla process per request. Only the private result file is protocol data.
paths <- commandArgs(trailingOnly = TRUE)
initial <- .libPaths()
tool <- Sys.getenv("RENV3_TOOL_LIBRARY")
if (nzchar(tool)) .libPaths(c(tool, initial))
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("The renv3 CLI requires jsonlite in the R tool library.", call. = FALSE)
}
request <- jsonlite::read_json(paths[[1L]], simplifyVector = TRUE)

.inventory <- function(project, library, profile, check_load, ambient) {
  if ("renv3_status" %in% getNamespaceExports("renvvv")) {
    result <- renvvv::renv3_status(project, library, profile, check_load)
    if (length(result$issues)) result$issues <- as.list(result$issues)
    return(result)
  }
  if (check_load) stop("Install the matching renvvv tool library for status --load.")
  # Retain basic inventory with tool libraries predating the R status API.
  lock <- renv::paths$lockfile(project = project)
  locked <- if (file.exists(lock)) renv::lockfile_read(lock)$Packages
  if (is.null(library)) {
    library <- renv::paths$library(project = project)
    configured <- any(nzchar(Sys.getenv(c("RENV_PATHS_LIBRARY", "RENV_PATHS_LIBRARY_ROOT",
                                          "RENV_PATHS_RENV"))))
    if (!configured && !nzchar(profile) && !file.exists(lock) && !dir.exists(library) &&
        !dir.exists(file.path(project, "renv"))) library <- ambient
  } else if (any(!dir.exists(library))) {
    stop("Expected existing status libraries.")
  }
  installed <- utils::installed.packages(lib.loc = library, noCache = TRUE)
  deps <- renv::dependencies(project, progress = FALSE, errors = "fatal")
  # renv can include installed package demos when scanning the active profile.
  for (lib in unique(c(library, renv::paths$library(project = project)))) {
    deps <- deps[!startsWith(deps$Source, paste0(lib, "/")), ]
  }
  discovered <- unique(deps$Package)
  packages <- sort(unique(c(rownames(installed), names(locked), discovered)))
  list(status = "complete", libraries = I(library), lockfile = if (file.exists(lock)) lock,
       packages = lapply(packages, function(pkg) {
         list(package = pkg, installed = installed[match(pkg, rownames(installed)), "Version"],
              locked = locked[[pkg]]$Version, discovered = pkg %in% discovered)
       }))
}

# Package publication can replace or unlink existing children of the target.
.check_library <- function(project, library) {
  if (is.null(library)) library <- renv::paths$library(project = project)
  canonical <- function(path) {
    if (!dir.exists(path)) {
      if (dirname(path) == path || basename(path) %in% c(".", "..") ||
          isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) {
        stop("Cannot safely resolve the target library.")
      }
      path <- file.path(canonical(dirname(path)), basename(path))
    } else {
      path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    }
    if (.Platform$OS.type == "windows") tolower(path) else path
  }
  target <- canonical(library)
  tools <- canonical(dirname(find.package("renvvv", lib.loc = .libPaths())))
  protected <- c(canonical(project), tools)
  if (dirname(target) == target || target %in% protected ||
      any(startsWith(protected, paste0(target, "/"))) ||
      startsWith(target, paste0(tools, "/"))) {
    stop("Unsafe target library. Choose a dedicated package library outside the tool library.")
  }
}

# Even a successful restore can rewrite an existing activation script.
.check_infrastructure <- function(project, startup, snapshot, upgrade) {
  if (Sys.getenv("RENV_PATHS_RENV", "renv") != "renv") {
    stop("Expected project-local renv infrastructure.")
  }
  files <- file.path(project, "renv/activate.R")
  if (!startup && !snapshot && !file.exists(files)) return(invisible(NULL))
  if (startup || snapshot) files <- c(files, file.path(project, ".Rbuildignore"))
  if (snapshot || upgrade) {
    lock <- renv::paths$lockfile(project = project)
    files <- c(files, gsub("/([.]/)+", "/", lock))
  }
  if (startup) {
    settings <- renv::paths$settings(project = project)
    files <- c(files, settings, file.path(dirname(settings), ".gitignore"),
               file.path(project, c(".Rprofile", "renv/profile", "renv/.gitignore")))
  }
  paths <- files
  if (startup) paths <- c(paths, renv::paths$library(project = project))
  if (any(dir.exists(files))) stop("Expected project infrastructure files.")
  # A missing destination can still be redirected by a linked parent.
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

# Keep raw R outcomes. A successful installation may be a substitute or a
# discovery from the development scan, neither of which matches a lock pin.
.restore_outcome <- function(row) {
  if (length(row$recovery$blocked_by) || identical(row$outcome, "dependency_blocked")) return("blocked")
  if (isTRUE(row$outcome %in% c("skipped", "skipped_incompatible"))) return("skipped")
  if (isTRUE(row$outcome %in% c("substituted", "cache_hit_alternative"))) return("substituted")
  if (identical(row$outcome, "cache_hit_unverified") && is.null(row$lockfile) &&
      all(is.na(unlist(row$requested))) && identical(row$usability$loadability, "loadable")) {
    return("added")
  }
  if (identical(row$recovery$state, "exact") ||
      isTRUE(row$outcome %in% c("installed", "already_satisfied", "updated", "cache_hit_exact"))) {
    if (is.null(row$lockfile)) return("added")
    if (identical(row$lockfile_match, "match")) return("exact")
  }
  "failed"
}

.restore_progress <- function(row) {
  name <- row$package
  if (!isTRUE(grepl("^[A-Za-z][A-Za-z0-9.]{0,63}$", name))) return(NULL)
  version <- row$after$version
  requested <- row$requested$version
  valid <- function(x) isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", x))
  paste0("strategy ", row$restore_outcome, " ", name,
         if (valid(version)) paste0(" ", version),
         if (valid(requested) && !identical(version, requested)) paste0(" (requested ", requested, ")"))
}

# Keep --vanilla isolation while accepting the devcontainer's site defaults.
.site_paths <- function(site) {
  if (is.null(site)) {
    etc <- R.home("etc")
    site <- file.path(etc, .Platform$r_arch, "Renviron.site")
    if (!file.exists(site)) site <- file.path(etc, "Renviron.site")
  }
  # Empty files, devices and pipes have no settings to import.
  if (!isTRUE(file.size(site) > 0) || dir.exists(site)) return()
  lines <- trimws(readLines(site, warn = FALSE))
  suffixes <- c("CACHE", "ROOT", "LIBRARY_ROOT", "SANDBOX")
  defaults <- paste0("RENV_CACHE_DEFAULT_", suffixes)
  keys <- c(paste0("RENV_PATHS_", suffixes), defaults)
  missing <- keys[is.na(Sys.getenv(keys, unset = NA_character_))]
  lines <- lines[trimws(sub("=.*", "", lines)) %in% missing & grepl("=", lines, fixed = TRUE)]
  # Permit nested feature defaults, but never expand unrelated credentials.
  allowed <- paste(c(keys, "RENV_CACHE_RUNTIME"), collapse = "|")
  refs <- paste0("[$][{](", allowed, ")(:?-|[}])")
  selected <- lines[!grepl("$", gsub(refs, "", lines), fixed = TRUE) &
                    nchar(lines, type = "bytes") < 8192L]
  if (!length(selected)) return()
  on.exit(Sys.unsetenv(intersect(defaults, missing)))
  file <- tempfile(tmpdir = dirname(paths[[1L]]))
  on.exit(unlink(file), add = TRUE)
  writeLines(selected, file)
  readRenviron(file)
}

# Trust only the system-installed feature and its exact site registration.
.r_packages <- function(site_profile = NULL) {
  if (.Platform$OS.type != "unix" || Sys.getenv("R_PACKAGES_MODE") == "off") return()
  profile <- "/usr/local/share/r-packages/profile.R"
  site <- file.path(R.home("etc"), "Rprofile.site")
  if (!is.null(site_profile) && !identical(site_profile, site)) return()
  if (!isTRUE(file.size(profile) > 0) || !isTRUE(file.size(site) > 0) ||
      dir.exists(profile) || dir.exists(site)) return()
  registration <- sprintf('source("%s", local = TRUE)', profile)
  if (!registration %in% readLines(site, warn = FALSE)) return()
  if (normalizePath(profile, mustWork = TRUE) != profile) {
    stop("Refusing a redirected r-packages profile. Set R_PACKAGES_MODE=off to disable it.")
  }
  source(profile, local = TRUE)
  # connect.sh links this storage directory into the workspace. Resolve only
  # that link so infrastructure checks still reject redirected children.
  storage <- "/r-packages/renv"
  root <- Sys.getenv("RENV_PATHS_LIBRARY_ROOT")
  if (!startsWith(root, paste0(storage, "/library/"))) return()
  abi <- readLines(file.path(dirname(profile), "abi"), n = 1L)
  if (!identical(root, file.path(storage, "library", abi))) return()
  # renv canonicalises existing directories before the project checks run.
  if (any(nzchar(Sys.readlink(c(dirname(root), root)), keepNA = TRUE), na.rm = TRUE)) {
    stop("Unsafe linked project infrastructure path.")
  }
  target <- Sys.readlink(storage)
  if (isTRUE(nzchar(target, keepNA = TRUE))) {
    if (!endsWith(target, "/.r-packages/renv") ||
        !identical(target, normalizePath(storage, mustWork = TRUE))) {
      stop("Unexpected r-packages workspace link.")
    }
    Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(target, "library", abi))
  }
}

.dispatch <- function(req) {
  project <- req$project
  if (!dir.exists(project)) stop("Project directory does not exist.")
  project <- normalizePath(project, winslash = "/", mustWork = TRUE)
  if (!is.null(req$cache)) Sys.setenv(RENV_PATHS_CACHE = req$cache)
  .site_paths(req[["site"]])
  tools <- .libPaths()
  .libPaths(initial)
  .r_packages(req$site_profile)
  ambient <- .libPaths()
  .libPaths(c(tools, ambient))
  options(renv.config.auto.snapshot = FALSE,
          renvvv.quiet = isTRUE(req$quiet),
          renvvv.cli.progress = if (!isTRUE(req$quiet)) file.path(dirname(paths[[1L]]), "progress"))
  locked <- req$operation %in% c("restore", "restore_exact")
  setup <- req$operation == "setup"
  worker <- locked || setup || req$operation %in% c("populate", "restore_relaxed")
  if (req$operation %in% c("install", "update", "prewarm", "restore_and_update")) {
    options(renvvv.cli.tools = tools)
    # Cache path eligibility can need fs before the worker is selected.
    if (!isTRUE(req$check)) requireNamespace("fs", quietly = TRUE)
  } else if (!worker) options(renvvv.provision_renv = FALSE)
  repos <- unlist(req$repos)
  if (!is.null(repos)) {
    Sys.unsetenv("RENV_CONFIG_REPOS_OVERRIDE")
    options(repos = repos, renv.config.repos.override = repos,
            renvvv.provision.keep_repos = setup || req$operation == "upgrade")
  }
  if (nzchar(tool) && !length(find.package("renvvv", lib.loc = tool, quiet = TRUE))) {
    stop("The selected tool library must contain renvvv.")
  }
  for (pkg in c("renv", "cli", "renvvv")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Cannot load required R package ", pkg, ".")
  }
  if (package_version(getNamespaceVersion("renvvv")) < "0.13.0") {
    stop("renvvv 0.13.0 or newer is required.")
  }
  if (locked && length(renv::config$repos.override()) &&
      !exists(".repository_override", asNamespace("renvvv"), inherits = FALSE)) {
    stop("Install a matching renvvv tool library before restoring with repository overrides.")
  }
  if (req$operation != "cache_list") {
    if (Sys.getenv("RENV_PATHS_RENV", "renv") != "renv" &&
        is.null(req$profile) && !nzchar(Sys.getenv("RENV_PROFILE")) &&
        !exists(".project_renv_root", envir = asNamespace("renvvv"), inherits = FALSE)) {
      stop("This renvvv tool library cannot find saved profiles under RENV_PATHS_RENV. ",
           "Install the matching tool library or specify --profile.")
    }
    if (exists(".scope_profile", asNamespace("renvvv"), inherits = FALSE)) {
      profile <- renvvv:::.scope_profile(project, req$profile)
    } else {
      profile <- renvvv:::.provision_profile(project, req$profile)
      Sys.setenv(RENV_PROFILE = profile)
    }
  }
  if ((setup || req$operation == "upgrade") &&
      !paste0("renv3_", req$operation) %in% getNamespaceExports("renvvv")) {
    stop("Install a matching renvvv tool library for ", req$operation, ".")
  }
  if (locked || setup || req$operation %in% c("restore_relaxed", "restore_and_update", "populate",
                                              "install", "update", "init", "upgrade")) {
    .check_library(project, req$library)
  }
  upgrade <- req$operation == "upgrade" || (setup && !is.null(req$upgrade))
  if (upgrade && renv::paths$library(project = project) %in% normalizePath(ambient, winslash = "/")) {
    stop("Upgrade requires a dedicated project-local library.")
  }
  snapshot <- req$operation == "snapshot" || isTRUE(req$snapshot)
  setup_snapshot <- setup && "snapshot" %in% names(formals(renvvv::renv3_setup))
  if (setup && snapshot && !setup_snapshot) {
    stop("Install a matching renvvv tool library for setup snapshots or use --no-snapshot.")
  }
  startup <- upgrade || (req$operation %in% c("restore_relaxed", "populate", "init", "setup") &&
    !file.exists(renv::paths$lockfile(project = project)) &&
    !file.exists(file.path(project, "renv/activate.R")))
  restore <- locked || setup || req$operation %in% c("restore_relaxed", "restore_and_update",
                                                    "populate", "prewarm")
  if (startup || snapshot || restore) .check_infrastructure(project, startup, snapshot, upgrade)
  activate <- file.path(project, "renv/activate.R")
  if (restore && !upgrade && file.exists(activate)) {
    original <- readBin(activate, "raw", file.size(activate))
    on.exit({
      if (!file.exists(activate) || !identical(original, readBin(activate, "raw", file.size(activate)))) {
        writeBin(original, activate)
      }
    }, add = TRUE)
  }
  # renv 1.3.1 can remove the saved selector when writing project infrastructure.
  if (startup) {
    selector <- file.path(project, "renv/profile")
    if (file.exists(selector)) {
      saved <- readBin(selector, "raw", file.size(selector))
      on.exit(if (!file.exists(selector)) writeBin(saved, selector), add = TRUE)
    }
  }
  # Keep private tools out of native package resolution and inventory.
  if (!worker) .libPaths(ambient)
  library <- req$library
  target <- list(project = project, library = library)
  if (setup_snapshot) target$snapshot <- snapshot
  if (setup || req$operation %in% c("restore_relaxed", "populate")) {
    # Keep ordinary calls compatible with older installed tool libraries.
    if (isTRUE(req$dev)) target$dev <- TRUE
    if (length(req$extra)) target$extra <- as.character(req$extra)
  }
  backend <- if (is.null(req$backend)) "auto" else req$backend
  # Leave policy validation and precedence to R. Never silently discard a
  # requested constraint when the selected tool library predates its API.
  rules <- req[intersect(c("packages", "exclude", "skip", "limit", "limits", "pins"), names(req))]
  if (!is.null(req$policy)) {
    if (!utils::file_test("-f", req$policy)) stop("Expected an existing --policy JSON file.")
    policy <- tryCatch(jsonlite::read_json(req$policy, simplifyVector = FALSE),
                       error = function(e) stop("Cannot parse the --policy JSON file."))
    if (!is.list(policy) || is.null(names(policy))) stop("Expected a JSON object in --policy.")
    rules$policy <- policy
  }
  invoke <- function(fun, args) {
    if (length(setdiff(names(rules), names(formals(fun)))) ||
        (!"policy" %in% names(formals(fun)) &&
         (!is.null(rules$skip) || file.exists(file.path(project, "renvvv.json"))))) {
      stop("Install a matching renvvv tool library for these package rules.")
    }
    do.call(fun, c(args, rules))
  }
  result <- switch(req$operation,
    doctor = {
      versions <- lapply(c(renv = "renv", renvvv = "renvvv", jsonlite = "jsonlite", pak = "pak"),
                         function(pkg) {
                           if (isNamespaceLoaded(pkg)) return(as.character(getNamespaceVersion(pkg)))
                           if (length(find.package(pkg, quiet = TRUE))) as.character(utils::packageVersion(pkg))
                         })
      versions$R <- as.character(getRversion())
      cache <- renv::paths$cache()
      present <- dir.exists(cache)
      searchable <- present
      if (.Platform$OS.type == "unix") searchable <- present & file.access(cache, 1L) == 0L
      access <- data.frame(path = cache, exists = present,
                           readable = searchable & file.access(cache, 4L) == 0L,
                           writable = searchable & file.access(cache, 2L) == 0L, row.names = NULL)
      list(status = "complete", versions = versions, project = project, profile = profile,
           library = renv::paths$library(project = project),
           root = renv::paths$root(), sandbox = renv::paths$sandbox(),
           libraries = I(ambient), cache = I(cache), cache_access = access)
    },
    status = .inventory(project, library, profile, isTRUE(req$check_load), ambient),
    cache_list = list(status = "complete", entries = renvvv::renv3_cache_list(req$packages)),
    snapshot = {
      result <- invoke(renvvv::renv3_snapshot, c(target, list(profile = profile)))
      result$libraries <- I(result$libraries)
      result$omitted <- as.list(result$omitted)
      result
    },
    restore = ,
    restore_exact = {
      lock <- renv::paths$lockfile(project = project)
      if (!utils::file_test("-f", lock)) stop("Restore requires a lockfile: ", lock)
      pin <- renv::lockfile_read(lock)$Packages[["renv"]]
      result <- if (req$operation == "restore_exact") {
        target$git_sources <- unlist(req$git_sources)
        invoke(renvvv::renv3_restore_exact, target)
      } else {
        args <- list(args_restore = target, details = TRUE)
        args$git_sources <- unlist(req$git_sources)
        invoke(renvvv::renv3_restore, args)
      }
      result$lockfile <- lock
      if (!is.null(pin) && is.null(result$renv_pin)) {
        result$renv_pin <- list(locked = pin$Version, action = "skipped")
      }
      result
    },
    restore_relaxed = ,
    populate = {
      target$details <- TRUE
      target$bioc <- req$bioc
      invoke(renvvv::renv3_populate, target)
    },
    restore_and_update = invoke(renvvv::renv3_restore_and_update, list(
      args_restore = target, args_update = target, args_install = target, details = TRUE
    )),
    install = invoke(renvvv::renv3_install, list(args_install = target, backend = backend, details = TRUE)),
    update = {
      args <- list(args_update = target, backend = backend)
      if (isTRUE(req$check)) args$check <- TRUE else {
        args$args_install <- target
        args$details <- TRUE
      }
      invoke(renvvv::renv3_update, args)
    },
    prewarm = renvvv::renv3_prewarm(project = project, backend = backend),
    init = invoke(renvvv::renv3_init, list(project = project, snapshot = isTRUE(req$snapshot), details = TRUE)),
    setup = invoke(renvvv::renv3_setup, c(target, list(
      upgrade = req$upgrade, update = isTRUE(req$update), repos = repos, details = TRUE
    ))),
    upgrade = invoke(renvvv::renv3_upgrade, list(
      project = project, version = req$upgrade, repos = repos, details = TRUE
    )),
    stop("Unsupported operation.")
  )
  if (setup) {
    for (phase in intersect(c("restore", "populate"), names(result$phases))) {
      # Setup has already reported final verification. Earlier versions may have changed.
      result$phases[[phase]] <- .restore_report(result$phases[[phase]], quiet = TRUE)
    }
  } else if (locked || req$operation %in% c("restore_relaxed", "populate")) {
    result <- .restore_report(result, req$quiet)
  }
  result
}

.restore_report <- function(result, quiet) {
  # jsonlite drops names on atomic vectors, including scan failure reasons.
  if (length(result$scan$unresolved)) result$scan$unresolved <- as.list(result$scan$unresolved)
  if (length(result$packages)) {
    result$packages <- lapply(result$packages, function(row) {
      row$restore_outcome <- .restore_outcome(row)
      row
    })
    if (!isTRUE(quiet) && length(result$packages) <= 20L) {
      messages <- unlist(lapply(result$packages, .restore_progress))
      try(suppressWarnings(cat(messages, file = getOption("renvvv.cli.progress"),
                               sep = "\n", append = TRUE)), silent = TRUE)
    }
  }
  result
}

# Repository credentials can also appear in backend diagnostics and package metadata.
.redact <- function(x) {
  if (is.list(x)) {
    x[] <- lapply(x, .redact)
  } else if (is.character(x)) {
    sensitive <- grepl("://[^/[:space:]]*@|://[^[:space:]]*[?#]|(token|password|secret|authorization)[=:]",
                       x, ignore.case = TRUE)
    x[sensitive] <- "[redacted]"
  }
  x
}

result <- tryCatch(.dispatch(request), error = function(e) {
  list(status = "error", message = conditionMessage(e))
})
result$protocol <- 1L
result$operation <- request$operation
jsonlite::write_json(.redact(result), paths[[2L]], auto_unbox = TRUE, null = "null", na = "null")
