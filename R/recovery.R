# Staged recovery engine, consolidated from MiguelRodo/DevContainerFeatures#333
# (src/renv-cache/scripts/recovery.R at ffc860a). The algorithm is unchanged:
# cache-first staging, conflict-informed pak partitioning, bounded bisection,
# native fallback, relaxed alternatives in disposable libraries, publication of
# verified packages only, and independent final-library evidence. renvvv
# generalises the origin check from one repository to each record's own
# repository and reports through the structured result machinery.

.recovery_base_packages <- function() {
  rownames(utils::installed.packages(lib.loc = .Library, priority = c("base", "recommended")))
}

.recovery_url <- function(x) sub("/+$", "", x)

.recovery_solver_report <- function(error) {
  parent <- error$parent
  if (inherits(error, "callr_status_error") && inherits(parent, "error") &&
      is.null(conditionCall(parent)) && is.character(parent$message) &&
      length(parent$message) == 1L &&
      startsWith(parent$message, "Could not solve package dependencies:")) {
    parent$message
  }
}

# Authentication, server, integrity and filesystem errors: never recoverable.
.recovery_fatal <- function(error) {
  grepl(paste0("HTTP (401|403|407|5[0-9]{2})|certificate verification|",
               "checksum mismatch|permission denied|no space left|disk quota exceeded|",
               "read-only file system|integrity check failed|operation not permitted|",
               "access is denied|not writable|failed (MD5|SHA256) verification"),
        conditionMessage(error), ignore.case = TRUE)
}

# Recoverable package failures only; infrastructure and integrity errors are fatal.
.recovery_package_error <- function(error, pak, packages) {
  if (.recovery_fatal(error)) return(FALSE)
  if (pak) {
    # pak 0.9+ has typed build failures, but wraps solver diagnostics as plain conditions.
    return(inherits(error, "callr_status_error") &&
             (inherits(error$parent, "package_build_error") ||
                !is.null(.recovery_solver_report(error))))
  }
  # renv reports failed packages with an untyped condition. Accept only its exact list format.
  length(.recovery_failed_packages(error, packages)) > 0L
}

.recovery_failed_packages <- function(error, packages) {
  message <- conditionMessage(error)
  if (!startsWith(message, 'failed to install "')) return(character())
  failed <- strsplit(sub('^failed to install "', "", sub('"$', "", message)),
                     '", "', fixed = TRUE)[[1L]]
  expected <- paste0("failed to install ", paste0('"', failed, '"', collapse = ", "))
  if (length(failed) && all(failed %in% packages) && identical(message, expected)) {
    failed
  } else character()
}

# renv's final error lists failed packages and skipped dependents together.
# Keep native install diagnostics private to this stage, including when the
# caller has disabled verbose output. Read them only on failure.
.recovery_install_log <- function(code, path) {
  if (is.null(path)) return(force(code))
  old <- options(renv.verbose = TRUE, renv.caution.verbose = TRUE,
                 renv.pretty.print.emitter = NULL)
  on.exit(options(old))
  sink(path)
  on.exit(sink(), add = TRUE, after = FALSE)
  force(code)
}

# renv prints download failures in a per-package bulletin, and compiler
# output under separate package headings. Never forward arbitrary log lines.
.recovery_diagnostic <- function(pkg, summary, lines) {
  if (length(summary)) {
    status <- regmatches(summary, regexpr("HTTP [45][0-9]{2}\\b", summary))
    if (length(status)) return(paste("Download failed:", status[1L]))
    source <- summary[startsWith(summary, paste0("failed to find source for '", pkg, " "))]
    if (length(source) && grepl(
      "^failed to find source for '[A-Za-z][A-Za-z0-9.]{0,63} [0-9.-]{1,32}' in package repositories$",
      source[1L], useBytes = TRUE
    )) return(paste("Download failed:", source[1L]))
    if (any(startsWith(summary, "failed to find source for ")))
      return("Download failed: source unavailable in package repositories.")
    if (any(grepl("timed out|timeout", summary, ignore.case = TRUE)))
      return("Download timed out.")
    if (any(grepl("failed to download|failed to retrieve|cannot open URL|download failed",
                  summary, ignore.case = TRUE))) return("Failed to download package.")
  }

  # Accept short, printable compiler diagnostics with a relative filename.
  # Drop commands, paths, URLs, environment assignments and credential markers.
  # GCC uses typographic quotes, a suggestion and a warning flag suffix.
  # Keep only the first diagnostic before applying the ASCII allowlist.
  lines <- iconv(lines, to = "UTF-8", sub = "?")
  lines <- chartr("\u2018\u2019\u201c\u201d", "''\"\"", lines)
  lines <- sub("; did you mean .*| \\[-W[a-zA-Z0-9-]+\\]$", "", lines)
  lines <- sub("; expected ([0-9]+), have ([0-9]+)$", ", expected \\1, have \\2", lines)
  candidates <- lines[grepl(
    "^[A-Za-z0-9_.-]{1,64}:[0-9]+(:[0-9]+)?: (fatal )?error: [A-Za-z0-9_. #'\":,()<>+-]{1,160}$",
    lines, useBytes = TRUE
  )]
  safe <- function(x) !grepl(
    "password|passwd|secret|token|authorization|bearer|api.key|credential|gh[pousr]_|github_pat_|[A-Za-z0-9_]{32}",
    x, ignore.case = TRUE, useBytes = TRUE
  )
  candidates <- candidates[safe(candidates)]
  if (length(candidates)) return(candidates[1L])
  missing <- regmatches(lines, regexec("there is no package called '([A-Za-z][A-Za-z0-9.]{0,63})'", lines))
  missing <- Filter(length, missing)
  if (length(missing) && safe(missing[[1L]][2L])) return(paste("Missing package:", missing[[1L]][2L]))
  if (any(startsWith(lines, "ERROR: compilation failed"))) return("Compilation failed.")
  if (any(startsWith(lines, "ERROR: configuration failed"))) return("Configuration failed.")
  if (any(startsWith(lines, "ERROR: lazy loading failed"))) return("Lazy loading failed.")
  NULL
}

.recovery_source_errors <- function(error, output, packages, edges, report = NULL) {
  if (.recovery_fatal(simpleError(paste(output, collapse = "\n"))))
    stop("Fatal infrastructure or integrity error during source installation.", call. = FALSE)
  message <- conditionMessage(error)
  failed <- .recovery_failed_packages(error, packages)
  if (!length(failed)) {
    failed <- packages[startsWith(message, paste0("error testing if '", packages, "' can be loaded"))]
  }
  direct <- Filter(function(p) !any(edges[[p]] %in% failed), intersect(failed, packages))
  headers <- grep("^# [[:alnum:].]+ -+", output)
  sections <- headers[sub("^# ([[:alnum:].]+) -+.*", "\\1", output[headers]) %in% failed]
  bulletin <- if (length(sections)) output[seq_len(sections[1L] - 1L)] else output
  result <- diagnostics <- list()
  for (pkg in direct) {
    start <- headers[startsWith(output[headers], paste0("# ", pkg, " "))]
    lines <- if (length(start)) {
      end <- min(c(headers[headers > start[1L]], length(output) + 1L))
      output[start[1L]:(end - 1L)]
    } else message
    prefix <- paste0("- [", pkg, "]: ")
    summary <- substring(bulletin[startsWith(bulletin, prefix)], nchar(prefix) + 1L)
    diagnostic <- .recovery_diagnostic(pkg, summary, lines)
    if (!is.null(diagnostic)) {
      diagnostics[[pkg]] <- diagnostic
      if (!is.null(report)) report$diagnostics[[pkg]] <- diagnostic
      .strategy(pkg, ": ", diagnostic)
    }
    pattern <- "there is no package called .([[:alpha:]][[:alnum:].]*)."
    matched <- regmatches(lines, regexec(pattern, lines))
    result[[pkg]] <- unique(vapply(Filter(length, matched), `[[`, "", 2L))
  }
  if (length(diagnostics)) {
    i <- length(report$events)
    if (i) report$events[[i]]$diagnostics <- diagnostics
    # Raw installer output can contain credentials. Persist only the same
    # allowlisted, package-specific evidence retained in the attempt log.
    dir <- Sys.getenv("RENVVV_LOG_DIR")
    if (nzchar(dir)) {
      tryCatch({
        if (!dir.exists(dir)) stop("Missing log directory.")
        path <- tempfile("renvvv-failure-", tmpdir = dir, fileext = ".log")
        writeLines(paste(names(diagnostics), unlist(diagnostics), sep = ": "), path)
        .strategy("Saved package diagnostics to ", .strategy_path(path))
      }, error = function(e) .strategy("Could not save package diagnostics. Check RENVVV_LOG_DIR."))
    }
  }
  result
}

.recovery_version_ok <- function(actual, operator, required) {
  # R treats trailing zero components as equal, including single-number bounds.
  actual <- numeric_version(actual, strict = FALSE)
  required <- numeric_version(required, strict = FALSE)
  if (is.na(actual) || is.na(required)) return(FALSE)
  switch(operator, ">=" = actual >= required, "<=" = actual <= required,
         "==" = actual == required, "!=" = actual != required,
         ">" = actual > required, "<" = actual < required)
}

# Older list records store the package name as a key and its bound as the value.
.dependency_entries <- function(field) {
  if (!is.list(field)) return(as.character(field))
  if (is.null(names(field))) return(as.character(unlist(field, use.names = FALSE)))
  vapply(seq_along(field), function(i) {
    name <- names(field)[i]
    bound <- field[[i]]
    if (!nzchar(name)) return(as.character(bound))
    if (!length(bound) || identical(bound, "*") || identical(bound, "")) return(name)
    if (!is.character(bound) || length(bound) != 1L || is.na(bound)) return("?")
    paste0(name, " (", bound, ")")
  }, "")
}

.recovery_hard_deps <- function(fields) {
  fields <- .dependency_entries(fields)
  entries <- trimws(unlist(strsplit(fields[!is.na(fields)], ",", fixed = TRUE)))
  entries <- entries[nzchar(entries)]
  parsed <- utils::strcapture(
    "^([A-Za-z](?:[A-Za-z0-9.]*[A-Za-z0-9])?)([[:space:]]*\\([[:space:]]*(>=|<=|==|!=|>|<)[[:space:]]*([0-9]+(?:[.-][0-9]+)*)[[:space:]]*\\))?$",
    entries, list(package = "", condition = "", operator = "", version = ""), perl = TRUE
  )
  if (anyNA(parsed$package)) {
    bad <- sub("[[:space:](<>=!].*$", "", entries[is.na(parsed$package)])
    attr(parsed, "rejected") <- bad[.valid_dependency_name(bad)]
  }
  parsed
}

# Hard-dependency compatibility: TRUE, FALSE (a known version/absence conflict)
# or NA (unknown). Provenance is tracked separately in attr(, "verified"):
# FALSE if any resolved non-base dependency has an unknown name or unverified
# origin, even when a version conflict is also present. Never load-probe a
# package unless the result is TRUE and verified.
.recovery_deps_ok <- function(pkg, lib, allowed, base, seen = new.env(parent = emptyenv()),
                              problem = NULL, path = file.path(lib, pkg), origin = NULL,
                              extra = character()) {
  verified <- function(x) structure(x, verified = is.null(seen$.unverified))
  if (exists(pkg, seen, inherits = FALSE)) return(verified(seen[[pkg]]))
  seen[[pkg]] <- TRUE
  description <- file.path(path, "DESCRIPTION")
  if (!file.exists(description)) return(verified(FALSE))
  fields <- read.dcf(description, fields = c("Version", "Depends", "Imports", "LinkingTo"))
  deps <- .recovery_hard_deps(fields[, -1L])
  report <- function(...) {
    if (!is.null(problem)) problem(pkg, unname(fields[1L, "Version"]), ...)
  }
  # Package names cannot start with ".", so this flag cannot collide with a package.
  unverified <- function() seen$.unverified <- TRUE
  seen[[pkg]] <- all(vapply(seq_len(nrow(deps)), function(i) {
    dep <- deps$package[i]
    if (is.na(dep) || (!is.null(allowed) && !dep %in% c(allowed, base, "R"))) {
      unverified()
      return(NA)
    }
    in_lib <- FALSE
    dep_desc <- NULL
    if (dep == "R") {
      actual <- as.character(getRversion())
    } else {
      where <- file.path(c(lib, extra, if (dep %in% base) .Library), dep)
      where <- where[file.exists(file.path(where, "DESCRIPTION"))][1L]
      dep_desc <- if (!is.na(where)) read.dcf(file.path(where, "DESCRIPTION"))[1L, ]
      actual <- if (is.na(where)) NA_character_ else unname(dep_desc["Version"])
      in_lib <- !is.na(where) && where %in% file.path(lib, dep)
    }
    # Provenance is checked whether or not the version matches: a load would execute it.
    trusted <- !in_lib || is.null(origin) || isTRUE(origin(dep_desc, dep, where))
    if (!trusted) {
      unverified()
      report(dep, deps$operator[i], deps$version[i], actual, "origin")
    }
    compatible <- !is.na(actual) && (!nzchar(deps$operator[i]) ||
      .recovery_version_ok(actual, deps$operator[i], deps$version[i]))
    if (!compatible) {
      report(dep, deps$operator[i], deps$version[i], actual,
             if (is.na(actual)) "missing" else "version")
    }
    nested <- if (in_lib && trusted) {
      .recovery_deps_ok(dep, lib, allowed, base, seen, problem, path = where,
                        origin = origin, extra = extra)
    } else {
      TRUE
    }
    if (!compatible) FALSE else if (!trusted) NA else as.vector(nested)
  }, NA))
  verified(seen[[pkg]])
}

# Windows temp paths can mix short and long components. Only look up the
# expected repository, never a path supplied by an installed DESCRIPTION.
.recovery_windows_alias <- function(origin, repository) {
  if (.Platform$OS.type != "windows") return(FALSE)
  urls <- c(origin, repository)
  if (!all(grepl("^file:///[A-Za-z]:/", urls)) || !any(grepl("~[0-9]", urls))) return(FALSE)
  paths <- substring(urls, 9L)
  if (!dir.exists(paths[2L])) return(FALSE)
  long <- tryCatch(normalizePath(paths[2L], winslash = "/", mustWork = TRUE),
                   error = function(e) NULL)
  if (is.null(long) || !grepl("^[A-Za-z]:/", long)) return(FALSE)
  short <- tryCatch(getExportedValue("utils", "shortPathName")(long),
                    error = function(e) NA_character_)
  if (is.na(short)) return(FALSE)
  parts <- strsplit(c(paths, long, chartr("\\", "/", short)), "/", fixed = TRUE)
  if (length(unique(lengths(parts))) != 1L) return(FALSE)
  is_alias <- function(x) all(x == parts[[3L]] | x == parts[[4L]])
  isTRUE(is_alias(parts[[1L]]) && is_alias(parts[[2L]]))
}

# A repository package installed from `repository` (a URL), at its own version.
.recovery_same_origin <- function(desc, pkg, repository) {
  if (is.null(desc) || is.null(repository) || is.na(repository)) return(FALSE)
  origin <- unname(desc["RemoteRepos"])
  if (is.na(origin)) origin <- unname(desc["Repository"])
  origin <- .recovery_url(origin)
  identical(unname(desc["Package"]), pkg) && !is.na(origin) &&
    (identical(origin, repository) || .recovery_windows_alias(origin, repository)) &&
    (is.na(desc["RemoteType"]) || desc["RemoteType"] %in% c("standard", "cran")) &&
    (is.na(desc["RemoteSha"]) || identical(unname(desc["RemoteSha"]), unname(desc["Version"])))
}

.recovery_cache_enabled <- function(project) {
  renv::config$cache.enabled() && renv::settings$use.cache(project = project)
}

# Follow renv's Windows drive rule for the actual destination, which can
# differ from the default project library when staging an explicit target.
.recovery_copy_cache <- function(library = NULL, windows = .Platform$OS.type == "windows",
                                 cache = renv::paths$cache()) {
  links <- renv::config$cache.symlinks(default = NULL)
  if (!is.null(links)) return(isFALSE(links))
  if (!windows || !length(library)) return(FALSE)
  # Either path may be new when choosing the backend. Resolve mapped
  # drives through their existing parents before comparing drive letters.
  paths <- c(library[1L], cache)
  if (.Platform$OS.type == "windows") {
    paths <- vapply(paths, function(path) {
      while (!dir.exists(path) && dirname(path) != path) path <- dirname(path)
      normalizePath(path, winslash = "/", mustWork = FALSE)
    }, "")
  }
  drives <- toupper(substr(paths, 1L, 2L))
  !all(grepl("^[A-Z]:$", drives)) || length(unique(drives)) != 1L
}

# Both file.copy and renv can preserve read-only directories. Moving between
# parents on Unix requires write access to update its '..' entry. Restore
# owner access on the new directories only, preserving executable files.
.recovery_writable_copies <- function(paths) {
  if (.Platform$OS.type == "windows") return(TRUE)
  writable <- function(path, root = path) {
    if (.recovery_is_link(path)) {
      # Only relative links within the copy survive moving the package.
      return(!identical(path, root) && file.exists(path) && !startsWith(Sys.readlink(path), "/") &&
               startsWith(normalizePath(path, mustWork = TRUE), paste0(root, "/")))
    }
    if (file.access(path, 2L) != 0L &&
        !Sys.chmod(path, bitwOr(file.mode(path), as.octmode("700")))) return(FALSE)
    children <- list.files(path, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    # Native copies may retain symlinks to individual files, including
    # shared objects. Validate those too, without following linked directories.
    links <- Sys.readlink(children)
    check <- dir.exists(children) | (!is.na(links) & nzchar(links))
    all(vapply(children[check], writable, FALSE, root = root))
  }
  all(vapply(paths, writable, FALSE))
}

# A broken candidate must not hide independent packages or later cache roots.
.recovery_description <- function(path, pkg) {
  file <- file.path(path, "DESCRIPTION")
  if (!utils::file_test("-f", file)) return(NULL)
  metadata <- tryCatch(read.dcf(file), error = function(e) NULL, warning = function(w) NULL)
  if (is.null(metadata) || nrow(metadata) != 1L) return(NULL)
  desc <- metadata[1L, ]
  if (!identical(unname(desc["Package"]), unname(pkg)) ||
      !grepl("^[0-9]+([.-][0-9]+)+$", desc["Version"])) return(NULL)
  desc
}

# Read each candidate once for this planning pass. Never retain these
# descriptions across acquisition, staging or verification.
.recovery_cache_candidates <- function(record) {
  if (!renv::config$cache.enabled()) return(stats::setNames(list(), character()))
  pkg <- record$Package
  caches <- renv::paths$cache()
  caches <- normalizePath(caches[dir.exists(caches)], winslash = "/", mustWork = TRUE)
  paths <- unlist(lapply(unique(caches), function(cache) {
    paths <- Sys.glob(file.path(cache, pkg, "*", "*", pkg))
    paths[normalizePath(paths, winslash = "/", mustWork = TRUE) == paths &
            grepl("^[0-9a-f]{32}$", basename(dirname(paths)))]
  }), use.names = FALSE)
  candidates <- lapply(paths, function(path) {
    desc <- .recovery_description(path, pkg)
    if (is.null(desc)) return(NULL)
    v <- unname(desc["Version"])
    if (basename(dirname(dirname(path))) != v ||
        (v == record$Version && !is.null(record$Hash) && basename(dirname(path)) != record$Hash)) {
      return(NULL)
    }
    list(path = path, desc = desc)
  })
  candidates <- Filter(Negate(is.null), candidates)
  versions <- vapply(candidates, function(entry) unname(entry$desc["Version"]), "")
  names(candidates) <- versions
  candidates[order(versions == record$Version, numeric_version(versions), decreasing = TRUE)]
}

# Same-origin paths named by version for callers that need no metadata.
.recovery_cache_entries <- function(record, repository, matches = NULL) {
  if (is.null(matches)) matches <- function(desc, pkg, path) .recovery_same_origin(desc, pkg, repository)
  entries <- Filter(function(entry) matches(entry$desc, record$Package, entry$path),
                    .recovery_cache_candidates(record))
  vapply(entries, "[[", "", "path")
}

# Repositories (named, normalised URLs) when the lockfile is in the engine's
# scope: repository records, from named repositories in the lockfile, whose
# locked dependencies are themselves locked. Otherwise FALSE, or an error.
.recovery_scope <- function(lock, required = FALSE) {
  unsupported <- function(reason) {
    if (required) stop(reason, call. = FALSE)
    FALSE
  }
  repositories <- unlist(lock$R$Repositories)
  if (!length(repositories) || is.null(names(repositories)) ||
      any(!nzchar(names(repositories))) || anyDuplicated(names(repositories)) ||
      any(!grepl("^(https?://|file:///)", repositories)) ||
      any(grepl("://[^/]*@|[?#]", repositories))) {
    return(unsupported("Recovery requires named repository URLs in the lockfile."))
  }
  if (!is.null(lock$Bioconductor) || !is.null(lock$Python)) {
    return(unsupported("Recovery does not support Bioconductor or Python lockfile sections."))
  }
  repositories <- vapply(repositories, .recovery_url, "")
  packages <- setdiff(names(lock$Packages), "renv")
  base <- .recovery_base_packages()
  for (pkg in packages) {
    record <- lock$Packages[[pkg]]
    url <- .recovery_record_repository(record, repositories)
    refs <- unlist(record[intersect(c("RemoteRef", "RemotePkgRef"), names(record))],
                   use.names = FALSE)
    if (!grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg) || !identical(record$Package, pkg) ||
        length(record$Version) != 1L || !grepl("^[0-9]+([.-][0-9]+)+$", record$Version) ||
        !identical(record$Source, "Repository") || is.na(url) ||
        any(grepl("^Remote", setdiff(names(record), c(
          "RemoteType", "RemoteRef", "RemotePkgRef", "RemoteRepos", "RemoteReposName",
          "RemotePkgPlatform", "RemoteSha"
        )))) ||
        (!is.null(record$RemoteType) && !isTRUE(record$RemoteType %in% c("standard", "cran"))) ||
        any(!refs %in% c(pkg, paste0(pkg, "@", record$Version))) ||
        (!is.null(record$RemoteRepos) && !identical(.recovery_url(record$RemoteRepos), url)) ||
        (!is.null(record$RemoteSha) && !identical(record$RemoteSha, record$Version)) ||
        any(!.deps_from_requirements_pkg(record) %in% c(packages, base, "R"))) {
      return(unsupported(paste(
        "Recovery requires repository records and their locked dependencies:", pkg
      )))
    }
  }
  repositories
}

.recovery_record_repository <- function(record, repositories) {
  name <- record$Repository
  if (!is.character(name) || length(name) != 1L) return(NA_character_)
  if (name %in% names(repositories)) return(unname(repositories[[name]]))
  if (.recovery_url(name) %in% repositories) return(.recovery_url(name))
  NA_character_
}

.recovery_link <- function(target, path) {
  if (.Platform$OS.type != "windows") return(file.symlink(target, path))
  get("Sys.junction", envir = baseenv())(target, path)
}

# The real target of a symbolic link or junction, or NULL.
.recovery_link_target <- function(path) {
  if (!file.exists(path)) return(NULL)
  real <- normalizePath(path, winslash = "/", mustWork = TRUE)
  own <- file.path(normalizePath(dirname(path), winslash = "/", mustWork = TRUE), basename(path))
  same <- if (.Platform$OS.type == "windows") identical(tolower(real), tolower(own)) else
    identical(real, own)
  if (same) NULL else real
}

# TRUE for a symbolic link or junction, dangling or not.
.recovery_is_link <- function(path) {
  link <- Sys.readlink(path)
  (!is.na(link) && nzchar(link)) || !is.null(.recovery_link_target(path))
}

.recovery_absent <- function(path) {
  link <- Sys.readlink(path)
  !file.exists(path) & (is.na(link) | link == "")
}

# A matching source checkout also has DESCRIPTION. Require installation evidence.
.recovery_package_destination <- function(path, pkg, repair = FALSE) {
  file <- file.path(path, "DESCRIPTION")
  if (!utils::file_test("-f", file)) return(FALSE)
  desc <- tryCatch(read.dcf(file, fields = c("Package", "Built")), error = function(e) NULL)
  if (is.null(desc) || nrow(desc) != 1L || !identical(unname(desc[1L, "Package"]), pkg)) return(FALSE)
  utils::file_test("-f", file.path(path, "Meta/package.rds")) ||
    (repair && grepl("^R [0-9]", desc[1L, "Built"]))
}

.recovery_loadable <- function(pkg, lib, script, imports = NULL) {
  # Point the child's ambient libraries at an empty path. Set them in this
  # process: system2(env = ) prefixes a Unix shell command and fails on Windows.
  variables <- c("R_LIBS", "R_LIBS_SITE", "R_LIBS_USER")
  old <- Sys.getenv(variables, unset = NA)
  on.exit({
    Sys.unsetenv(variables[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  empty <- tempfile()
  do.call(Sys.setenv, as.list(stats::setNames(rep(empty, 3L), variables)))
  # A package hook can terminate R with exit code zero before the load
  # completes. Require the namespace list written after loadNamespace().
  if (is.null(imports)) {
    imports <- tempfile("loaded-")
    on.exit(unlink(imports), add = TRUE)
  } else if (file.exists(imports)) {
    writeLines(character(), imports)
  }
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script), shQuote(lib), shQuote(pkg), shQuote(imports)),
    stdout = FALSE, stderr = FALSE
  )
  if (!status %in% c(0L, 2L)) stop("Cannot verify ", pkg, ": Rscript exited ", status, call. = FALSE)
  status == 0L && file.exists(imports) && pkg %in% readLines(imports, warn = FALSE)
}

.recovery_probe_script <- function(dir) {
  script <- file.path(dir, "probe.R")
  writeLines(c(
    "a <- commandArgs(TRUE)",
    "lib <- strsplit(a[1], .Platform$path.sep, fixed = TRUE)[[1L]]",
    ".libPaths(lib)",
    "tryCatch({",
    "  ns <- loadNamespace(a[2], lib.loc = lib)",
    "  if (a[2] == 'renv') {",
    "    path <- file.path(lib[1L], 'renv')",
    "    version <- read.dcf(file.path(path, 'DESCRIPTION'), 'Version')[1L, 1L]",
    "    stopifnot(identical(normalizePath(getNamespaceInfo(ns, 'path')), normalizePath(path)),",
    "              package_version(getNamespaceVersion(ns)) == package_version(version))",
    "  }",
    "}, error = function(e) quit(status = 2L))",
    "if (length(a) == 3L) writeLines(loadedNamespaces(), a[3])"
  ), script)
  script
}

# With no pak solver, try one same-repository candidate set per root. Native
# renv does the install; do not search combinations or admit new dependencies.
.recovery_native_plan <- function(pkg, roots, lock, index, base, substitute_root, repo_of) {
  if (!all(roots %in% rownames(index))) return(NULL)
  rows <- index[roots, , drop = FALSE]
  if (any(!is.na(rows[, c("Remotes", "Additional_repositories")]))) return(NULL)
  if (!all(startsWith(rows[, "Repository"], paste0(repo_of[roots], "/")))) return(NULL)
  versions <- stats::setNames(rows[, "Version"], roots)
  if (!substitute_root) versions[pkg] <- lock$Packages[[pkg]]$Version
  required <- lapply(roots, function(p) .recovery_hard_deps(rows[p, c("Depends", "Imports", "LinkingTo")]))
  edges <- do.call(rbind, required)
  if (anyNA(edges$package) || any(!edges$package %in% c(roots, base, "R"))) return(NULL)
  eq <- unique(edges[edges$operator %in% "==" & edges$package %in% roots, c("package", "version")])
  if (anyDuplicated(eq$package)) return(NULL)
  versions[eq$package] <- eq$version
  lock$Packages <- lock$Packages[roots]
  for (p in roots) {
    if (versions[p] != lock$Packages[[p]]$Version) {
      lock$Packages[[p]]$Version <- unname(versions[p])
      lock$Packages[[p]]$Hash <- NULL
    }
  }
  lock
}

# Packages whose own-repository metadata contradicts a locked dependency: a
# partition hint after a pak solver failure, not pak's hidden explanation.
.recovery_pak_conflicts <- function(records, requirements, repo_of, metadata) {
  if (is.null(metadata) ||
      !all(c("package", "version", "mirror", "status", "deps") %in% names(metadata))) {
    return(character())
  }
  Filter(function(pkg) {
    rows <- which(metadata$package == pkg & metadata$version == records[[pkg]]$Version &
                    .recovery_url(metadata$mirror) == repo_of[[pkg]] & metadata$status == "OK")
    if (length(rows) != 1L) return(FALSE)
    deps <- metadata$deps[[rows]]
    if (!all(c("type", "package", "op", "version") %in% names(deps))) return(FALSE)
    edges <- which(tolower(deps$type) %in% c("imports", "depends", "linkingto") &
                     deps$package %in% intersect(requirements[[pkg]], names(records)) &
                     deps$op %in% c("==", ">=", "<=", ">", "<", "!=") &
                     grepl("^[0-9]+([.-][0-9]+)*$", deps$version))
    any(vapply(edges, function(i) {
      !.recovery_version_ok(records[[deps$package[i]]]$Version, deps$op[i], deps$version[i])
    }, FALSE))
  }, names(records))
}

# Ask pak for one root's hard dependencies, not a solution for the whole lock.
# pak does not enumerate historical versions on ordinary repositories; an
# explicit equality in same-origin metadata can nominate that repository's archive.
.recovery_relaxed_plan <- function(pkg, roots, lock, metadata, repo_of, base, substitute_root) {
  if (is.null(metadata) ||
      !all(c("package", "version", "mirror", "status", "deps") %in% names(metadata))) {
    return(NULL)
  }
  rows <- metadata[which(metadata$package %in% roots & metadata$status == "OK" &
                           .recovery_url(metadata$mirror) ==
                             unname(repo_of[metadata$package])), , drop = FALSE]
  if (!pkg %in% rows$package || anyDuplicated(rows$package)) return(NULL)
  archive <- character()
  archive_url <- function(p, v) {
    sprintf("%s/src/contrib/Archive/%s/%s_%s.tar.gz", repo_of[[p]], p, p, v)
  }
  if (!substitute_root && rows$version[rows$package == pkg] != lock$Packages[[pkg]]$Version) {
    archive[pkg] <- archive_url(pkg, lock$Packages[[pkg]]$Version)
  }
  for (i in seq_len(nrow(rows))) {
    edges <- rows$deps[[i]]
    edges <- edges[tolower(edges$type) %in% c("imports", "depends", "linkingto"), , drop = FALSE]
    if (any(!edges$package %in% c(roots, base, "R")) || any(edges$ref != edges$package)) {
      return(NULL)
    }
    for (j in which(edges$op %in% "==" & edges$package %in% rows$package)) {
      dep <- edges$package[j]
      version <- edges$version[j]
      if (!grepl("^[0-9]+([.-][0-9]+)+$", version) ||
          rows$version[rows$package == dep] == version) next
      url <- archive_url(dep, version)
      if (dep %in% names(archive) && archive[[dep]] != url) return(NULL)
      archive[dep] <- url
    }
  }
  refs <- c(paste0(pkg, "@", lock$Packages[[pkg]]$Version),
            if (length(archive)) paste0(names(archive), "=url::", archive))
  if (pkg %in% names(archive)) refs <- refs[-1L]
  plan <- tryCatch(getExportedValue("pak", "pkg_deps")(refs, dependencies = NA), error = function(e) {
    if (!.recovery_package_error(e, TRUE, roots) || is.null(.recovery_solver_report(e))) stop(e)
    cli::cli_alert_warning("No relaxed pak solution for {.pkg {pkg}}: {conditionMessage(e)}")
    NULL
  })
  if (is.null(plan)) return(NULL)
  arch <- plan$type == "url" & plan$package %in% names(archive)
  standard <- plan$type == "standard" & !is.na(plan$mirror) &
    .recovery_url(plan$mirror) == unname(repo_of[plan$package])
  if (!pkg %in% plan$package || anyDuplicated(plan$package) || any(!plan$package %in% roots) ||
      !all(plan$status == "OK" & (standard | arch)) ||
      !all(grepl("^[0-9]+([.-][0-9]+)+$", plan$version)) ||
      (any(arch) && !all(plan$ref[arch] ==
                           paste0(plan$package[arch], "=url::", archive[plan$package[arch]])))) {
    return(NULL)
  }
  lock$Packages <- lock$Packages[plan$package]
  for (i in seq_len(nrow(plan))) {
    p <- plan$package[i]
    deps <- plan$deps[[i]]
    hard <- tolower(deps$type) %in% c("imports", "depends", "linkingto")
    if (any(!deps$package[hard] %in% c(plan$package, base, "R"))) return(NULL)
    if (lock$Packages[[p]]$Version != plan$version[i]) {
      lock$Packages[[p]]$Version <- plan$version[i]
      lock$Packages[[p]]$Hash <- NULL
    }
    lock$Packages[[p]]$Requirements <- deps$package[hard]
  }
  lock
}

# Publish all or nothing: on failure, remove what this call added.
# Publish staged entries. With `backup`, existing destinations are moved there
# first; a failed move or a FALSE `verify()` removes what was added and puts
# the backups back. Returns TRUE when committed.
.recovery_publish <- function(source, destination, move, backup = NULL, verify = NULL) {
  added <- saved <- character()
  committed <- FALSE
  on.exit(if (!committed) {
    ok <- all(vapply(rev(added), .recovery_remove, TRUE))
    for (path in rev(saved)) {
      ok <- suppressWarnings(file.rename(file.path(backup, basename(path)), path)) && ok
    }
    if (!ok) {
      stop("Recovery publication failed and rollback was incomplete; backups preserved at ",
           .recovery_preserve(backup), call. = FALSE)
    }
  })
  for (i in seq_along(source)) {
    to <- destination[[i]]
    if (!is.null(backup) && !.recovery_absent(to)) {
      if (!file.rename(to, file.path(backup, basename(to)))) {
        stop("Could not back up installed package: ", basename(to), call. = FALSE)
      }
      saved <- c(saved, to)
    }
    if (!move(source[[i]], to)) {
      stop("Could not publish staged package: ", basename(to), call. = FALSE)
    }
    added <- c(added, to)
  }
  if (!is.null(verify) && !isTRUE(verify())) return(FALSE)
  committed <- TRUE
  TRUE
}

# Remove one library entry; a link is removed without following it.
.recovery_remove <- function(path) {
  .recovery_cleanup(path)
  .recovery_absent(path)
}

# An installer can bring its own renv, including a cache link. Linking onto
# that directory would create renv/renv inside the installer's copy.
.recovery_stage_renv <- function(stage, pin) {
  if (!dir.exists(stage) || .recovery_is_link(dirname(stage)) || .recovery_is_link(stage)) {
    stop("Unsafe recovery staging library.", call. = FALSE)
  }
  path <- file.path(stage, "renv")
  if (!.recovery_remove(path) ||
      (!is.null(pin) && (!dir.exists(pin) || !.recovery_link(pin, path)))) {
    stop("Cannot stage the project renv dependency.", call. = FALSE)
  }
}

# Remove `dir`. A link (symlink or junction) is removed without following
# it, whether it is `dir` itself or below it; a link's referent is never
# traversed or deleted. If a link cannot be removed, nothing is deleted
# recursively and FALSE is returned.
.recovery_cleanup <- function(dir) {
  if (.recovery_absent(dir)) return(invisible(TRUE))
  if (.recovery_is_link(dir) || !file.exists(dir)) return(invisible(.recovery_unlink_link(dir)))
  walk <- function(d) {
    ok <- TRUE
    for (entry in list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)) {
      if (.recovery_is_link(entry) || !file.exists(entry)) {
        ok <- .recovery_unlink_link(entry) && ok
      } else if (dir.exists(entry)) {
        ok <- walk(entry) && ok
      }
    }
    ok
  }
  if (dir.exists(dir) && !walk(dir)) {
    cli::cli_alert_warning("Left {.path {dir}} in place: a link below it could not be removed.")
    return(invisible(FALSE))
  }
  unlink(dir, recursive = TRUE)
  invisible(.recovery_absent(dir))
}

# After a failed rollback, move the backup directory out of the recovery
# directory (which is removed on exit) into the library beside it, and
# return where it now is. If it cannot be moved, mark the recovery directory
# so that its cleanup keeps it.
.recovery_preserve <- function(backup, near = dirname(dirname(backup))) {
  guard <- dirname(backup)
  kept <- tempfile(".renvvv-rollback-", tmpdir = near)
  if (suppressWarnings(file.rename(backup, kept))) return(kept)
  # Recorded in this session first, so keeping it does not depend on the
  # marker file; the marker also tells later sessions.
  .recovery_kept$guards <- union(.recovery_kept$guards, .recovery_key(guard))
  suppressWarnings(file.create(file.path(guard, ".renvvv-keep")))
  backup
}

# Recovery directories holding backups from a failed rollback, this session.
.recovery_kept <- new.env(parent = emptyenv())

.recovery_key <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

# Clean up a recovery directory unless a failed rollback marked it to keep.
.recovery_release <- function(guard) {
  if (.recovery_key(guard) %in% .recovery_kept$guards ||
      file.exists(file.path(guard, ".renvvv-keep"))) {
    cli::cli_alert_danger("Kept {.path {guard}}: it holds backups from a failed rollback.")
    return(invisible(FALSE))
  }
  # NFS can keep an unlinked open file as .nfs* until its last reader
  # exits. Retire our completed stage atomically before recursive cleanup.
  # Never retry cleanup at the lock name: another process may now own it.
  if (.Platform$OS.type == "unix" && basename(guard) == ".renvvv-recovery") {
    retired <- tempfile(".renvvv-cleanup-", tmpdir = dirname(guard))
    if (!file.rename(guard, retired)) return(invisible(FALSE))
    guard <- retired
  }
  .recovery_cleanup(guard)
}

.recovery_unlink_link <- function(path) {
  if (.Platform$OS.type == "windows") {
    # rmdir removes a junction itself; it never recurses into the target.
    # The path is not normalised: that would resolve the junction to its target.
    system2(Sys.getenv("COMSPEC", "cmd.exe"),
            c("/c", "rmdir", shQuote(gsub("/", "\\\\", path), type = "cmd")),
            stdout = FALSE, stderr = FALSE)
    if (file.exists(path)) unlink(path)
  } else {
    unlink(path)
  }
  .recovery_absent(path)
}

.strong_fields <- c("Depends", "Imports", "LinkingTo")

.recovery_dep_names <- function(path, fields = .strong_fields) {
  description <- file.path(path, "DESCRIPTION")
  description <- description[file.exists(description)][1L]
  if (is.na(description)) return(character())
  fields <- read.dcf(description, fields = fields)
  setdiff(stats::na.omit(.recovery_hard_deps(fields[1L, ])$package), "R")
}

# Usable = hard dependencies compatible and the namespace loads in a fresh
# process, looking in `lib` first and then `extra` libraries.
.recovery_usable <- function(pkg, lib, extra, probe, base = .recovery_base_packages()) {
  ok <- .recovery_deps_ok(pkg, lib, NULL, base, extra = extra)
  isTRUE(as.vector(ok)) &&
    .recovery_loadable(pkg, paste(c(lib, extra), collapse = .Platform$path.sep), probe)
}

# Packages in `lib` whose hard-dependency closure includes one of `changed`.
.recovery_dependents <- function(lib, changed) {
  packages <- list.files(lib)
  packages <- packages[file.exists(file.path(lib, packages, "DESCRIPTION"))]
  deps <- lapply(stats::setNames(packages, packages), function(p) .recovery_dep_names(file.path(lib, p)))
  affected <- changed
  repeat {
    more <- names(Filter(function(d) any(d %in% affected), deps))
    if (all(more %in% affected)) return(setdiff(affected, changed))
    affected <- union(affected, more)
  }
}

# Move `names` from `from` into `to`, backing up existing entries. If a move
# fails, or `verify()` returns FALSE, everything is put back.
.recovery_swap <- function(names, from, to, backup, verify = function() TRUE) {
  # Staging can introduce dependencies outside the original request.
  for (p in names) {
    destination <- file.path(to, p)
    if (!.recovery_absent(destination) &&
        !.recovery_package_destination(destination, p, repair = TRUE)) {
      stop("Refusing to replace an unrecognized library entry: ", destination, call. = FALSE)
    }
  }
  dir.create(backup, showWarnings = FALSE)
  moved <- replaced <- character()
  committed <- FALSE
  on.exit(if (!committed) {
    failed <- character()
    for (p in rev(moved)) {
      if (!suppressWarnings(file.rename(file.path(to, p), file.path(from, p)))) failed <- c(failed, p)
    }
    for (p in rev(replaced)) {
      if (!suppressWarnings(file.rename(file.path(backup, p), file.path(to, p)))) failed <- c(failed, p)
    }
    if (length(failed)) {
      stop("Rollback failed for ", paste(failed, collapse = ", "),
           "; backups preserved at ", .recovery_preserve(backup), call. = FALSE)
    }
  })
  for (p in names) {
    destination <- file.path(to, p)
    if (!.recovery_absent(destination)) {
      if (!file.rename(destination, file.path(backup, p))) {
        stop("Cannot back up installed package: ", p, call. = FALSE)
      }
      replaced <- c(replaced, p)
    }
    if (!file.rename(file.path(from, p), destination)) {
      stop("Cannot publish staged package: ", p, call. = FALSE)
    }
    moved <- c(moved, p)
  }
  if (!isTRUE(verify())) return(FALSE)
  committed <- TRUE
  TRUE
}

.recovery_check_args <- function(split_depth, mode, skip_incompatible, replace = FALSE) {
  if (replace && mode != "exact") {
    stop("Replacing installed packages applies only to an exact restore.", call. = FALSE)
  }
  if (length(split_depth) != 1L || !is.numeric(split_depth) || !split_depth %in% 0:3) {
    stop("split_depth must be an integer from 0 to 3.", call. = FALSE)
  }
  if (!isFALSE(skip_incompatible) && !(isTRUE(skip_incompatible) && mode == "relaxed")) {
    stop("skip_incompatible applies only to a relaxed restore.", call. = FALSE)
  }
}

# Only plain source closures may go to pak. Native renv consumes selected
# archives, cache links and pins. Use the same rule before provisioning tools.
.recovery_pak_sources <- function(plan, requirements = lapply(plan$records, .deps_from_requirements_pkg)) {
  eligible <- Filter(function(p) {
    rec <- plan$requested[[p]]
    plan$acquisition[[p]] == "source" && identical(rec$Source, "Repository") &&
      is.null(rec$Path) && !.policy_archive_pinned(rec) && !any(startsWith(names(rec), "Remote")) &&
      !startsWith(plan$repo_of[[p]], "https://bioconductor.org/packages/") &&
      !.policy_is_bioc(rec, plan$repo_of[[p]], plan$bioc, plan$repositories) &&
      plan$repo_of[[p]] %in% plan$repositories
  }, setdiff(names(plan$records), "pak"))
  base <- setdiff(c(.recovery_base_packages(), "R"), names(plan$records))
  repeat {
    allowed <- c(eligible, base)
    batch <- Filter(function(p) all(unlist(requirements[[p]]) %in% allowed), eligible)
    if (identical(batch, eligible)) return(batch)
    eligible <- batch
  }
}

# With `replace`, an exact restore also replaces installed packages that are
# not exact (wrong version or origin, incompatible or unloadable): replacements
# are staged and verified, the old entries backed up, and each publication is
# rolled back if a published package, or a previously usable dependent, is not
# usable afterwards.
# Run the engine. `mode` is "exact" (locked records only), "relaxed" (also
# same-origin alternatives, never replacing existing packages) or "prewarm"
# (disposable libraries; success means verified cache entries). Returns states
# per package: "exact", "different@<v>", "substituted@<v>" (prewarm),
# "dependency-mismatch", "unverified", "unusable" or "missing".
.recovery_run <- function(lock, library = NULL, mode = c("exact", "relaxed", "prewarm"),
                          backend = c("native", "pak"), split_depth = 3L,
                          skip_incompatible = FALSE, skip = character(),
                          project = NULL, report = NULL, replace = FALSE, plan = NULL) {
  mode <- match.arg(mode)
  backend <- match.arg(backend)
  prewarm <- mode == "prewarm"
  relaxed <- mode == "relaxed"
  use_pak <- backend == "pak"
  .recovery_check_args(split_depth, mode, skip_incompatible, replace)
  policy <- plan
  rules <- getOption("renvvv.package.policy")
  repositories <- if (is.null(policy)) .recovery_scope(lock, required = TRUE) else policy$repositories
  if (use_pak && !requireNamespace("pak", quietly = TRUE)) {
    stop("The pak backend requires the pak package.", call. = FALSE)
  }

  records <- lock$Packages[setdiff(names(lock$Packages), "renv")]
  repo_of <- vapply(records, .recovery_record_repository, "", repositories = repositories)
  if (!is.null(policy)) {
    records <- policy$records
    repo_of <- policy$repo_of
    lock$Bioconductor <- lock$Python <- NULL
  }
  requirements <- lapply(records, .deps_from_requirements_pkg)
  sources <- policy$sources
  for (p in names(sources$extra)) requirements[[p]] <- union(requirements[[p]], sources$extra[[p]])
  closure <- function(roots, edges = requirements) .restore_closure(roots, edges)
  # Skipped packages are not requested, but remain available to locked closures.
  packages <- closure(setdiff(names(records), skip))
  base <- .recovery_base_packages()
  empty <- list(states = stats::setNames(character(), character()), rows = list(),
                variants = character(), repositories = repositories)
  if (!length(packages)) return(empty)
  # Use a URL, not a label, so strict native lookup cannot select another repository.
  if (is.null(policy)) records <- lapply(records, function(record) {
    record$Repository <- repo_of[[record$Package]]
    record[grepl("^Remote", names(record))] <- NULL
    record
  })
  lock$Packages <- records
  lock$R$Repositories <- as.list(repositories)

  if (prewarm && !.recovery_cache_enabled(project)) {
    stop("Cache prewarming requires the renv installed-package cache.", call. = FALSE)
  }
  if (!prewarm) {
    if (is.null(library)) stop("Recovery requires a target library.", call. = FALSE)
    dir.create(library, recursive = TRUE, showWarnings = FALSE)
    library <- normalizePath(library, winslash = "/", mustWork = TRUE)
    if (file.access(library, 2L) != 0L) {
      stop("Recovery requires a writable target library: ", library, call. = FALSE)
    }
  }
  guard <- if (prewarm) tempfile("renvvv-prewarm-") else file.path(library, ".renvvv-recovery")
  if (!dir.create(guard, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot lock the target library for recovery: ", guard, call. = FALSE)
  }
  on.exit(.recovery_release(guard), add = TRUE)
  guard <- normalizePath(guard, winslash = "/", mustWork = TRUE)
  probe <- .recovery_probe_script(guard)
  # Installed entries an exact restore may still replace, and those replaced.
  replaceable <- replaced <- character()
  blocked_upgrades <- policy$blocked_upgrades
  if (is.null(blocked_upgrades)) blocked_upgrades <- list()
  if (is.null(project)) {
    project <- file.path(guard, "project")
    dir.create(project)
  }
  # renv snapshots every supplied library: expose the provisioning tools only.
  tools <- c("renv", if (use_pak) "pak")
  bootstrap <- file.path(guard, "tools")
  tool_paths <- vapply(tools, function(p) getNamespaceInfo(asNamespace(p), "path"), "")
  if (!dir.create(bootstrap) || !all(.recovery_link(tool_paths, file.path(bootstrap, tools)))) {
    stop("Cannot isolate the recovery tools.", call. = FALSE)
  }

  # Native builds must see the verified runtime without write access to the pin.
  runtime <- NULL
  if (!is.null(policy$pin)) {
    runtime <- file.path(guard, "runtime")
    if (!dir.create(runtime) || !file.copy(policy$pin, runtime, recursive = TRUE) ||
        (basename(policy$pin) != "renv" &&
         !file.rename(file.path(runtime, basename(policy$pin)), file.path(runtime, "renv")))) {
      stop("Cannot isolate the project renv dependency.", call. = FALSE)
    }
  }

  mirror <- if ("CRAN" %in% names(repositories)) repositories[["CRAN"]] else repositories[[1L]]
  restrict <- !is.null(.repository_override())
  options_old <- options(
    repos = repositories, renv.config.repos.override = repositories,
    renv.config.crandb.enabled = FALSE, renv.config.ppm.enabled = FALSE,
    renv.config.pak.enabled = use_pak, useFancyQuotes = FALSE, renv.cache.linkable = TRUE
  )
  variables <- c("RENV_CONFIG_PAK_ENABLED", "RENV_CONFIG_PPM_ENABLED", "RENV_PPM_ENABLED",
                 "PKG_USE_BIOCONDUCTOR", "PKG_CRAN_MIRROR")
  if (restrict) variables <- c(variables, "RENV_PATHS_SOURCE", "RENV_PATHS_BINARY")
  environment_old <- Sys.getenv(variables, unset = NA)
  restore_context <- function() {
    options(options_old)
    Sys.unsetenv(names(environment_old)[is.na(environment_old)])
    if (any(!is.na(environment_old))) {
      do.call(Sys.setenv, as.list(environment_old[!is.na(environment_old)]))
    }
  }
  on.exit(restore_context(), add = TRUE)
  if (restrict) {
    Sys.setenv(RENV_PATHS_SOURCE = file.path(guard, "source"),
               RENV_PATHS_BINARY = file.path(guard, "binary"))
  }
  Sys.setenv(RENV_CONFIG_PPM_ENABLED = "FALSE", RENV_PPM_ENABLED = "FALSE",
             PKG_USE_BIOCONDUCTOR = "false", PKG_CRAN_MIRROR = mirror)

  copy_cache <- .recovery_copy_cache(library)
  stage_packages <- function(paths, dir) {
    # Disposable prewarm probes need direct links to verify cache targets.
    if (copy_cache && !prewarm) {
      # Only cache entries need private copies. R's bundled packages must
      # still resolve to .Library so the origin check can verify them.
      roots <- caches()
      if (length(roots)) roots <- paste0(roots, "/")
      copy <- vapply(normalizePath(paths, winslash = "/"), function(path) {
        any(startsWith(path, roots))
      }, FALSE)
      if (any(copy)) {
        if (!all(file.copy(paths[copy], dir, recursive = TRUE)) ||
            !.recovery_writable_copies(file.path(dir, basename(paths[copy])))) return(FALSE)
      }
      paths <- paths[!copy]
    }
    if (!length(paths)) TRUE else .recovery_link(paths, file.path(dir, basename(paths)))
  }
  observed <- stats::setNames(rep("missing", length(packages)), packages)
  variants <- character()
  attempted <- list()
  failed_binary <- native_failed <- character()
  reuse_paths <- policy$reuse
  metadata <- function() {
    value <- tryCatch(getExportedValue("pak", "meta_list")(packages), error = function(e) {
      cli::cli_alert_info("No pak metadata hint available; using bounded bisection.")
      NULL
    })
    metadata <<- function() value
    value
  }
  incompatible <- NULL
  caches <- function() {
    caches <- renv::paths$cache()
    normalizePath(caches[dir.exists(caches)], winslash = "/", mustWork = TRUE)
  }
  cache_target <- function(path) {
    target <- .recovery_link_target(path)
    if (!is.null(target) && any(startsWith(target, paste0(caches(), "/")))) target
  }
  same_origin <- function(description, pkg, path) {
    .recovery_same_origin(description, pkg, unname(repo_of[pkg]))
  }
  if (!is.null(policy)) same_origin <- policy$matches
  state <- function(roots, lib = library, expected = records, imports = NULL, label = NULL) {
    start <- proc.time()[["elapsed"]]
    progress <- .strategy_timer()
    checked <- 0L
    values <- vapply(roots, function(pkg) {
      if (!is.null(label)) progress(label, ". Checked ", checked, " of ", length(roots))
      checked <<- checked + 1L
      path <- file.path(lib, pkg, "DESCRIPTION")
      if (!file.exists(path)) {
        return(if (.recovery_absent(dirname(path))) "missing" else "unusable")
      }
      record <- tryCatch(read.dcf(path)[1L, ], error = function(e) NULL)
      if (is.null(record)) return("unusable")
      if (!same_origin(record, pkg, dirname(path)) ||
          !.policy_pin_matches(records[[pkg]], record, dirname(path)) ||
          !.policy_allows(records[[pkg]], unname(record["Version"]), .policy_required(policy$upgrades[[pkg]]))) {
        return("unverified")
      }
      allowed <- c(closure(pkg), if (!is.null(policy$pin)) "renv")
      compatible <- .recovery_deps_ok(pkg, lib, allowed, base, origin = same_origin)
      if (is.na(compatible) || !attr(compatible, "verified")) return("unverified")
      if (!compatible) return("dependency-mismatch")
      capture <- if (pkg == roots[1L]) imports
      if (!.recovery_loadable(pkg, lib, probe, capture)) return("unusable")
      version <- unname(record["Version"])
      if (identical(version, expected[[pkg]]$Version)) "exact" else paste0("different@", version)
    }, "", USE.NAMES = TRUE)
    if (!is.null(label)) progress(label, ". Checked ", checked, " of ", length(roots), force = TRUE)
    if (!is.null(report)) {
      report$verification <- sum(report$verification, proc.time()[["elapsed"]] - start)
    }
    values
  }
  # A missing hard skip cannot be repaired in the staging library. Exclude
  # its clients from both the installer and the relaxed cache fallback.
  unavailable <- policy$blocked
  if (!prewarm && length(rules$skip)) {
    protected <- intersect(packages, rules$skip)
    unavailable <- union(unavailable, protected[.recovery_absent(file.path(library, protected))])
  }
  eligible_roots <- function(roots) {
    if (!length(unavailable)) return(roots)
    Filter(function(pkg) !any(closure(pkg) %in% unavailable), roots)
  }
  attempt <- function(roots, pak, plan = NULL, strategy = "batch") {
    alternative <- !is.null(plan)
    warming <- prewarm || alternative
    retained <- character()
    if (!warming && !pak && length(policy$upgrades)) {
      # Stage selected installed clients with their repairs, even when only
      # the prerequisite is pending. Never publish a link back to the client.
      installed <- names(policy$acquisition)[policy$acquisition == "installed"]
      for (pkg in intersect(closure(roots), names(policy$upgrades))) {
        clients <- names(.upgrade_requests(policy$upgrades[[pkg]]))
        retained <- union(retained, intersect(clients, intersect(installed, packages)))
      }
      roots <- union(roots, retained)
    }
    if (is.null(plan)) {
      # renv resolves dependencies before applying exclude. Keep blocked
      # closures out of both its package requests and the disposable lock.
      roots <- eligible_roots(roots)
      if (!length(roots)) return(NULL)
      roots <- closure(roots)
      plan <- lock
    } else {
      roots <- names(plan$Packages)
    }
    if ("pak" %in% roots) {
      pak <- FALSE
    } else if (pak) {
      # renv otherwise bootstraps its backend from this unrelated project pin.
      plan$Packages$pak <- NULL
    }
    versions <- vapply(plan$Packages[roots], `[[`, "", "Version")
    pins <- sort(paste(roots, versions, sep = "@"))
    cached_pins <- if (alternative) intersect(pins, variants)
    key <- paste(pak, paste(pins, collapse = ","), paste(cached_pins, collapse = ","))
    if (strategy == "deferred_source") key <- paste("late", key)
    if (key %in% names(attempted)) return(attempted[[key]])
    stage <- tempfile("library-", tmpdir = guard)
    if (!dir.create(stage, mode = "0700")) {
      stop("Cannot create a staging library for recovery.", call. = FALSE)
    }
    on.exit(if (!.recovery_is_link(guard)) .recovery_cleanup(stage), add = TRUE)
    native <- !pak && !alternative
    reuse <- if (native) intersect(roots, names(reuse_paths)) else character()
    # Lazy loading stops at the first missing namespace. A late attempt can
    # also see other successful publications from this same policy run.
    # Keep them outside the install plan and the per-package load probes.
    imports <- NULL
    if (strategy == "deferred_source") {
      auxiliary <- setdiff(intersect(sources$published, names(reuse_paths)), roots)
      if (length(auxiliary)) {
        reuse <- c(reuse, auxiliary)
        imports <- tempfile(tmpdir = guard)
        on.exit(unlink(imports), add = TRUE)
      }
    }
    if (length(reuse)) {
      if (!all(stage_packages(unname(reuse_paths[reuse]), stage))) {
        stop("Cannot stage selected packages.", call. = FALSE)
      }
    }
    if (!warming && is.null(policy)) {
      existing <- file.path(library, setdiff(roots, reuse))
      existing <- existing[file.exists(file.path(existing, "DESCRIPTION"))]
      existing <- Filter(function(path) is.null(cache_target(path)), existing)
      if (length(existing) && !all(file.copy(existing, stage, recursive = TRUE))) {
        stop("Cannot copy existing packages into the staging library.", call. = FALSE)
      }
    }
    # Disposable probes verify cache links. Publication follows the target drive.
    old_links <- options(renv.config.cache.symlinks = warming || !copy_cache)
    on.exit(options(old_links), add = TRUE)
    # Strict restore can still add optional DESCRIPTION Remotes outside the plan.
    if (!pak) {
      old_remotes <- options(renv.config.install.remotes = FALSE)
      on.exit(options(old_remotes), add = TRUE)
    }
    options(renv.config.pak.enabled = pak)
    Sys.setenv(RENV_CONFIG_PAK_ENABLED = if (pak) "TRUE" else "FALSE")
    label <- if (pak) "pak" else "native renv"
    if (alternative) {
      cli::cli_alert_info("Relaxed {label}: {.pkg {pins}}; verified cache: {.pkg {cached_pins}}")
    } else {
      cli::cli_alert_info("Recovery {label} ({strategy}): {.pkg {roots}}")
    }
    log <- if (native) tempfile(tmpdir = guard)
    if (!is.null(log)) on.exit(unlink(log), add = TRUE)
    conflicts <- tryCatch({
      needed <- setdiff(roots, c(reuse, policy$blocked))
      if (!is.null(policy)) {
        plan$Packages <- plan$Packages[roots]
        urls <- unique(policy$repo_of[roots])
        filtered <- repositories[repositories %in% urls]
        if (length(filtered)) repositories <- filtered
        plan$R$Repositories <- as.list(repositories)
      }
      # A new attempt supersedes evidence from a previous version or build.
      if (!is.null(report)) report$diagnostics[needed] <- NULL
      if (length(needed)) .strategy("Installing with ", label, ". Batch size ", length(needed), ".")
      if (length(needed)) .recovery_install_log(.provision_attempt(
        report, needed, if (prewarm) stage else library, if (pak) "pak" else "renv",
        "restore", strategy = if (alternative) "relaxed" else strategy,
        renv::restore(project = project, lockfile = plan, repos = repositories,
                      library = c(stage, if (!pak) runtime, if (!"pak" %in% roots) bootstrap),
                      packages = needed, exclude = c(reuse, policy$blocked), strict = TRUE, retry = FALSE,
                      transactional = FALSE, prompt = FALSE)
      ), log)
      # For native recovery NULL means success, character(0) means an
      # interrupted package batch without an identified blocker.
      if (!native) character()
    }, error = function(e) {
      failed_load <- character()
      if (native && !.recovery_fatal(e)) {
        failed_load <- roots[startsWith(conditionMessage(e),
                                       paste0("error testing if '", roots, "' can be loaded"))]
        # Retrying the same archive in every dependent's closure cannot
        # repair its imports. Leave it for the policy's locked-source retry.
        broken <- failed_load[policy$acquisition[failed_load] == "binary"]
        failed_binary <<- union(failed_binary, broken)
      }
      unnamed <- native && identical(conditionMessage(e), "package installation failed")
      if (!unnamed && !length(failed_load) && !.recovery_package_error(e, pak, roots)) stop(e)
      .strategy(if (pak && !is.null(.recovery_solver_report(e)))
        "Dependency conflict in pak. Checking which requests can proceed independently." else
        "Restore attempt failed. Keeping verified packages and checking outstanding requests.")
      if (native) {
        failed <- .recovery_source_errors(e, readLines(log, warn = FALSE), needed, requirements, report)
        if (!is.null(sources)) for (p in names(failed)) {
          if (policy$acquisition[[p]] != "source") next
          sources$failed[[p]] <- setdiff(failed[[p]], closure(p))
        }
        blockers <- as.character(names(failed))
        if (split_depth > 0L) {
          # Source retries own their blockers until a verified late publication.
          native_failed <<- union(native_failed, setdiff(blockers, names(sources$failed)))
        }
        return(blockers)
      }
      if (!pak || !split_depth || is.null(.recovery_solver_report(e))) return(character())
      if (is.null(incompatible)) {
        incompatible <<- .recovery_pak_conflicts(records, requirements, repo_of, metadata())
      }
      intersect(roots, incompatible)
    })
    # Expose the verified project dependency only after the installer exits.
    .recovery_stage_renv(stage, policy$pin)
    # Native renv can copy cache hits directly, bypassing stage_packages().
    if (copy_cache && !warming && .Platform$OS.type == "unix") {
      copies <- file.path(stage, needed)
      copies <- Filter(Negate(.recovery_is_link), copies[dir.exists(copies)])
      if (!.recovery_writable_copies(copies)) stop("Cannot prepare staged package copies.")
    }
    attempted[key] <<- list(conflicts)
    staged <- state(roots, stage, plan$Packages, imports, "Verifying staged packages and dependencies")
    if (!is.null(imports) && staged[1L] == "exact") {
      # Carry only namespaces loaded by the isolated probe into later
      # dependent stages. The probe cannot introduce a new lockfile record.
      pkg <- roots[1L]
      used <- intersect(auxiliary, readLines(imports, warn = FALSE))
      sources$extra[[pkg]] <- union(sources$extra[[pkg]], used)
    }
    if (warming) {
      exact <- names(staged)[staged == "exact"]
      cached <- Filter(function(pkg) !is.null(cache_target(file.path(stage, pkg))), exact)
      if (length(setdiff(exact, cached))) {
        stop("Prewarming did not link verified packages to the configured cache: ",
             paste(setdiff(exact, cached), collapse = ", "), call. = FALSE)
      }
      edges <- lapply(plan$Packages, `[[`, "Requirements")
      verified <- Filter(function(pkg) all(closure(pkg, edges) %in% cached), cached)
      if (!alternative && length(verified)) {
        reuse_paths[verified] <<- vapply(file.path(stage, verified), cache_target, "")
      }
      new <- verified[observed[verified] != "exact"]
      if (length(new)) cli::cli_alert_success("Verified in cache after {label}: {.pkg {new}}")
      for (pkg in verified) {
        variants <<- union(variants, paste0(pkg, "@", versions[[pkg]]))
        if (versions[[pkg]] == records[[pkg]]$Version) {
          observed[[pkg]] <<- "exact"
        } else {
          cli::cli_alert_info(
            "Cached alternative {pkg}@{versions[[pkg]]} (locked {records[[pkg]]$Version})."
          )
          if (observed[[pkg]] != "exact") observed[[pkg]] <<- paste0("substituted@", versions[[pkg]])
        }
      }
      return(conflicts)
    }
    live <- state(roots)
    open <- stats::setNames(live == "missing" | names(live) %in% replaceable, names(live))
    open[intersect(names(open), rules$skip)] <- FALSE
    candidates <- Filter(function(pkg) {
      deps <- closure(pkg)
      all(staged[deps] == "exact") && all(live[deps] == "exact" | open[deps] | deps %in% retained)
    }, names(staged)[staged == "exact" & (open | names(staged) %in% retained)])
    # Never publish a prerequisite alone after its client failed or was
    # split into a separate batch. Independent successes can still commit.
    repeat {
      withheld <- Filter(function(pkg) {
        !any(vapply(.upgrade_requests(policy$upgrades[[pkg]]), function(request) {
          identical(request$client, "DESCRIPTION") ||
            (request$client %in% candidates &&
             identical(records[[request$client]]$Version, request$candidate))
        }, FALSE))
      }, intersect(candidates, names(policy$upgrades)))
      if (!length(withheld)) break
      candidates <- Filter(function(pkg) !any(closure(pkg) %in% withheld), candidates)
    }
    ordered <- character()
    ready <- names(live)[live == "exact"]
    while (length(candidates)) {
      next_packages <- Filter(function(pkg) {
        all(intersect(requirements[[pkg]], packages) %in% ready)
      }, candidates)
      if (!length(next_packages)) {
        stop("Cannot order staged package dependencies for publication.", call. = FALSE)
      }
      ordered <- c(ordered, next_packages)
      ready <- union(ready, next_packages)
      candidates <- setdiff(candidates, next_packages)
    }
    # Rollback removes moved stage entries. Isolate independent upgrades
    # before moving them, keeping shared prerequisites with all their clients.
    groups <- list(ordered)
    if (any(ordered %in% intersect(replaceable, names(policy$upgrades)))) {
      edges <- requirements[ordered]
      for (pkg in ordered) {
        for (dep in intersect(requirements[[pkg]], ordered)) {
          edges[[dep]] <- union(edges[[dep]], pkg)
        }
      }
      groups <- list()
      remaining <- ordered
      while (length(remaining)) {
        group <- intersect(remaining, closure(remaining[1L], edges))
        groups[[length(groups) + 1L]] <- group
        remaining <- setdiff(remaining, group)
      }
    }
    for (group in groups) {
      ordered <- setdiff(group, retained)
      if (!length(ordered)) next
      replacing <- intersect(ordered, replaceable)
      backup <- verify <- NULL
      if (length(replacing) || any(group %in% retained)) {
        backup <- tempfile("backup-", tmpdir = guard)
        stopifnot(dir.create(backup))
        dependents <- setdiff(.recovery_dependents(library, replacing), ordered)
        usable <- Filter(function(p) .recovery_usable(p, library, character(), probe), dependents)
        verify <- function() {
          broken <- Filter(function(p) !.recovery_usable(p, library, character(), probe), usable)
          if (all(state(group) == "exact") && !length(broken)) return(TRUE)
          why <- if (length(broken)) paste("would break", paste(broken, collapse = ", ")) else
            "not verified in the target library"
          for (pkg in intersect(replacing, names(policy$upgrades))) {
            for (client in names(.upgrade_requests(policy$upgrades[[pkg]]))) {
              blocked_upgrades[[client]] <<- list(package = pkg, reason = why)
            }
          }
          cli::cli_alert_warning("Rolled back replacement of {.pkg {replacing}}: {why}")
          FALSE
        }
      }
      published <- .recovery_publish(
        file.path(stage, ordered), file.path(library, ordered), function(from, to) {
          if (!.recovery_absent(to)) return(FALSE)
          if (is.null(.recovery_link_target(from))) return(file.rename(from, to))
          target <- cache_target(from)
          # Only publish a non-cache link when planning selected this exact
          # R installation and the verified staged link still points there.
          bundled <- file.path(.Library, basename(from))
          if (is.null(target) && identical(unname(policy$reuse[basename(from)]), bundled) &&
              identical(.recovery_link_target(from), normalizePath(bundled, winslash = "/"))) {
            target <- bundled
          }
          !is.null(target) && .recovery_link(target, to)
        }, backup = backup, verify = verify
      )
      # A rolled-back replacement is not retried; the installed entry stays.
      replaceable <<- setdiff(replaceable, ordered)
      if (published) {
        replaced <<- union(replaced, replacing)
        # Later native attempts, including fallback after pak, can link
        # these verified dependencies and check them again in their stage.
        reuse_paths[ordered] <<- file.path(library, ordered)
        if (!is.null(sources)) sources$published <- union(sources$published, ordered)
        cli::cli_alert_success("Published after {label}: {.pkg {ordered}}")
        if (!is.null(policy)) {
          substituted <- ordered[vapply(ordered, function(pkg) {
            !identical(records[[pkg]]$Version, policy$requested[[pkg]]$Version)
          }, FALSE)]
          .strategy("Published ", length(ordered), " verified ",
                    if (length(ordered) == 1L) "package" else "packages",
                    if (length(substituted)) paste0(" including ", length(substituted), " substitutions"), ".")
        }
      }
    }
    conflicts
  }
  missing <- function(roots) {
    if (!length(roots)) return(character())
    if (prewarm) return(roots[observed[roots] != "exact"])
    roots[.recovery_absent(file.path(library, roots)) | roots %in% replaceable]
  }
  blocked <- function(pkg) {
    any(closure(pkg) %in% c(failed_binary, native_failed, names(sources$failed)))
  }
  unfinished <- function(roots) {
    pending <- missing(roots)
    if (use_pak) pending else Filter(Negate(blocked), pending)
  }
  # Each failure produces at most two smaller batches. With depth <= 3
  # this bounds the split phase at 14 calls after the initial bulk attempt.
  split_batch <- function(roots, remaining, conflicts) {
    if (remaining == 0L || is.null(conflicts)) return(invisible())
    roots <- unfinished(roots)
    if (length(roots) < 2L) return(invisible())
    excluded <- if (use_pak && length(conflicts)) {
      Filter(function(pkg) any(closure(pkg) %in% conflicts), roots)
    } else character()
    if (length(excluded) || (!use_pak && length(conflicts))) {
      .strategy("Separating blocked requests from the remaining batch.")
      batches <- list(setdiff(roots, excluded))
      strategy <- "partition"
    } else {
      .strategy("Splitting ", length(roots), " unresolved requests into smaller batches.")
      half <- seq_len(length(roots) %/% 2L)
      batches <- list(roots[half], roots[-half])
      strategy <- "bisection"
    }
    for (batch in batches) {
      pending <- unfinished(batch)
      if (length(pending)) {
        hints <- attempt(pending, use_pak, strategy = strategy)
        split_batch(pending, remaining - 1L, hints)
      }
    }
  }
  # Publish absent packages from same-origin cache entries; never replace an
  # existing entry. Returns the cached candidates it rejected.
  publish_cached <- function(include_incompatible) {
    absent <- missing(packages)
    pending <- eligible_roots(setdiff(absent, rules$skip))
    if (!length(pending)) return(character())
    preview <- tempfile("preview-", tmpdir = guard)
    stopifnot(dir.create(preview))
    on.exit(unlink(preview, recursive = TRUE))
    present <- setdiff(packages, absent)
    if (length(present)) {
      stopifnot(all(.recovery_link(file.path(library, present), file.path(preview, present))))
    }
    candidates <- lapply(records[pending], function(record) {
      .recovery_cache_entries(record, repo_of[[record$Package]])
    })
    chosen <- rejected <- character()
    for (pass in c("exact", "usable", if (include_incompatible) "incompatible")) repeat {
      count <- length(chosen)
      for (pkg in setdiff(pending, names(chosen))) for (path in candidates[[pkg]]) {
        dest <- file.path(preview, pkg)
        stopifnot(stage_packages(path, preview))
        outcome <- state(pkg, preview)[[1L]]
        if (outcome == "exact" || (pass != "exact" && startsWith(outcome, "different@")) ||
            (pass == "incompatible" && outcome == "dependency-mismatch")) {
          chosen[pkg] <- path
          break
        }
        if (is.na(rejected[pkg])) rejected[pkg] <- path
        stopifnot(.recovery_remove(dest))
      }
      if (length(chosen) == count) break
    }
    if (length(chosen)) {
      .recovery_publish(file.path(preview, names(chosen)), file.path(library, names(chosen)),
                        file.rename)
      cli::cli_alert_success("Published from verified repository cache entries: {.pkg {names(chosen)}}")
    }
    rejected[setdiff(names(rejected), names(chosen))]
  }

  preexisting <- if (!prewarm) packages[!.recovery_absent(file.path(library, packages))]
  eligible <- if (replace) preexisting else {
    requested <- union(names(attr(lock, "renvvv.upgrades", exact = TRUE)),
                       attr(lock, "renvvv.discovery", exact = TRUE)$roots)
    intersect(preexisting, intersect(names(policy$upgrades), closure(requested)))
  }
  # Never replace an installed entry with its own temporary link. Verify
  # these packages once in the final library, after dependency repairs.
  if (!is.null(policy)) {
    eligible <- setdiff(eligible, names(policy$acquisition)[policy$acquisition == "installed"])
  }
  if (length(eligible)) {
    current <- state(eligible)
    replaceable <- names(current)[current != "exact"]
    if (!is.null(policy)) {
      for (pkg in replaceable) {
        before <- .pkg_installed_version(pkg, library)
        after <- records[[pkg]]$Version
        if (!is.na(before) && utils::compareVersion(before, after) > 0L) {
          if (policy$policy == "exact_or_newer") {
            replaceable <- setdiff(replaceable, pkg)
            cli::cli_alert_warning("Keeping {pkg} {before}: refusing to downgrade to {after}.")
          } else {
            cli::cli_alert_info("Exact policy requests a downgrade of {pkg} from {before} to {after}.")
          }
        }
      }
    }
    for (pkg in replaceable) {
      path <- file.path(library, pkg)
      if (!file.exists(path) && .recovery_is_link(path)) next
      if (!.recovery_package_destination(path, pkg, repair = TRUE)) {
        stop("Refusing to replace an unrecognized library entry: ", path, call. = FALSE)
      }
    }
    if (length(replaceable)) {
      cli::cli_alert_info("Installed but not exact; staging replacements: {.pkg {replaceable}}")
    }
  }
  if (relaxed) publish_cached(FALSE)
  pending <- missing(packages)
  if (length(sources$failed)) pending <- Filter(Negate(blocked), pending)
  if (use_pak && !is.null(policy)) {
    batch <- intersect(pending, .recovery_pak_sources(policy, requirements))
    if (length(batch)) {
      .strategy("Trying ", length(batch), " eligible repository ",
                if (length(batch) == 1L) "package" else "packages", " with pak.")
      hints <- attempt(batch, TRUE)
      split_batch(batch, split_depth, hints)
      pending <- missing(packages)
    }
    if (length(pending)) {
      .strategy("Using native renv for remaining pins, selected archives and recovery.")
    }
    if (isTRUE(policy$pak_only)) {
      return(list(published = sources$published, replaced = replaced))
    }
    use_pak <- FALSE
  }
  if (use_pak && "pak" %in% packages) {
    # The upstream pak backend ignores pak itself: keep these closures native,
    # where the provisioning pak cannot satisfy the project's pin.
    project_pak <- Filter(function(p) "pak" %in% closure(p), pending)
    if (length(project_pak)) attempt(project_pak, FALSE, strategy = "project_pak")
    pending <- setdiff(missing(packages), project_pak)
  }
  if (length(pending)) {
    conflicts <- attempt(pending, use_pak)
    split_batch(pending, split_depth, conflicts)
  }
  fallback <- function() {
    for (pkg in missing(packages)) {
      if (!blocked(pkg) && length(missing(pkg))) attempt(pkg, FALSE, strategy = "native_fallback")
    }
  }
  fallback()
  # A missing namespace can be a separately locked package whose publication
  # followed the failed build. Require its verified closure before retrying.
  # The session is shared with the policy's binary-to-source fallback pass.
  repeat {
    ready <- Filter(function(p) {
      needed <- sources$failed[[p]]
      inputs <- closure(needed)
      length(needed) && all(needed %in% sources$published) &&
        all(inputs %in% names(reuse_paths)) && all(state(inputs) == "exact")
    }, setdiff(names(sources$failed), sources$tried))
    if (!length(ready)) break
    for (p in ready) {
      sources$tried <- c(sources$tried, p)
      sources$extra[[p]] <- sources$failed[[p]]
      requirements[[p]] <- union(requirements[[p]], sources$extra[[p]])
      attempt(p, FALSE, strategy = "deferred_source")
      # A rollback also leaves a package at this path. Only a verified
      # publication releases dependents.
      if (p %in% sources$published) {
        requirements[[p]] <- union(requirements[[p]], sources$extra[[p]])
        sources$failed[[p]] <- NULL
      }
    }
    fallback()
  }
  if (is.null(policy) && relaxed) {
    index <- NULL
    if (!use_pak && length(missing(packages))) {
      index <- tryCatch(
        utils::available.packages(repos = repositories, type = "source",
                                  fields = c("Remotes", "Additional_repositories")),
        error = function(e) {
          cli::cli_alert_info("No repository index available; no relaxed native alternatives.")
          NULL
        }
      )
    }
    for (pkg in missing(packages)) {
      if (observed[[pkg]] == "exact") next
      indexed <- if (use_pak) metadata() else index
      if (is.null(indexed)) next
      current <- if (use_pak) {
        unique(indexed$version[indexed$package == pkg])
      } else {
        indexed[rownames(indexed) %in% pkg, "Version"]
      }
      substitutes <- c(FALSE, if (length(current) == 1L && current != records[[pkg]]$Version) TRUE)
      for (substitute in substitutes) {
        plan <- if (use_pak) {
          .recovery_relaxed_plan(pkg, closure(pkg), lock, indexed, repo_of, base, substitute)
        } else {
          .recovery_native_plan(pkg, closure(pkg), lock, index, base, substitute, repo_of)
        }
        if (is.null(plan)) next
        changed <- Filter(function(p) plan$Packages[[p]]$Version != records[[p]]$Version,
                          names(plan$Packages))
        if (!length(changed)) next
        changes <- vapply(changed, function(p) {
          paste0(p, "@", records[[p]]$Version, " -> ", plan$Packages[[p]]$Version)
        }, "")
        cli::cli_alert_info("Relaxing for {.pkg {pkg}} in a disposable library: {changes}")
        attempt(pkg, use_pak, plan)
        if (use_pak && observed[[pkg]] == "missing") {
          before <- variants
          attempt(pkg, FALSE, plan)
          pins <- paste(names(plan$Packages), vapply(plan$Packages, `[[`, "", "Version"), sep = "@")
          if (observed[[pkg]] == "missing" && length(intersect(pins, setdiff(variants, before)))) {
            attempt(pkg, TRUE, plan)
          }
        }
        if (observed[[pkg]] != "missing") break
      }
    }
  }
  skipped <- if (relaxed) publish_cached(!skip_incompatible) else character()
  if (length(skipped)) {
    cli::cli_alert_info(paste0(
      "Not linked (cached candidates failed verification",
      if (skip_incompatible) "; skip_incompatible", "): {.pkg {names(skipped)}}"
    ))
  }
  # Verify in the caller's environment. Installation-only variables can
  # mask errors in .onLoad(). An isolated worker never shares this guard.
  same_context <- getOption("renvvv.setup.verify")
  identity <- if (!prewarm && is.function(same_context)) {
    restore_context()
    if (same_context(restore_backend = TRUE)) .setup_identity(library, base)
  }
  states <- if (prewarm) observed else state(packages, label = "Verifying published target packages")
  checks <- if (!is.null(identity)) {
    list(identity = identity, packages = names(states)[grepl("^(exact|different@)", states)])
  }
  if (!is.null(policy)) {
    for (pkg in packages) {
      actual <- records[[pkg]]$Version
      if (identical(states[[pkg]], paste0("different@", policy$requested[[pkg]]$Version))) {
        states[[pkg]] <- "exact"
      } else if (states[[pkg]] == "exact" && actual != policy$requested[[pkg]]$Version) {
        states[[pkg]] <- paste0(if (prewarm) "substituted@" else "different@", actual)
      }
    }
    records <- policy$requested
  }
  rows <- if (!prewarm) {
    .recovery_target_report(records, library, repo_of, preexisting, skipped, states, probe,
                            replaced, matches = policy$matches)
  }
  if (prewarm) {
    locked <- paste(packages, vapply(records[packages], `[[`, "", "Version"), sep = "@")
    extra <- setdiff(variants, locked)
    cli::cli_alert_info(paste0(
      "Cache coverage: {sum(states != 'missing')}/{length(states)} identities; ",
      "{sum(states == 'exact')} at locked versions. Additional records: {.pkg {extra}}"
    ))
  }
  list(states = states, rows = rows, variants = variants, repositories = repositories, checks = checks,
       blocked_upgrades = blocked_upgrades,
       diagnostics = report$diagnostics,
       source_failures = union(names(sources$failed), intersect(native_failed, names(states)[states == "missing"])),
       closures = lapply(stats::setNames(packages, packages), closure))
}

# Final-target evidence: inspect the real library, never a stage. Cache entries,
# dependency compatibility, dependency provenance and namespace loadability are
# measured separately. `known` reuses load probes already run by the engine.
.recovery_target_report <- function(records, lib, repo_of, preexisting, skipped,
                                    known = character(), probe, replaced = character(), matches = NULL) {
  base <- .recovery_base_packages()
  origin <- function(desc, pkg, path) .recovery_same_origin(desc, pkg, unname(repo_of[pkg]))
  if (!is.null(matches)) origin <- matches
  packages <- names(known)
  entries <- lapply(records, function(record) {
    .recovery_cache_entries(record, repo_of[[record$Package]], matches)
  })
  rows <- lapply(packages, function(pkg) {
    present <- file.exists(file.path(lib, pkg, "DESCRIPTION"))
    path <- if (present) file.path(lib, pkg) else unname(skipped[pkg])
    assessed <- !is.na(path)
    issues <- list()
    problem <- function(owner, owner_version, dep, op, need, actual, reason) {
      matches <- names(entries[[dep]])
      if (nzchar(op)) matches <- Filter(function(v) .recovery_version_ok(v, op, need), matches)
      issues[[length(issues) + 1L]] <<- list(
        package = owner, version = owner_version, dependency = dep, operator = op,
        required_version = need, actual_version = actual, reason = reason,
        matching_cached_versions = I(unique(as.character(matches)))
      )
    }
    desc <- if (assessed) read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
    verified <- assessed && origin(desc, pkg, path)
    ok <- if (assessed) {
      .recovery_deps_ok(pkg, lib, NULL, base, problem = problem, path = path, origin = origin)
    }
    dependencies <- if (!assessed) "missing" else if (is.na(ok)) "unverified" else
      if (ok) "compatible" else "incompatible"
    dependency_origins <- if (!assessed) "n/a" else if (attr(ok, "verified")) "verified" else "unverified"
    # A load probe executes the closure: only when the root and every resolved
    # dependency are same-origin.
    prior <- if (pkg %in% names(known)) known[[pkg]] else ""
    loadability <- if (!present) {
      "not-installed"
    } else if (!verified || dependency_origins != "verified") {
      "unverified"
    } else if (grepl("^(exact|different@)", prior)) {
      "loadable"
    } else if (prior == "unusable" && isTRUE(ok)) {
      "unloadable"
    } else if (.recovery_loadable(pkg, lib, probe)) {
      "loadable"
    } else {
      "unloadable"
    }
    publication <- if (present) {
      if (pkg %in% replaced) "replaced" else if (pkg %in% preexisting) "retained" else "installed"
    } else if (assessed) "skipped" else "missing"
    row <- list(
      package = pkg, requested = records[[pkg]]$Version, state = known[[pkg]],
      cached_versions = I(unique(names(entries[[pkg]]))),
      version = if (present || assessed) unname(desc["Version"]) else NA_character_,
      candidate = if (!present && assessed) unname(path),
      publication = publication,
      origin = if (assessed) { if (verified) "verified" else "unverified" } else "n/a",
      dependency_origins = dependency_origins, dependencies = dependencies,
      loadability = loadability, issues = issues
    )
    if (assessed && (dependencies != "compatible" || loadability != "loadable")) {
      cli::cli_alert_info(paste0(
        "Target {pkg}: publication={publication}; version={row$version} ",
        "(locked {row$requested}); origin={row$origin}; dependency-origins={dependency_origins}; ",
        "dependencies={dependencies}; loadability={loadability}; cached={.val {row$cached_versions}}"
      ))
      for (issue in issues) {
        need <- if (nzchar(issue$operator)) paste0(" ", issue$operator, " ", issue$required_version) else ""
        what <- switch(issue$reason, missing = "absent from the target",
                       origin = paste0("target ", issue$actual_version, " has an unverified origin"),
                       paste0("target has ", issue$actual_version))
        cli::cli_alert_warning(paste0(
          "{issue$package}@{issue$version} requires {issue$dependency}{need}: {what}; ",
          "same-origin cached versions satisfying it: {.val {issue$matching_cached_versions}}"
        ))
      }
    }
    row
  })
  stats::setNames(rows, packages)
}

# A usable substitution is not a blocker. Classify only after all retries
# have completed, including the optional newer-version pass.
.recovery_outcomes <- function(run, mode) {
  states <- run$states
  outcomes <- stats::setNames(rep("failed", length(states)), names(states))
  outcomes[states == "exact"] <- "exact"
  for (pkg in names(states)[startsWith(states, "different@")]) {
    ev <- run$rows[[pkg]]
    if ((mode == "relaxed" && ev$publication == "installed") ||
        (mode == "exact_or_newer" && utils::compareVersion(ev$version, ev$requested) > 0L)) {
      outcomes[pkg] <- "substituted"
    }
  }
  missing <- names(states)[states == "missing"]
  for (pkg in missing) {
    if (length(intersect(setdiff(run$closures[[pkg]], pkg), missing))) outcomes[pkg] <- "blocked"
  }
  outcomes[intersect(missing, names(run$blocked_upgrades))] <- "blocked"
  outcomes[states == "dependency-mismatch"] <- "blocked"
  outcomes
}

# Fold engine evidence into a structured provisioning result.
.recovery_result <- function(result, run, mode) {
  evidence <- run$rows
  result$packages <- lapply(result$packages, function(row) {
    ev <- evidence[[row$package]]
    if (is.null(ev)) return(row)
    row$usability <- list(dependencies = ev$dependencies, loadability = ev$loadability,
                          dependency_origins = ev$dependency_origins, issues = ev$issues,
                          reason = row$usability$reason)
    row$recovery <- list(state = ev$state, publication = ev$publication, origin = ev$origin,
                         cached_versions = ev$cached_versions, candidate = ev$candidate)
    if (row$outcome == "skipped") return(row)
    if (row$package %in% names(run$acquisition)) row$recovery$planned_source <- run$acquisition[[row$package]]
    state <- ev$state
    deps <- setdiff(run$closures[[row$package]], row$package)
    row$recovery$blocked_by <- intersect(deps, run$source_failures)
    if (identical(state, "exact")) {
      # Version and the record's repository URL were verified on the installed
      # package; the label comparison cannot resolve repository aliases.
      row$lockfile_match <- row$request_match <- "match"
      if (!row$outcome %in% c("installed", "already_satisfied", "updated")) {
        row$outcome <- if (identical(ev$publication, "retained")) "already_satisfied" else "installed"
      }
      row$reason <- NULL
    } else if (startsWith(state, "different@")) {
      row$outcome <- if (run$outcomes[[row$package]] == "substituted") "substituted" else "failed_retained"
      row$reason <- "Usable, but not at the locked version."
    } else if (state == "dependency-mismatch") {
      row$outcome <- "dependency_blocked"
      row$reason <- "Installed, but its hard dependencies are incompatible in the target library."
    } else if (state == "unverified") {
      row$outcome <- "unverified"
      row$reason <- "The package or a resolved dependency is not from its locked repository."
    } else if (state == "unusable") {
      row$outcome <- "failed"
      row$reason <- "The namespace could not be loaded from the target library."
    } else {
      row$outcome <- if (ev$publication == "skipped") "skipped_incompatible" else "missing"
      row$reason <- if (ev$publication == "skipped") {
        "A cached candidate failed verification and was not linked."
      } else {
        "No verified candidate could be installed."
      }
    }
    conflict <- run$blocked_upgrades[[row$package]]
    if (!is.null(conflict) && state == "missing") {
      row$outcome <- "dependency_blocked"
      row$recovery$blocked_by <- conflict$package
      row$reason <- paste("Blocked because upgrading", conflict$package, conflict$reason)
    } else if (length(row$recovery$blocked_by)) {
      row$reason <- paste("Blocked by failed source:", paste(row$recovery$blocked_by, collapse = ", "))
    } else if (state == "missing" && run$outcomes[[row$package]] == "blocked") {
      row$recovery$blocked_by <- intersect(deps, names(run$states)[run$states == "missing"])
      row$reason <- paste("Blocked by missing dependencies:", paste(row$recovery$blocked_by, collapse = ", "))
    } else if (row$package %in% run$source_failures) {
      row$reason <- "Source installation failed."
    }
    if (identical(run$outcomes[[row$package]], "failed") && !length(row$recovery$blocked_by)) {
      row$recovery$error <- run$diagnostics[[row$package]]
    }
    if (identical(run$pin$action, "blocked") && row$package %in% run$pin$dependents &&
        identical(run$outcomes[[row$package]], "blocked")) {
      row$recovery$blocked_by <- union(row$recovery$blocked_by, "renv")
      row$reason <- run$pin$reason
    }
    original <- run$original[[row$package]]
    if (!is.null(original)) {
      row$lockfile <- .provision_identity(original)
      row$lockfile_match <- if (is.null(row$after)) "missing" else "different"
      if (!is.null(run$unavailable[[row$package]])) {
        row$reason <- run$unavailable[[row$package]]
        row$request_match <- "unverified"
      } else if (identical(run$outcomes[[row$package]], "substituted")) {
        row$outcome <- "substituted"
        row$reason <- if (row$package %in% run$replacements) {
          "Verified against the replacement requested by package policy."
        } else "Verified against the requested Bioconductor release."
      }
    }
    row
  })
  outcomes <- vapply(result$packages, `[[`, "", "outcome")
  exact <- outcomes != "substituted" &
    vapply(result$packages, function(row) identical(row$recovery$state, "exact"), FALSE)
  counted <- outcomes != "skipped"
  usable <- exact | outcomes == "substituted"
  result$status <- if (all(usable[counted])) "complete" else if (any(usable[counted])) "partial" else "failed"
  result$recovery <- list(
    mode = mode,
    cache = list(
      identities = sum(vapply(evidence, function(e) length(e$cached_versions) > 0L, FALSE)),
      locked = sum(vapply(evidence, function(e) e$requested %in% e$cached_versions, FALSE)),
      total = length(evidence)
    ),
    publication = as.list(table(factor(vapply(evidence, `[[`, "", "publication"),
                                       c("installed", "replaced", "retained", "skipped",
                                         "missing")))),
    loadability = as.list(table(factor(vapply(evidence, `[[`, "", "loadability"),
                                       c("loadable", "unloadable", "unverified", "not-installed"))))
  )
  result
}

.recovery_lock <- function(args) {
  lockfile <- args$lockfile
  if (is.null(lockfile)) lockfile <- renv::paths$lockfile(project = args$project)
  if (is.list(lockfile)) return(lockfile)
  if (!is.character(lockfile) || length(lockfile) != 1L || !file.exists(lockfile)) {
    stop("Cannot read the requested renv lockfile: ", lockfile, call. = FALSE)
  }
  renv::lockfile_read(lockfile)
}

# Why a lockfile cannot use the staged engine in this session, or NULL.
.recovery_blocker <- function(lock, binary_policy = NULL) {
  if (!all(c("strict", "retry") %in% names(formals(renv::restore)))) {
    return(paste0("renv ", utils::packageVersion("renv"),
                  " lacks restore(strict, retry), which the staged engine needs"))
  }
  if (!is.null(binary_policy)) return(NULL)
  tryCatch({
    .recovery_scope(lock, required = TRUE)
    NULL
  }, error = function(e) conditionMessage(e))
}

# The engine route for renvvv_restore(). NULL means "use the standard restore".
.recovery_restore <- function(selection, relaxed, skip_incompatible, split_depth, skip,
                              non_github, prefer_cache, transactional, args_restore,
                              ncpus, details, retain_installed = FALSE,
                              binary_policy = NULL, prefer_binaries = TRUE,
                              lock = .recovery_lock(args_restore), input = lock) {
  mode <- if (isTRUE(relaxed)) "relaxed" else "exact"
  if (!is.logical(retain_installed) || length(retain_installed) != 1L || is.na(retain_installed)) {
    stop("retain_installed must be TRUE or FALSE.", call. = FALSE)
  }
  replace <- mode == "exact" && !retain_installed
  .recovery_check_args(split_depth, mode, skip_incompatible, replace)
  population <- attr(lock, "renvvv.population", exact = TRUE)
  attr(lock, "renvvv.population") <- NULL
  first <- identical(binary_policy, "exact_then_newer")
  blocker <- if (isTRUE(prefer_cache)) {
    "prefer_cache uses its own cache installer"
  } else if (isTRUE(transactional)) {
    "transactional restores are delegated to renv"
  } else if (!isTRUE(non_github)) {
    "non_github = FALSE"
  } else if (length(setdiff(names(args_restore), c("library", "project", "lockfile", "repos")))) {
    "args_restore has entries other than library, project, lockfile or repos"
  } else {
    .recovery_blocker(lock, binary_policy)
  }
  if (!is.null(blocker)) {
    if (length(attr(lock, "renvvv.local", exact = TRUE))) {
      stop("Local sources require staged recovery: ", blocker, call. = FALSE)
    }
    if (.policy_restricted(retained = if (isTRUE(prefer_cache)) "renv") ||
        (!first && !is.null(binary_policy)) || identical(getOption("renvvv.provider.type"), "binary")) {
      stop("Cannot apply binary_policy: ", blocker, call. = FALSE)
    }
    if (mode == "relaxed") stop("A relaxed restore is unavailable: ", blocker, call. = FALSE)
    .strategy("Using standard restore because staged recovery is unavailable.")
    return(NULL)
  }
  library <- .provision_library(args_restore$library)
  project <- args_restore$project
  if (is.null(project)) project <- renv::project()
  # Planning and diagnostics inspect the cache outside renv's project context.
  if (!.recovery_cache_enabled(project)) {
    old <- options(renv.config.cache.enabled = FALSE)
    on.exit(options(old), add = TRUE)
  }
  references <- setdiff(names(lock$Packages), "renv")
  pin <- population$pin
  if (isTRUE(attr(lock, "renvvv.lockless", exact = TRUE)) && !is.null(pin$installed)) {
    # The worker replaces a cache link with a private copy before recovery.
    if (!identical(pin$path, normalizePath(file.path(library, "renv"), winslash = "/"))) {
      pin <- .populate_renv(lock, library, project, skip = skip)
    }
    attr(lock, "renvvv.bootstrap") <- pin
  }
  if (is.null(population) && !is.null(binary_policy)) {
    pin <- .populate_renv(lock, library, project, recover = FALSE, skip = skip)
  }
  if (is.null(pin) && !is.null(lock$Packages[["renv"]])) {
    .strategy("Skipping the project renv pin. Check it separately in an isolated target library.")
  }
  # Without details track backend calls only, with no extra library inspection.
  if (!is.null(population$input)) input <- population$input
  report <- .provision_begin("restore", if (isTRUE(details)) references else character(), input = input,
                             lock$Packages, library = library, use_pak = selection$selected == "pak")
  if (length(population$attempts)) report$events <- population$attempts
  # Full lockfiles can carry DESCRIPTION fields instead of Requirements.
  # Include these edges when choosing and verifying a pak batch.
  if (first && selection$selected == "pak") {
    lock$Packages <- lapply(lock$Packages, function(rec) {
      deps <- .policy_deps(rec)$package
      if (length(deps)) rec$Requirements <- union(.deps_from_requirements_pkg(rec), deps)
      rec
    })
  }
  # Plan the project's exact pass even for a plain repository lock to preserve
  # installed, cached and bundled packages and enforce allowed origins.
  policy <- !is.null(binary_policy) &&
    (!first || length(getOption("renvvv.package.policy")$pins) ||
       length(getOption("renvvv.package.policy")$skip) || is.null(args_restore$lockfile) ||
       selection$selected == "native" ||
       !is.null(getOption("renvvv.provision.allowed_repos")) ||
       !is.null(.recovery_blocker(lock)))
  run <- .with_fast_options(prefer_binaries = FALSE, ncpus = ncpus, code = {
    if (policy) {
      .with_backend("native", .policy_run(lock, library, project,
        if (first) "exact" else binary_policy, prefer_binaries, report, skip, replace, split_depth,
        backend = selection$selected))
    } else {
      .with_backend(selection$selected, .recovery_run(
        lock, library, mode, selection$selected, split_depth = split_depth,
        skip_incompatible = skip_incompatible, skip = skip, project = project, report = report,
        replace = replace
      ))
    }
  })
  if (first && any(run$states != "exact")) {
    initial <- run
    .strategy("Checking compatible newer versions and required prerequisites for ",
              sum(run$states != "exact"), " unresolved requests with native renv.")
    run <- .with_fast_options(prefer_binaries = FALSE, ncpus = ncpus,
      code = .with_backend("native", .policy_run(lock, library, project, "exact_or_newer",
        prefer_binaries, report, skip, replace, split_depth, previous = initial)))
    run <- .restore_keep_exact(run, initial)
  }
  if (!is.null(binary_policy)) mode <- if (first) "exact_or_newer" else binary_policy
  run$outcomes <- .recovery_outcomes(run, mode)
  run$pin <- pin
  if (identical(pin$action, "blocked")) {
    blocked <- intersect(pin$dependents, names(run$outcomes)[run$outcomes == "failed"])
    run$outcomes[blocked] <- "blocked"
  }
  run$original <- population$original
  run$replacements <- intersect(getOption("renvvv.package.policy")$replacements, names(input$Packages))
  if (length(run$replacements)) run$original[run$replacements] <- input$Packages[run$replacements]
  run$unavailable <- population$unavailable
  migrated <- intersect(names(run$original), names(run$outcomes)[run$outcomes == "exact"])
  run$outcomes[migrated] <- "substituted"
  # Discovery skips locked roots, but may have replaced nested prerequisites.
  if (!is.null(population)) {
    published <- Filter(function(pkg) {
      run$rows[[pkg]]$publication %in% c("installed", "replaced")
    }, intersect(names(run$upgrades), names(run$rows)))
    skip <- setdiff(skip, published)
  }
  .provision_note(report, intersect(skip, references), "skipped", "Listed in skip.")
  outcomes <- run$outcomes[!names(run$outcomes) %in% skip]
  summarize <- function(items) {
    paste0(paste(utils::head(items, 4L), collapse = ", "),
           if (length(items) > 4L) paste0(" and ", length(items) - 4L, " more"))
  }
  verified <- names(run$outcomes)[run$outcomes %in% c("exact", "substituted")]
  for (pkg in intersect(verified, names(run$upgrades))) {
    row <- run$rows[[pkg]]
    bound <- run$upgrades[[pkg]]
    # The client that first raised a shared minimum may have failed to load.
    if (length(bound$requests) > 1L) {
      clients <- Filter(function(request) {
        identical(request$client, "DESCRIPTION") ||
          (request$client %in% verified &&
           identical(run$rows[[request$client]]$version, request$candidate))
      }, bound$requests)
      if (length(clients)) {
        repair <- Reduce(.upgrade_bound, clients, init = NULL)
        repair$before <- bound$before
        run$upgrades[[pkg]] <- bound <- repair
      }
    }
    if (run$outcomes[[pkg]] == "exact" && identical(row$publication, "replaced") &&
        !is.na(bound$before)) {
      .strategy("Repaired ", pkg, " ", bound$before, " -> ", row$version, " (",
                bound$client, " requires ", pkg, " ", bound$operator, " ", bound$version, ").")
    }
  }
  changed <- names(outcomes)[outcomes == "substituted"]
  if (length(changed) && !.strategy_quiet()) {
    changes <- vapply(changed, function(pkg) {
      row <- run$rows[[pkg]]
      version <- if (pkg %in% names(run$original)) run$original[[pkg]]$Version else row$requested
      bound <- run$upgrades[[pkg]]
      reason <- if (!is.null(bound)) paste0(" (", bound$client, " requires ",
        if (bound$operator == ">=") "at least " else "more than ", bound$version, ")")
      paste0(pkg, " ", version, " -> ", row$version, reason)
    }, "")
    .strategy("Substituted ", summarize(changes), ".")
  }
  counts <- table(factor(outcomes, c("exact", "substituted", "failed", "blocked")))
  .strategy("Restore results include ", paste(as.integer(counts), names(counts), collapse = ", "), ".")
  failed <- names(outcomes)[outcomes == "failed"]
  blocked <- names(outcomes)[outcomes == "blocked"]
  if (length(failed)) .strategy("Could not restore ", summarize(failed), ".")
  for (pkg in utils::head(blocked, 4L)) {
    deps <- setdiff(run$closures[[pkg]], pkg)
    causes <- intersect(deps, failed)
    if (identical(pin$action, "blocked") && pkg %in% pin$dependents) causes <- union(causes, "renv")
    if (!length(causes)) causes <- intersect(deps, blocked)
    if (!length(causes)) causes <- "incompatible dependencies"
    .strategy(pkg, " is blocked by ", summarize(causes), ".")
  }
  if (length(blocked) > 4L) .strategy(length(blocked) - 4L, " more blocked requests.")
  if (!isTRUE(details)) {
    used <- unique(vapply(report$events, `[[`, "", "backend"))
    if (isTRUE(pin$native_attempted)) used <- union("renv", used)
    .strategy_result(list(operation = "restore", status = "finished", effective_backends = used), selection)
    return(TRUE)
  }
  result <- .recovery_result(.provision_result(report), run, mode)
  attr(result, "target_checks") <- run$checks
  result$timings <- list(backend = sum(vapply(report$events, `[[`, 0, "elapsed")),
                         verification = sum(report$verification))
  if (!is.null(pin)) result$renv_pin <- pin
  if (isTRUE(pin$native_attempted)) result$effective_backends <- I(union("renv", result$effective_backends))
  if (first) result$recovery$mode <- "exact_then_newer"
  if (!is.null(run$acquisition)) result <- .policy_result(result, run)
  .backend_record(result, selection)
}

#' Prewarm the renv Cache from a Lockfile
#'
#' Build and verify the lockfile's packages in disposable libraries so that
#' they are available in the renv installed-package cache. The default
#' attempts locked versions first using the selected backend and bounded
#' splitting. A second, native pass can fill remaining gaps from compatible
#' newer binaries or cache entries of the same origin. It does not compile
#' alternative sources or change Git pins. No project library is changed
#' and the lockfile is never written.
#'
#' Staged recovery checks cache links, dependencies and loadability in
#' disposable libraries. Mixed Bioconductor and Git lockfiles use the native
#' identity checks of the staged binary policy. Unsupported lockfiles and
#' versions of renv without `restore(strict, retry)` use a standard locked
#' restore into a disposable library without a second pass.
#'
#' When a pin is unavailable, pak may build a different version in the
#' disposable library despite receiving an exact request. It can leave
#' that version in the cache. Verification never counts it as exact.
#' For strict cache preparation use `backend = "native"` and
#' `binary_policy = "exact"`.
#'
#' @param binary_policy Leave `NULL` for the default two passes. Set
#'   `"exact"` to request locked versions only or `"exact_or_newer"` to
#'   permit compatible newer same-origin binaries or cache entries from
#'   the start. Both explicit policies require native renv with
#'   `restore(strict, retry)` and keep Git pins exact.
#' @param relaxed Whether to try a newer binary or cache entry for missing
#'   packages. Defaults to `TRUE` unless `RENVVV_PREWARM_RELAXED=false`.
#'   An explicit `binary_policy` always selects its own single policy instead.
#' @inheritParams renv3_restore
#' @param lockfile Path to a lockfile, or a lockfile list. Defaults to the
#'   active project's lockfile.
#' @param backend `"auto"` (default), `"pak"` or `"native"`, with the
#'   capability rules and isolated engine described in [renv3_install()]. In
#'   the isolated engine, prewarming uses the project's lockfile, so supply
#'   `project` rather than `lockfile`.
#' @param project Project whose renv settings apply. Defaults to the active
#'   project, or a disposable directory.
#'
#' @return Invisibly, a list with `operation = "prewarm"`, `strategy`
#'   (`"staged"`, or `"standard"` with the reason in `strategy_reason`), `status`
#'   (`complete` if every locked identity is cached at its locked version,
#'   `partial` if some identity is cached, otherwise `failed`), `packages`
#'   (rows with `package`, `requested` and `state`: `exact`,
#'   `substituted@<version>` or `missing`, with `blocked_by` for missing
#'   dependents of named failures), `additional_records` (extra cached
#'   versions including newer alternatives), backend fields and
#'   the `attempt_log`. With no explicit policy each row includes
#'   `first_state` for comparison with its final state. Substitutions
#'   never count as a complete exact result.
#' @export
#' @rdname renvvv_prewarm
#' @aliases renvvv_prewarm
renv3_prewarm <- function(lockfile = NULL, backend = "auto", split_depth = 3L,
                           project = NULL, binary_policy = NULL, prefer_binaries = TRUE,
                           relaxed = NULL) {
  .policy_validate(binary_policy)
  default <- is.null(binary_policy)
  if (default && is.null(relaxed)) {
    value <- tolower(Sys.getenv("RENVVV_PREWARM_RELAXED", "true"))
    if (!value %in% c("true", "false")) stop("RENVVV_PREWARM_RELAXED must be true or false.")
    relaxed <- value == "true"
  }
  if (default && (!is.logical(relaxed) || length(relaxed) != 1L || is.na(relaxed))) {
    stop("relaxed must be TRUE or FALSE.")
  }
  .check_renv()
  .ensure_cli()
  backend <- .backend_args(backend, FALSE, FALSE)
  .scope_profile(project)
  provider_opts <- .provider_options(list(project = project), staged = TRUE)
  on.exit(options(provider_opts), add = TRUE)
  .strategy_start("Prewarming the cache", project, "temporary", lockfile,
                  "Use disposable libraries. Preserve the project library and lockfile. ",
                  if (default && relaxed) "Try exact pins first, then compatible newer cache entries or binaries for misses." else
                    if (identical(binary_policy, "exact_or_newer")) "Allow compatible newer versions." else
                      "Request exact pins only.")
  delegated <- .backend_delegate("prewarm", backend, environment())
  if (!is.null(delegated)) return(invisible(delegated))
  lock <- .restore_repositories(.recovery_lock(list(lockfile = lockfile, project = project)))
  if (default && (!is.null(getOption("renvvv.provider.type")) ||
      (!is.null(.repository_override()) && is.null(.recovery_blocker(lock))) ||
      (is.null(.recovery_blocker(lock, "exact")) &&
       (!is.null(lock$Bioconductor) || any(vapply(lock$Packages, .policy_git, FALSE)) ||
        !is.null(getOption("renvvv.release_provider")))))) {
    binary_policy <- "exact"
  }
  blocker <- .recovery_blocker(lock, binary_policy)
  if (!is.null(binary_policy) && !is.null(blocker)) stop("Cannot apply binary_policy: ", blocker)
  .recovery_check_args(split_depth, "prewarm", FALSE)
  selection <- .backend_select(backend, names(lock$Packages))
  if (is.null(project)) project <- renv::project()
  references <- setdiff(names(lock$Packages), "renv")
  report <- .provision_begin("prewarm", references, lock$Packages, library = tempdir(),
                             use_pak = selection$selected == "pak")
  run <- if (!is.null(binary_policy)) {
    selection <- .policy_backend(selection)
    .with_backend("native", .policy_run(lock, NULL, project, binary_policy,
                                        prefer_binaries, report, split_depth = split_depth))
  } else if (is.null(blocker)) {
    .with_backend(selection$selected, .recovery_run(
      lock, mode = "prewarm", backend = selection$selected, split_depth = split_depth,
      project = project, report = report
    ))
  } else {
    .strategy("Using standard restore in a disposable library because staged prewarming is unavailable.")
    .with_backend(selection$selected, .prewarm_standard(lock, references, project, report))
  }
  first <- states <- run$states
  missing <- names(first)[first == "missing"]
  if (default && relaxed && is.null(blocker) && length(missing)) {
    old <- options(renvvv.warm_missing = missing, renvvv.release_provider = NULL)
    on.exit(options(old), add = TRUE)
    .strategy("Checking compatible newer cached versions",
              if (prefer_binaries) " and binaries", " for ", length(missing), " cache misses.")
    extra <- .with_backend("native", .policy_run(
      lock, NULL, project, "exact_or_newer", prefer_binaries, report,
      skip = setdiff(references, missing), split_depth = split_depth
    ))
    # The second pass may also verify prerequisites. Never overwrite the
    # first pass's successful evidence with a dependent's failed closure.
    states[missing] <- extra$states[missing]
    run$variants <- union(run$variants, extra$variants)
    run$acquisition[missing] <- extra$acquisition[missing]
    run$origin[missing] <- extra$origin[missing]
    run$source_failures <- intersect(run$source_failures, names(states)[states == "missing"])
  }
  locked <- paste(names(states), vapply(lock$Packages[names(states)], `[[`, "", "Version"), sep = "@")
  status <- if (length(states) && all(states == "exact")) "complete" else
    if (any(states != "missing")) "partial" else "failed"
  if (!length(states)) status <- "complete"
  .strategy("Cache results include ", sum(states == "exact"), " exact, ",
            sum(startsWith(states, "substituted@")), " substituted, ", sum(states == "missing"), " missing.")
  result <- list(
    operation = "prewarm", strategy = if (is.null(blocker)) "staged" else "standard",
    strategy_reason = blocker, status = status,
    packages = lapply(names(states), function(pkg) {
      row <- list(package = pkg, requested = lock$Packages[[pkg]]$Version, state = states[[pkg]])
      blockers <- intersect(setdiff(run$closures[[pkg]], pkg), run$source_failures)
      if (row$state == "missing" && length(blockers)) row$blocked_by <- blockers
      if (default) row$first_state <- first[[pkg]]
      if (!is.null(binary_policy) || pkg %in% names(run$acquisition)) {
        row$requested_version <- row$requested
        row$actual_version <- switch(row$state, exact = row$requested, missing = NA_character_,
                                     sub("^substituted@", "", row$state))
        row$acquisition <- if (row$state == "missing") "missing" else run$acquisition[[pkg]]
        row$origin <- if (row$state == "missing") NA_character_ else run$origin[[pkg]]
      }
      row
    }),
    additional_records = I(setdiff(run$variants, locked)),
    effective_backends = I(unique(vapply(report$events, `[[`, "", "backend"))),
    versions = list(renv = as.character(utils::packageVersion("renv")),
                    pak = if (isNamespaceLoaded("pak")) as.character(getNamespaceVersion("pak"))),
    attempts = length(report$events), attempt_log = report$events,
    elapsed = proc.time()[["elapsed"]] - report$started
  )
  invisible(.backend_record(result, selection))
}

#' @export
renvvv_prewarm <- renv3_prewarm

# Best-effort standard restore of a lockfile into a disposable library, for
# lockfiles or renv versions outside the staged engine. A package counts as
# cached when its installed version is in the renv cache.
.prewarm_standard <- function(lock, references, project, report) {
  .check_standard_pin(lock)
  dir <- tempfile("renvvv-prewarm-")
  dir.create(dir)
  on.exit(.recovery_cleanup(dir), add = TRUE)
  library <- file.path(dir, "library")
  dir.create(library)
  lockfile <- file.path(dir, "renv.lock")
  renv::lockfile_write(lock, file = lockfile)
  if (is.null(project)) {
    project <- file.path(dir, "project")
    dir.create(project)
  }
  records <- lock$Packages[references]
  pak <- isTRUE(getOption("renv.config.pak.enabled")) && !"pak" %in% references
  args <- list(lockfile = lockfile, library = .backend_pak_libraries(library, pak, dir),
               project = project)
  .renv_restore_or_update_impl(
    package_list = .renv_lockfile_pkg_get(records), github = TRUE, non_github = TRUE,
    restore = TRUE, biocmanager_install = FALSE, lockfile_list_pkg = records,
    args_restore = args, args_install = args[c("library", "project")], report = report,
    exact = TRUE
  )
  cached <- renvvv_cache_list(references)
  states <- vapply(references, function(pkg) {
    version <- .pkg_installed_version(pkg, library)
    if (!identical(version, records[[pkg]]$Version) ||
        !any(cached$package == pkg & cached$version == version)) return("missing")
    if (.policy_git(records[[pkg]])) {
      path <- file.path(library, pkg)
      desc <- read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
      if (!.policy_origin(desc, records[[pkg]], NA_character_, NULL, path)) return("missing")
    }
    "exact"
  }, "")
  list(states = states, variants = character())
}

# Bounded bisection shared by install and update recovery: retry halves of the
# outstanding requests, at most `depth` splits per branch. `attempt(batch)`
# runs one call; `outstanding(batch)` re-inspects the library.
.recovery_bisect <- function(items, depth, attempt, outstanding) {
  items <- outstanding(items)
  if (depth <= 0L || length(items) < 2L) return(invisible())
  .strategy("Splitting ", length(items), " unresolved requests into smaller batches.")
  half <- seq_len(length(items) %/% 2L)
  for (batch in list(items[half], items[-half])) {
    batch <- outstanding(batch)
    if (length(batch)) {
      attempt(batch)
      .recovery_bisect(batch, depth - 1L, attempt, outstanding)
    }
  }
}

# Update recovery. The update runs in a staging library holding links to every
# installed package, so the target is untouched until the end:
#   1. renv::update() for outstanding requests with the selected backend;
#   2. with pak, bounded bisection of what is still outstanding;
#   3. native renv::update() for the rest, batch then per package;
#   4. native renv::install() of absent identities by their recorded reference.
# Outstanding: absent; a repository package older than the repository's
# candidate; or an installed GitHub/Bioconductor/remote package that no
# completed update call has confirmed (renv checks its remote, including
# same-version commits). For pak, pass the recorded reference and verify
# the resolved source before confirming a remote update.
# Before publication every changed package, and every previously usable
# package that depends on one, must still be usable (compatible hard
# dependencies and a loadable namespace); changes that break them are held
# back. Skipped packages and the renv pin are never changed, even
# transitively. Publication swaps entries in with backup and rollback.
.recovery_update <- function(references, selection, split_depth, library, args,
                             report, lockfile_packages, skip = character(), bioc = NULL,
                             review = NULL, windows = .Platform$OS.type == "windows") {
  .recovery_check_args(split_depth, "exact", FALSE)
  rules <- getOption("renvvv.package.policy")
  skip <- union(skip, rules$skip)
  # Named references (package names) keep remote specs unambiguous.
  names <- names(references)
  if (is.null(names)) names <- vapply(references, .extract_pkg_name, "")
  keep <- nzchar(names) & names != "renv"
  references <- references[keep]
  names <- names[keep]
  if (!length(references)) return(invisible(character()))
  # renv 1.3.1 update() lacks a repos argument. Keep its resolver and every
  # subsequent install on the same repositories used for the candidate check.
  repos <- args$repos
  if (is.null(repos)) repos <- renv::config$repos.override()
  if (is.null(repos)) repos <- review$repos
  if (length(repos)) {
    repo_options <- options(repos = repos, renv.config.repos.override = repos)
    on.exit(options(repo_options), add = TRUE)
  }
  library <- .provision_library(library)
  dir.create(library, recursive = TRUE, showWarnings = FALSE)
  guard <- file.path(library, ".renvvv-recovery")
  if (!dir.create(guard, mode = "0700", showWarnings = FALSE)) {
    stop("Cannot lock the target library for update recovery: ", guard, call. = FALSE)
  }
  on.exit(.recovery_release(guard), add = TRUE)
  guard <- normalizePath(guard, winslash = "/", mustWork = TRUE)
  stage <- file.path(guard, "stage")
  dir.create(stage)
  probe <- .recovery_probe_script(guard)
  installed <- list.files(library)
  installed <- installed[file.exists(file.path(library, installed, "DESCRIPTION"))]
  if (length(installed) &&
      !all(.recovery_link(file.path(library, installed), file.path(stage, installed)))) {
    stop("Cannot stage links to the installed packages.", call. = FALSE)
  }
  others <- setdiff(vapply(.libPaths(), .provision_library, ""), library)
  repository <- vapply(names, function(name) {
    rec <- lockfile_packages[[name]]
    is.null(rec) || (identical(rec$Source, "Repository") && is.null(rec$RemoteUsername))
  }, logical(1))
  lookup <- .filter_outdated_cran_pkgs(
    names[repository], avail = review$source, library = library, report = report, args = args,
    with_candidates = TRUE
  )
  candidates <- attr(lookup, "candidates")
  confirmed <- character()
  held <- character()
  present <- function(name) !is.na(.pkg_installed_version(name, stage))
  commit <- function(name) {
    path <- file.path(stage, name, "DESCRIPTION")
    if (!file.exists(path)) return(NA_character_)
    desc <- read.dcf(path)[1L, ]
    if ("RemoteSha" %in% names(desc)) unname(desc[["RemoteSha"]]) else NA_character_
  }
  # Outstanding against `lib`: the stage while updating, the target library
  # once staged changes have been published (moved) there.
  outstanding <- function(batch, lib = stage) {
    batch[vapply(batch, function(name) {
      if (name %in% skip) return(FALSE)
      version <- .pkg_installed_version(name, lib)
      if (is.na(version)) return(TRUE)
      if (!repository[[name]]) return(!name %in% setdiff(confirmed, names(held)))
      candidate <- candidates[name]
      !is.na(candidate) && utils::compareVersion(version, candidate) < 0L
    }, logical(1))]
  }
  # Verify, hold back what breaks previously usable packages, then publish.
  same <- function(p) {
    !.recovery_absent(file.path(library, p)) && file.exists(file.path(stage, p)) &&
      identical(normalizePath(file.path(stage, p), winslash = "/"),
                normalizePath(file.path(library, p), winslash = "/"))
  }
  changes <- function() {
    entries <- list.files(stage)
    # pak also creates a _cache directory in the staging library.
    entries <- entries[file.exists(file.path(stage, entries, "DESCRIPTION"))]
    entries[!vapply(entries, same, FALSE)]
  }
  # Put the installed entry back in the stage. If that fails, stop before
  # anything is published: the target library has not been changed.
  revert <- function(packages, reason = NULL) {
    for (p in packages) {
      ok <- .recovery_cleanup(file.path(stage, p))
      if (ok && !.recovery_absent(file.path(library, p))) {
        ok <- .recovery_link(file.path(library, p), file.path(stage, p))
      }
      if (!isTRUE(ok) || p %in% changes()) {
        stop("Cannot hold back ", p, " in the staging library; nothing was published.",
             call. = FALSE)
      }
      if (!is.null(reason)) held[[p]] <<- reason
    }
    if (length(packages) && !is.null(reason)) cli::cli_alert_warning("Held back: {.pkg {packages}} ({reason})")
  }
  fallback <- function(name, reason) {
    if (!is.null(report)) report$native_reasons[[name]] <- reason
    cli::cli_alert_info("Using native renv for {name}: {reason}.")
  }
  call <- function(fun, batch, backend, kind, strategy, packages = batch) {
    if (!length(batch)) return(invisible())
    call_args <- c(list(packages = packages, prompt = FALSE), args)
    call_args$library <- .backend_pak_libraries(stage, backend == "pak", guard)
    call_args <- call_args[!duplicated(names(call_args))]
    call_args <- call_args[names(call_args) %in% names(formals(fun))]
    if ("exclude" %in% names(formals(fun))) {
      call_args$exclude <- union(call_args$exclude, c(skip, "renv"))
    }
    remote <- batch[!repository[batch]]
    # renv resolves the direct name from DESCRIPTION before expanding dependencies.
    if (kind == "install" && length(remote)) {
      if (!"include" %in% names(formals(fun))) {
        held[[batch]] <<- "this renv cannot restrict remote installs by package name"
        return(invisible())
      }
      if (length(call_args$include) && !batch %in% call_args$include) return(invisible())
      call_args$include <- batch
      record <- lockfile_packages[[batch]]
      if (.update_enterprise(record)) {
        resolved <- .update_enterprise_record(record, args$project)
        if (is.null(resolved) || !.update_github_record_matches(record, resolved)) {
          held[[batch]] <<- "cannot verify the GitHub host, package or ref"
          cli::cli_alert_warning("Held back: {.pkg {batch}} ({held[[batch]]})")
          return(invisible())
        }
        call_args$packages <- stats::setNames(list(resolved), batch)
      }
    }
    before <- vapply(batch, commit, "")
    if (!is.null(report)) {
      event <- length(report$events) + 1L
      on.exit({
        if (length(report$events) >= event) report$events[[event]]$packages <- I(unname(batch))
      })
    }
    # Native update has no include argument and may adopt a new direct name.
    origin <- function(pkg) .recovery_origin(file.path(stage, pkg))
    origins <- character()
    if (backend == "native" && kind == "update" && length(remote)) {
      origins <- vapply(remote, origin, "")
      origins <- origins[grepl("^(git|github):", origins)]
    }
    bioc_batch <- backend == "pak" && any(startsWith(packages, "bioc::"))
    result <- NULL
    failure <- tryCatch({
      result <- .with_backend(backend, .provision_attempt(
        report, packages, library, if (backend == "pak") "pak" else "renv", kind,
        strategy = strategy, if (bioc_batch) .update_pak_bioc(call_args, bioc) else do.call(fun, call_args)
      ))
      NULL
    }, error = function(e) {
      if (.recovery_fatal(e)) stop(e)
      cli::cli_alert_warning("Update attempt failed for {.pkg {batch}}: {conditionMessage(e)}")
      conditionMessage(e)
    })
    completed <- is.null(failure)
    # A solver may have added a held dependency even in a failed batch.
    # Restore it before any subsequent retry sees the staging library.
    protected <- intersect(list.files(stage), c(skip, "renv"))
    revert(protected[!vapply(protected, same, FALSE)])
    if (length(review$binaries)) {
      for (pkg in changes()) {
        path <- file.path(stage, pkg)
        if (!.recovery_origin(path) %in% c("repository", "bioconductor")) next
        fields <- read.dcf(file.path(path, "DESCRIPTION"),
                           fields = c("Version", "NeedsCompilation", "OS_type"))[1L, ]
        reason <- .update_binary_hold(pkg, fields[["Version"]], review$binaries, fields)
        if (!is.null(reason)) {
          revert(pkg, reason)
          skip <<- union(skip, pkg)
        }
      }
    }
    if (backend == "pak") {
      if (length(remote) && is.list(result)) {
        unexpected <- setdiff(result$package[result$direct %in% TRUE], batch)
        revert(intersect(unexpected, changes()), "unexpected direct package in pak resolution")
      }
      for (name in remote) {
        if (!completed || !.update_pak_verified(result, name, lockfile_packages[[name]], stage, bioc)) {
          revert(intersect(name, changes()))
          fallback(name, "pak could not verify the recorded target")
          next
        }
        confirmed <<- union(confirmed, name)
        if (identical(.provision_installed(name, library), .provision_installed(name, stage))) {
          revert(intersect(name, changes()))
          .provision_note(report, name, "current", TRUE)
        }
      }
      return(invisible())
    }
    if (length(origins)) {
      for (pkg in setdiff(changes(), remote)) {
        renamed <- names(origins)[origins == origin(pkg)]
        if (!length(renamed)) next
        revert(pkg, "unexpected package name for the requested remote")
        held[renamed] <<- paste("remote now resolves to", pkg)
      }
    }
    changed <- remote[!mapply(identical, vapply(remote, commit, ""), before[remote])]
    checked <- if (completed) remote[vapply(remote, present, FALSE)] else changed
    for (name in checked) {
      record <- lockfile_packages[[name]]
      if (.update_source_matches(file.path(stage, name), record, bioc)) {
        confirmed <<- union(confirmed, name)
        if (completed && same(name) && .update_enterprise(record)) {
          .provision_note(report, name, "current", TRUE)
        }
      } else {
        held[[name]] <<- "native update could not verify the recorded source"
      }
    }
    invisible(failure)
  }
  updatable <- function(batch) Filter(function(name) {
    if (!present(name)) return(repository[[name]])
    record <- lockfile_packages[[name]]
    # Native update resolves installed remotes before we can verify the result.
    d <- as.list(read.dcf(file.path(stage, name, "DESCRIPTION"))[1L, ])
    if (identical(record$Source, "GitHub")) {
      matches <- .update_github_location_matches(record, d)
    } else if (isTRUE(record$Source %in% c("git", "Git"))) {
      matches <- .update_git_location_matches(record, d)
    } else {
      matches <- !isTRUE(tolower(d$RemoteType) %in% c("git", "git2r", "xgit", "github", "gitlab", "bitbucket"))
    }
    if (!matches) held[[name]] <<- "installed Git location does not match the locked source"
    matches
  }, batch)

  # Verify private branches before either solver can look up the package.
  for (name in outstanding(names)) {
    record <- lockfile_packages[[name]]
    if (!.update_enterprise(record)) next
    reason <- .update_enterprise_reason(record, file.path(stage, name, "DESCRIPTION"))
    if (!is.null(reason)) {
      held[[name]] <- reason
      skip <- union(skip, name)
      cli::cli_alert_warning("Held back: {.pkg {name}} ({reason})")
    }
  }
  if (selection$selected == "pak") {
    eligible <- Filter(function(name) {
      reason <- .update_pak_reason(lockfile_packages[[name]], name, bioc)
      if (!is.null(reason)) fallback(name, reason)
      is.null(reason)
    }, outstanding(names))
    attempt <- function(batch, strategy = "bisection") {
      call(renv::update, batch, "pak", "update", strategy, references[match(batch, names)])
    }
    attempt(eligible, "batch")
    .recovery_bisect(eligible, split_depth, attempt, outstanding)
  }
  pending <- updatable(outstanding(names))
  if (length(pending)) {
    strategy <- if (selection$selected == "pak") "native_fallback" else "batch"
    .strategy("Updating ", length(pending), " outstanding packages with native renv.")
    failure <- call(renv::update, pending, "native", "update", strategy)
    # Windows renv can print a worker socket error but report only this
    # installation failure. Retry once if the original entry is still staged.
    if (windows && length(pending) == 1L && repository[[pending]] &&
        identical(failure, paste0("package installation failed\n- ", pending)) &&
        same(pending) && length(outstanding(pending))) {
      call(renv::update, pending, "native", "update", "native_fallback")
    }
  }
  if (length(pending) > 1L) {
    for (name in updatable(outstanding(names))) {
      call(renv::update, name, "native", "update", "native_fallback")
    }
  }
  for (i in which(names %in% outstanding(names) & !vapply(names, present, FALSE))) {
    name <- names[[i]]
    record <- lockfile_packages[[name]]
    if ((!is.null(record$RemoteUsername) || identical(record$Source, "GitHub")) &&
        !is.null(.update_github_reason(record))) {
      held[[name]] <- "cannot install an absent remote without an unambiguous source"
      next
    }
    call(renv::install, name, "native", "install", "native_fallback",
         packages = .recovery_update_reference(record, name))
  }

  revert(intersect(changes(), c(skip, "renv")), "skipped packages and the renv pin are not changed")
  # Verify solver-added dependencies too, including packages absent from
  # the index used for preview. Revert before probing clients for breakage.
  if (!is.null(rules)) for (p in changes()) {
    rec <- lockfile_packages[[p]]
    rec$Package <- p
    path <- file.path(stage, p)
    desc <- read.dcf(file.path(path, "DESCRIPTION"))[1L, ]
    if (!.policy_allows(rec, unname(desc["Version"])) || !.policy_pin_matches(rec, desc, path)) {
      reason <- "Staged package does not satisfy the required identity or movement limit."
      revert(p, reason)
      .provision_note(report, p, "policy_failure", reason)
    }
  }
  for (p in intersect(changes(), names(lockfile_packages))) {
    if (!.update_source_matches(file.path(stage, p), lockfile_packages[[p]], bioc)) {
      revert(p, "could not verify the recorded remote or Bioconductor release")
    }
  }
  # Check every final change, requested or transitive, against what it replaces.
  for (p in intersect(changes(), installed)) {
    old <- file.path(library, p)
    new <- file.path(stage, p)
    old_version <- .pkg_installed_version(p, library)
    new_version <- .pkg_installed_version(p, stage)
    if (!is.na(new_version) && utils::compareVersion(new_version, old_version) < 0L) {
      revert(p, paste0("would downgrade ", old_version, " to ", new_version))
    } else if (!identical(.recovery_origin(old), .recovery_origin(new))) {
      revert(p, paste0("would change its source from ", .recovery_origin(old), " to ",
                       .recovery_origin(new)))
    }
  }
  before <- list()
  usable_before <- function(p) {
    if (is.null(before[[p]])) {
      before[[p]] <<- p %in% installed && .recovery_usable(p, library, others, probe)
    }
    before[[p]]
  }
  repeat {
    changed <- changes()
    if (!length(changed)) break
    # Recheck after rollbacks, which can restore a different dependency version.
    blocked <- .update_dependency_failures(changed, stage)
    if (length(blocked)) {
      for (p in names(blocked)) revert(p, blocked[[p]])
      next
    }
    broken <- Filter(function(p) !.recovery_usable(p, stage, others, probe), changed)
    dependents <- intersect(.recovery_dependents(stage, changed), installed)
    broken_dependents <- Filter(function(p) {
      usable_before(p) && !.recovery_usable(p, stage, others, probe)
    }, setdiff(dependents, changed))
    if (!length(broken) && !length(broken_dependents)) break
    revert(broken, "not usable after the update")
    for (p in broken_dependents) {
      closure <- c(p, .recovery_dependents_of(stage, p))
      culprits <- intersect(setdiff(closure, p), changes())
      revert(culprits, paste0("would break ", p))
    }
  }
  changed <- changes()
  if (length(changed)) {
    .recovery_swap(changed, stage, library, file.path(guard, "backup"))
    cli::cli_alert_success("Published updates: {.pkg {changed}}")
  }
  for (p in names(held)) .provision_note(report, p, "held_back", held[[p]])
  remaining <- union(outstanding(names, library), intersect(names(held), names))
  if (length(remaining)) {
    cli::cli_alert_danger("Not updated: {.pkg {remaining}}")
  }
  if (!isTRUE(attr(lookup, "index_ok"))) {
    unknown <- intersect(names(candidates)[is.na(candidates)], setdiff(installed, changed))
    if (length(unknown)) {
      cli::cli_alert_warning("Could not verify repository candidates for {.pkg {unknown}}.")
      remaining <- union(remaining, unknown)
    }
  }
  invisible(remaining)
}

# Where an installed package came from: its remote identity (type, host,
# owner, repository, subdirectory or URL), "bioconductor", or "repository".
# Versions and commits are not part of it. Ordinary repositories (CRAN, a
# mirror, RSPM, r-universe, a local repository) are deliberately not told
# apart: installs record their repository inconsistently (install.packages()
# records none, renv and pak record the URL), so a URL comparison would hold
# back legitimate updates.
.recovery_origin <- function(path) {
  file <- file.path(path, "DESCRIPTION")
  if (!file.exists(file)) return(NA_character_)
  desc <- read.dcf(file)[1L, ]
  field <- function(name) if (name %in% names(desc)) tolower(unname(desc[[name]])) else ""
  type <- field("RemoteType")
  if (type %in% c("github", "gitlab", "bitbucket")) {
    paste(type, field("RemoteHost"), field("RemoteUsername"), field("RemoteRepo"),
          field("RemoteSubdir"), sep = ":")
  } else if (type %in% c("git", "git2r", "xgit")) {
    paste("git", field("RemoteUrl"), field("RemoteSubdir"), sep = ":")
  } else if (type %in% c("url", "local")) {
    paste(type, field("RemoteUrl"), sep = ":")
  } else if (type == "bioc" || (nzchar(field("biocViews")) && field("Repository") != "cran")) {
    "bioconductor"
  } else {
    "repository"
  }
}

# Only the root can request fields beyond hard dependencies.
.recovery_dependents_of <- function(lib, pkg, include_missing = FALSE, fields = .strong_fields,
                                    on_error = stop) {
  closure <- character()
  queue <- pkg
  while (length(queue)) {
    deps <- unique(unlist(lapply(queue, function(p) {
      tryCatch(.recovery_dep_names(file.path(lib, p), fields), error = on_error)
    })))
    fields <- .strong_fields
    if (!include_missing) {
      deps <- Filter(function(p) any(file.exists(file.path(lib, p, "DESCRIPTION"))), deps)
    }
    deps <- setdiff(deps, c(closure, pkg))
    closure <- c(closure, deps)
    queue <- deps
  }
  closure
}

# Namespace loadability of installed rows, in a fresh R process per package.
.recovery_probe_rows <- function(result, libraries) {
  dir <- tempfile("renvvv-probe-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  script <- .recovery_probe_script(dir)
  path <- paste(unique(libraries), collapse = .Platform$path.sep)
  result$packages <- lapply(result$packages, function(row) {
    if (identical(row$outcome, "skipped")) return(row)
    if (is.null(row$after)) {
      row$usability$loadability <- "not-installed"
    } else if (identical(row$usability$dependencies, "compatible") &&
               identical(row$usability$loadability, "unverified") &&
               (!result$operation %in% c("install", "restore") ||
                row$outcome %in% c("installed", "updated", "already_satisfied"))) {
      loadable <- .recovery_loadable(row$package, path, script)
      row$usability$loadability <- if (loadable) "loadable" else "unloadable"
    }
    row
  })
  result$status <- .provision_status(result$packages)
  result
}
