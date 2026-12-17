#' Structured provisioning results
#'
#' Use `details = TRUE` with [renv3_install()], [renv3_restore()],
#' [renv3_update()] or [renv3_restore_and_update()] to receive an invisible
#' plain list rather than the legacy invisible `TRUE`. The same option is
#' supported by the `renvvv_*` aliases.
#'
#' @section Progress and automation:
#' Provisioning messages describe the selected project and strategy, changes
#' of backend, and results. Set `options(renvvv.quiet = TRUE)` to suppress
#' strategy messages, or use `suppressMessages()` to silence R messages from
#' the operation as well. Check the structured result when automating a run.
#' A completed call can leave packages unresolved.
#'
#' The CLI sends progress to standard error. Use `renv3 restore --quiet --json`
#' to receive only the result on standard output. A partial or failed package
#' result exits with code 2. Fatal errors exit with code 1.
#'
#' @section Result fields:
#' - `operation` and `status`: `complete` when all non-skipped requests
#'   succeeded under the selected policy and their dependency compatibility was
#'   verified (also for no requests), `partial` when some did, otherwise
#'   `failed`. This is not a reproducibility or loadability guarantee.
#'   Invalid configuration detected before provisioning
#'   (such as a missing lockfile or invalid target library) and unsafe cache
#'   filesystem errors still raise errors. With details enabled, an incomplete
#'   cache-preferred result is reported rather than raised as a package error.
#' - `environment_status` reports package success independently of snapshot
#'   publication and mandatory policy failures. Setup uses the final verification.
#' - `lockfile_fidelity` is `exact`, `different`, `incomplete` for missing or
#'   unverified identities, or `not_applicable` without pins to compare. Restore
#'   compares requested pins. Setup also counts additions to the input lockfile.
#' - `fidelity` separates `package_identity`, `r_version`, `bioconductor`
#'   and `platform`. A comparison can be `match`, `different`, `unverified`
#'   when evidence is insufficient, or `not_applicable` without a constraint.
#'   Package rows report version, source, recorded archive checksums, renv
#'   cache hash and build compatibility. An archive digest is compared with
#'   installation metadata, without redownloading the archive. A cache hash
#'   is a separate identity and may be unavailable for a detached copy.
#'   Build compatibility checks the installed R series and platform. A
#'   different R version alone does not fail ordinary provisioning.
#' - `policy_compliance` is `compliant` unless a mandatory violation was
#'   reported. A violation sets it to `violated` and fails the operation.
#' - `snapshot_outcome` is `written`, `unchanged`, `skipped`, `partial` or
#'   `failed`. A partial setup snapshot can still publish verified records.
#' - `packages`: one record per request with `package`, `reference`,
#'   `requested`, target `library`, `before` and `after` metadata read in
#'   that library, and `fallback` metadata if a different library was
#'   targeted by a fallback. Metadata records contain `version`, `source`
#'   and `commit` where available. Missing metadata fields are `NA`; an
#'   absent package is `NULL`. The `lockfile` metadata is kept separately
#'   from an update candidate. `request_match` and `lockfile_match` are
#'   `match`, `different`, `missing` or `unverified`. They only compare
#'   recorded metadata, not package contents or hashes.
#' - Each package record has `outcome`, an available `reason`, `cache`,
#'   `usability`, `attempts`, `attempt_ids` and `backends`. The dependency
#'   check reports `compatible`, `incompatible`, `missing` or `unverified`.
#'   `usability$reason` contains a dependency-inspection error when available.
#'   Detailed installs, staged restores and updates with an explicit
#'   `backend` check namespace loadability in a fresh R process. Results are
#'   `loadable`, `unloadable`, `not-installed` or `unverified`. A package published
#'   from the cache by `prefer_cache` is also loaded in a fresh R process from
#'   the target libraries; if it does not load, its outcome is
#'   `dependency_blocked` and it does not count as complete. Compatibility uses
#'   the libraries visible to the target and does not verify binaries or
#'   system dependencies.
#' - Staged restores (see [renv3_restore()]) evaluate the final target
#'   library itself. `usability` also has `dependency_origins` (`verified`,
#'   `unverified` or `n/a`) and `issues`, one per dependency problem, with the
#'   `dependency`, `operator`, `required_version`, `actual_version`, `reason`
#'   (`missing`, `version` or `origin`) and `matching_cached_versions`. A known
#'   version conflict never masks an unverified origin, and a namespace is only
#'   loaded when the package and every resolved dependency come from their
#'   locked repositories. Each row has `recovery`: the final `state` (`exact`,
#'   `different@<version>`, `dependency-mismatch`, `unverified`, `unusable` or
#'   `missing`), `publication` (`installed`, `retained`, `skipped` or
#'   `missing`), `origin`, `cached_versions` (same-origin cache entries; not
#'   verified builds) and a skipped `candidate` path. The result has
#'   `recovery` totals for cache coverage, publication and loadability, and
#'   `status` is `complete` when all requested packages meet the selected policy.
#' - `attempt_log`: ordered backend calls, counted by `attempts`. Each entry
#'   has an `id` referenced by affected package rows, `phase`, `kind`,
#'   `strategy`, `packages`, `references`, `backend`, `library`, `state`,
#'   `error`, `warnings` and `elapsed` seconds. A batch counts once at operation level.
#'   `completed` only means the call did not throw. Errors have a `category`,
#'   condition `classes` and `message`; they remain `unclassified` unless the
#'   backend supplies reliable evidence. Consumers should allow new categories
#'   and strategies, such as solver conflicts, compatible subsets and native
#'   fallback, without having to parse console text.
#' - `requested_backend`, `effective_backends`, `versions` and `elapsed`:
#'   the backend requested by `use_pak` or `backend`, observed backend routes, the loaded
#'   renv and (if known) pak versions, and elapsed seconds. A `pak` route
#'   means renv was configured to delegate to pak, not that it necessarily
#'   reached the solver. Internal renv/pak actions are not separate attempts.
#'   With an explicit `backend`, `selected_backend` and `backend_reason`
#'   record the policy's decision and why it fell back to native renv.
#'   Recovery attempt strategies include `batch`, `partition`, `bisection`,
#'   `native_fallback`, `relaxed` and `project_pak`.
#' - `phases` is present for `restore_and_update`, with full `restore` and
#'   `update` results. The top-level `packages` and `status` reflect the
#'   combined targets. An omitted or skipped update keeps the restore result.
#'   The top-level log and counts cover both phases.
#' - With `details = TRUE`, an explicitly supplied `project` selects its
#'   renv library unless the caller also supplies `library`. A restore's
#'   fallback inherits this target unless given a separate project or library.
#'
#' @section Outcomes:
#' `installed`, `updated`, `already_satisfied` and `already_current` describe
#' observed provisioned packages. `updated` can include a commit change
#' or a switch to the requested source without a version change. A known
#' source mismatch does not count toward completion, even if the installed
#' version is current or newer. The exception is a confirmed alternative
#' cache hit explicitly allowed by `prefer_cache = TRUE`, which is reported
#' as `cache_hit_alternative` rather than an ordinary update success.
#'
#' `update_unavailable` means the queried
#' repository index was read successfully but did not advertise a candidate,
#' and no installation failure was observed on the last attempt; the package
#' is unchanged and this counts as success. When the index could not be read,
#' the outcome is not `update_unavailable` and the status is reduced. For
#' updates, a different repository label (for example `CRAN` in the lockfile
#' and `RSPM` or a mirror on the installed package) is not a source change;
#' the installed version must still reach the candidate. `repository_candidate` reports
#' `available`, `unavailable` or `unverified` separately for updates, even
#' when the backend fails. `failed_retained` means an operation failed
#' without an observed change to the previous installed
#' version/source. Check `usability` before relying on the retained package.
#' Other outcomes include `skipped`, `dependency_blocked`, `missing`, `failed`
#' and `unverified`. A relaxed staged restore reports a published usable
#' alternative version as `substituted` and a cached candidate withheld by
#' `skip_incompatible` as `skipped_incompatible`. Only the verified alternative
#' counts as success.
#' Update recovery reports `held_back` when a successful upgrade was not
#' published because it would break a previously usable package (or a
#' skipped package or the renv pin would have changed); the previous
#' installation is kept.
#'
#' `cache_hit_exact`, `cache_hit_alternative` and `cache_hit_unverified`
#' describe confirmed reuse by `prefer_cache`, compared with the known
#' request metadata. For example, a cache hit for an unpinned update cannot
#' establish that the package is current. `not_reused` means a cache attempt
#' did not produce a confirmed hit, not that the cache was necessarily empty.
#' Cache reuse inside ordinary renv calls is not inferred.
#'
#' @section JSON serialization:
#' Use `jsonlite::toJSON(result, auto_unbox = TRUE, null = "null", na = "null")`.
#' Result records are objects, scalar fields are scalars, and unknown or
#' absent values are JSON `null`. `packages`, `attempt_log`,
#' `effective_backends`, package `attempt_ids` and `backends`, and attempt
#' `packages`, `references`, `warnings` and `error$classes` are always
#' arrays, including when empty or holding just one item. `phases`, when
#' present, is an object keyed by `restore` and `update`.
#'
#' @examples
#' \dontrun{
#' # In renv-cache, use the result instead of interpreting console output.
#' result <- renv3_restore(prefer_cache = TRUE, details = TRUE)
#' if (result$status != "complete") {
#'   message("Some requested packages were not provisioned.")
#' }
#' # For an exact-restore policy, also check lockfile_match and usability,
#' # or use renv directly to enforce its reproducibility guarantees.
#' }
#' @name provisioning_results
NULL

.provision_library <- function(library) {
  if (is.null(library)) library <- .libPaths()[1L]
  if (!is.character(library) || !length(library) ||
      anyNA(library) || any(!nzchar(library))) {
    stop("Invalid target library.")
  }
  path <- path.expand(library[1L])
  if (!grepl("^(/|[[:alpha:]]:[/\\\\]|\\\\\\\\)", path)) path <- file.path(getwd(), path)
  if (file.exists(path) && !dir.exists(path)) {
    stop("Target library is not a directory: ", path)
  }
  if (!dir.exists(path) && dirname(path) != path) {
    # Keep absent descendants comparable to protected cache and library paths.
    # Only the filesystem can safely resolve '..' across a link or junction.
    leaf <- basename(path)
    if (leaf == "..") stop("Cannot resolve '..' in a missing library path.")
    parent <- .provision_library(dirname(path))
    return(if (leaf == ".") parent else file.path(parent, leaf))
  }
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

.provision_project <- function(project) {
  if (!is.null(project) && (!is.character(project) || length(project) != 1L ||
                            is.na(project) || !dir.exists(project))) {
    stop("Invalid renv project directory.")
  }
}

.provision_target_args <- function(args) {
  .provision_project(args$project)
  if (!is.null(args$project) && is.null(args$library)) {
    args$library <- renv::paths$library(project = args$project)
  }
  library <- .provision_library(args$library)
  project <- args$project
  if (is.null(project)) project <- renv::project(default = getwd())
  .provision_check_project_library(.provision_library(project), library, args$lockfile)
  # Publishing a package at the cache root would replace all its cached versions.
  if (.provision_overlaps(library, vapply(renv::paths$cache(), .provision_library, ""))) {
    stop("The target library must not overlap the renv cache.", call. = FALSE)
  }
  args
}

.provision_check_library_globs <- function(library) {
  # .libPaths() expands globs on both entry and restoration.
  paths <- unique(path.expand(c(library, .libPaths())))
  pattern <- if (.Platform$OS.type == "windows") "[*?[]" else "[*?[\\\\]"
  for (path in paths[grepl(pattern, paths)]) {
    if (!identical(Sys.glob(path), path)) {
      stop("Cannot select library safely because glob expansion changes its path: ",
           path, call. = FALSE)
    }
  }
}

.provision_ensure_library <- function(library) {
  path <- .provision_library(library)
  .provision_check_library_globs(c(library, path))
  if (is.null(library)) return(invisible(NULL))
  if (!dir.exists(path) && !dir.create(path, recursive = TRUE, showWarnings = FALSE) &&
      !dir.exists(path)) {
    stop("Cannot create the target library: ", path)
  }
}

.provision_lockfile <- function(args) {
  .provision_project(args$project)
  lockfile <- args$lockfile
  if (is.null(lockfile)) lockfile <- renv::paths$lockfile(project = args$project)
  if (!is.list(lockfile)) {
    if (!is.character(lockfile) || length(lockfile) != 1L ||
        is.na(lockfile) || !file.exists(lockfile) || dir.exists(lockfile)) {
      stop("Cannot read the requested renv lockfile: ", lockfile)
    }
    lockfile <- renv::lockfile_read(lockfile)
  }
  packages <- lockfile$Packages
  if (is.null(packages)) packages <- list()
  if (!is.list(packages) || (length(packages) && is.null(names(packages)))) {
    stop("Invalid lockfile Packages section.")
  }
  packages
}

.provision_identity <- function(record) {
  field <- function(key) {
    value <- record[[key]]
    if (is.null(value) || is.na(value) || !nzchar(value)) NA_character_ else value
  }
  source <- field("RemoteType")
  if (!is.na(source) && tolower(source) %in% c("bioc", "bioconductor")) {
    source <- "Bioconductor"
  } else if (!is.na(source) && !tolower(source) %in% c("github", "standard", "repository")) {
    url <- field("RemoteUrl")
    source <- if (is.na(url)) NA_character_ else paste(source, url)
  } else {
    source <- .cache_source_label(record)
  }
  if (is.null(source) || tolower(source) %in% c("unknown", "repository", "github")) {
    source <- NA_character_
  }
  commit <- field("RemoteSha")
  # renv can put the package version in RemoteSha for repository records.
  if (identical(commit, field("Version")) &&
      tolower(field("RemoteType")) %in% c("standard", "repository")) commit <- NA_character_
  if (is.na(commit)) commit <- field("GithubSHA1")
  list(version = field("Version"), source = source, commit = commit)
}

.provision_description <- function(package, library) {
  if (!grepl("^[[:alnum:]][[:alnum:].]*$", package)) return(NULL)
  if (!file.exists(file.path(library, package, "DESCRIPTION"))) return(NULL)
  path <- find.package(package, lib.loc = library, quiet = TRUE)
  if (!length(path)) return(NULL)
  tryCatch(as.list(read.dcf(file.path(path[1L], "DESCRIPTION"))[1L, ]),
           error = function(e) NULL)
}

.provision_installed <- function(package, library, repositories = NULL,
                                 record = .provision_description(package, library)) {
  if (is.null(record)) return(NULL)
  identity <- .provision_identity(record)
  # Native renv can record only RemoteRepos, without the lock's repository label.
  if (is.na(identity$source) && length(repositories) && !is.null(record$RemoteRepos)) {
    matches <- names(repositories)[vapply(repositories, function(url) {
      .recovery_same_origin(unlist(record), package, .recovery_url(url))
    }, FALSE)]
    if (length(matches) == 1L) identity$source <- matches
  }
  identity
}

.provision_request <- function(reference) {
  record <- list()
  if (is.na(reference)) return(.provision_identity(record))
  local <- .install_local_record(reference)
  if (!is.null(local)) return(.provision_identity(local))
  spec <- sub("^github::|^https?://(www\\.)?github\\.com/", "", reference)
  if (grepl("^[[:alnum:]_.-]+/[[:alnum:]_.-]+(@[^/]+)?$", spec)) {
    repo <- strsplit(sub("@.*$", "", spec), "/", fixed = TRUE)[[1L]]
    record <- list(Source = "GitHub", RemoteUsername = repo[1L],
                   RemoteRepo = repo[2L])
    ref <- sub("^[^@]*@?", "", spec)
    if (grepl("^[[:xdigit:]]{40}$", ref)) record$RemoteSha <- ref
  } else if (grepl("^(cran::)?[[:alnum:].]+@[0-9]+([.-][0-9]+)*$", spec)) {
    record$Version <- sub("^.*@", "", spec)
  }
  if (startsWith(reference, "cran::")) record$Repository <- "CRAN"
  if (startsWith(reference, "bioc::")) record$Source <- "Bioconductor"
  .provision_identity(record)
}

.provision_begin <- function(operation, references, records = NULL, library,
                             fallback = NULL, use_pak, repositories = NULL, input = NULL) {
  report <- new.env(parent = emptyenv())
  report$input <- if (is.list(input) && !isTRUE(attr(input, "renvvv.lockless"))) input
  report$operation <- operation
  report$repositories <- repositories
  report$started <- proc.time()[["elapsed"]]
  report$library <- .provision_library(library)
  report$libraries <- if (is.null(library)) {
    .libPaths()
  } else {
    c(report$library, library[-1L], .Library)
  }
  report$fallback <- .provision_library(fallback)
  report$requested_backend <- if (isTRUE(use_pak)) "pak" else "renv"
  report$events <- list()
  report$notes <- list()
  report$packages <- lapply(seq_along(references), function(i) {
    reference <- references[[i]]
    package <- .extract_pkg_name(reference)
    record <- records[[package]]
    lock <- if (!is.null(record)) .provision_identity(record)
    requested <- if (operation == "install") .provision_request(reference) else lock
    if (operation == "update") {
      requested$version <- requested$commit <- NA_character_
      original <- report$input$Packages[[package]]
      lock <- if (!is.null(original)) .provision_identity(original)
    }
    list(
      package = package, reference = reference, requested = requested, lock = lock,
      before = .provision_installed(package, report$library, repositories),
      fallback_before = if (report$fallback != report$library) {
        .provision_installed(package, report$fallback)
      }
    )
  })
  report
}

.provision_note <- function(report, packages, key, value) {
  if (is.null(report)) return(invisible(NULL))
  for (package in packages[nzchar(packages)]) {
    report$notes[[package]][[key]] <- value
  }
}

.provision_progress <- function(...) {
  path <- getOption("renvvv.cli.progress")
  if (is.null(path)) return(invisible(NULL))
  try(suppressWarnings(cat(paste(...), file = path, sep = "\n", append = TRUE)), silent = TRUE)
}

.provision_attempt <- function(report, packages, library, backend, kind, code,
                               strategy = if (length(packages) > 1L) "batch" else "individual") {
  if (is.null(report)) return(force(code))
  if (backend == "renv" && is.function(renv::config$pak.enabled) &&
      isTRUE(renv::config$pak.enabled())) backend <- "pak"
  i <- length(report$events) + 1L
  started <- proc.time()[["elapsed"]]
  event <- list(
    id = paste0(report$operation, ":", i),
    phase = report$operation, kind = kind, strategy = strategy,
    packages = I(unname(vapply(packages, .extract_pkg_name, character(1)))),
    references = I(unname(packages)), backend = backend,
    library = .provision_library(library), state = "completed",
    error = NULL, warnings = character()
  )
  report$events[[i]] <- event
  # Only publish plain package names. A remote or local reference can contain secrets.
  if (!is.null(getOption("renvvv.cli.progress"))) {
    count <- length(packages)
    label <- if (count == 1L && grepl("^[A-Za-z][A-Za-z0-9.]{0,63}$", packages)) packages else count
    .provision_progress(i, kind, backend, label)
  }
  on.exit({
    event$warnings <- I(event$warnings)
    event$elapsed <- proc.time()[["elapsed"]] - started
    report$events[[i]] <- event
  })
  withCallingHandlers(
    code,
    error = function(e) {
      event$state <<- "error"
      category <- if (isTRUE(attr(e, "renvvv.resolution_failed"))) "source_resolution" else "unclassified"
      event$error <<- list(category = category, classes = I(class(e)),
                           message = .condition_message(e))
    },
    warning = function(w) event$warnings <<- c(event$warnings, conditionMessage(w))
  )
}

.provision_cached <- function(report, packages, library) {
  if (is.null(report)) return(invisible(NULL))
  for (package in packages) {
    .provision_note(report, package, "cached",
                    .provision_installed(package, library, report$repositories))
  }
}

# TRUE for a source label naming a package repository rather than a remote
# (GitHub and other VCS, URL, local) or Bioconductor.
.provision_repository_source <- function(source) {
  if (is.null(source) || length(source) != 1L || is.na(source) || !nzchar(source)) {
    return(FALSE)
  }
  source <- tolower(source)
  remote <- c("github", "gitlab", "bitbucket", "git", "git2r", "xgit", "url", "local",
              "svn", "bioc", "bioconductor")
  !source %in% remote && !sub(" .*", "", source) %in% remote
}
.provision_compare <- function(expected, actual) {
  expected <- tolower(unlist(expected, use.names = FALSE))
  actual <- tolower(unlist(actual, use.names = FALSE))
  if (!length(actual)) return("missing")
  known <- !is.na(expected)
  if (any(known & !is.na(actual) & expected != actual)) return("different")
  if (!any(known) || any(known & is.na(actual))) return("unverified")
  "match"
}

# Enforce versions and commits on the native fallback. A verified cache
# alternative may satisfy an explicit cache preference for a repository pin.
.provision_exact_status <- function(result, prefer_cache = FALSE) {
  exact <- vapply(result$packages, function(row) {
    lock <- row$lockfile
    if (identical(row$outcome, "skipped") || is.null(lock)) return(TRUE)
    if (prefer_cache && identical(row$outcome, "cache_hit_alternative") && is.na(lock$commit) &&
        identical(row$usability$loadability, "loadable")) return(TRUE)
    after <- row$after
    !is.null(after) && !is.na(lock$version) && identical(after$version, lock$version) &&
      (is.na(lock$commit) || identical(tolower(after$commit), tolower(lock$commit)))
  }, logical(1))
  if (identical(result$status, "complete") && !all(exact)) result$status <- "partial"
  result
}

.provision_result <- function(report) {
  packages <- unique(vapply(report$packages, `[[`, character(1), "package"))
  descriptions <- stats::setNames(lapply(packages, .provision_description, library = report$library), packages)
  present <- packages[!vapply(descriptions, is.null, FALSE)]
  inspection_errors <- list()
  compatible <- tryCatch(
    .cache_valid(present, report$libraries, on_error = function(pkg, e) {
      inspection_errors[[pkg]] <<- conditionMessage(e)
      NA
    }),
    error = function(e) {
      inspection_errors <<- structure(rep(list(conditionMessage(e)), length(present)),
                                      names = present)
      structure(rep(NA, length(present)), names = present)
    }
  )
  rows <- lapply(report$packages, function(row) {
    package <- row$package
    note <- report$notes[[package]]
    library <- report$library
    desc <- descriptions[[package]]
    after <- .provision_installed(package, library, report$repositories, desc)
    record <- report$input$Packages[[package]]
    evidence <- if (!is.null(record)) {
      .fidelity_package(record, desc, file.path(library, package), report$input)
    }
    events <- Filter(function(event) package %in% event$packages, report$events)
    primary <- Filter(function(event) event$library == library &&
                        event$backend != "renv-cache", events)
    last <- if (length(primary)) primary[[length(primary)]]
    if (isTRUE(note$pins_repaired)) last$error <- NULL
    error <- last$error$message
    fallback <- if (report$fallback != library &&
                    any(vapply(events, function(x) x$library == report$fallback,
                               logical(1)))) list(
      library = report$fallback, before = row$fallback_before,
      after = .provision_installed(package, report$fallback)
    )
    if (!is.null(note$candidate)) row$requested$version <- note$candidate
    repository_candidate <- if (report$operation == "update") {
      if (!is.null(note$candidate)) "available" else if (isTRUE(note$unavailable)) {
        "unavailable"
      } else "unverified"
    }
    # Repository labels (CRAN, a mirror, RSPM/P3M, r-universe) are one source
    # for an update: a different label on the installed record is not a
    # different source. The version check against the candidate still applies.
    compared <- row$requested
    if (report$operation == "update" && !is.null(after) &&
        .provision_repository_source(compared$source) &&
        .provision_repository_source(after$source)) {
      compared$source <- NA_character_
    }
    match <- .provision_compare(compared, after)
    if (report$operation != "restore" && match == "match" &&
        is.na(row$requested$version) && is.na(row$requested$commit)) {
      match <- "unverified"
    }
    before <- row$before
    if (report$operation == "update" && !is.null(before) && !is.null(after) &&
        .provision_repository_source(before$source) &&
        .provision_repository_source(after$source)) {
      # A reinstall under another repository label is not an update.
      before$source <- after$source
    }
    changed <- !is.null(before) && .provision_compare(before, after) == "different"
    retained <- !is.null(row$before) && !is.null(after) && !changed
    cache <- if (!is.null(note$cached) && identical(note$cached, after)) {
      switch(match, match = "cache_hit_exact", different = "cache_hit_alternative",
             "cache_hit_unverified")
    } else if (any(vapply(events, function(x) x$kind == "cache", logical(1)))) {
      "not_reused"
    } else {
      "not_attempted"
    }
    usable <- unname(compatible[package])
    dependency_status <- if (is.null(after)) {
      "missing"
    } else if (isTRUE(usable)) {
      "compatible"
    } else if (identical(usable, FALSE)) {
      "incompatible"
    } else {
      "unverified"
    }
    reason <- NULL

    outcome <- if (!is.null(note$skipped)) {
      reason <- note$skipped
      "skipped"
    } else if (!is.null(note$held_back)) {
      reason <- paste("Update held back:", note$held_back)
      "held_back"
    } else if (!is.null(note$rebuild_error)) {
      reason <- note$rebuild_error
      if (retained) "failed_retained" else "failed"
    } else if (!is.null(note$pin_error)) {
      reason <- note$pin_error
      if (retained) "failed_retained" else "failed"
    } else if (dependency_status == "incompatible") {
      reason <- "Missing or incompatible dependencies in the target library."
      "dependency_blocked"
    } else if (startsWith(cache, "cache_hit_")) {
      cache
    } else if (!is.null(note$blocked) &&
               (is.null(after) || (report$operation == "restore" && match != "match"))) {
      reason <- paste("Unavailable dependencies:", paste(note$blocked, collapse = ", "))
      "dependency_blocked"
    } else if (report$operation == "update" &&
               .provision_compare(compared["source"], after["source"]) == "different") {
      reason <- "Installed source differs from the update request."
      if (retained && !is.null(error)) "failed_retained" else "failed"
    } else if (!is.null(note$candidate) && !is.null(after) && !is.na(after$version) &&
               utils::compareVersion(after$version, note$candidate) < 0L) {
      reason <- if (!is.null(error)) error else "Installed version is older than the update candidate."
      if (retained && !is.null(error)) "failed_retained" else "failed"
    } else if (isTRUE(note$current) && retained) {
      "already_current"
    } else if (identical(repository_candidate, "unavailable") && is.null(error) &&
               !changed && (retained || is.null(after))) {
      reason <- "No candidate in the queried repository index."
      "update_unavailable"
    } else if (is.null(after) && grepl("^[[:alnum:]][[:alnum:].]*$", package)) {
      reason <- if (!is.null(error)) error else "Not installed in the target library."
      "missing"
    } else if (is.null(after)) {
      reason <- "Package name could not be determined."
      "unverified"
    } else if (report$operation == "restore" && match == "different") {
      reason <- if (!is.null(error)) error else "Installed metadata differs from the lockfile."
      if (retained && !is.null(error)) "failed_retained" else "failed"
    } else if (length(last$packages) == 1L && identical(last$error$category, "source_resolution")) {
      # A matching installed version cannot verify unresolved dependency pins.
      reason <- error
      if (retained) "failed_retained" else "failed"
    } else if (report$operation == "install" && match == "different") {
      reason <- if (!is.null(error)) error else "Installed metadata differs from the request."
      if (retained && !is.null(error)) "failed_retained" else "failed"
    } else if (is.na(after$version) ||
               (report$operation == "restore" && match == "unverified") ||
               (report$operation == "install" && match == "unverified" &&
                !all(is.na(unlist(row$requested))))) {
      reason <- "Installed metadata does not verify the request."
      "unverified"
    } else if (is.null(row$before)) {
      "installed"
    } else if (changed) {
      "updated"
    } else if (report$operation != "update" && (match == "match" ||
               (is.null(error) && identical(row$reference, package)))) {
      "already_satisfied"
    } else if (!is.null(error)) {
      reason <- error
      "failed_retained"
    } else {
      reason <- "No change or satisfaction of the request could be verified."
      "unverified"
    }

    list(package = package, reference = row$reference, requested = row$requested,
         library = library, before = row$before, after = after, fallback = fallback,
         request_match = match, repository_candidate = repository_candidate,
         lockfile = row$lock, lockfile_match = if (!is.null(row$lock)) {
           .provision_compare(row$lock, after)
         },
         outcome = outcome, reason = reason, cache = cache, policy_failure = note$policy_failure,
         fidelity = evidence,
         usability = list(dependencies = dependency_status, loadability = "unverified",
                          reason = inspection_errors[[package]]),
         attempts = length(events),
         attempt_ids = I(vapply(events, `[[`, character(1), "id")),
         backends = I(unique(vapply(events, `[[`, character(1), "backend"))))
  })
  rows <- .provision_probe_cached(rows, report$libraries)
  status <- .provision_status(rows)
  list(
    operation = report$operation, status = status, packages = rows,
    fidelity = list(r_version = list(locked = report$input$R$Version),
                    bioconductor = list(locked = report$input$Bioconductor$Version)),
    requested_backend = report$requested_backend,
    effective_backends = I(unique(vapply(report$events, `[[`, character(1), "backend"))),
    versions = list(
      renv = as.character(utils::packageVersion("renv")),
      pak = if (isNamespaceLoaded("pak")) as.character(getNamespaceVersion("pak"))
    ),
    attempts = length(report$events), attempt_log = report$events,
    elapsed = proc.time()[["elapsed"]] - report$started
  )
}

# Packages published from the cache by prefer_cache must load from the target
# libraries (dependencies are checked above); otherwise they are not complete.
.provision_probe_cached <- function(rows, libraries) {
  hits <- which(vapply(rows, function(row) {
    startsWith(row$cache, "cache_hit_") && identical(row$usability$dependencies, "compatible")
  }, logical(1)))
  if (!length(hits)) return(rows)
  usable <- .cache_usable(vapply(rows[hits], `[[`, "", "package"), libraries)
  for (i in hits) {
    loadable <- isTRUE(usable[[rows[[i]]$package]])
    rows[[i]]$usability$loadability <- if (loadable) "loadable" else "unloadable"
    if (!loadable) {
      rows[[i]]$outcome <- "dependency_blocked"
      rows[[i]]$reason <- "The cached package does not load from the target library."
    }
  }
  rows
}

.provision_status <- function(rows) {
  outcomes <- vapply(rows, `[[`, character(1), "outcome")
  # update_unavailable is only recorded when the repository index was read
  # successfully and has no candidate: the package is unchanged, not failed.
  success <- outcomes %in% c("substituted", "installed", "updated", "already_satisfied",
                             "already_current", "update_unavailable", "cache_hit_exact",
                             "cache_hit_alternative", "cache_hit_unverified")
  success <- success & vapply(rows, function(row) {
    row$usability$dependencies == "compatible" &&
      !identical(row$usability$loadability, "unloadable")
  }, logical(1))
  if (all(success | outcomes == "skipped")) {
    "complete"
  } else if (any(success)) {
    "partial"
  } else {
    "failed"
  }
}

# Fall back to the recorded comparison for older worker results.
.provision_evidence <- function(rows) {
  locked <- Filter(function(row) !is.null(row$lockfile) && !identical(row$outcome, "skipped"), rows)
  lapply(locked, function(row) {
    if (!is.null(row$fidelity)) return(row$fidelity)
    identity <- if (identical(row$outcome, "substituted") || identical(row$lockfile_match, "different")) {
      "different"
    } else "unverified"
    list(identity = identity, platform = "unverified")
  })
}

.provision_assess <- function(result, environment = result$status,
                              fidelity = NULL, snapshot = "skipped") {
  violated <- function(phase) {
    length(phase$policy_failures) || identical(phase$policy_compliance, "violated") ||
      any(vapply(phase[["packages"]], function(row) length(row$policy_failure) > 0L, FALSE))
  }
  failed <- violated(result) || any(vapply(result$phases, violated, FALSE))
  if (is.null(result$phases$verify)) {
    result$fidelity <- .fidelity_report(.provision_evidence(result$packages),
                                       result$fidelity$r_version$locked,
                                       result$fidelity$bioconductor$locked)
  }
  if (is.null(fidelity)) fidelity <- .fidelity_label(result$fidelity$package_identity)
  rules <- getOption("renvvv.package.policy")
  if (!is.null(rules)) result$policy_sources <- rules$sources
  result$environment_status <- environment
  result$lockfile_fidelity <- fidelity
  result$policy_compliance <- if (failed) "violated" else "compliant"
  result$snapshot_outcome <- snapshot
  if (failed) result$status <- "failed"
  result
}
