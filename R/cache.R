#' List renv Cache Entries
#'
#' Lists the package versions in the renv installed-package cache
#' (`renv::paths$cache()`), for example to see which versions of a package
#' are already available offline. Nothing is changed.
#'
#' @param packages Character vector of package names, or `NULL` (default) for
#'   every package in the cache.
#'
#' @return A data frame with one row per cache entry and columns `package`,
#'   `version`, `hash`, `source` (the repository, remote such as
#'   `"github owner/repo"`, or `NA` when not recorded) and `path`. Entries whose
#'   `DESCRIPTION` cannot be read or does not match their location in the
#'   cache are omitted.
#'
#' @examples
#' \dontrun{
#' renv3_cache_list("cli")
#' }
#' @export
#' @rdname renvvv_cache_list
#' @aliases renvvv_cache_list
renv3_cache_list <- function(packages = NULL) {
  .check_renv()
  if (!is.null(packages) && (!is.character(packages) || anyNA(packages))) {
    stop("packages must be a character vector or NULL.")
  }
  caches <- renv::paths$cache()
  caches <- caches[nzchar(caches) & dir.exists(caches)]
  pattern <- if (is.null(packages)) "*" else unique(packages)
  paths <- unlist(lapply(caches, function(cache) {
    Sys.glob(file.path(cache, pattern, "*", "*", pattern))
  }), use.names = FALSE)
  rows <- lapply(paths, function(path) {
    hash <- basename(dirname(path))
    version <- basename(dirname(dirname(path)))
    package <- basename(path)
    file <- file.path(path, "DESCRIPTION")
    desc <- if (file.exists(file)) tryCatch(
      as.list(read.dcf(file)[1L, ]),
      error = function(e) NULL
    )
    if (!identical(desc$Package, package) ||
        !identical(basename(dirname(dirname(dirname(path)))), package) ||
        !identical(desc$Version, version)) {
      return(NULL)
    }
    source <- .cache_source_label(desc)
    data.frame(
      package = package, version = version, hash = hash,
      source = if (is.null(source)) NA_character_ else source,
      path = path, stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(data.frame(
      package = character(), version = character(), hash = character(),
      source = character(), path = character(), stringsAsFactors = FALSE
    ))
  }
  result <- do.call(rbind, rows)
  result <- result[order(result$package, numeric_version(result$version, strict = FALSE),
                         result$hash), , drop = FALSE]
  rownames(result) <- NULL
  result
}

#' @export
renvvv_cache_list <- renv3_cache_list

#' Purge renv Cache Entries Not Used by Lockfiles
#'
#' Removes every renv cache entry whose package version is not recorded in
#' any of the given lockfiles, for example to keep a shared cache to what a set
#' of projects needs. Entries are removed with `renv::purge()`, so projects
#' that link to a removed entry lose that package.
#'
#' A cache entry is kept when its package and version match a record in any
#' lockfile (whatever its build hash), or its package is listed in `keep`.
#' Nothing is removed if a lockfile is missing, cannot be read, records no
#' packages or has a record without a `Package` or `Version`, or if nothing
#' would be kept (no lockfile records and no `keep`, or no cache entry
#' matching them, so that every entry would be removed) unless `allow_empty =
#' TRUE`. A dry run only reports.
#'
#' @param lockfiles Character vector of paths to lockfiles whose recorded
#'   package versions are kept.
#' @param keep Character vector of package names whose cache entries are all
#'   kept, such as tools not recorded in the lockfiles.
#' @param dry_run Logical. If `TRUE`, report what would be removed without
#'   removing anything. Default is `FALSE`.
#' @param prompt Logical. Whether to ask for confirmation before removing
#'   entries. Default is `interactive()`.
#' @param allow_empty Logical. Whether to proceed when every cache entry would
#'   be removed. Default is `FALSE`.
#'
#' @return Invisibly, the `renv3_cache_list()` data frame with additional
#'   columns `status` (`kept`, `purged`, `would_purge` or `failed`), `reason`
#'   (`lockfile` or `keep` for kept entries, otherwise `NA`) and `error` (the
#'   message of a failed removal, otherwise `NA`).
#'
#' @examples
#' \dontrun{
#' # Show what is not needed by two projects' lockfiles
#' renv3_cache_purge(c("a/renv.lock", "b/renv.lock"), dry_run = TRUE)
#' }
#' @export
#' @rdname renvvv_cache_purge
#' @aliases renvvv_cache_purge
renv3_cache_purge <- function(lockfiles, keep = character(), dry_run = FALSE,
                               prompt = interactive(), allow_empty = FALSE) {
  .check_renv()
  .ensure_cli()
  if (!is.character(lockfiles) || anyNA(lockfiles)) {
    stop("lockfiles must be a character vector of paths.", call. = FALSE)
  }
  if (!is.character(keep) || anyNA(keep)) stop("keep must be a character vector.", call. = FALSE)
  # Validate everything before anything is removed.
  locked <- unlist(lapply(lockfiles, .cache_lockfile_versions), use.names = FALSE)
  if (!length(locked) && !length(keep) && !isTRUE(allow_empty)) {
    stop("Nothing would be kept: supply lockfiles or keep, or set allow_empty = TRUE ",
         "to remove every cache entry.", call. = FALSE)
  }

  entries <- renvvv_cache_list()
  in_lockfile <- paste0(entries$package, "@", entries$version) %in% locked
  entries$reason <- ifelse(in_lockfile, "lockfile",
                           ifelse(entries$package %in% keep, "keep", NA_character_))
  purge <- is.na(entries$reason)
  entries$status <- ifelse(purge, "would_purge", "kept")
  entries$error <- NA_character_
  cli::cli_alert_info(
    "{sum(!purge)} cache entr{?y/ies} kept, {sum(purge)} not used by the lockfiles."
  )
  if (!any(purge) || isTRUE(dry_run)) return(invisible(entries))
  if (all(purge) && !isTRUE(allow_empty)) {
    stop("Every cache entry would be removed: nothing in the cache matches the ",
         "lockfiles or keep. Set allow_empty = TRUE to remove them all.", call. = FALSE)
  }
  if (isTRUE(prompt) && interactive() &&
      !isTRUE(utils::askYesNo(sprintf("Remove %d cache entries?", sum(purge)),
                              default = FALSE))) {
    cli::cli_alert_info("No cache entries were removed.")
    return(invisible(entries))
  }
  for (i in which(purge)) {
    error <- tryCatch({
      renv::purge(entries$package[i], version = entries$version[i],
                  hash = entries$hash[i], prompt = FALSE)
      NULL
    }, error = function(e) conditionMessage(e))
    removed <- is.null(error) && !dir.exists(entries$path[i])
    entries$status[i] <- if (removed) "purged" else "failed"
    if (!removed) {
      entries$error[i] <- if (is.null(error)) "The entry is still present." else error
    }
  }
  failed <- entries$status == "failed"
  cli::cli_alert_success("Removed {sum(entries$status == 'purged')} cache entr{?y/ies}.")
  if (any(failed)) {
    cli::cli_alert_warning(
      "Could not remove {.val {paste0(entries$package[failed], '@', entries$version[failed])}}."
    )
  }
  invisible(entries)
}

#' @export
renvvv_cache_purge <- renv3_cache_purge

# "package@version" for every record of a keep-lockfile; an error for a
# missing, unreadable, empty or malformed lockfile.
.cache_lockfile_versions <- function(path) {
  if (!file.exists(path)) stop("Lockfile not found: ", path, call. = FALSE)
  records <- tryCatch(renv::lockfile_read(path)$Packages, error = function(e) {
    stop("Cannot read lockfile ", path, ": ", conditionMessage(e), call. = FALSE)
  })
  if (!is.list(records)) stop("Lockfile has no Packages list: ", path, call. = FALSE)
  if (!length(records)) stop("Lockfile records no packages: ", path, call. = FALSE)
  labels <- names(records)
  if (is.null(labels)) labels <- rep("", length(records))
  unlist(Map(function(record, label) {
    value <- vapply(c("Package", "Version"), function(name) {
      value <- if (is.list(record)) record[[name]]
      if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) {
        stop("Malformed record ", sQuote(label), " (", name, ") in lockfile: ", path,
             call. = FALSE)
      }
      value
    }, "")
    paste(value, collapse = "@")
  }, records, labels), use.names = FALSE)
}

# Newest cached version of each of `packages` and, recursively, of their
# cached hard dependencies (other than base packages): a named character
# vector of versions. Packages without a cache entry are omitted.
.cache_closure <- function(packages, constraints = NULL) {
  entries <- renvvv_cache_list()
  base <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
  versions <- character()
  queue <- unique(packages)
  while (length(queue)) {
    pkg <- queue[[1L]]
    queue <- queue[-1L]
    if (pkg %in% c(names(versions), base, constraints$retained)) next
    if (!is.null(constraints$allowed) && !pkg %in% constraints$allowed) next
    rows <- entries[entries$package == pkg, , drop = FALSE]
    if (!is.null(constraints$bounds[[pkg]])) {
      keep <- vapply(rows$version, .init_satisfies, logical(1), bounds = constraints$bounds[[pkg]])
      rows <- rows[keep, , drop = FALSE]
    }
    if (!nrow(rows)) next
    # order(): which.max() does not accept numeric_version on older R (<= 4.4).
    newest <- rows[order(numeric_version(rows$version, strict = FALSE), decreasing = TRUE)[1L], ]
    if (!length(newest$version) || is.na(newest$version)) next
    versions[[pkg]] <- newest$version
    queue <- c(queue, setdiff(.recovery_dep_names(newest$path), c(names(versions), base)))
  }
  versions
}

# Names of lockfile records whose locked version (and hash, when recorded) is
# in the renv cache, so that an ordinary restore links them from it.
.cache_locked_hits <- function(records) {
  if (!length(records)) return(character())
  entries <- renvvv_cache_list(names(records))
  names(records)[vapply(names(records), function(name) {
    record <- records[[name]]
    hit <- entries$package == name & entries$version %in% record$Version
    if (!is.null(record$Hash)) hit <- hit & entries$hash == record$Hash
    any(hit)
  }, logical(1))]
}
