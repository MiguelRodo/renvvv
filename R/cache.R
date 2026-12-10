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
#' renvvv_cache_list("cli")
#' }
#' @export
renvvv_cache_list <- function(packages = NULL) {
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

#' Purge renv Cache Entries Not Used by Lockfiles
#'
#' Removes every renv cache entry whose package version is not recorded in
#' any of the given lockfiles, for example to keep a shared cache to what a set
#' of projects needs. Entries are removed with `renv::purge()`, so projects
#' that link to a removed entry lose that package.
#'
#' A cache entry is kept when its package and version match a record in any
#' lockfile (whatever its build hash), or its package is listed in `keep`.
#' Nothing is removed if a lockfile cannot be read.
#'
#' @param lockfiles Character vector of paths to lockfiles whose recorded
#'   package versions are kept. At least one is required.
#' @param keep Character vector of package names whose cache entries are all
#'   kept, such as tools not recorded in the lockfiles.
#' @param dry_run Logical. If `TRUE`, report what would be removed without
#'   removing anything. Default is `FALSE`.
#' @param prompt Logical. Whether to ask for confirmation before removing
#'   entries. Default is `interactive()`.
#'
#' @return Invisibly, the `renvvv_cache_list()` data frame with additional
#'   columns `status` (`kept`, `purged`, `would_purge` or `failed`), `reason`
#'   (`lockfile` or `keep` for kept entries, otherwise `NA`) and `error` (the
#'   message of a failed removal, otherwise `NA`).
#'
#' @examples
#' \dontrun{
#' # Show what is not needed by two projects' lockfiles
#' renvvv_cache_purge(c("a/renv.lock", "b/renv.lock"), dry_run = TRUE)
#' }
#' @export
renvvv_cache_purge <- function(lockfiles, keep = character(), dry_run = FALSE,
                               prompt = interactive()) {
  .check_renv()
  .ensure_cli()
  if (!is.character(lockfiles) || !length(lockfiles) || anyNA(lockfiles)) {
    stop("Supply at least one lockfile path.")
  }
  if (!is.character(keep) || anyNA(keep)) stop("keep must be a character vector.")
  locked <- unlist(lapply(lockfiles, function(path) {
    if (!file.exists(path)) stop("Lockfile not found: ", path, call. = FALSE)
    records <- renv::lockfile_read(path)$Packages
    vapply(names(records), function(name) {
      paste0(name, "@", records[[name]]$Version)
    }, character(1), USE.NAMES = FALSE)
  }), use.names = FALSE)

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
