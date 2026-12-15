#' Install one approved GitHub Release binary
#'
#' Trust the catalogue publisher as you would trust a package repository.
#' Requires jsonlite. Only the selected Linux binary is installed. Install
#' prerequisites separately. The project lockfile is not changed.
#' A subsequent `renv::snapshot()` records the versioned release asset URL.
#' Native `renv::restore()` can download that binary again on a compatible
#' target. It does not repeat catalogue compatibility or SHA256 checks.
#' Use immutable release assets and retain the catalogue for verification.
#' The installed DESCRIPTION retains the upstream X-Binary provenance.
#'
#' @param package Exact `"Name@version"` or explicit `"Name@latest"` for the newest
#'   approved compatible binary. No prompts or source fallback.
#' @inheritParams renv3_github_release_binaries
#' @param catalogue An explicitly trusted schema 1 JSON file or HTTPS URL.
#' @param library Existing writable installation library.
#' @return The verified asset record, invisibly.
#' @examples
#' \dontrun{
#' renv3_install_github_release_binary("examplePkg@1.0", repo = "example/binaries")
#' }
#' @export
#' @rdname renvvv_install_github_release_binary
#' @aliases renvvv_install_github_release_binary
renv3_install_github_release_binary <- function(package, repo = NULL, catalogue = NULL,
                                                  library = .libPaths()[1L]) {
  if (!is.character(package) || length(package) != 1L || is.na(package) ||
      !grepl("^[A-Za-z][A-Za-z0-9.]*@(latest|[0-9]+([.-][0-9]+)+)$", package))
    stop("Supply one exact Name@version or explicit Name@latest.")
  if (length(library) != 1L || !dir.exists(library) || file.access(library, 3L) != 0L)
    stop("Expected a writable library.")
  if (!"lock" %in% names(formals(renv::install))) stop("Update renv for explicit lock control.")
  parts <- strsplit(package, "@", fixed = TRUE)[[1L]]
  version <- if (parts[2L] != "latest") parts[2L]
  .strategy_start("Install release binary", NULL, library, NULL,
    if (is.null(version)) "Select the latest matching release." else "Require the exact release.",
    " Verify the binary before installation. Skip dependencies and leave the lockfile unchanged.")
  asset <- .release_select(.release_catalogue(catalogue, repo), parts[1L], version)
  dir <- .release_directory()
  on.exit(.recovery_cleanup(dir))
  path <- .release_fetch(asset, dir)
  # Path is only the transport. Installing the filename as a reference would
  # make renv record a Local source that disappears when staging is cleaned up.
  record <- list(Package = asset$package, Version = asset$version, Source = "URL",
                 Path = path, RemoteType = "url", RemoteUrl = asset$url,
                 RemotePkgRef = paste0("url::", asset$url))
  old <- options(renv.config.pak.enabled = FALSE, renv.config.install.shortcuts = FALSE,
                 renv.config.auto.snapshot = FALSE)
  on.exit(options(old), add = TRUE)
  renv::install(stats::setNames(list(record), asset$package), library = library,
                dependencies = FALSE, prompt = FALSE, rebuild = TRUE,
                transactional = TRUE, lock = FALSE)
  desc <- read.dcf(file.path(library, parts[1L], "DESCRIPTION"))[1L, ]
  if (!identical(unname(desc["Version"]), asset$version) ||
      !identical(unname(desc["RemoteType"]), "url") ||
      !identical(unname(desc["RemoteUrl"]), asset$url) ||
      !identical(unname(desc["X-Binary-Source-SHA256"]), asset$source_sha256))
    stop("Installed package does not match the selected release.")
  .strategy("Installed and verified the release version, origin and source checksum.")
  invisible(asset)
}

.release_directory <- function() {
  path <- tempfile("release-")
  if (!dir.create(path, mode = "0700")) stop("Cannot create private release staging directory.")
  path
}

.release_origin <- function(record, lock) {
  if (.policy_git(record)) {
    return(sub("[.]git$", "", if (!is.null(record$RemoteUrl)) record$RemoteUrl else
      paste0("https://github.com/", record$RemoteUsername, "/", record$RemoteRepo)))
  }
  if (identical(record$Source, "Bioconductor"))
    return(paste0("https://bioconductor.org/packages/", lock$Bioconductor$Version, "/bioc"))
  .recovery_record_repository(record, unlist(lock$R$Repositories))
}

# One repository per lock keeps multiple versions and conflicting pins separate.
.release_repository <- function(lock, assets, directory, downloads) {
  selected <- list()
  origins <- character()
  for (pkg in setdiff(names(lock$Packages), "renv")) {
    record <- lock$Packages[[pkg]]
    origin <- .release_origin(record, lock)
    if (is.na(origin)) next
    if (identical(record$Source, "Repository")) record$Repository <- origin
    asset <- .release_select(assets, pkg, record$Version, record, optional = TRUE)
    if (is.null(asset) || !identical(asset$bioc, lock$Bioconductor$Version)) next
    selected[[pkg]] <- asset
    origins[pkg] <- origin
  }
  if (!length(selected)) return(NULL)
  contrib <- file.path(directory, "src", "contrib")
  if (!dir.create(contrib, recursive = TRUE)) stop("Cannot create release repository.")
  for (asset in selected) {
    key <- asset$sha256
    if (is.null(downloads[[key]])) {
      dest <- file.path(dirname(directory), key)
      if (!dir.create(dest)) stop("Cannot stage release.")
      downloads[[key]] <- list(asset = asset, path = .release_fetch(asset, dest))
    }
    entry <- downloads[[key]]
    if (!identical(entry$asset, asset) || !file.copy(entry$path, contrib))
      stop("Conflicting release metadata or failed copy.")
  }
  tools::write_PACKAGES(contrib, type = "source", fields = "Built")
  db <- readRDS(file.path(contrib, "PACKAGES.rds"))
  pkgs <- db[, "Package"]
  if (!setequal(pkgs, names(selected))) stop("Incomplete release index.")
  db <- cbind(db, BinaryOrigin = unname(origins[pkgs]), Platform = R.version$platform,
              SHA256 = unname(vapply(selected[pkgs], `[[`, "", "sha256")))
  saveRDS(db, file.path(contrib, "PACKAGES.rds"))
  write.dcf(db, file.path(contrib, "PACKAGES"))
  con <- gzfile(file.path(contrib, "PACKAGES.gz"), "wt")
  tryCatch(write.dcf(db, con), finally = close(con))
  url <- paste0("file://", directory)
  provider <- .binary_providers(character(), bioc = NA_character_, extra = url)
  list(assets = selected, provider = provider, origins = origins)
}

#' Warm an image cache with approved release binaries for exact locks
#'
#' Only compatible locked records are fetched. Other packages follow the
#' usual exact prewarm policy, which may require source builds. Inspect each
#' result before committing a layer. No lockfiles or projects are rewritten.
#' @param lockfiles Paths to one or more existing lockfiles.
#' @inheritParams renv3_install_github_release_binary
#' @param cache Writable cache directory for the image build.
#' @param relaxed Try compatible newer binaries for unresolved packages after
#'   exact warming. Defaults to true. Set RENVVV_PREWARM_RELAXED=false to opt out.
#' @return Invisibly, a list of per-lock results and selected asset records.
#' @examples
#' \dontrun{
#' renv3_prewarm_github_release_binaries("renv.lock", "releases.json", "/renv/cache")
#' }
#' @export
#' @rdname renvvv_prewarm_github_release_binaries
#' @aliases renvvv_prewarm_github_release_binaries
renv3_prewarm_github_release_binaries <- function(lockfiles, catalogue = NULL, cache,
                                                    relaxed = NULL) {
  if (is.null(relaxed)) {
    value <- tolower(Sys.getenv("RENVVV_PREWARM_RELAXED", "true"))
    if (!value %in% c("true", "false")) stop("RENVVV_PREWARM_RELAXED must be true or false.")
    relaxed <- value == "true"
  }
  if (!is.logical(relaxed) || length(relaxed) != 1L || is.na(relaxed))
    stop("relaxed must be TRUE or FALSE.")
  if (!is.character(lockfiles) || !length(lockfiles) || !all(file.exists(lockfiles)))
    stop("Supply existing lockfile paths.")
  if (!is.character(cache) || length(cache) != 1L || is.na(cache) || !nzchar(cache) ||
      grepl(.Platform$path.sep, cache, fixed = TRUE)) stop("Supply one cache directory.")
  .strategy("Prewarm the image cache without changing lockfiles.",
            if (!is.null(catalogue)) " Use catalogue binaries only for exact pins.")
  assets <- if (is.null(catalogue)) list() else .release_catalogue(catalogue)
  dir <- .release_directory()
  on.exit(.recovery_cleanup(dir))
  if (!dir.exists(cache)) dir.create(cache, recursive = TRUE)
  if (!dir.exists(cache) || file.access(cache, 3L) != 0L) stop("Cannot write image cache.")
  previous <- Sys.getenv("RENV_PATHS_CACHE", unset = NA_character_)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_CACHE") else
    Sys.setenv(RENV_PATHS_CACHE = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_CACHE = normalizePath(cache))
  downloads <- new.env(parent = emptyenv())
  passes <- lapply(seq_along(lockfiles), function(i) {
    lock <- renv::lockfile_read(lockfiles[i])
    repo <- if (length(assets)) .release_repository(lock, assets, file.path(dir, i), downloads)
    old <- options(renvvv.release_provider = repo, renvvv.warm_missing = NULL)
    on.exit(options(old))
    first <- renvvv_prewarm(lock, backend = "native", project = dir, binary_policy = "exact")
    final <- first
    missing <- vapply(Filter(function(x) x$state == "missing", first$packages), `[[`, "", "package")
    if (relaxed && length(missing)) {
      # Only the original lock can select a release asset. The second pass
      # uses ordinary providers and cache entries, never a catalogue upgrade.
      .strategy("Retry cache misses with compatible newer binaries outside the catalogue.")
      options(renvvv.release_provider = NULL, renvvv.warm_missing = missing)
      final <- renvvv_prewarm(lock, backend = "native", project = dir,
                              binary_policy = "exact_or_newer")
    }
    list(exact = first, result = final)
  })
  .strategy("Image prewarm finished. Lockfiles processed ", length(passes),
            ". Release assets downloaded ", length(downloads), ".")
  invisible(list(exact = lapply(passes, `[[`, "exact"), results = lapply(passes, `[[`, "result"),
                 assets = lapply(as.list(downloads), `[[`, "asset")))
}

#' @export
renvvv_install_github_release_binary <- renv3_install_github_release_binary

#' @export
renvvv_prewarm_github_release_binaries <- renv3_prewarm_github_release_binaries
