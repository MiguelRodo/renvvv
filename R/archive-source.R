# When a package is no longer in the current index (including R-version
# filtering), renv's archive fallback may cache a build with Repository: CRAN
# but no RemoteRepos URL. That label is not proof of origin. It is only a
# signal to try a fresh, exact archive from the locked mirror.
.policy_archive_retry <- function(record, origin, dir) {
  if (!identical(record$Source, "Repository") || !is.null(record$Path) ||
      any(grepl("^Remote(?!s$)|^git_", names(record), perl = TRUE)) ||
      !isTRUE(origin %in% c("https://cloud.r-project.org", "https://cran.r-project.org",
                            "https://cran.rstudio.com"))) return(NULL)
  unlabeled <- function(desc, pkg, path) {
    identical(unname(desc["Package"]), pkg) &&
      identical(unname(desc["Version"]), record$Version) &&
      identical(unname(desc["Repository"]), "CRAN") &&
      !any(grepl("^Remote(?!s$)", names(desc), perl = TRUE))
  }
  if (!length(.recovery_cache_entries(record, origin, unlabeled))) return(NULL)
  .policy_source_file(record, origin, dir, archive = TRUE, valid = unlabeled,
                      label = "CRAN", cacheable = FALSE)
}

# A Linux src/contrib URL can deliver a binary. Give renv the very same
# archive we inspected, including for repositories that change between reads.
.policy_source_file <- function(record, origin, dir, archive, valid, label, cacheable) {
  pkg <- record$Package
  file <- paste0(pkg, "_", record$Version, ".tar.gz")
  url <- if (archive) paste(origin, "src/contrib/Archive", pkg, file, sep = "/") else
    paste(origin, "src/contrib", file, sep = "/")
  tmp <- tempfile("source-", tmpdir = dir)
  if (!dir.create(tmp, mode = "0700")) stop("Cannot stage archived source.")
  path <- file.path(tmp, file)
  tryCatch({
    if (suppressWarnings(.policy_archive_download(url, path)) != 0L) return(NULL)
    if (!is.null(record$SHA256) && !identical(.policy_sha256(path), tolower(record$SHA256))) {
      stop("SHA256 checksum mismatch for ", pkg)
    }
    if (!is.null(record$MD5sum) && !identical(unname(tools::md5sum(path)), tolower(record$MD5sum))) {
      stop("MD5 checksum mismatch for ", pkg)
    }
    desc <- .source_description(path, pkg, tmp)
    if (is.null(desc) || !valid(desc, pkg, NULL)) return(NULL)
    list(Source = "Local", Path = path, Cacheable = cacheable, RemoteType = "standard",
         RemoteRepos = origin, RemoteReposName = label)
  }, error = function(e) {
    if (.recovery_fatal(e)) stop(e)
    cli::cli_alert_info("Cannot verify archived source for {pkg}.")
    NULL
  })
}

.source_description <- function(path, pkg, tmp) {
  member <- paste0(pkg, "/DESCRIPTION")
  files <- utils::untar(path, list = TRUE, tar = "internal")
  if (sum(files == member) != 1L || any(grepl("^[^/]+/Meta(/|$)", files))) return(NULL)
  utils::untar(path, files = member, exdir = tmp, tar = "internal")
  desc <- read.dcf(file.path(tmp, member))[1L, ]
  if (identical(unname(desc["Package"]), pkg) && is.na(desc["Built"])) desc
}

.policy_archive_download <- function(url, path, override = getOption("renv.download.override")) {
  # As in renv, a download override owns authentication. Otherwise resolve
  # headers separately for each URL, including the archive fallback.
  headers <- getOption("renv.download.headers")
  tryCatch({
    if (is.function(override)) {
      override(url = url, destfile = path, quiet = TRUE, mode = "wb", headers = NULL)
      return(if (file.exists(path)) 0L else 1L)
    }
    if (!is.null(headers)) {
      headers <- headers(url)
      if (is.list(headers)) headers <- unlist(headers, recursive = FALSE)
      if (length(headers) && (!is.character(headers) || is.null(names(headers)) ||
                              anyNA(names(headers)) || any(!nzchar(names(headers))))) {
        stop("Invalid renv.download.headers response.")
      }
    }
    utils::download.file(url, path, mode = "wb", quiet = TRUE, headers = headers)
  }, error = function(e) {
    # Hook errors can contain authorization headers or signed URLs.
    if (.recovery_fatal(e)) stop("Package download failed an integrity check or access is denied.",
                                 call. = FALSE)
    1L
  })
}

# renv 1.3.1 consults public crandb for archived pins even when disabled.
# Resolve restricted requests locally before handing the graph to renv.
.policy_prepare_archives <- function(plan, dir, warming, verify_sources) {
  if (!warming && !verify_sources) return(plan)
  pending <- names(plan$acquisition)[plan$acquisition %in% c("source", "binary")]
  for (pkg in setdiff(pending, c(plan$blocked, names(plan$reuse)))) {
    rec <- plan$records[[pkg]]
    # No verified cache entry was selected. A build with the same version
    # may belong to a different origin or have failed validation.
    if (renv::config$cache.enabled() &&
        length(Sys.glob(file.path(renv::paths$cache(), pkg, rec$Version, "*", pkg)))) {
      plan$records[[pkg]]$Cacheable <- FALSE
    }
    cacheable <- !isFALSE(plan$records[[pkg]]$Cacheable)
    if (warming && !cacheable) {
      plan$acquisition[pkg] <- "unknown"
      plan$blocked <- union(plan$blocked, pkg)
      next
    }
    record <- plan$requested[[pkg]]
    if (!verify_sources || plan$acquisition[[pkg]] != "source" ||
        .policy_git(record) || !is.null(rec$Path)) next
    origin <- plan$repo_of[[pkg]]
    valid <- function(desc, pkg, path) {
      identical(unname(desc["Package"]), pkg) && identical(unname(desc["Version"]), record$Version) &&
        (is.na(desc["RemoteRepos"]) || identical(.recovery_url(unname(desc["RemoteRepos"])), origin)) &&
        (is.na(desc["RemoteType"]) || desc["RemoteType"] %in% c("standard", "cran", "bioc"))
    }
    for (archive in c(FALSE, TRUE)) {
      source <- .policy_source_file(record, origin, dir, archive, valid, origin, cacheable)
      if (!is.null(source)) break
    }
    if (is.null(source)) {
      plan$acquisition[pkg] <- "unknown"
      plan$blocked <- union(plan$blocked, pkg)
    } else {
      plan$records[[pkg]][names(source)] <- source
    }
  }
  plan
}

# A plain src/contrib can serve prebuilt Linux packages. Retrieve the graph
# without installing it, then give renv only the files we actually checked.
.install_request <- function(args) {
  if (!identical(getOption("renvvv.provider.type"), "source")) {
    return(do.call(renv::install, args))
  }
  dir <- tempfile("renvvv-source-")
  if (!dir.create(dir, mode = "0700")) stop("Cannot stage source packages.")
  on.exit(.recovery_cleanup(dir), add = TRUE)
  repos <- sub("/__linux__/[^/]+/", "/", getOption("repos"))
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  repos <- sub("/+$", "", repos)
  override <- getOption("renv.download.override")
  origins <- list()
  download <- function(url, destfile, ...) {
    candidates <- which(startsWith(url, paste0(repos, "/")))
    if (!length(candidates)) stop("Download outside selected repositories.")
    index <- candidates[which.max(nchar(repos[candidates]))]
    status <- .policy_archive_download(url, destfile, override)
    if (status != 0L) stop("Source download failed.")
    origins[[basename(destfile)]] <<- index
    status
  }
  old <- options(repos = repos, renv.config.repos.override = repos, pkgType = "source",
                 renv.config.ppm.enabled = FALSE, renv.settings.ppm.enabled = FALSE,
                 renv.config.crandb.enabled = FALSE, renv.download.override = download,
                 renv.verbose = FALSE)
  on.exit(options(old), add = TRUE)
  paths <- .libPaths()
  on.exit(.libPaths(paths), add = TRUE)
  .libPaths(c(args$library, .Library), include.site = FALSE)
  files <- suppressWarnings(renv::retrieve(args$packages, project = args$project, destdir = dir))
  roots <- vapply(args$packages, .extract_pkg_name, "")
  if (!all(roots %in% names(files))) stop("Missing source archive.")
  if (isFALSE(args$dependencies)) files <- files[roots]
  files <- files[!names(files) %in% args$exclude]
  args$packages <- lapply(names(files), function(pkg) {
    path <- files[[pkg]]
    desc <- .source_description(path, pkg, dir)
    index <- origins[[basename(path)]]
    if (is.null(desc) || is.null(index)) stop("Cannot verify source archive for ", pkg)
    list(Package = pkg, Version = unname(desc["Version"]), Source = "Local", Path = path,
         RemoteType = "standard", RemoteRepos = repos[[index]],
         RemoteReposName = names(repos)[index], Cacheable = FALSE)
  })
  args$dependencies <- FALSE
  .with_backend("native", do.call(renv::install, args))
}
