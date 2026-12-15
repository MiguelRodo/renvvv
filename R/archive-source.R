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

.source_description <- function(path, pkg, tmp, remote = FALSE, subdir = NULL) {
  if (!is.null(subdir) && !isTRUE(grepl(
    "^[A-Za-z0-9_-][A-Za-z0-9_.-]*(/[A-Za-z0-9_-][A-Za-z0-9_.-]*)*$", subdir
  ))) return(NULL)
  files <- utils::untar(path, list = TRUE, tar = "internal")
  prefix <- if (is.null(subdir)) "" else paste0(subdir, "/")
  relative <- sub("^[A-Za-z0-9_.-]+/", "", files)
  member <- files[relative != files & relative == paste0(prefix, "DESCRIPTION")]
  if (length(member) != 1L || sub("/.*", "", member) %in% c(".", "..") ||
      (!remote && dirname(member) != pkg) || any(relative == paste0(prefix, "Meta")) ||
      any(startsWith(relative, paste0(prefix, "Meta/")))) return(NULL)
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

# renv's older sequential installer passes every download through its
# override. Newer parallel installs need a separate retrieve and verify step.
.install_request <- function(args, pins = character()) {
  if (!identical(getOption("renvvv.provider.type"), "source")) {
    return(do.call(renv::install, args))
  }
  dir <- tempfile("renvvv-source-")
  if (!dir.create(dir, mode = "0700")) stop("Cannot stage source packages.")
  on.exit(.recovery_cleanup(dir), add = TRUE)
  dir <- normalizePath(dir, winslash = "/")
  # Avoid picking up an unverified same-name download from a prior install.
  source <- Sys.getenv("RENV_PATHS_SOURCE", unset = NA_character_)
  on.exit(if (is.na(source)) Sys.unsetenv("RENV_PATHS_SOURCE") else
    Sys.setenv(RENV_PATHS_SOURCE = source), add = TRUE)
  Sys.setenv(RENV_PATHS_SOURCE = file.path(dir, "source"))
  repos <- sub("/__linux__/[^/]+/", "/", getOption("repos"))
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  repos <- sub("/+$", "", repos)
  old <- options(repos = repos, renv.config.repos.override = repos, pkgType = "source",
                 renv.config.ppm.enabled = FALSE, renv.settings.ppm.enabled = FALSE,
                 renv.config.crandb.enabled = FALSE, renv.config.install.shortcuts = FALSE,
                 renv.verbose = FALSE)
  on.exit(options(old), add = TRUE)
  args$repos <- repos
  retrieve <- "retrieve" %in% getNamespaceExports("renv") &&
    "destdir" %in% names(formals(renv::retrieve))
  if (retrieve) {
    args$packages <- tryCatch(.source_requests(args, dir, repos, pins), error = function(e) {
      attr(e, "renvvv.resolution_failed") <- TRUE
      stop(e)
    })
    if (!length(args$packages)) return(invisible(list()))
    # The verified records already contain the requested dependencies.
    args$dependencies <- FALSE
    args[c("include", "exclude")] <- NULL
  } else {
    override <- getOption("renv.download.override")
    prior <- options(renv.config.cache.enabled = FALSE, renv.download.override = function(url, destfile, ...) {
      if (.policy_archive_download(url, destfile, override) != 0L) stop("Source download failed.")
      if (grepl("[.]tar[.]gz$", destfile)) {
        pkg <- sub("_.*", "", basename(destfile))
        if (is.null(.source_description(destfile, pkg, dir, remote = TRUE))) stop("Expected source for ", pkg)
      }
      0L
    })
    on.exit(options(prior), add = TRUE)
  }
  .with_backend("native", do.call(renv::install, args))
}

.source_requests <- function(args, dir, repos, pins = character()) {
  override <- getOption("renv.download.override")
  origins <- list()
  cache <- .recovery_cache_enabled(args$project)
  # Resolve Git remotes with native credentials, keeping the commit and
  # remote fields. Never treat a Git checkout as a repository package.
  git <- grepl("/", args$packages, fixed = TRUE)
  remotes <- if (any(git)) {
    renv::record(args$packages[git], lockfile = list(), project = args$project,
                 enrich = FALSE)$Packages
  }
  check_url <- function(url, destfile = url) {
    hosts <- unlist(lapply(remotes, function(rec) if (.policy_git(rec)) rec$RemoteHost))
    candidates <- which(startsWith(url, paste0(repos, "/")))
    if (!length(candidates) && !(length(hosts) && any(startsWith(url, paste0("https://", hosts, "/"))))) {
      stop("Download outside selected repositories.")
    }
    if (length(candidates)) origins[[basename(destfile)]] <<- candidates[which.max(nchar(repos[candidates]))]
  }
  # renv adds Git credentials only after checking for a download override.
  headers <- getOption("renv.download.headers")
  old <- if (is.function(override) || (!length(remotes) && !length(pins))) {
    options(renv.download.override = function(url, destfile, ...) {
      check_url(url, destfile)
      if (.policy_archive_download(url, destfile, override) != 0L) stop("Source download failed.")
      0L
    })
  } else {
    options(renv.download.headers = function(url) {
      check_url(url)
      if (!is.null(headers)) tryCatch(headers(url), error = function(e) {
        if (.recovery_fatal(e)) stop("Source download failed an integrity check or access is denied.")
        stop("Source headers failed.")
      })
    })
  }
  on.exit(options(old), add = TRUE)
  if (!is.null(args$dependencies)) {
    fields <- args$dependencies
    if (isTRUE(fields)) fields <- c("Depends", "Imports", "LinkingTo", "Suggests")
    if (identical(fields, NA) || identical(fields, "strong")) fields <- c("Depends", "Imports", "LinkingTo")
    if (isFALSE(fields)) fields <- character()
    prior <- options(renv.settings.package.dependency.fields = fields)
    on.exit(options(prior), add = TRUE)
  }
  paths <- .libPaths()
  set_paths <- if ("include.site" %in% names(formals(.libPaths))) {
    function(x) .libPaths(x, include.site = FALSE)
  } else .libPaths
  on.exit(set_paths(paths), add = TRUE)
  set_paths(c(args$library, .Library))
  specs <- c(as.list(args$packages[!git]), unname(remotes))
  roots <- c(vapply(args$packages[!git], .extract_pkg_name, ""), names(remotes))
  lockfile <- NULL
  if (length(pins)) {
    # An omitted root can still pin a dependency. retrieve() needs a path
    # to distinguish these records from the roots it should download.
    # Named Git pins already include the resolved record for selected roots.
    specs <- specs[!roots %in% names(pins)]
    lock <- renv::record(c(specs, unname(pins)), project = args$project,
                         lockfile = list(), enrich = FALSE)
    remotes <- Filter(.policy_git, lock$Packages)
    lockfile <- file.path(dir, "requests.lock")
    renv::lockfile_write(lock, lockfile)
    specs <- roots
  }
  files <- suppressWarnings(renv::retrieve(specs, project = args$project, destdir = dir,
                                           lockfile = lockfile))
  if (!all(roots %in% names(files))) stop("Missing source archive.")
  if (isFALSE(args$dependencies)) files <- files[roots]
  lapply(names(files), function(pkg) {
    path <- files[[pkg]]
    remote <- remotes[[pkg]]
    if (.policy_git(remote)) {
      remote$Cacheable <- FALSE
      if (dir.exists(path)) {
        if (dir.exists(file.path(path, "Meta"))) stop("Expected source for ", pkg)
        return(remote)
      }
      if (is.null(.source_description(path, pkg, dir, remote = TRUE, subdir = remote$RemoteSubdir))) {
        stop("Expected source for ", pkg)
      }
      remote$Source <- "Local"
      remote$Path <- path
      return(remote)
    }
    desc <- .source_description(path, pkg, dir)
    index <- origins[[basename(path)]]
    if (is.null(desc) || is.null(index) || normalizePath(dirname(path), winslash = "/") != dir) {
      stop("Cannot verify source archive for ", pkg)
    }
    if (!identical(basename(path), paste0(pkg, "_", desc["Version"], ".tar.gz"))) {
      stop("Source archive version mismatch for ", pkg)
    }
    # A forced rebuild can overwrite another writer's build even if the
    # version directory is empty when we plan this install.
    version <- unname(desc["Version"])
    rebuild <- isTRUE(args$rebuild) || pkg %in% args$rebuild
    cacheable <- cache && !rebuild &&
      all(.recovery_absent(file.path(renv::paths$cache(), pkg, version)))
    list(Package = pkg, Version = version, Source = "Local", Path = path,
         RemoteType = "standard", RemoteRepos = repos[[index]],
         RemoteReposName = names(repos)[index], Cacheable = cacheable)
  })
}
