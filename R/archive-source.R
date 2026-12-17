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
    source <- list(Source = "Local", Path = path, Cacheable = cacheable, RemoteType = "standard",
                   RemoteRepos = origin, RemoteReposName = label)
    c(source, .policy_archive_fields(record))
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
  progress <- .strategy_timer()
  checked <- 0L
  pending <- names(plan$acquisition)[plan$acquisition %in% c("source", "binary")]
  for (pkg in setdiff(pending, c(plan$blocked, names(plan$reuse)))) {
    rec <- plan$records[[pkg]]
    record <- plan$requested[[pkg]]
    pinned <- .policy_archive_pinned(record)
    if (!warming && !verify_sources && !pinned) next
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
    if ((!verify_sources && !pinned) || plan$acquisition[[pkg]] != "source" ||
        .policy_git(record) || !is.null(rec$Path)) next
    if (pkg %in% names(plan$upgrades)) record <- rec
    origin <- plan$repo_of[[pkg]]
    valid <- function(desc, pkg, path) {
      identical(unname(desc["Package"]), pkg) && identical(unname(desc["Version"]), record$Version) &&
        (is.na(desc["RemoteRepos"]) || identical(.recovery_url(unname(desc["RemoteRepos"])), origin)) &&
        (is.na(desc["RemoteType"]) || desc["RemoteType"] %in% c("standard", "cran", "bioc"))
    }
    progress("Acquiring and verifying locked sources. Checked ", checked)
    checked <- checked + 1L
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

# An unversioned bioc:: request has no Repository field. renv can find a
# namesake on CRAN, so verify its origin against the selected Bioc mirrors.
.source_pin_repositories <- function(pin, repos) {
  if (identical(pin$Source, "Bioconductor")) {
    named <- names(repos) %in% c("BioCsoft", "BioCann", "BioCexp", "BioCworkflows", "BioCbooks")
    official <- grepl("^https://bioconductor[.]org/packages/[0-9]+[.][0-9]+/(bioc|data/annotation|data/experiment|workflows|books)/?$", repos)
    return(repos[union(which(named), which(official))])
  }
  if (!is.null(pin$Repository)) return(repos[tolower(names(repos)) == tolower(pin$Repository)])
  repos
}

.source_can_retrieve <- function() {
  "retrieve" %in% getNamespaceExports("renv") && "destdir" %in% names(formals(renv::retrieve))
}

# renv's older sequential installer passes every download through its
# override. Newer parallel installs need a separate retrieve and verify step.
.install_request <- function(args, pins = list()) {
  if (!identical(getOption("renvvv.provider.type"), "source")) {
    # Native rebuilds can overwrite a shared build with the same DESCRIPTION.
    # A named rebuild may target a dependency resolved inside renv.
    if (length(args$rebuild) && !isFALSE(args$rebuild)) {
      prior <- options(renv.config.cache.enabled = FALSE)
      on.exit(options(prior), add = TRUE)
    }
    return(do.call(renv::install, args))
  }
  # Native renv installation can restore site libraries the caller excluded.
  paths <- .libPaths()
  set_paths <- if ("include.site" %in% names(formals(.libPaths))) {
    function(x) .libPaths(x, include.site = FALSE)
  } else .libPaths
  on.exit(set_paths(paths), add = TRUE)
  if (!is.null(args$library)) set_paths(c(args$library, .Library))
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
  dependencies <- list()
  if (.source_can_retrieve()) {
    plan <- tryCatch(.source_requests(args, dir, repos, pins), error = function(e) {
      # Only translate the error for the specific missing path used to
      # block an unresolved Git pin. Native errors for other packages stand.
      for (pin in pins) {
        problem <- attr(pin, "renvvv.remote_error", exact = TRUE)
        if (!is.null(problem) && grepl(basename(pin$Path), conditionMessage(e), fixed = TRUE)) {
          e <- simpleError(problem)
          break
        }
      }
      attr(e, "renvvv.resolution_failed") <- TRUE
      stop(e)
    })
    args$packages <- plan$records
    dependencies <- plan$dependencies
    if (!length(args$packages)) return(invisible(list()))
    # The verified records already contain the requested dependencies.
    args$dependencies <- FALSE
    args[c("include", "exclude")] <- NULL
    # A concurrent writer can publish a different build with the same
    # DESCRIPTION hash. Keep our verified build when renv syncs the cache.
    # renv can still add unverified Remotes with dependencies = FALSE.
    install_options <- options(renv.cache.linkable = FALSE, renv.config.install.remotes = FALSE)
    on.exit(options(install_options), add = TRUE)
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
  install <- function() .with_backend("native", do.call(renv::install, args))
  if (!length(dependencies)) return(install())

  # Even after a build error, the target may hold a verified dependency
  # or a same-version namesake left behind by the failed install.
  library <- .provision_library(args$library)
  result <- tryCatch(install(), error = identity)
  failures <- .source_pin_failures(library, dependencies, repos)
  if (length(failures)) {
    e <- simpleError(paste(failures, collapse = "\n"))
    if (inherits(result, "error")) e$parent <- result
    attr(e, "renvvv.failed_pins") <- dependencies[names(failures)]
    attr(e, "renvvv.pin_repos") <- repos
    attr(e, "renvvv.install_attempted") <- TRUE
    attr(e, "renvvv.resolution_failed") <- TRUE
    stop(e)
  }
  if (inherits(result, "error")) stop(result)
  invisible(result)
}

.source_pin_failures <- function(library, pins, repos) {
  failures <- character()
  for (pkg in names(pins)) {
    path <- file.path(library, pkg, "DESCRIPTION")
    desc <- tryCatch(suppressWarnings(read.dcf(path)[1L, ]), error = function(e) NULL)
    problem <- tryCatch(.source_check_pin(desc, pkg, pins[[pkg]], repos), error = conditionMessage)
    if (!is.null(problem)) failures[pkg] <- problem
  }
  failures
}

# Match renv::retrieve() at the roots. Descendants always use strong fields.
.source_dependency_fields <- function(args) {
  fields <- args$dependencies
  if (is.null(fields)) fields <- renv::settings$package.dependency.fields(project = args$project)
  selected <- character()
  for (field in fields) {
    if (isFALSE(field)) next
    if (is.na(field) || identical(field, "strong")) {
      field <- .strong_fields
    } else if (isTRUE(field) || field %in% c("most", "all")) {
      field <- c(.strong_fields, "Suggests", if (field == "all") "Enhances")
    }
    selected <- union(selected, field)
  }
  selected
}

.source_requests <- function(args, dir, repos, pins = list()) {
  override <- getOption("renv.download.override")
  origins <- list()
  cache <- .recovery_cache_enabled(args$project)
  remotes <- Filter(function(pin) is.list(pin) && .policy_git(pin), pins)
  hosts <- unlist(lapply(remotes, `[[`, "RemoteHost"))
  check_url <- function(url, destfile = url) {
    candidates <- which(startsWith(url, paste0(repos, "/")))
    if (!length(candidates) && !(length(hosts) && any(startsWith(url, paste0("https://", hosts, "/"))))) {
      stop("Download outside selected repositories.")
    }
    if (length(candidates)) origins[[basename(destfile)]] <<- candidates[which.max(nchar(repos[candidates]))]
  }
  # renv adds Git credentials only after checking for a download override.
  headers <- getOption("renv.download.headers")
  old <- if (is.function(override) || !length(remotes)) {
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
  fields <- .source_dependency_fields(args)
  prior <- options(renv.settings.package.dependency.fields = fields)
  on.exit(options(prior), add = TRUE)
  specs <- as.list(args$packages)
  roots <- vapply(args$packages, .extract_pkg_name, "", USE.NAMES = FALSE)
  lockfile <- NULL
  if (length(pins)) {
    # An omitted root can still pin a dependency. retrieve() needs a path
    # to distinguish these records from the roots it should download.
    # Named pins apply to the entire batch, including individual retries.
    specs <- specs[!roots %in% names(pins)]
    lock <- renv::record(c(specs, unname(pins)), project = args$project,
                         lockfile = list(), enrich = FALSE)
    pins <- lock$Packages[names(pins)]
    lockfile <- file.path(dir, "requests.lock")
    renv::lockfile_write(lock, lockfile)
    specs <- roots
  }
  files <- suppressWarnings(renv::retrieve(specs, project = args$project, destdir = dir,
                                           lockfile = lockfile))
  if (!all(roots %in% names(files))) stop("Missing source archive.")
  if (isFALSE(args$dependencies)) files <- files[roots]
  warm <- if (!isFALSE(args$dependencies)) {
    Filter(function(pkg) any(file.exists(file.path(.libPaths(), pkg, "DESCRIPTION"))),
           setdiff(names(pins), names(files)))
  }
  needed <- character()
  records <- lapply(names(files), function(pkg) {
    path <- files[[pkg]]
    pin <- pins[[pkg]]
    git <- .policy_git(pin)
    if (git && dir.exists(path)) {
      src <- if (is.null(pin$RemoteSubdir)) path else file.path(path, pin$RemoteSubdir)
      desc <- read.dcf(file.path(src, "DESCRIPTION"))[1L, ]
      if (dir.exists(file.path(src, "Meta")) || !is.na(desc["Built"]) ||
          !identical(unname(desc["Package"]), pkg)) stop("Expected source for ", pkg)
    } else {
      desc <- .source_description(path, pkg, dir, remote = git, subdir = pin$RemoteSubdir)
      if (is.null(desc) || normalizePath(dirname(path), winslash = "/") != dir) {
        stop("Cannot verify source archive for ", pkg)
      }
    }
    if (length(warm)) {
      selected <- if (pkg %in% roots) fields else .strong_fields
      needed <<- union(needed, .recovery_hard_deps(desc[selected])$package)
    }
    # renv can replace a pin that conflicts with a client's requirements.
    version <- unname(desc["Version"])
    if (!is.null(pin$Version) && !identical(version, pin$Version)) {
      stop("Source pin version mismatch for ", pkg)
    }
    index <- origins[[basename(path)]]
    if (git) {
      pin$Cacheable <- FALSE
      if (dir.exists(path)) return(pin)
      if (!is.null(index) || !identical(basename(path), paste0(pkg, "_", pin$RemoteSha, ".tar.gz"))) {
        stop("Source commit mismatch for ", pkg)
      }
      pin$Source <- "Local"
      pin$Path <- path
      return(pin)
    }
    if (is.null(index) || identical(pin$Source, "Local") ||
        !repos[[index]] %in% .source_pin_repositories(pin, repos)) {
      stop("Cannot verify source repository for ", pkg)
    }
    if (!identical(basename(path), paste0(pkg, "_", version, ".tar.gz"))) {
      stop("Source archive version mismatch for ", pkg)
    }
    # A forced rebuild can overwrite another writer's build even if the
    # version directory is empty when we plan this install.
    cacheable <- cache && !.rebuild_requested(pkg, args$rebuild) &&
      all(.recovery_absent(file.path(renv::paths$cache(), pkg, version)))
    list(Package = pkg, Version = version, Source = "Local", Path = path,
         RemoteType = "standard", RemoteRepos = repos[[index]],
         RemoteReposName = names(repos)[index], Cacheable = cacheable)
  })

  # retrieve() omits installed dependencies and may match only name and version.
  # Follow their imports as well, without checking pins unrelated to this retry.
  seen <- c(names(files), "R", NA_character_)
  while (length(warm) && length(needed)) {
    pkg <- needed[[1L]]
    needed <- needed[-1L]
    if (pkg %in% seen) next
    seen <- c(seen, pkg)
    descriptions <- file.path(.libPaths(), pkg, "DESCRIPTION")
    path <- descriptions[file.exists(descriptions)][1L]
    if (is.na(path)) next
    desc <- read.dcf(path)[1L, ]
    needed <- union(needed, .policy_deps(desc)$package)
    if (!pkg %in% warm) next
    pin <- pins[[pkg]]
    .source_check_pin(desc, pkg, pin, repos)
    warm <- setdiff(warm, pkg)
  }
  # A pinned root may also be required by another root in the batch.
  retrieved <- intersect(names(pins), names(files))
  list(records = records, dependencies = pins[retrieved])
}

.source_check_pin <- function(desc, pkg, pin, repos) {
  if (is.null(desc)) stop("Cannot verify installed source dependency ", pkg)
  if (!is.null(pin$Version) && !identical(unname(desc["Version"]), pin$Version)) {
    stop("Installed source pin version mismatch for ", pkg)
  }
  matches <- if (.policy_git(pin)) {
    .policy_origin(desc, pin, NA_character_, NULL)
  } else {
    allowed <- .source_pin_repositories(pin, repos)
    !identical(pin$Source, "Local") &&
      any(vapply(allowed, function(url) .recovery_same_origin(desc, pkg, url), FALSE))
  }
  if (!matches) stop("Cannot verify installed source origin for ", pkg)
}
