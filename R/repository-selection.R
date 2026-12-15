# renv::restore resolves explicit repos before config and the lockfile. Resolve
# once, before considering an isolated process or looking for binary mirrors.
.repository_override <- function(repos = NULL) {
  if (isTRUE(getOption("renvvv.provision.keep_repos"))) return(NULL)
  if (is.null(repos)) repos <- renv::config$repos.override()
  if (!length(repos)) return(NULL)
  repos <- unlist(repos)
  if (!is.character(repos) || anyNA(repos) || any(!grepl("^(https?://[^/]+|file:///.)", repos)) ||
      any(grepl("://[^/]*@|[?#[:cntrl:]]", repos)) || anyNA(names(repos)) ||
      anyDuplicated(names(repos)[nzchar(names(repos))])) {
    stop("Use unique repository names and HTTP(S) or file URLs without embedded credentials, queries or fragments.",
         call. = FALSE)
  }
  .recovery_url(repos)
}

# A named mirror replaces a label, never an independent URL pin. Match an
# unnamed mirror by URL, or by the sole repository label if unambiguous.
.restore_repositories <- function(lock, repos = .repository_override(), skip = character()) {
  if (is.null(repos) || is.null(lock)) return(lock)
  locked <- .policy_repositories(lock)
  labels <- names(repos)
  if (is.null(labels)) labels <- rep("", length(repos))
  for (i in which(!nzchar(labels))) {
    label <- names(locked)[match(repos[i], locked)]
    if (!length(label) || is.na(label)) {
      label <- if (length(repos) == 1L && length(names(locked)) == 1L) names(locked) else "CRAN"
    }
    labels[i] <- label
  }
  if (anyDuplicated(labels)) stop("Supply a uniquely named mirror for each repository.", call. = FALSE)
  names(repos) <- labels
  # Some local installs lack a Repository field. Only infer it when the
  # sole named lock origin is unchanged and the record has no other pin.
  sole <- length(lock$R$Repositories) == 1L && length(locked) == 1L &&
    length(repos) == 1L && identical(unname(repos), unname(locked)) &&
    isTRUE(nzchar(names(lock$R$Repositories)))
  lock$R$Repositories <- as.list(repos)
  selected <- .policy_repositories(lock)
  requested <- .policy_pending(lock$Packages, skip)
  for (pkg in requested) {
    record <- lock$Packages[[pkg]]
    if (!isTRUE(record$Source %in% c("Repository", "Bioconductor")) ||
        .policy_git(record) || !is.null(record$Path)) next
    if (sole && identical(record$Source, "Repository") && is.null(record$Repository) &&
        !any(grepl("^Remote|^git_", names(record)))) {
      lock$Packages[[pkg]]$Repository <- record$Repository <- labels[[1L]]
    }
    origin <- .policy_record_repository(record, selected, lock$Bioconductor$Version)
    # Staged recovery never installs project renv. Keep its original repository
    # only for checking a local pin, e.g. after an explicit setup upgrade.
    if (pkg == "renv" && is.na(origin) && identical(record$Source, "Repository")) {
      if (!is.na(.policy_record_repository(record, locked))) {
        attr(lock$Packages$renv, "renvvv.pin_repos") <- locked
      }
      next
    }
    if (is.na(origin) || !origin %in% repos || !is.null(record$RemoteUrl)) {
      stop("Repository selection conflicts with a locked package origin. Supply the matching named ",
           "repository or remove the override after reviewing the lockfile.", call. = FALSE)
    }
  }
  lock
}

# Standard renv can resolve project renv itself, including as a dependency.
# Do not give that path an origin reserved for local validation.
.check_standard_pin <- function(lock) {
  pin <- lock$Packages[["renv"]]
  if (!identical(pin$Source, "Repository") || is.null(.repository_override())) return()
  origin <- .policy_record_repository(pin, .policy_repositories(lock))
  if (is.na(origin) || !origin %in% .repository_override() || !is.null(pin$RemoteUrl)) {
    stop("Standard restore cannot use the project renv pin with the selected repositories. ",
         "Supply the matching named repository or use staged recovery.", call. = FALSE)
  }
}

.provider_settings <- function(project = NULL) {
  setting <- function(key) {
    read <- renv::settings[[key]]
    if (is.function(read)) read(project = project)
  }
  ppm <- setting("ppm.enabled")
  if (is.null(ppm)) ppm <- renv::config$ppm.enabled()
  legacy <- Sys.getenv("RENV_PPM_ENABLED", Sys.getenv("RENV_RSPM_ENABLED"))
  # The isolated worker disables renv's own rewriting. Its planner receives
  # the delegating session's PPM decision without passing ambient URLs.
  if (isTRUE(getOption("renvvv.provision.keep_repos"))) {
    ppm <- getOption("renvvv.provision.ppm", ppm)
  } else if (nzchar(legacy)) ppm <- !tolower(legacy) %in% c("false", "f", "0", "no")
  list(ppm = isTRUE(ppm),
       ignored = .recovery_url(c(setting("ppm.ignored.urls"), getOption("renv.ppm.ignoredUrls"))),
       bioc = !identical(setting("bioconductor.enabled"), FALSE))
}

# On Linux pkgType = "source" is also the transport for binary repositories.
.provider_type <- function(type = NULL, os = Sys.info()[["sysname"]]) {
  if (is.null(type)) {
    type <- getOption("pkgType")
    if (os == "Linux" && identical(type, "source")) return(NULL)
  }
  if (identical(type, "source")) return("source")
  if (isTRUE(grepl("binary", type, fixed = TRUE))) return("binary")
  NULL
}

.provider_options <- function(args, staged = FALSE, packages = NULL, locked = FALSE) {
  settings <- .provider_settings(args$project)
  type <- .provider_type(args$type)
  # With a version pin renv falls back to a source archive even on native
  # binary platforms and with install.packages.check.source disabled.
  pinned <- locked || any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", packages))
  if (!staged && identical(type, "binary") && (pinned || .Platform$pkgType == "source")) {
    stop("Native installation can compile source during this binary-only request. ",
         "Use renv3_restore(binary_policy = 'exact', args_install = list(type = 'binary')) ",
         "with a lockfile and a compatible binary repository.", call. = FALSE)
  }
  repos <- .repository_override(args$repos)
  opts <- list(renvvv.provider.settings = settings, renvvv.provider.type = type)
  if (!is.null(args$type)) opts$pkgType <- args$type
  if (!is.null(repos)) {
    opts$repos <- opts$renv.config.repos.override <- repos
    opts$renv.bioconductor.repos <- repos[grep("^BioC", names(repos))]
  }
  # Native install(type = "source") removes PPM's Linux binary suffix.
  # With PPM disabled the same URL would silently deliver binaries.
  source <- identical(type, "source")
  if (!staged && source) {
    urls <- if (is.null(repos)) getOption("repos") else repos
    if (any(grepl("/bin/linux(/|$)", c(urls, packages))) ||
        (!settings$ppm && any(grepl("/__linux__/", urls)))) {
      stop("For source-only installs, supply a source repository URL.", call. = FALSE)
    }
  }
  if (!settings$ppm || (!is.null(repos) && !source)) {
    opts$renv.settings.ppm.enabled <- opts$renv.config.ppm.enabled <- FALSE
  }
  if (identical(type, "binary")) opts$install.packages.check.source <- "no"
  options(opts)
}
