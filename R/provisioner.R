# The cache-aware renv tested with pak 0.11.2 (renv's GitHub main; unreleased).
.renvvv_pak_renv_ref <- "1ca554e79ff7d075de9742ad777ce3f698098f6e"

# Verified on upstream main with the pak cache fix. Only this digest-pinned
# archive can skip live ancestry queries, which public runners may rate-limit.
.renvvv_pak_renv_sha256 <- "f09bb38279a3e4c5a45233c378235442654975ecc9abbc622960d097fd2ca8f1"

#' Select and Bootstrap an Isolated Provisioning Engine
#'
#' Use a verified installation from `tool_dir` if one is available. Otherwise
#' resolve a stable upstream release or an exact upstream revision, and install
#' it without changing the calling session or any project's renv installation.
#'
#' @param tool_dir Dedicated, trusted directory for provisioning engines.
#'   Completed installations are immutable and scoped to the running R platform
#'   and major/minor version. Share only with users you trust to install code.
#' @param ref `"stable"`, an exact release version (with or without `v`), or
#'   a full 40-character development commit reachable from upstream `main`.
#' @param backend `"native"` (default) or `"pak"`. Pak requires the upstream
#'   renv cache fix and the tested released pak 0.11.2. Other pak versions
#'   are not selected automatically.
#' @param pak_path Optional path to an isolated installation of the tested
#'   pak release. It is verified in a clean R process before use.
#' @param fallback_native Allow an explicitly reported native backend when pak
#'   is unsuitable. Never changes an explicitly pinned renv revision.
#' @param refresh Recheck upstream releases instead of reusing the cached stable
#'   selection. Exact pins are already immutable.
#' @param offline Only reuse an engine in `tool_dir`; do not contact upstream.
#'   This controls bootstrapping, not network access during project operations.
#'
#' @return A provisioning engine descriptor, including version, source, commit,
#'   requested policy and effective backend, for [renvvv::renv3_provision()].
#' @export
#' @rdname renvvv_provisioner
#' @aliases renvvv_provisioner
renv3_provisioner <- function(tool_dir, ref = "stable",
                              backend = c("native", "pak"),
                              fallback_native = FALSE, refresh = FALSE,
                              offline = FALSE, pak_path = NULL) {
  .provision_require("callr")
  backend <- match.arg(backend)
  if (!is.character(ref) || length(ref) != 1L || is.na(ref) ||
      !grepl("^(stable|v?[0-9]+\\.[0-9]+\\.[0-9]+|[a-f0-9]{40})$", ref)) {
    stop("ref must be 'stable', an exact release version, or a full commit SHA.")
  }
  ref <- sub("^v", "", ref)
  if (refresh && offline) stop("refresh and offline cannot be used together.")
  platform <- paste(R.version$platform, R.version$major,
                    strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = "-")
  store <- file.path(path.expand(tool_dir), platform)
  if (!offline) dir.create(store, recursive = TRUE, mode = "0700", showWarnings = FALSE)

  if (backend != "pak") pak_path <- NULL
  reason <- NULL
  if (backend == "pak") {
    pak_path <- .provision_r(.provision_load_pak, list(pak_path))
    if (is.null(pak_path)) {
      reason <- "released pak 0.11.2 is not available to the worker"
      if (!fallback_native) stop("Cannot use pak: ", reason, ".")
    }
  }

  # Only a fully installed, probed generation is ever published in the store.
  cached <- lapply(list.files(store, "^engine-", full.names = TRUE), function(path) {
    stamp <- tryCatch(readRDS(file.path(path, "engine.rds")), error = function(e) NULL)
    if (is.null(stamp) || !identical(stamp$ref, ref)) return(NULL)
    stamp$library <- normalizePath(path, winslash = "/", mustWork = TRUE)
    stamp
  })
  cached <- Filter(Negate(is.null), cached)
  if (length(cached)) {
    cached <- cached[order(numeric_version(vapply(cached, `[[`, "", "version")),
                           decreasing = TRUE)]
  }
  want_pak <- backend == "pak" && is.null(reason)
  reuse <- function(require_pak, checked = FALSE) {
    for (engine in cached) {
      if (require_pak && !isTRUE(engine$pak_cache)) next
      if (checked && !isTRUE(engine$pak_checked)) next
      probe <- tryCatch(.provision_r(.provision_probe, list(engine)),
                        error = function(e) FALSE)
      if (isTRUE(probe)) return(engine)
    }
    NULL
  }
  engine <- NULL
  if (!refresh || ref != "stable") {
    engine <- reuse(want_pak)
    # A cached stable decision also records whether a newer pak-capable
    # stable release was unavailable when it was resolved.
    if (is.null(engine) && want_pak && fallback_native) {
      engine <- reuse(FALSE, checked = !offline)
    }
  }
  if (is.null(engine)) {
    if (offline) stop("No verified compatible provisioner in ", store, " (offline).")
    if (!dir.exists(store)) stop("Cannot create provisioner directory: ", store)
    engine <- .provision_bootstrap(store, ref, want_pak, fallback_native)
  } else {
    .strategy("Reusing verified isolated renv ", engine$version, " from upstream commit ",
              engine$commit, ".")
  }
  if (want_pak && !engine$pak_cache) {
    reason <- "the selected renv does not contain the upstream pak cache fix"
  }
  engine$backend <- if (want_pak && is.null(reason)) "pak" else "native"
  if (!is.null(reason)) .strategy("Using native renv because ", reason, ".")
  engine$requested_backend <- backend
  engine$fallback_native <- fallback_native
  engine["fallback_reason"] <- list(reason)
  engine["pak_path"] <- list(if (engine$backend == "pak") pak_path)
  engine["pak_version"] <- list(if (engine$backend == "pak") "0.11.2")
  engine
}

#' @export
renvvv_provisioner <- renv3_provisioner

.provision_require <- function(package) {
  # A loaded renv project can hide site tools from .libPaths(). These paths
  # are used only to load the named provisioning tool.
  site <- strsplit(Sys.getenv("R_LIBS_SITE"), .Platform$path.sep, fixed = TRUE)[[1L]]
  if (!requireNamespace(package, quietly = TRUE, lib.loc = c(.libPaths(), site))) {
    stop("Isolated provisioning requires the '", package, "' package.")
  }
  invisible(getNamespaceInfo(asNamespace(package), "path"))
}

.provision_r <- function(fun, args = list(), show = FALSE, repos = getOption("repos"),
                         isolate_site = FALSE) {
  environment(fun) <- baseenv()
  env <- callr::rcmd_safe_env()
  if (identical(getOption("renv.config.cache.enabled"), FALSE)) {
    env[["RENV_CONFIG_CACHE_ENABLED"]] <- "FALSE"
  }
  if (isolate_site) {
    # R 4.0's .libPaths() cannot exclude .Library.site after startup.
    env[["R_LIBS_SITE"]] <- tempfile("renvvv-empty-site-")
  }
  result <- callr::r(function(fun, args, isolate_site, ncpus, progress, quiet, started, links, verify) {
    scratch <- tempfile("renvvv-worker-")
    if (!dir.create(scratch, mode = "0700")) stop("Unable to create a worker directory.")
    wd <- setwd(scratch)
    on.exit({
      setwd(wd)
      unlink(scratch, recursive = TRUE)
    })
    root <- Sys.getenv("RENV_PATHS_ROOT", unset = NA)
    paths <- grep("^RENV_(PATHS|CONFIG|SETTINGS)_", names(Sys.getenv()), value = TRUE)
    keep <- c("RENV_PATHS_CACHE", "RENV_PATHS_LOCKFILE",
              "RENV_PATHS_PREFIX", "RENV_PATHS_PREFIX_AUTO", "RENV_PATHS_PREFIX_OVERRIDE",
              "RENV_CONFIG_CACHE_SYMLINKS", "RENV_CONFIG_CACHE_ENABLED",
              "RENV_CONFIG_CONNECT_TIMEOUT", "RENV_CONFIG_CONNECT_RETRY",
              "RENV_CONFIG_INSTALL_VERBOSE")
    Sys.unsetenv(c(setdiff(paths, keep), "RENV_PROJECT", "R_LIBS",
                   if (!isolate_site) "R_LIBS_SITE",
                   "R_BIOC_VERSION", "RENV_PPM_ENABLED", "RENV_RSPM_ENABLED",
                   "RENV_CACHE_ACLS", "RENV_CACHE_USER", "RENV_CACHE_MODE",
                   "RENV_CACHE_VERSION", "RENV_LOG_FILE", "RENV_EXT_ENABLED"))
    Sys.setenv(RENV_PATHS_ROOT = file.path(scratch, "root"),
               RENV_PATHS_SANDBOX = file.path(scratch, "sandbox"))
    options(Ncpus = ncpus, renv.config.sandbox.enabled = FALSE, renv.config.cache.symlinks = links,
            renvvv.provision.original_root = root, renvvv.cli.progress = progress,
            renvvv.quiet = quiet, renvvv.strategy.started = started, renvvv.setup.verify = verify)
    tryCatch(list(value = do.call(fun, args)),
             error = function(e) list(error = conditionMessage(e)))
  }, list(fun, args, isolate_site, getOption("Ncpus"), getOption("renvvv.cli.progress"),
          .strategy_quiet(), getOption("renvvv.strategy.started"), getOption("renv.config.cache.symlinks"),
          isTRUE(getOption("renvvv.setup.verify"))),
  cmdargs = c("--vanilla", "--slave"), user_profile = FALSE,
  repos = repos, show = show, env = env)
  if (!is.null(result$error)) stop(result$error, call. = FALSE)
  result$value
}

.provision_load_pak <- function(path = NULL) {
  if (is.null(path)) path <- find.package("pak", quiet = TRUE)
  if (!length(path)) return(NULL)
  tryCatch({
    ns <- loadNamespace("pak", lib.loc = dirname(path))
    if (!identical(normalizePath(getNamespaceInfo(ns, "path"), winslash = "/"),
                   normalizePath(path, winslash = "/"))) return(NULL)
    if (!identical(as.character(getNamespaceVersion(ns)), "0.11.2")) return(NULL)
    desc <- read.dcf(file.path(path, "DESCRIPTION"))
    if ("RemoteType" %in% colnames(desc) &&
        !desc[1L, "RemoteType"] %in% c("standard", "repository")) return(NULL)
    normalizePath(path, winslash = "/", mustWork = TRUE)
  }, error = function(e) NULL)
}

.provision_probe <- function(engine) {
  ns <- loadNamespace("renv", lib.loc = engine$library)
  if (!identical(normalizePath(getNamespaceInfo(ns, "path"), winslash = "/"),
                 normalizePath(file.path(engine$library, "renv"), winslash = "/")) ||
      !identical(as.character(getNamespaceVersion(ns)), engine$version)) {
    stop("The worker did not load the selected renv installation.")
  }
  exports <- getNamespaceExports(ns)
  if (!all(c("load", "paths", "project", "install", "restore",
             "lockfile_read", "lockfile_write") %in% exports)) {
    stop("The selected renv lacks provisioning APIs.")
  }
  if (isTRUE(engine$pak_cache) &&
      !all(vapply(c("renv_pak_cache_synchronize", "renv_pak_restore_cache"),
                  exists, logical(1), envir = ns, mode = "function", inherits = FALSE))) {
    stop("The selected renv lacks the upstream pak cache implementation.")
  }
  TRUE
}

.provision_download <- function(url, path) {
  if (!identical(utils::download.file(url, path, mode = "wb", quiet = TRUE), 0L)) {
    stop("Could not download ", url)
  }
}

.provision_github <- function(path) {
  file <- tempfile()
  on.exit(unlink(file))
  tryCatch({
    .provision_download(paste0("https://api.github.com/repos/rstudio/renv/", path), file)
    jsonlite::fromJSON(file, simplifyVector = FALSE)
  }, error = function(e) {
    stop("Cannot resolve upstream renv metadata (", path, "). ",
         conditionMessage(e), ". Check GitHub availability or rate limits; ",
         "use offline = TRUE with an already verified engine.")
  })
}

.provision_ancestor <- function(ancestor, revision) {
  .provision_github(paste0("compare/", ancestor, "...", revision))$status %in%
    c("identical", "ahead")
}

.provision_releases <- function() {
  releases <- .provision_github("releases?per_page=100")
  tags <- vapply(Filter(function(x) !x$draft && !x$prerelease, releases),
                 `[[`, "", "tag_name")
  tags <- grep("^v[0-9]+\\.[0-9]+\\.[0-9]+$", tags, value = TRUE)
  tags[order(numeric_version(sub("^v", "", tags)), decreasing = TRUE)]
}

.provision_supports_r <- function(desc, version = getRversion()) {
  if (!"Depends" %in% names(desc)) return(TRUE)
  dependency <- trimws(strsplit(desc[["Depends"]], ",", fixed = TRUE)[[1L]])
  dependency <- grep("^R(\\s|\\(|$)", dependency, value = TRUE)
  all(vapply(dependency, function(dep) {
    if (dep == "R") return(TRUE)
    match <- regmatches(dep, regexec("^R\\s*\\(\\s*(>=|<=|==|>|<)\\s*([0-9.]+)\\s*\\)$",
                                     dep))[[1L]]
    if (!length(match)) return(FALSE)
    comparison <- utils::compareVersion(as.character(version), match[3L])
    switch(match[2L], ">=" = comparison >= 0L, "<=" = comparison <= 0L,
           "==" = comparison == 0L, ">" = comparison > 0L, "<" = comparison < 0L)
  }, logical(1)))
}

.provision_bootstrap <- function(store, ref, want_pak, fallback_native) {
  .provision_require("jsonlite")
  dev <- grepl("^[a-f0-9]{40}$", ref)
  pinned <- identical(ref, .renvvv_pak_renv_ref)
  if (dev && !pinned && !.provision_ancestor(ref, "main")) {
    stop("The pinned commit is not reachable from upstream renv main.")
  }
  if (!dev && ref != "stable") {
    release <- .provision_github(paste0("releases/tags/v", ref))
    if (!identical(release$tag_name, paste0("v", ref)) ||
        !identical(release$draft, FALSE) || !identical(release$prerelease, FALSE)) {
      stop("The requested renv version is not a stable upstream release: ", ref)
    }
  }
  candidates <- if (ref == "stable") .provision_releases() else if (dev) ref else paste0("v", ref)
  stage <- tempfile(".stage-", tmpdir = normalizePath(store, mustWork = TRUE))
  if (!dir.create(stage, mode = "0700")) stop("Unable to stage a provisioner installation.")
  on.exit(unlink(stage, recursive = TRUE))

  fix <- "e81c4feb6b9780b6206a3ab26fdd1aafb11bfaa1"
  selected <- NULL
  for (candidate in candidates) {
    if (!dev && numeric_version(sub("^v", "", candidate)) < "1.0.3") break
    if (!dev && want_pak && !is.null(selected) &&
        numeric_version(sub("^v", "", candidate)) <= "1.3.1") break
    if (!dev && want_pak && !fallback_native &&
        numeric_version(sub("^v", "", candidate)) <= "1.3.1") break
    commit <- if (dev) candidate else .provision_github(paste0("commits/", candidate))$sha
    if (length(commit) != 1L || !grepl("^[a-f0-9]{40}$", commit)) {
      stop("Cannot verify upstream renv revision: ", candidate)
    }
    pak_cache <- (dev || numeric_version(sub("^v", "", candidate)) > "1.3.1") &&
      (pinned || .provision_ancestor(fix, commit))
    if (want_pak && !pak_cache && (!fallback_native || !is.null(selected))) next

    source <- paste0("https://codeload.github.com/rstudio/renv/tar.gz/", commit)
    bundle <- file.path(stage, paste0("renv-", commit, ".tar.gz"))
    .strategy("Downloading isolated renv from upstream commit ", commit,
              if (pinned) " with pinned SHA-256 verification." else ".")
    .provision_download(source, bundle)
    if (pinned && !identical(.policy_sha256(bundle), .renvvv_pak_renv_sha256)) {
      stop("Cannot verify SHA-256 of the pinned provisioning renv.")
    }
    member <- paste0("renv-", commit, "/DESCRIPTION")
    tar <- unname(Sys.which("tar"))
    utils::untar(bundle, files = member, exdir = stage, tar = if (nzchar(tar)) tar else "internal")
    desc <- read.dcf(file.path(stage, member))[1L, ]
    if (!identical(unname(desc[["Package"]]), "renv") ||
        (!dev && !identical(desc[["Version"]], sub("^v", "", candidate)))) {
      stop("Upstream archive does not match ", candidate, ".")
    }
    if (!.provision_supports_r(desc) || numeric_version(desc[["Version"]]) < "1.0.3") next
    selected <- list(version = desc[["Version"]], ref = ref, commit = commit,
                     source = source, pak_cache = pak_cache, pak_checked = want_pak)
    archive <- bundle
    if (!want_pak || pak_cache || !identical(ref, "stable")) break
  }
  if (is.null(selected)) stop("No compatible upstream renv for ref ", ref,
                              if (want_pak) " with the pak cache fix" else "", ".")

  library <- file.path(stage, "library")
  dir.create(library)
  .provision_install_engine(archive, library)
  stamp <- selected
  selected$library <- library
  .provision_r(.provision_probe, list(selected))
  selected$library <- .provision_publish(library, store, stamp)
  selected
}

.provision_install_engine <- function(archive, library) {
  .provision_r(function(archive, library) {
    setwd(dirname(archive))
    utils::install.packages(archive, lib = library, repos = NULL, type = "source")
  }, list(archive, library), show = TRUE)
}

.provision_publish <- function(library, store, stamp) {
  saveRDS(stamp, file.path(library, "engine.rds"))
  published <- tempfile("engine-", tmpdir = normalizePath(store, mustWork = TRUE))
  if (!file.rename(library, published)) stop("Could not publish the verified provisioner.")
  normalizePath(published, winslash = "/", mustWork = TRUE)
}
