# Backend selection shared by all operations. `backend = NULL` keeps the legacy
# `use_pak` behaviour (inherit the session's renv configuration unless
# `use_pak = TRUE`). An explicit backend is scoped to the call: the option and
# environment variable are set and restored on exit; startup files and
# project settings are never written.

.backend_args <- function(backend, use_pak, use_pak_supplied) {
  if (is.null(backend)) return(NULL)
  if (use_pak_supplied) stop("Supply either backend or use_pak, not both.", call. = FALSE)
  if (!is.character(backend) || length(backend) != 1L ||
      !backend %in% c("auto", "pak", "native")) {
    stop("backend must be one of \"auto\", \"pak\" or \"native\".", call. = FALSE)
  }
  backend
}

# Why pak cannot be used in this session, or NULL. Both "auto" and "pak" need
# the tested pak release and a renv whose pak backend keeps the renv
# installed-package cache (rstudio/renv#2518; on renv's GitHub main, not yet
# released), so neither silently bypasses the cache. `renv_only` reports only
# the renv capability.
.backend_pak_problem <- function(renv_only = FALSE) {
  if (!renv_only && !requireNamespace("pak", quietly = TRUE)) return("pak is not installed")
  if (!renv_only && utils::packageVersion("pak") < "0.11.2") {
    return("the installed pak is older than the tested 0.11.2")
  }
  if (!exists("renv_pak_cache_synchronize", envir = asNamespace("renv"), inherits = FALSE)) {
    return(paste0("renv ", utils::packageVersion("renv"),
                  " lacks the pak installed-package cache integration"))
  }
  NULL
}

.backend_opted_out <- function() {
  option <- getOption("renv.config.pak.enabled")
  variable <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  identical(option, FALSE) ||
    (!is.na(variable) && tolower(variable) %in% c("false", "f", "0", "no"))
}

# list(requested, selected, reason). `packages` are the locked package names:
# a project pin of pak must not be satisfied by, or replace, the tool.
.backend_select <- function(backend, packages = character()) {
  reason <- if (backend == "native") {
    NULL
  } else if (backend == "auto" && (!is.null(.repository_override()) ||
                                    !is.null(getOption("renvvv.provider.type")) ||
                                    identical(getOption("renvvv.provider.settings")$bioc, FALSE))) {
    "repository or package type settings require native renv"
  } else if (backend == "auto" && .backend_opted_out()) {
    "pak is disabled by renv.config.pak.enabled or RENV_CONFIG_PAK_ENABLED"
  } else {
    .backend_pak_problem()
  }
  if (backend == "pak" && !is.null(reason)) {
    stop("backend = \"pak\" is unavailable: ", reason, ". Use backend = \"auto\" or ",
         "\"native\", or set options(renvvv.provision_renv = TRUE) to run with an ",
         "isolated cache-aware renv.", call. = FALSE)
  }
  selected <- if (backend == "native" || !is.null(reason)) "native" else "pak"
  selection <- list(requested = backend, selected = selected, reason = reason)
  .strategy_backend(selection)
  selection
}

.with_backend <- function(selected, code) {
  if (is.null(selected)) return(force(code))
  enabled <- identical(selected, "pak")
  old_option <- options(renv.config.pak.enabled = enabled)
  old_variable <- Sys.getenv("RENV_CONFIG_PAK_ENABLED", unset = NA)
  Sys.setenv(RENV_CONFIG_PAK_ENABLED = if (enabled) "TRUE" else "FALSE")
  on.exit({
    options(old_option)
    if (is.na(old_variable)) {
      Sys.unsetenv("RENV_CONFIG_PAK_ENABLED")
    } else {
      Sys.setenv(RENV_CONFIG_PAK_ENABLED = old_variable)
    }
  }, add = TRUE)
  force(code)
}

.backend_record <- function(result, selection) {
  if (!is.list(result)) return(result)
  if (isTRUE(result$operation %in% c("restore", "install", "update"))) {
    result <- .provision_assess(result)
  }
  .strategy_result(result, selection)
  if (is.null(selection)) return(result)
  result$requested_backend <- selection$requested
  result$selected_backend <- selection$selected
  result["backend_reason"] <- list(selection$reason)
  result
}

.backend_tool_dir <- function() {
  dir <- getOption("renvvv.tool_dir")
  if (is.null(dir)) dir <- Sys.getenv("RENVVV_TOOL_DIR")
  if (!nzchar(dir)) dir <- file.path(tools::R_user_dir("renvvv", "cache"), "provisioners")
  dir
}

# Whether the experimental cache-aware renv may be used (and installed):
# options(renvvv.provision_renv) or RENVVV_PROVISION_RENV; NA when unset.
.backend_opt_in <- function() {
  flag <- function(x) {
    x <- tolower(as.character(x))
    if (x %in% c("true", "t", "1", "yes")) TRUE else if (x %in% c("false", "f", "0", "no")) FALSE else NA
  }
  setting <- getOption("renvvv.provision_renv")
  if (is.null(setting)) flag(Sys.getenv("RENVVV_PROVISION_RENV")) else flag(setting)
}

# Prefer a verified installed tool. A default bootstrap lives only for this
# call. Persistent writes require the existing explicit provisioning setting.
.backend_engine <- function(scratch) {
  for (package in c("callr", "fs", "jsonlite")) {
    if (!requireNamespace(package, quietly = TRUE)) {
      return(list(reason = paste0("isolated provisioning requires '", package, "'")))
    }
  }
  if (!length(find.package("renvvv", quiet = TRUE))) {
    return(list(reason = "the provisioning worker requires an installed renvvv"))
  }
  ref <- getOption("renvvv.pak_renv_ref", .renvvv_pak_renv_ref)
  tool_dir <- .backend_tool_dir()
  setting <- .backend_opt_in()
  pak_path <- tryCatch(.backend_tool_pak(scratch, setting), error = identity)
  if (inherits(pak_path, "error")) return(list(reason = conditionMessage(pak_path)))
  select <- function(offline) {
    tryCatch(renvvv_provisioner(tool_dir, ref = ref, backend = "pak",
                                offline = offline, pak_path = pak_path),
             error = function(e) list(reason = conditionMessage(e)))
  }
  engine <- if (dir.exists(tool_dir)) select(offline = TRUE)
  if (!is.null(engine$library)) return(engine)
  if (identical(setting, FALSE)) {
    return(list(reason = "installing the cache-aware renv was not approved"))
  }
  if (is.na(setting)) tool_dir <- scratch
  select(offline = FALSE)
}

.backend_tool_pak <- function(scratch, setting) {
  # A project pin can mask a site installation. Probe candidates in separate
  # processes so an old namespace cannot influence the next candidate.
  site <- strsplit(Sys.getenv("R_LIBS_SITE"), .Platform$path.sep, fixed = TRUE)[[1L]]
  dirs <- unique(c(.libPaths(), site[nzchar(site)]))
  for (path in file.path(dirs, "pak")) {
    if (!dir.exists(path)) next
    verified <- .provision_r(.provision_load_pak, list(path))
    if (!is.null(verified)) return(verified)
  }
  approved <- isTRUE(setting) || (is.na(setting) && tolower(Sys.getenv("CI")) %in% c("true", "1"))
  if (is.na(setting) && !approved && interactive()) {
    approved <- isTRUE(utils::askYesNo(
      "Install pak 0.11.2 from r-lib in temporary storage for this operation?", default = FALSE
    ))
  }
  if (!approved) stop("pak 0.11.2 is unavailable for the isolated worker")
  .strategy("Downloading pak 0.11.2 into temporary storage for this operation.")
  .provision_r(.backend_install_pak, list(file.path(scratch, "tools")))
}

.backend_install_pak <- function(lib) {
  if (!dir.create(lib, recursive = TRUE, mode = "0700")) stop("Cannot stage pak.")
  repo <- sprintf("https://r-lib.github.io/p/pak/stable/%s/%s/%s",
                  .Platform$pkgType, R.version$os, R.version$arch)
  options(timeout = max(300, getOption("timeout")))
  index <- utils::available.packages(repos = repo)
  if (!"pak" %in% rownames(index) || index["pak", "Version"] != "0.11.2") {
    stop("The tested pak 0.11.2 is unavailable for this platform.")
  }
  utils::install.packages("pak", lib = lib, repos = repo, available = index,
                          dependencies = FALSE, quiet = TRUE)
  normalizePath(file.path(lib, "pak"), winslash = "/", mustWork = TRUE)
}

.cache_site_policy <- function() {
  !is.null(getOption("renv.cache.callback")) ||
    any(nzchar(Sys.getenv(c("RENV_CACHE_ACLS", "RENV_CACHE_MODE", "RENV_CACHE_USER"))))
}

# Neither an isolated worker nor a local pak subprocess inherits R hooks.
.backend_session_reason <- function(prefer_binaries) {
  # Relative roots would be resolved inside the worker's disposable directory.
  cache <- Sys.getenv("RENV_PATHS_CACHE", Sys.getenv("RENV_PATHS_ROOT"))
  roots <- strsplit(cache, if (.Platform$OS.type == "windows") ";" else "[:;]")[[1L]]
  if (any(grepl("^renv[.]auth([.]|$)", names(options()))) ||
      !is.null(getOption("renv.download.headers")) || !is.null(getOption("renv.download.override"))) {
    "download hooks require native renv in this session"
  } else if (length(roots) && (!requireNamespace("fs", quietly = TRUE) ||
                               !all(fs::is_absolute_path(roots)))) {
    "the session uses a relative cache path"
  } else if (nzchar(Sys.getenv("RENV_CACHE_VERSION"))) {
    "the session selects the renv cache version"
  } else if (any(nzchar(Sys.getenv(c("RENV_PATHS_CELLAR", "RENV_PATHS_LOCAL"))))) {
    "the session supplies local package archives"
  } else if (isTRUE(prefer_binaries) &&
             (!is.null(getOption("renvvv.providers")) || length(.provider_urls()))) {
    "custom providers require native renv in this session"
  }
}

# The worker resolves local paths in a different directory and stages
# neither project archives nor DESCRIPTION. Discovery already split out Remotes.
.install_project_reason <- function(project, packages, discovery = FALSE) {
  if (is.null(project)) project <- renv::project(default = getwd())
  roots <- unique(c(.project_renv_root(project), dirname(renv::paths$settings(project = project))))
  if (any(dir.exists(file.path(roots, "cellar"))) || any(dir.exists(file.path(roots, "local"))) ||
      any(file.exists(file.path(project, packages)))) {
    return("the project contains local package sources")
  }
  if (discovery) return(NULL)
  specs <- sub("^[A-Za-z][A-Za-z0-9.]*=", "", packages)
  if (any(grepl("^([.]|local::)", specs) |
          (grepl("[.](tar[.]gz|tgz|zip)$", specs) & file.exists(specs)))) {
    return("local package paths must resolve in the caller's directory")
  }
  desc <- tryCatch(.snapshot_description(project, "explicit"), error = identity)
  if (inherits(desc, "error") || length(.project_remotes(desc))) {
    return("native renv must resolve the project's DESCRIPTION remotes")
  }
  NULL
}

# The worker cannot inherit the caller's repository and package type policy.
.backend_requires_session <- function(providers) {
  !is.null(.repository_override()) || !is.null(.provider_type()) ||
    !providers$bioc || length(providers$ignored) > 0L
}

# A failed bootstrap can fall back before the operation starts. Never replay
# an operation after the worker has started modifying the target.
.backend_delegate <- function(operation, backend, env, args = NULL) {
  population <- operation == "restore" && isTRUE(env$pak_population)
  init_misses <- operation == "install" && isTRUE(env$init_misses)
  project_settings <- operation %in% c("install", "restore", "update", "restore_and_update")
  native_policy <- (!is.null(env$binary_policy) || isTRUE(env$configured_exact)) &&
    !isTRUE(env$pak_exact) && !population
  # Cache-first operations can finish locally before a worker would be available.
  if (backend == "auto" && isTRUE(env$prefer_cache) && !init_misses) return(NULL)
  discovery <- population || init_misses
  if (backend == "native" || (backend == "auto" && native_policy)) return(NULL)
  reason <- if (isTRUE(getOption("renvvv.provision.keep_repos"))) {
    "the session controls repositories"
  } else if (backend == "auto" && .backend_opted_out()) {
    "pak is disabled"
  } else if (backend == "auto" && identical(.backend_opt_in(), FALSE)) {
    "automatic provisioning is disabled"
  } else if (is.null(.backend_pak_problem(renv_only = TRUE)) && is.null(.backend_pak_problem())) {
    "the session already supports cache-aware pak"
  }
  if (!is.null(reason)) {
    if (discovery && backend == "auto") .strategy("Skipping isolated renv because ", reason, ".")
    return(NULL)
  }
  # The CLI hides its tool library during native provisioning. Expose it
  # only while launching the isolated worker, including its eligibility checks.
  tools <- getOption("renvvv.cli.tools")
  if (length(tools)) {
    ambient <- .libPaths()
    on.exit(.libPaths(ambient), add = TRUE)
    .libPaths(c(tools, ambient))
  }
  explicit <- backend == "pak"
  give_up <- function(reason, explanation = reason) {
    .strategy("Skipping isolated renv because ", explanation, ".")
    if (explicit) {
      stop("backend = \"pak\" is unavailable: ", reason, ". Use backend = \"auto\" or ",
           "\"native\".", call. = FALSE)
    }
    NULL
  }
  # Every isolated operation loses session-only settings, including an
  # explicitly requested pak worker. The in-session route returned above.
  reason <- .backend_session_reason(env$prefer_binaries)
  if (!is.null(reason)) return(give_up(reason))
  if (.cache_site_policy()) return(give_up("the worker cannot preserve site cache ownership or permissions"))
  if (is.null(args)) {
    fun <- get(paste0("renvvv_", operation))
    args <- mget(setdiff(names(formals(fun)), "..."), envir = env)
  }
  if (population) args$args_restore$lockfile <- NULL
  if (init_misses) args$prefer_cache <- FALSE
  routes <- grep("^args_", names(args), value = TRUE)
  target <- function(field) {
    values <- unique(unlist(lapply(args[routes], `[[`, field)))
    if (length(values) > 1L) NA_character_ else if (length(values)) values else NULL
  }
  project <- if (operation == "prewarm") args$project else target("project")
  library <- target("library")
  blocker <- if (operation == "prewarm" && !is.null(args$lockfile)) {
    "prewarming in the worker uses the project's lockfile, not a supplied one"
  } else if (identical(project, NA_character_) || identical(library, NA_character_)) {
    "the operation targets more than one project or library"
  } else if (any(vapply(routes, function(route) {
    subset <- operation == "restore" && route == "args_restore" && !is.null(env$scope)
    length(setdiff(names(args[[route]]), c("library", "project", if (subset) c("packages", "exclude"))))
  }, 0L) > 0L)) {
    "args_* contains entries the worker controls"
  } else if (isTRUE(args$prompt) || isTRUE(args$biocmanager_install)) {
    "prompts and BiocManager installation are unavailable in the worker"
  }
  if (is.null(project)) project <- renv::project(default = NULL)
  if (is.null(blocker) && is.null(project)) blocker <- "no renv project is active or supplied"
  if (!is.null(blocker)) return(give_up(blocker))
  providers <- getOption("renvvv.provider.settings", .provider_settings(project))
  if (.backend_requires_session(providers)) {
    return(give_up("the operation must preserve the caller's repository or package type settings"))
  }
  if (identical(getOption("renv.consent"), FALSE)) stop("renv consent has been withdrawn")
  if (init_misses) {
    reason <- .install_project_reason(project, args$packages, discovery = TRUE)
    if (!is.null(reason)) return(give_up(reason))
    if (any(args$packages %in% c("pak", "renv"))) {
      return(give_up("the request includes provisioning tools"))
    }
    if (is.null(args$repos)) args$repos <- getOption("repos")
  }
  if (!explicit) {
    path <- renv::paths$lockfile(project = project)
    if (operation != "install" && !discovery && !file.exists(path)) {
      return(give_up("no project lockfile is available to the worker"))
    }
    if (!requireNamespace("fs", quietly = TRUE)) return(give_up("isolated provisioning requires 'fs'"))
    if (!startsWith(.provision_path(path), paste0(.provision_path(project), "/"))) {
      return(give_up("the lockfile is outside the project"))
    }
  }
  if (!explicit && length(renv::settings$external.libraries(project = project))) {
    return(give_up("the project uses external libraries"))
  }
  if (!explicit && operation %in% c("restore", "prewarm", "restore_and_update")) {
    local <- tryCatch({
      source_lock <- if (population) env$lock else renv::lockfile_read(path)
      .provision_check_sources(source_lock)
    }, error = identity)
    if (inherits(local, "error")) {
      return(give_up(conditionMessage(local), "the worker could not verify lockfile sources"))
    }
    if (length(.local_sources(project, source_lock, NULL))) {
      return(give_up("the isolated worker cannot use the project cellar"))
    }
  }
  if (is.null(library) && operation != "prewarm") {
    library <- renv::paths$library(project = project)
  }
  if (!explicit && (!.recovery_cache_enabled(project) || .recovery_copy_cache(library))) {
    return(give_up("the operation must preserve the caller's cache settings"))
  }
  if (Sys.getenv("RENV_PATHS_RENV", "renv") != "renv") {
    return(give_up("the worker uses the default renv directory"))
  }
  if (!explicit && project_settings) {
    target_path <- .provision_library(library)
    # R omits configured libraries from .libPaths() until they exist.
    configured <- .provision_paths(Sys.getenv(c("R_LIBS_USER", "R_LIBS", "R_LIBS_SITE")))
    if (.provision_overlaps(target_path, c(.libPaths(), configured))) {
      if (!.provision_active_library(normalizePath(project, winslash = "/"), target_path)) {
        return(give_up("the worker protects libraries on the search path"))
      }
      if (any(dir.exists(file.path(library, c("renvvv", "pak"))))) {
        return(give_up("the target library supplies the provisioning tools"))
      }
    }
  }
  if (((!explicit && project_settings) || isTRUE(env$pak_exact)) &&
      dir.exists(file.path(library, "renv"))) {
    lock <- if (operation == "restore" || init_misses) {
      env$lock
    } else if (operation == "restore_and_update") {
      source_lock
    } else if (file.exists(path)) {
      renv::lockfile_read(path)
    }
    pin <- lock$Packages[["renv"]]$Version
    if (length(pin) && !identical(.pkg_installed_version("renv", library), pin)) {
      return(give_up("the worker requires a matching project renv pin"))
    }
  }
  if (!explicit && (isTRUE(env$pak_exact) || population)) {
    # Probe local candidates only, before a bootstrap can touch the network.
    policy <- if (population) "exact_or_newer" else "exact"
    plan <- .policy_plan(env$lock, library, policy, FALSE, args$skip, dir = NULL)
    if (!length(.recovery_pak_sources(plan))) {
      return(give_up("no remaining repository packages need pak"))
    }
  }
  scratch <- tempfile("renvvv-tools-")
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  if (discovery) .strategy("Checking the isolated cache-aware pak worker for repository requests.")
  engine <- .backend_engine(scratch)
  if (is.null(engine$library) || !identical(engine$backend, "pak")) {
    reason <- engine$reason
    if (is.null(reason)) reason <- "the provisioner did not select a verified pak backend"
    return(give_up(reason, .strategy_reason(reason)))
  }
  if (discovery) engine$population <- env$lock
  if (!explicit) engine$fallback_native <- TRUE
  engine$ppm_enabled <- providers$ppm
  if (interactive() && is.null(getOption("renv.consent")) &&
      !nzchar(Sys.getenv("RENV_PATHS_ROOT")) && !nzchar(Sys.getenv("RENV_PATHS_CACHE")) &&
      !dir.exists(renv::paths$root())) renv::consent()
  for (route in routes) args[[route]][c("library", "project")] <- NULL
  args[c("backend", "use_pak", "prompt", "biocmanager_install", "lockfile", "project")] <- NULL
  # The caller already resolved the lock and library for this profile. An
  # empty profile selects the root even when a different profile is saved.
  if (project_settings) {
    args$profile <- Sys.getenv("RENV_PROFILE")
  }
  previous <- options(renvvv.strategy.started = TRUE)
  on.exit(options(previous), add = TRUE)
  # Discovery already selected the roots. A worker applying that scope
  # again would turn an ordinary staged install into a native population.
  rules <- getOption("renvvv.package.policy")
  if (init_misses && .policy_scoped(rules) && !.policy_restricted(rules)) {
    stopifnot(all(args$packages %in% .policy_roots(args$packages, rules)))
    rules$packages <- rules$exclude <- NULL
    old_rules <- options(renvvv.package.policy = rules)
    on.exit(options(old_rules), add = TRUE)
  }
  run <- do.call(renvvv_provision, c(
    list(engine = engine, operation = operation, project = project, library = library,
         staged = TRUE),
    args
  ))
  result <- run$result
  if (is.list(result)) {
    result$requested_backend <- backend
    if (!is.null(run$engine$fallback_reason)) result$backend_reason <- run$engine$fallback_reason
    result$provisioner <- run$engine[c("version", "commit", "backend")]
  }
  result
}

# Libraries for an explicit target when renv's pak backend is used. renv runs
# pak in a subprocess that sees only the target libraries, so pak installed in
# a separate tool library would not load there. Expose the session's pak (only)
# through a link in `dir`, as the staged engine does with its tool library.
.backend_pak_libraries <- function(library, pak, dir) {
  if (!isTRUE(pak) || is.null(library) ||
      length(find.package("pak", lib.loc = library, quiet = TRUE))) {
    return(library)
  }
  path <- if (isNamespaceLoaded("pak")) getNamespaceInfo("pak", "path") else
    find.package("pak", quiet = TRUE)
  if (!length(path)) return(library)
  tools <- file.path(dir, "pak-tools")
  if (!dir.exists(tools) && !dir.create(tools, recursive = TRUE)) {
    stop("Cannot create the pak tool library: ", tools, call. = FALSE)
  }
  link <- file.path(tools, "pak")
  if (!file.exists(link) && !.recovery_link(path[1L], link)) {
    stop("Cannot expose pak to the target library: ", link, call. = FALSE)
  }
  c(library, tools)
}

# A condition's message followed by those of its parents (rlang-style chains,
# such as pak subprocess errors whose cause is only in the parent).
.condition_message <- function(e) {
  messages <- character()
  while (inherits(e, "condition") && length(messages) < 10L) {
    # The raw header: methods such as rlang's already append the parents.
    message <- if (is.character(e$message)) e$message else conditionMessage(e)
    messages <- c(messages, paste(message, collapse = "\n"))
    e <- e$parent
  }
  paste(unique(messages[nzchar(messages)]), collapse = "\nCaused by: ")
}
