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

# Why pak should not be used, or NULL. Automatic selection also requires the
# tested pak release and a renv whose pak backend keeps the installed-package
# cache (rstudio/renv#2518; on renv's GitHub main, not yet released).
.backend_pak_problem <- function(automatic) {
  if (!requireNamespace("pak", quietly = TRUE)) return("pak is not installed")
  if (!automatic) return(NULL)
  if (utils::packageVersion("pak") < "0.11.2") {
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
  } else if (backend == "auto" && .backend_opted_out()) {
    "pak is disabled by renv.config.pak.enabled or RENV_CONFIG_PAK_ENABLED"
  } else {
    .backend_pak_problem(automatic = backend == "auto")
  }
  selected <- if (backend == "native" || !is.null(reason)) "native" else "pak"
  if (!is.null(reason)) {
    cli::cli_alert_info("Using native renv: {reason}.")
  }
  list(requested = backend, selected = selected, reason = reason)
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
  if (is.null(selection) || !is.list(result)) return(result)
  result$requested_backend <- selection$requested
  result$selected_backend <- selection$selected
  result["backend_reason"] <- list(selection$reason)
  result
}

# The cache-aware renv tested with pak 0.11.2 (renv's GitHub main; unreleased).
.renvvv_pak_renv_ref <- "f7cc5022e8d17558d9f4fa4840365e8339a11964"

.backend_tool_dir <- function() {
  dir <- getOption("renvvv.tool_dir")
  if (is.null(dir)) dir <- Sys.getenv("RENVVV_TOOL_DIR")
  if (!nzchar(dir)) dir <- file.path(tools::R_user_dir("renvvv", "cache"), "provisioners")
  dir
}

# TRUE only with consent: an explicit option or environment variable, or an
# interactive answer. Non-interactive sessions never install without opt-in.
.backend_consent <- function(ref, tool_dir) {
  flag <- function(x) {
    x <- tolower(as.character(x))
    if (x %in% c("true", "t", "1", "yes")) TRUE else if (x %in% c("false", "f", "0", "no")) FALSE else NA
  }
  setting <- getOption("renvvv.provision_renv")
  setting <- if (is.null(setting)) flag(Sys.getenv("RENVVV_PROVISION_RENV")) else flag(setting)
  if (!is.na(setting)) return(setting)
  if (!interactive()) return(FALSE)
  cli::cli_alert_info(paste0(
    "The loaded renv's pak backend does not use the renv cache. renvvv can install ",
    "renv {.val {ref}} from GitHub into {.path {tool_dir}} and run this operation ",
    "in a separate R process. Your session and the project's renv pin are not changed."
  ))
  isTRUE(utils::askYesNo("Install it now?", default = FALSE))
}

# A verified cache-aware engine, reusing an installed one first; otherwise a
# list with only a `reason`.
.backend_engine <- function() {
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
  select <- function(offline) {
    tryCatch(suppressMessages(renvvv_provisioner(tool_dir, ref = ref, backend = "pak",
                                                 offline = offline)),
             error = function(e) list(reason = conditionMessage(e)))
  }
  engine <- if (dir.exists(tool_dir)) select(offline = TRUE)
  if (!is.null(engine$library)) return(engine)
  if (!.backend_consent(ref, tool_dir)) {
    return(list(reason = paste0(
      "installing the cache-aware renv was not approved (set ",
      "options(renvvv.provision_renv = TRUE) to allow it)"
    )))
  }
  select(offline = FALSE)
}

# Run the operation in the isolated worker with a cache-aware renv when the
# loaded renv cannot preserve the renv cache under pak. NULL means "continue
# in this session". `env` is the calling operation's frame.
.backend_delegate <- function(operation, backend, env) {
  if (backend == "native" || (backend == "auto" && .backend_opted_out()) ||
      !requireNamespace("pak", quietly = TRUE) ||
      is.null(.backend_pak_problem(automatic = TRUE)) ||
      isTRUE(getOption("renvvv.provision.keep_repos"))) {
    return(NULL)
  }
  fun <- get(paste0("renvvv_", operation))
  args <- mget(setdiff(names(formals(fun)), "..."), envir = env)
  routes <- grep("^args_", names(args), value = TRUE)
  target <- function(field) {
    values <- unique(unlist(lapply(args[routes], `[[`, field)))
    if (length(values) > 1L) NA_character_ else if (length(values)) values else NULL
  }
  project <- target("project")
  library <- target("library")
  blocker <- if (identical(project, NA_character_) || identical(library, NA_character_)) {
    "the operation targets more than one project or library"
  } else if (any(vapply(args[routes], function(x) {
    length(setdiff(names(x), c("library", "project")))
  }, 0L) > 0L)) {
    "args_* contains entries the worker controls"
  } else if (isTRUE(args$prompt) || isTRUE(args$biocmanager_install)) {
    "prompts and BiocManager installation are unavailable in the worker"
  }
  if (is.null(project)) project <- renv::project()
  if (is.null(blocker) && is.null(project)) blocker <- "no renv project is active or supplied"
  if (!is.null(blocker)) {
    cli::cli_alert_info("Not using an isolated cache-aware renv: {blocker}.")
    return(NULL)
  }
  engine <- .backend_engine()
  if (is.null(engine$library) || !identical(engine$backend, "pak")) {
    reason <- engine$reason
    if (is.null(reason)) reason <- "the provisioner did not select a verified pak backend"
    cli::cli_alert_info("Not using an isolated cache-aware renv: {reason}.")
    return(NULL)
  }
  if (is.null(library)) library <- renv::paths$library(project = project)
  for (route in routes) args[[route]][c("library", "project")] <- NULL
  args[c("backend", "use_pak", "prompt", "biocmanager_install")] <- NULL
  cli::cli_alert_info("Using isolated renv {engine$version} ({engine$commit}) with pak.")
  run <- do.call(renvvv_provision, c(
    list(engine = engine, operation = operation, project = project, library = library,
         staged = TRUE),
    args
  ))
  result <- run$result
  if (is.list(result)) {
    result$requested_backend <- backend
    result$provisioner <- run$engine[c("version", "commit", "backend")]
  }
  result
}
