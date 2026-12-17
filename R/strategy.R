.strategy_quiet <- function() {
  isTRUE(getOption("renvvv.quiet")) || isTRUE(getOption("cli.quiet")) ||
    identical(getOption("rlib_message_verbosity"), "quiet")
}

# Strategy lines are also a single-line CLI protocol. Never send raw installer
# output, conditions, repository URLs, package references or credentials.
.strategy <- function(...) {
  if (.strategy_quiet()) return(invisible(NULL))
  text <- paste0(...)
  if (length(text) != 1L || !nzchar(text) || nchar(text, type = "bytes") > 512L ||
      grepl("[^ -~]|://|[@=]|token|password|secret|authorization|bearer|api_key",
            text, ignore.case = TRUE, useBytes = TRUE)) return(invisible(NULL))
  .provision_progress("strategy", text)
  # cli_inform requires cli's optional rlang dependency in the worker.
  if (isNamespaceLoaded("rlang")) cli::cli_inform(c(i = "{text}")) else cli::cli_alert_info("{text}")
  invisible(NULL)
}

# Keep counts lazy between updates, including on large warm-cache plans.
.strategy_timer <- function() {
  start <- proc.time()[["elapsed"]]
  last <- -Inf
  function(..., force = FALSE) {
    now <- proc.time()[["elapsed"]]
    if (.strategy_quiet() || (!force && now - last < 5)) return(invisible(NULL))
    last <<- now
    .strategy(..., " (", round(now - start), "s elapsed).")
  }
}

.strategy_path <- function(path) {
  if (!is.character(path) || !length(path) || is.na(path[1L]) ||
      grepl("://|[@=?#[:cntrl:]]|token|password|secret|authorization|bearer|api_key",
            path[1L], ignore.case = TRUE, useBytes = TRUE)) return("(hidden)")
  value <- chartr("\\", "/", path[1L])
  if (grepl("^([A-Za-z]:)?[a-zA-Z0-9_./~ -]{1,144}$", value, useBytes = TRUE) &&
      !startsWith(value, "//")) value else "(hidden)"
}

.strategy_source <- function() {
  desc <- file.path(getNamespaceInfo("renv", "path"), "DESCRIPTION")
  fields <- read.dcf(desc, fields = c("RemoteSha", "Repository"))[1L, ]
  if (grepl("^[[:xdigit:]]{40}$", fields[1L])) return(paste0(" from commit ", fields[1L]))
  if (fields[2L] %in% c("CRAN", "RSPM")) return(paste0(" from ", fields[2L]))
  " from the session library"
}

.strategy_package_type <- function(prefer_binaries = NULL) {
  type <- getOption("renvvv.provider.type")
  if (identical(type, "source")) return(" Use source packages only.")
  if (identical(type, "binary")) return(" Use binary packages only.")
  if (is.null(prefer_binaries)) return("")
  if (isTRUE(prefer_binaries)) " Prefer binaries when available." else " Use session package types."
}

.strategy_start <- function(operation, project = NULL, library = NULL, lockfile = NULL,
                            ..., profile = NULL, lock = NULL) {
  if (.strategy_quiet() || isTRUE(getOption("renvvv.strategy.started"))) return(invisible(NULL))
  # Metadata for the explanation must not introduce new validation or activation.
  if (is.null(profile)) profile <- Sys.getenv("RENV_PROFILE")
  if (is.null(library)) {
    library <- if (is.null(project)) .libPaths()[1L] else
      tryCatch(renv::paths$library(project = project), error = function(e) NULL)
  }
  if (is.null(project)) project <- renv::project(default = getwd())
  if (is.null(lockfile)) {
    lockfile <- tryCatch(renv::paths$lockfile(project = project), error = function(e) NULL)
  }
  if (is.list(lockfile)) lock <- lockfile
  label <- if (is.list(lockfile)) "in memory" else {
    path <- .strategy_path(lockfile)
    if (path != "(hidden)" && !file.exists(lockfile[1L])) paste0(path, " (absent)") else path
  }
  .strategy(operation, " in ", .strategy_path(project), ", profile ",
            if (isTRUE(nzchar(profile))) .strategy_path(profile) else "default",
            ", lockfile ", label, ".")
  .strategy("Library ", .strategy_path(library),
            if (length(library) > 1L) paste0(" and ", length(library) - 1L, " more"), ".")
  pin <- tryCatch(lock$Packages[["renv"]]$Version, error = function(e) NULL)
  source <- tryCatch(suppressWarnings(.strategy_source()), error = function(e) NULL)
  cache <- tryCatch(suppressWarnings({
    if (.recovery_cache_enabled(project))
      " Installed-package cache enabled." else " Installed-package cache disabled."
  }), error = function(e) NULL)
  .strategy(if (is.null(getOption("renvvv.provision.original_root"))) "Current session uses renv " else
              "Worker loaded renv ", getNamespaceVersion("renv"), source,
            if (isTRUE(grepl("^[0-9.-]+$", pin))) paste0(", project pin ", pin), ".", cache)
  if (...length()) .strategy(...)
  invisible(NULL)
}

.strategy_backend <- function(selection) {
  if (is.null(selection) || .strategy_quiet()) return(invisible(NULL))
  if (identical(selection$selected, "pak")) {
    version <- if (isNamespaceLoaded("pak")) paste0(" ", getNamespaceVersion("pak"))
    .strategy("Selected pak", version, " because renv supports caching pak installs.")
  } else {
    .strategy("Selected native renv", if (is.null(selection$reason)) " as requested" else
      paste0(" because ", selection$reason), ".")
  }
}

.strategy_result <- function(result, selection) {
  if (is.null(result$effective_backends) || .strategy_quiet()) return(invisible(NULL))
  used <- as.character(result$effective_backends)
  .strategy(result$operation, " ", result$status, ". Selected ",
            if (is.null(selection)) "session settings" else selection$selected,
            if (length(used)) paste0(". Used ", paste(used, collapse = ", ")) else
              ". No backend calls recorded", ".")
}

# Bootstrap and worker errors can include arbitrary logs. Only describe known causes.
.strategy_reason <- function(reason) {
  if (startsWith(reason, "the pak worker could not start")) return("the pak worker could not start")
  if (reason %in% c("the provisioning worker requires an installed renvvv",
                    "pak 0.11.2 is unavailable for the isolated worker",
                    "the project pins pak, which upstream renv could load in place of the tool version",
                    "the selected released pak installation is no longer available",
                    paste0("isolated provisioning requires '", c("callr", "fs", "jsonlite"), "'"))) {
    return(reason)
  }
  "the preferred engine could not be installed or verified"
}
