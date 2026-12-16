# The wrapper can retry a smaller set after a successful batch. Native
# cleanup, transactional and rebuild controls cannot span those calls.
.check_operation_controls <- function(operation, transactional = FALSE,
                                      args_restore = list(), args_update = list(),
                                      args_install = list(), backend = NULL, use_pak = FALSE) {
  unsupported <- function(control) {
    stop(control, " cannot be combined with best-effort ", operation,
         ". Use one native renv call for that operation.", call. = FALSE)
  }
  if (!isFALSE(transactional) && !isTRUE(transactional)) unsupported("Invalid transactional")
  rebuild <- FALSE
  for (args in list(args_restore, args_update, args_install)) {
    if (!length(args)) next
    if (is.null(names(args)) || anyNA(names(args)) || any(!nzchar(names(args)))) {
      stop("Use named arguments for native renv operations.", call. = FALSE)
    }
    for (key in c("clean", "retry", "transactional", "rebuild")) {
      # Native calls may accept partial names. Never let one bypass validation.
      idx <- which(startsWith(key, names(args)))
      if (!length(idx)) next
      if (length(idx) != 1L || names(args)[idx] != key) unsupported(key)
      value <- args[[idx]]
      if (is.null(value) || (isFALSE(value) && key != "retry")) next
      if (key != "rebuild" || operation != "install") unsupported(key)
      rebuild <- TRUE
    }
  }
  if (transactional) {
    if (operation != "restore" || !"transactional" %in% names(formals(renv::restore))) {
      unsupported("transactional = TRUE")
    }
    if (is.function(renv::config$install.staged) && isFALSE(renv::config$install.staged())) {
      stop("transactional = TRUE requires staging for rollback. Enable renv.config.install.staged.",
           call. = FALSE)
    }
    .strategy("Native transactions apply to each restore call. Successful retries can remain installed.")
  }
  if (transactional || rebuild) {
    if (identical(backend, "pak") || isTRUE(use_pak)) unsupported("pak with these native controls")
    return(if (transactional) "transactional restore requires native renv" else
      "rebuild requires native renv")
  }
  NULL
}

.check_update_controls <- function(settings, args_update, args_install, backend,
                                   prefer_cache, biocmanager_install, skip, check = FALSE) {
  # Even without an explicit hold, staged publication can reject transitive
  # upgrades after renv has already written its temporary solution to disk.
  staged <- !is.null(backend) && !prefer_cache && !biocmanager_install
  held <- length(settings$types) || length(settings$ignored) || length(skip) ||
    length(args_update[["exclude"]]) || length(args_install[["exclude"]])
  if (staged || held) .check_update_lock(args_update, args_install)
  if (check || !length(settings$types)) return(invisible(NULL))
  if (is.null(backend) || prefer_cache || biocmanager_install) {
    stop("Project update.filter requires staged updates. Use backend = 'auto' or 'native'.")
  }
  if (identical(backend, "pak")) {
    problem <- .backend_pak_problem()
    if (!is.null(problem)) {
      stop("Project update.filter requires pak in this session, but ", problem,
           ". Use backend = 'auto' or 'native'.", call. = FALSE)
    }
  }
}

.check_update_lock <- function(args_update, args_install) {
  for (args in list(args_update, args_install)) {
    for (i in which(names(args) == "lock")) {
      if (!is.null(args[[i]]) && !isFALSE(args[[i]])) {
        stop("Staged updates and package holds cannot be combined with lock = TRUE. ",
             "Snapshot the verified library separately.", call. = FALSE)
      }
    }
  }
}

# renv::install(exclude=) can still replace a dependency. Stage the whole
# update when the legacy installer cannot express a locked source.
.update_requires_staging <- function(records, backend, prefer_cache, biocmanager_install,
                                     prompt, args_update, args_install) {
  if (!is.null(backend) && !prefer_cache && !biocmanager_install) return(FALSE)
  if (all(vapply(records, .update_supported, FALSE, staged = FALSE))) return(FALSE)
  if (prefer_cache || biocmanager_install || prompt) {
    stop("Protecting locked sources requires staged updates. Use backend = 'native' ",
         "with prefer_cache, biocmanager_install and prompt set to FALSE.", call. = FALSE)
  }
  .check_update_lock(args_update, args_install)
  TRUE
}
