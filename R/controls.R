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
    return("native")
  }
  backend
}
