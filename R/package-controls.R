# Resolve once at the operation boundary. Nested recovery passes use provisional
# records, so they must retain the original limits, pins and target versions.
.operation_policy <- function(operation, project, library, lock, policy = NULL, packages = NULL,
                              exclude = NULL, skip = NULL, limit = NULL, pins = NULL,
                              limits = NULL, strict = FALSE,
                              anchors = .policy_anchors(lock, library[1L])) {
  active <- getOption("renvvv.package.policy")
  if (!is.null(active)) return(active)
  if (is.null(project)) project <- renv::project(default = getwd())
  rules <- renv3_policy(project, operation, policy = policy, packages = packages,
                        exclude = exclude, skip = skip, limit = limit, pins = pins,
                        limits = limits, strict = strict)
  if (is.null(library)) library <- renv::paths$library(project = project)
  if (is.null(lock) && (length(rules$pins) || length(rules$limits) || rules$explicit_limit)) {
    path <- renv::paths$lockfile(project = project)
    if (file.exists(path)) lock <- renv::lockfile_read(path)
  }
  if (.policy_restricted(rules) || .policy_scoped(rules)) {
    .strategy("Applying package policy for ", operation[length(operation)],
              ". Limit ", rules$limit, " (", rules$sources$limit, "), ",
              length(rules$pins), " pinned, ", length(rules$skip), " protected.")
  }
  .policy_validate_pins(rules, lock, library[1L], anchors)
}

.policy_restricted <- function(rules = getOption("renvvv.package.policy"), retained = character()) {
  length(setdiff(rules$skip, retained)) + length(rules$pins) + length(rules$limits) > 0L ||
    (isTRUE(rules$explicit_limit) && !isTRUE(rules$strict))
}

.policy_scoped <- function(rules) !is.null(rules$packages) || length(rules$exclude) > 0L

.policy_roots <- function(available, rules = getOption("renvvv.package.policy")) {
  if (!is.null(rules$packages)) available <- intersect(available, rules$packages)
  setdiff(available, c(rules$exclude, rules$skip))
}

.policy_records <- function(records, rules) {
  if (!length(records) || !.policy_scoped(rules)) return(records)
  roots <- setdiff(.policy_roots(names(records), rules), "renv")
  scope <- .restore_subset(list(Packages = records), roots, character())
  records[union(scope$roots, scope$dependencies)]
}

.policy_snapshot_ok <- function(pkg, library) {
  !pkg %in% getOption("renvvv.package.policy")$skip && .policy_installed_ok(pkg, library)
}

# A skip prevents publication, but a client may still rely on the installed identity.
.policy_installed_ok <- function(pkg, library) {
  rules <- getOption("renvvv.package.policy")
  if (is.null(rules$identities[[pkg]]) && !isTRUE(rules$explicit_limit) &&
      !pkg %in% names(rules$limits)) return(TRUE)
  path <- file.path(library, pkg)
  if (!file.exists(file.path(path, "DESCRIPTION"))) return(FALSE)
  desc <- tryCatch(read.dcf(file.path(path, "DESCRIPTION"))[1L, ], error = function(e) NULL)
  record <- list(Package = pkg)
  !is.null(desc) && .policy_allows(record, unname(desc["Version"])) &&
    .policy_pin_matches(record, desc, path)
}
