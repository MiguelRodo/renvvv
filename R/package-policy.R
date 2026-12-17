#' Inspect package selection and identity rules without installing packages
#'
#' Read an optional `renvvv.json` in the project root. The file contains a JSON
#' object with the same fields as the one-off `policy` list. Root fields apply
#' first, then `operations`, then the selected `profiles` entry and its
#' `operations`. A setup phase applies setup rules before its own at each level.
#' Apply the same sequence for `policy`, then apply direct arguments.
#'
#' Later selections and exclusions replace earlier ones. Skips accumulate.
#' Package limits take precedence over the global limit. A broader global
#' limit cannot relax explicit rules. One-off policy and direct arguments
#' can override individual package limits and pin fields. Unmentioned pins
#' remain binding. No lockfile, library or project file is changed.
#' This function resolves configuration only. It does not check lock evidence,
#' solve dependencies or enforce these rules during installation.
#'
#' @param project Existing project directory. Reading a file requires jsonlite.
#' @param operation One of `restore`, `populate`, `setup`, `update`, `install`,
#'   `init`, `upgrade` or `snapshot`. Use e.g. `c("setup", "update")` for a setup phase.
#' @param profile Explicit renv profile. Defaults to `RENV_PROFILE`, then
#'   the saved project profile. Use `default` for the unnamed profile.
#' @param policy Optional named list of one-off rules. Map operation and
#'   profile names to rule lists in `operations` and `profiles`, respectively.
#' @param packages Character vector of roots. Omission inherits the selection,
#'   initially all. Use `character(0)` (JSON `[]`) to select none.
#' @param exclude Roots to leave out. Dependencies may still require them.
#' @param skip Packages protected from changes even as dependencies.
#' @param limit Movement cap, one of `exact`, `patch`, `minor` or `major`.
#'   Defaults to minor except for updates and explicit renv upgrades (major).
#' @param limits Package-specific caps as a named character vector or list.
#' @param pins Named list of package identity constraints. Combine
#'   `exact = TRUE` (require the lock record), `version`, `commit` (40 hex),
#'   `sha256` (64 hex) and `source` (named renv source fields such as
#'   `Source`, `RemoteHost`, `RemoteUsername`, `RemoteRepo` and `RemoteSubdir`).
#'   Each field except `exact` accepts `"locked"` for the original lockfile
#'   value or an explicit replacement. The preview preserves `"locked"`
#'   until the operation checks the original lock.
#' @param strict Force exact movement. Reject incompatible one-off limits.
#' @return A list with `packages` (NULL for all), `exclude`, `skip`, `limit`,
#'   `limits`, `pins`, `explicit_limit`, `strict` and the contributing
#'   configuration layers in `sources`.
#' @examples
#' renv3_policy(tempdir(), "update", policy = list(limit = "patch"),
#'              skip = "surveyData", packages = character())
#' @export
#' @aliases renvvv_policy
renv3_policy <- function(project = getwd(), operation = "restore", profile = NULL,
                         policy = NULL, packages = NULL, exclude = NULL, skip = NULL,
                         limit = NULL, pins = NULL, limits = NULL, strict = FALSE) {
  .provision_project(project)
  if (is.null(project)) stop("Supply an existing project directory.")
  if (!is.character(operation) || !length(operation) || any(!operation %in% .rule_operations) ||
      (length(operation) > 1L && (length(operation) != 2L || operation[1L] != "setup" ||
                                 operation[2L] == "setup"))) stop("Invalid policy operation.")
  if (!is.logical(strict) || length(strict) != 1L || is.na(strict)) stop("Expected a logical strict flag.")
  if (!is.null(profile) && (!is.character(profile) || length(profile) != 1L)) stop("Invalid profile.")
  profile <- .provision_profile(project, profile)
  if (!nzchar(profile)) profile <- "default"

  path <- file.path(project, "renvvv.json")
  layers <- list()
  if (file.exists(path)) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Reading renvvv.json requires jsonlite.")
    config <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE),
                       error = function(e) stop("Cannot parse renvvv.json.", call. = FALSE))
    layers <- .rule_layers(config, "renvvv.json", operation, profile)
  }
  if (!is.null(policy)) layers <- c(layers, .rule_layers(policy, "policy", operation, profile))
  direct <- list(packages = packages, exclude = exclude, skip = skip,
                 limit = limit, pins = pins, limits = limits)
  layers$argument <- .rule_fields(Filter(Negate(is.null), direct))
  default <- if (operation[length(operation)] %in% c("update", "upgrade")) "major" else "minor"
  result <- list(packages = NULL, exclude = character(), skip = character(), limit = default,
                 limits = character(), pins = list(), explicit_limit = FALSE, strict = strict)
  sources <- list(packages = "default", exclude = "default", skip = character(),
                  limit = "default", limits = character(), pins = list(),
                  strict = if (strict) "argument" else "default")
  for (layer in names(layers)) {
    rules <- layers[[layer]]
    invocation <- !startsWith(layer, "renvvv.json")
    if (strict && invocation && any(c(rules$limit, rules$limits) != "exact")) {
      stop("Conflicting movement limit for strict exact restoration.")
    }
    for (key in intersect(names(rules), c("packages", "exclude"))) {
      result[[key]] <- rules[[key]]
      sources[[key]] <- layer
    }
    added <- setdiff(rules$skip, result$skip)
    result$skip <- c(result$skip, added)
    sources$skip[added] <- layer
    if ("limit" %in% names(rules)) {
      if (result$explicit_limit) .rule_cap(rules$limit, result$limit)
      result$limit <- rules$limit
      result$explicit_limit <- TRUE
      sources$limit <- layer
    }
    for (pkg in names(rules$limits)) {
      cap <- rules$limits[[pkg]]
      if (!invocation && pkg %in% names(result$limits)) .rule_cap(cap, result$limits[[pkg]])
      result$limits[pkg] <- cap
      sources$limits[pkg] <- layer
    }
    for (pkg in names(rules$pins)) {
      pin <- rules$pins[[pkg]]
      for (key in names(pin)) {
        previous <- result$pins[[pkg]][[key]]
        if (!invocation && !is.null(previous) && !identical(previous, pin[[key]])) {
          stop("Conflicting package pins for ", pkg, " (", key, ").")
        }
        result$pins[[pkg]][[key]] <- pin[[key]]
        sources$pins[[pkg]][key] <- layer
      }
      .rule_pin(result$pins[[pkg]])
    }
  }
  if (strict) {
    result$limit <- "exact"
    result$explicit_limit <- TRUE
    sources$limit <- "strict"
    result$limits[] <- "exact"
    sources$limits[] <- "strict"
  }
  # jsonlite serialises named vectors as arrays. Keep the package and field
  # keys with the rule origins, including when only one rule was supplied.
  sources$limits <- as.list(sources$limits)
  sources$skip <- as.list(sources$skip)
  sources$pins <- lapply(sources$pins, as.list)
  sources$effective <- list(limit = result$limit, limits = as.list(result$limits),
                            packages = if (!is.null(result$packages)) I(result$packages),
                            exclude = I(result$exclude), skip = I(result$skip),
                            pins = lapply(result$pins, function(pin) {
                              # Never echo remote locations from configuration.
                              if (is.list(pin$source)) pin$source <- pin$source$Source
                              pin
                            }))
  result$sources <- sources
  attr(result, "layers") <- names(layers)
  result
}

#' @export
renvvv_policy <- renv3_policy

.rule_operations <- c("restore", "populate", "setup", "update", "install", "init", "upgrade", "snapshot")
.rule_caps <- c("exact", "patch", "minor", "major")

.rule_cap <- function(cap, bound) {
  if (match(cap, .rule_caps) > match(bound, .rule_caps)) stop("Cannot relax an explicit movement limit.")
}

.rule_object <- function(x, keys = NULL) {
  if (!is.list(x) || is.data.frame(x) || is.null(names(x)) || anyNA(names(x)) ||
      any(!nzchar(names(x))) || anyDuplicated(names(x)) || any(vapply(x, is.null, TRUE)) ||
      (!is.null(keys) && any(!names(x) %in% keys))) {
    stop("Expected a policy object with unique, recognised fields and non-null values.", call. = FALSE)
  }
}

# Validate even inactive branches, so misspelled profiles and operations fail early.
.rule_layers <- function(config, label, operation, profile) {
  scope <- function(x, name, root = FALSE) {
    .rule_object(x)
    out <- list()
    fields <- setdiff(names(x), c("operations", if (root) "profiles"))
    out[[name]] <- .rule_fields(x[fields])
    if ("operations" %in% names(x)) {
      .rule_object(x$operations, .rule_operations)
      ops <- lapply(x$operations, .rule_fields)
      for (op in intersect(operation, names(ops))) out[[paste(name, "operations", op, sep = ".")]] <- ops[[op]]
    }
    out
  }
  out <- scope(config, label, TRUE)
  if ("profiles" %in% names(config)) {
    .rule_object(config$profiles)
    for (key in names(config$profiles)) {
      if (!grepl("^[A-Za-z0-9_-]+$", key)) stop("Invalid policy profile.")
      layers <- scope(config$profiles[[key]], paste(label, "profiles", key, sep = "."))
      if (key == profile) out <- c(out, layers)
    }
  }
  out
}

.rule_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)

.rule_fields <- function(x) {
  .rule_object(x, c("packages", "exclude", "skip", "limit", "limits", "pins"))
  check <- function(pkgs) {
    if (any(!grepl("^[A-Za-z]([A-Za-z0-9.]*[A-Za-z0-9])?$", pkgs)) || anyDuplicated(pkgs)) {
      stop("Expected unique R package names.")
    }
  }
  for (key in intersect(names(x), c("packages", "exclude", "skip"))) {
    value <- x[[key]]
    if (!is.null(names(value)) || !(is.character(value) ||
        (is.list(value) && all(vapply(value, .rule_string, TRUE))))) stop("Invalid package selection. Supply package names.")
    value <- as.character(value)
    check(value)
    x[[key]] <- value
  }
  if ("limit" %in% names(x) && (!.rule_string(x$limit) || !x$limit %in% .rule_caps)) {
    stop("Invalid movement limit.")
  }
  if ("limits" %in% names(x)) {
    if (is.character(x$limits)) x$limits <- as.list(x$limits)
    .rule_object(x$limits)
    check(names(x$limits))
    x$limits <- vapply(x$limits, function(value) {
      if (!.rule_string(value) || !value %in% .rule_caps) stop("Invalid package limit.")
      value
    }, "")
  }
  if ("pins" %in% names(x)) {
    .rule_object(x$pins)
    check(names(x$pins))
    x$pins <- lapply(x$pins, .rule_pin)
  }
  x
}

.rule_pin <- function(pin) {
  .rule_object(pin, c("exact", "version", "commit", "source", "sha256"))
  if (!length(pin) || (!is.null(pin$exact) && !isTRUE(pin$exact))) stop("Invalid exact pin.")
  patterns <- c(version = "^[0-9]+([.-][0-9]+)+$", commit = "^[[:xdigit:]]{40}$",
                sha256 = "^[[:xdigit:]]{64}$")
  for (field in intersect(names(patterns), names(pin))) {
    if (identical(pin[[field]], "locked")) next
    if (!.rule_string(pin[[field]]) || !grepl(patterns[[field]], pin[[field]])) {
      stop("Invalid ", field, " pin.")
    }
    if (field != "version") pin[[field]] <- tolower(pin[[field]])
  }
  if (is.null(pin$source) || identical(pin$source, "locked")) return(pin)
  source <- pin$source
  .rule_object(source, c("Source", "Repository", "RemoteType", "RemoteHost", "RemoteUsername",
                         "RemoteRepo", "RemoteSubdir", "RemoteRef", "RemoteUrl", "RemoteRepos"))
  if (!all(vapply(source, .rule_string, TRUE)) || is.null(source$Source) ||
      any(grepl("[?#@[:cntrl:]]|(^|/)[.][.](/|$)", unlist(source)))) {
    stop("Invalid source pin. Omit credentials, queries and fragments.")
  }
  type <- tolower(source$Source)
  required <- switch(type,
    github = , gitlab = , bitbucket = c("RemoteHost", "RemoteUsername", "RemoteRepo"),
    git = , url = "RemoteUrl",
    repository = "Repository", bioconductor = character(),
    stop("Unknown source pin type.")
  )
  if (!all(required %in% names(source)) ||
      (!is.null(pin$commit) && !type %in% c("github", "gitlab", "bitbucket", "git")) ||
      (!is.null(source$RemoteType) && !tolower(source$RemoteType) %in%
       switch(type, repository = c("standard", "cran"), bioconductor = "bioc", type)) ||
      any(!grepl("^(https?://[^/[:space:]]+|file:///.)", c(source$RemoteUrl, source$RemoteRepos)))) {
    stop("Incomplete or conflicting source pin.")
  }
  pin$source <- source[sort(names(source), method = "radix")]
  pin
}
