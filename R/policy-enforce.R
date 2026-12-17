# Resolve identity once, before selecting roots or creating a disposable plan.
# Never derive a retry's baseline from a substitution made in an earlier pass.
.policy_validate_pins <- function(policy, lock, library) {
  records <- lock$Packages
  policy$anchors <- lapply(records, function(rec) rec$Version)
  if (length(library) && dir.exists(library)) {
    extra <- setdiff(list.files(library), names(records))
    for (pkg in extra) {
      version <- .pkg_installed_version(pkg, library)
      if (!is.na(version)) policy$anchors[[pkg]] <- version
    }
  }
  policy$identities <- list()
  for (pkg in names(policy$pins)) {
    pin <- policy$pins[[pkg]]
    record <- records[[pkg]]
    fail <- function(field) {
      stop("Missing or conflicting ", field, " evidence for package pin ", pkg, ".", call. = FALSE)
    }
    if (isTRUE(pin$exact)) {
      if (is.null(record$Version) || !identical(record$Package, pkg)) fail("locked version")
      if (is.null(record$Source)) fail("locked source")
      if (.policy_git(record) && !.update_scalar(record$RemoteSha, "^[[:xdigit:]]{40}$")) fail("commit")
      pin$version <- if (is.null(pin$version)) record$Version else pin$version
      if (.policy_git(record) && is.null(pin$commit)) pin$commit <- tolower(record$RemoteSha)
      if (is.null(pin$sha256)) pin$sha256 <- record$SHA256
      if (!is.null(record$MD5sum)) pin$md5 <- tolower(record$MD5sum)
      fields <- c("Source", "Repository", "RemoteHost", "RemoteUsername", "RemoteRepo",
                  "RemoteSubdir", "RemoteUrl", "RemoteRepos")
      mandatory <- record[intersect(fields, names(record))]
      pin$source <- c(pin$source, mandatory[setdiff(names(mandatory), names(pin$source))])
    }
    if (!is.null(pin$version) && !is.null(record) &&
        !identical(pin$version, record$Version)) fail("version")
    if (!is.null(pin$commit)) {
      if (!is.null(record) && (!.policy_git(record) ||
          !identical(tolower(record$RemoteSha), pin$commit))) fail("commit")
      if (is.null(record) && is.null(pin$source)) fail("Git source")
    }
    if (!is.null(pin$sha256)) {
      if (!is.null(record$SHA256) &&
          !identical(tolower(record$SHA256), tolower(pin$sha256))) fail("SHA256")
      if (.policy_git(record) || .policy_git(pin$source) || !is.null(pin$commit)) fail("archive")
      pin$sha256 <- tolower(pin$sha256)
    }
    source <- pin$source
    if (!is.null(source)) {
      type <- tolower(source$Source)
      if (!is.null(record) && !identical(tolower(record$Source), type)) fail("source")
      if (type == "repository") {
        repos <- .policy_repositories(lock)
        origin <- .recovery_record_repository(source, repos)
        if (is.na(origin) || !grepl("^(https?|file)://", origin) ||
            (!is.null(record) && !identical(.policy_record_repository(record, repos), origin)) ||
            (!is.null(source$RemoteRepos) && !identical(.recovery_url(source$RemoteRepos), origin))) {
          fail("repository")
        }
        source$Repository <- NULL
        source$RemoteRepos <- origin
      } else if (type == "bioconductor") {
        if (is.null(lock$Bioconductor$Version)) fail("Bioconductor release")
        pin$bioc <- lock$Bioconductor$Version
      } else if (type %in% c("github", "gitlab", "bitbucket")) {
        if (any(!c("RemoteHost", "RemoteUsername", "RemoteRepo") %in% names(source))) fail("Git source")
      } else if (!type %in% c("git", "url") || is.null(source$RemoteUrl)) fail("source")
      for (key in setdiff(names(source), "Source")) {
        if (!is.null(record[[key]]) && !identical(source[[key]], record[[key]])) fail(key)
      }
      pin$source <- source
    }
    policy$identities[[pkg]] <- pin
  }
  policy
}

# Only change in-memory request records, including lockless discovery records.
.policy_apply_pins <- function(lock) {
  pins <- getOption("renvvv.package.policy")$identities
  for (pkg in intersect(names(lock$Packages), names(pins))) {
    pin <- pins[[pkg]]
    rec <- lock$Packages[[pkg]]
    if (!is.null(pin$version) && !identical(rec$Version, pin$version)) {
      rec$Version <- pin$version
      rec$Hash <- NULL
    }
    if (!is.null(pin$commit) && !identical(tolower(rec$RemoteSha), pin$commit)) {
      stop("Cannot verify requested Git commit for ", pkg, ".", call. = FALSE)
    }
    if (!is.null(pin$sha256)) rec$SHA256 <- pin$sha256
    lock$Packages[[pkg]] <- rec
  }
  lock
}

.policy_required <- function(bound) {
  !is.null(bound) && !identical(bound$client, "DESCRIPTION")
}

.policy_allows <- function(record, version, required = FALSE) {
  policy <- getOption("renvvv.package.policy")
  if (is.null(policy)) return(TRUE)
  pkg <- record$Package
  pin <- policy$identities[[pkg]]
  if (!is.null(pin$version) && !identical(unname(version), pin$version)) return(FALSE)
  from <- policy$anchors[[pkg]]
  if (is.null(from)) from <- record$Version
  if (!.update_scalar(unname(version), "^[0-9]+([.-][0-9]+)+$")) return(FALSE)
  if (is.null(from) || identical(unname(version), from)) return(TRUE)
  if (isTRUE(policy$strict)) return(FALSE)
  # Hard skips are never published. An existing version can still satisfy
  # an incoming edge, provided it has the required identity.
  if (pkg %in% policy$skip) return(TRUE)
  specific <- pkg %in% names(policy$limits)
  cap <- if (specific) policy$limits[[pkg]] else policy$limit
  if (identical(cap, "major")) return(TRUE)
  if (identical(cap, "exact")) return(FALSE)
  if (required && identical(cap, "minor") && !specific && !isTRUE(policy$explicit_limit)) return(TRUE)
  parts <- numeric_version(c(from, version), strict = FALSE)
  if (anyNA(parts)) return(FALSE)
  parts <- unclass(parts)
  n <- if (identical(cap, "patch")) 2L else 1L
  identical(parts[[1L]][seq_len(n)], parts[[2L]][seq_len(n)])
}

.policy_pin_matches <- function(record, desc, path = NULL) {
  pin <- getOption("renvvv.package.policy")$identities[[record$Package]]
  if (is.null(pin)) return(TRUE)
  if (!identical(unname(desc["Package"]), record$Package) ||
      (!is.null(pin$version) && !identical(unname(desc["Version"]), pin$version)) ||
      (!is.null(pin$commit) && !identical(tolower(unname(desc["RemoteSha"])), pin$commit)) ||
      (!is.null(pin$md5) && !identical(tolower(unname(desc["RemoteArchiveMD5sum"])), pin$md5)) ||
      (!is.null(pin$sha256) && !identical(tolower(unname(desc["RemoteArchiveSHA256"])), pin$sha256))) {
    return(FALSE)
  }
  source <- pin$source
  if (is.null(source)) return(TRUE)
  type <- tolower(source$Source)
  if (type == "repository") {
    if (!.recovery_same_origin(desc, record$Package, source$RemoteRepos)) return(FALSE)
    source$RemoteRepos <- NULL
  } else if (type == "bioconductor") {
    if (!.update_bioc_url(unname(desc["RemoteRepos"]), pin$bioc)) return(FALSE)
  } else if (!identical(tolower(unname(desc["RemoteType"])), type)) return(FALSE)
  all(vapply(setdiff(names(source), "Source"), function(key) {
    identical(unname(desc[key]), source[[key]])
  }, FALSE))
}
