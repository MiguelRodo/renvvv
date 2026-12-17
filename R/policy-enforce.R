# Resolve identity once, before selecting roots or creating a disposable plan.
# Never derive a retry's baseline from a substitution made in an earlier pass.
.policy_anchors <- function(lock, library) {
  records <- lock$Packages
  anchors <- lapply(records, function(rec) rec$Version)
  if (length(library) && dir.exists(library)) {
    extra <- setdiff(list.files(library), names(records))
    for (pkg in extra) {
      version <- .pkg_installed_version(pkg, library)
      if (!is.na(version)) anchors[[pkg]] <- version
    }
  }
  anchors
}

.policy_validate_pins <- function(policy, lock, library, anchors = .policy_anchors(lock, library)) {
  records <- lock$Packages
  policy$anchors <- anchors
  policy$identities <- list()
  policy$replacements <- character()
  for (pkg in names(policy$pins)) {
    pin <- policy$pins[[pkg]]
    record <- records[[pkg]]
    fail <- function(field) {
      stop("Missing or conflicting ", field, " evidence for package pin ", pkg, ".", call. = FALSE)
    }
    exact <- isTRUE(pin$exact)
    strict <- isTRUE(policy$strict)
    fields <- c("Source", "Repository", "RemoteType", "RemoteHost", "RemoteUsername",
                "RemoteRepo", "RemoteSubdir", "RemoteUrl", "RemoteRepos")
    source <- record[intersect(fields, names(record))]
    locked <- list(version = record$Version, source = source, commit = record$RemoteSha,
                   sha256 = record$SHA256)
    layers <- unlist(policy$sources$pins[[pkg]], use.names = TRUE)
    if (exact) {
      if (is.null(record$Version) || !identical(record$Package, pkg)) fail("locked version")
      if (is.null(record$Source)) fail("locked source")
      required <- c("version", "source", if (.policy_git(record)) "commit",
                    if (!is.null(record$SHA256)) "sha256")
      for (field in required) if (is.null(pin[[field]])) pin[[field]] <- "locked"
      if (!is.null(record$MD5sum)) pin$md5 <- tolower(record$MD5sum)
    }
    # For Git, an omitted subdirectory means the root, not a wildcard.
    moved <- is.list(pin$source) && .policy_git(pin$source) &&
      !identical(pin$source$RemoteSubdir, source$RemoteSubdir)
    evidence <- character()
    for (field in intersect(names(locked), names(pin))) {
      value <- locked[[field]]
      if (field == "commit" && !.policy_git(record)) value <- NULL
      if (field %in% c("commit", "sha256") && !is.null(value)) value <- tolower(value)
      if (identical(pin[[field]], "locked")) {
        if (!identical(record$Package, pkg) || !length(value)) fail(field)
        pin[[field]] <- value
        evidence[field] <- "lockfile"
      } else {
        layer <- if (field %in% names(layers)) layers[[field]] else "explicit"
        evidence[field] <- layer
        # A one-off field can override a saved exact identity. Fields
        # supplied together with exact must agree with the lock.
        order <- attr(policy, "layers")
        if (is.null(order)) order <- c("renvvv.json", "policy", "argument")
        override <- exact && field %in% names(layers) && !startsWith(layer, "renvvv.json") &&
          isTRUE(match(layer, order) > match(layers["exact"], order))
        if (strict || (exact && !override)) {
          if (field == "source") {
            if (moved || any(!vapply(names(pin$source), function(key) {
              identical(pin$source[[key]], value[[key]])
            }, FALSE))) fail(field)
            pin$source <- value
          } else if (!(field == "sha256" && is.null(value)) &&
                     !identical(pin[[field]], value)) fail(field)
        }
      }
    }
    if (!is.null(pin$commit) && !.update_scalar(pin$commit, "^[[:xdigit:]]{40}$")) fail("commit")
    if (!is.null(pin$sha256) && !.update_scalar(pin$sha256, "^[[:xdigit:]]{64}$")) fail("SHA256")
    if (!is.null(pin$version) && !.update_scalar(pin$version, "^[0-9]+([.-][0-9]+)+$")) fail("version")
    if (!is.null(pin$source)) {
      source <- .rule_pin(list(source = pin$source))$source
      type <- tolower(source$Source)
      if (type %in% c("repository", "bioconductor")) {
        # A session mirror can select a download location. It cannot prove
        # which repository the original lock intended.
        relative <- strict || exact || identical(evidence[["source"]], "lockfile")
        repositories <- .policy_repositories(lock, fallback = if (!relative) getOption("repos"))
        if (type == "bioconductor") {
          pin$bioc <- lock$Bioconductor$Version
          if (is.null(pin$bioc)) fail("Bioconductor release")
          pin$channels <- .policy_bioc_repos(pin$bioc, repositories)
          # Annotation and experiment records may identify their channel only by git_url.
          if (identical(evidence[["source"]], "lockfile")) source$git_url <- record$git_url
          origin <- .policy_record_repository(source, repositories, pin$bioc)
        } else {
          origin <- .recovery_record_repository(source, repositories)
          if (is.na(origin) && !is.null(source$RemoteRepos)) {
            origin <- .recovery_url(source$RemoteRepos)
          }
        }
        if (is.na(origin) || !grepl("^(https?|file)://", origin) || grepl("[?#@[:cntrl:]]", origin) ||
            (!is.null(source$RemoteRepos) && !identical(.recovery_url(source$RemoteRepos), origin))) {
          fail("repository")
        }
        pin$origin <- origin
      }
    }
    git <- .policy_git(if (is.null(pin$source)) record else pin$source)
    if (!is.null(pin$commit) && !git) fail("Git source")
    if (!is.null(pin$commit) && .update_scalar(pin$source$RemoteRef, "^[[:xdigit:]]{7,40}$") &&
        !startsWith(pin$commit, tolower(pin$source$RemoteRef))) fail("commit")
    if (!is.null(pin$sha256) && git) fail("archive")
    # A successful match to a deliberate replacement is still a difference
    # from the original lock. Additional evidence alone is not a replacement.
    if (!is.null(record) && any(vapply(names(evidence), function(field) {
      if (field == "source") {
        return(moved || any(vapply(intersect(names(pin$source), names(locked$source)), function(key) {
          a <- pin$source[[key]]
          b <- locked$source[[key]]
          if (key == "RemoteRepos") return(!identical(.recovery_url(a), .recovery_url(b)))
          !identical(a, b)
        }, FALSE)))
      }
      before <- locked[[field]]
      if (is.null(before)) return(FALSE)
      if (field != "version") before <- tolower(before)
      !identical(before, pin[[field]])
    }, FALSE))) policy$replacements <- c(policy$replacements, pkg)
    policy$sources$evidence[[pkg]] <- as.list(evidence)
    policy$identities[[pkg]] <- pin
    if (!is.null(pin$version) && !.policy_allows(list(Package = pkg), pin$version, policy = policy)) {
      fail("movement limit")
    }
  }
  policy
}

# Apply only to disposable request records. Remove stale transport and cache
# metadata when a replacement changes the requested identity.
.policy_apply_pins <- function(lock) {
  pins <- getOption("renvvv.package.policy")$identities
  for (pkg in intersect(names(lock$Packages), names(pins))) {
    pin <- pins[[pkg]]
    rec <- lock$Packages[[pkg]]
    source <- pin$source
    moved <- .policy_git(source) && !identical(source$RemoteSubdir, rec$RemoteSubdir)
    if (!is.null(source) && (moved || any(!vapply(names(source), function(key) {
      identical(source[[key]], rec[[key]])
    }, FALSE)))) {
      sha <- if (.policy_git(rec)) rec$RemoteSha
      rec <- rec[!grepl("^(Remote|git_|X-Binary-|Source$|Repository$|Path$)", names(rec))]
      rec[names(source)] <- source
      if (.policy_git(rec)) {
        if (is.null(rec$RemoteType)) rec$RemoteType <- tolower(rec$Source)
        rec$RemoteSha <- sha
        if (is.null(rec$RemoteRef) && !is.null(sha)) rec$RemoteRef <- sha
      } else if (identical(rec$Source, "URL")) {
        rec$RemoteType <- "url"
        rec$RemotePkgRef <- paste0("url::", rec$RemoteUrl)
      }
    }
    if (!is.null(pin$version) && !identical(rec$Version, pin$version)) {
      if (identical(rec$RemoteSha, rec$Version)) rec$RemoteSha <- NULL
      rec$Version <- pin$version
    }
    if (!is.null(pin$commit) && !identical(tolower(rec$RemoteSha), pin$commit)) {
      if (!.policy_git(rec)) stop("Cannot establish Git origin for ", pkg, ".")
      rec$RemoteSha <- pin$commit
      if (is.null(source$RemoteRef)) rec$RemoteRef <- pin$commit
      rec$RemotePkgRef <- NULL
    }
    if (!identical(rec, lock$Packages[[pkg]]) ||
        (!is.null(pin$sha256) && !identical(tolower(rec$SHA256), pin$sha256))) {
      rec$Hash <- rec$SHA256 <- rec$MD5sum <- NULL
    }
    if (!is.null(pin$sha256)) rec$SHA256 <- pin$sha256
    if (!is.null(pin$md5)) rec$MD5sum <- pin$md5
    lock$Packages[[pkg]] <- rec
  }
  lock
}

# A mirror may rebind a repository label, but a source pin fixes its original URL.
.policy_check_repositories <- function(lock, packages) {
  rules <- getOption("renvvv.package.policy")
  selected <- .policy_repositories(lock)
  for (pkg in intersect(setdiff(packages, rules$skip), names(rules$identities))) {
    pin <- rules$identities[[pkg]]
    if (is.null(pin$origin)) next
    record <- lock$Packages[[pkg]]
    if (is.null(record)) record <- pin$source
    origin <- .policy_record_repository(record, selected, lock$Bioconductor$Version)
    if (!identical(origin, pin$origin)) {
      stop("Repository selection conflicts with the source pin for ", pkg, ".", call. = FALSE)
    }
  }
}

.policy_required <- function(bound) !is.null(bound)

.policy_allows <- function(record, version, required = FALSE, policy = getOption("renvvv.package.policy")) {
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
  if (!is.null(pin$version) && !specific && !isTRUE(policy$explicit_limit)) return(TRUE)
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
  if (.policy_git(source) && .policy_git_conflict(desc, source)) return(FALSE)
  type <- tolower(source$Source)
  if (type == "repository") {
    if (!.recovery_same_origin(desc, record$Package, pin$origin)) return(FALSE)
    source$Repository <- NULL
    source$RemoteRepos <- NULL
  } else if (type == "bioconductor") {
    if (!identical(unname(desc["RemoteRepos"]), pin$origin) ||
        !.policy_source_matches(desc, c(list(Package = record$Package), source),
                                pin$origin, pin$bioc, path, pin$channels)) return(FALSE)
  } else if (!identical(tolower(unname(desc["RemoteType"])), type)) return(FALSE)
  all(vapply(setdiff(names(source), "Source"), function(key) {
    identical(unname(desc[key]), source[[key]])
  }, FALSE))
}
