# A positive mismatch takes precedence over missing evidence. Absent
# constraints (e.g. a lock without a digest) do not require a match.
.fidelity_summary <- function(states) {
  states <- setdiff(states, "not_applicable")
  if (!length(states)) "not_applicable" else if ("different" %in% states) "different" else
    if (all(states == "match")) "match" else "unverified"
}

.fidelity_label <- function(identity) {
  switch(identity, match = "exact", different = "different", unverified = "incomplete", "not_applicable")
}

.fidelity_compare <- function(locked, actual) {
  if (!length(locked)) return("not_applicable")
  if (length(locked) != 1L || anyNA(locked) || !nzchar(locked) ||
      length(actual) != 1L || anyNA(actual) || !nzchar(actual)) return("unverified")
  if (identical(locked, actual)) "match" else "different"
}

.fidelity_package <- function(record, desc, path, lock) {
  desc <- unlist(desc, use.names = TRUE)
  version <- .fidelity_compare(record$Version, unname(desc["Version"]))
  source <- if (length(desc)) .status_source(path, record, lock, desc, identity_only = TRUE) else "unverified"
  # renv Hash identifies the installed cache record. It is not an archive digest.
  hash <- NULL
  if (!is.null(record$Hash) && length(desc)) {
    target <- normalizePath(path, winslash = "/", mustWork = FALSE)
    root <- dirname(dirname(dirname(dirname(target))))
    if (root %in% normalizePath(renv::paths$cache(), winslash = "/", mustWork = FALSE) &&
        identical(basename(target), record$Package)) hash <- basename(dirname(target))
  }
  digests <- .policy_archive_fields(record)
  for (key in intersect(names(record), c("RemoteArchiveSHA256", "RemoteArchiveMD5sum",
                                          "X-Binary-Source-SHA256"))) {
    digests <- c(digests, stats::setNames(list(tolower(record[[key]])), key))
  }
  checksum <- .fidelity_summary(vapply(seq_along(digests), function(i) {
    key <- names(digests)[i]
    pattern <- if (endsWith(key, "MD5sum")) "^[[:xdigit:]]{32}$" else "^[[:xdigit:]]{64}$"
    actual <- tolower(unname(desc[key]))
    if (!isTRUE(grepl(pattern, digests[[i]])) || !isTRUE(grepl(pattern, actual))) return("unverified")
    .fidelity_compare(digests[[i]], actual)
  }, ""))
  cache <- .fidelity_compare(record$Hash, hash)
  built <- unname(desc["Built"])
  platform <- if (!length(built) || is.na(built) || !grepl("^R [0-9.]+;[^;]*;[^;]*;.", built)) {
    "unverified"
  } else if (.policy_built(desc, .policy_installed_files(path)) &&
             (!.policy_release_url(record) || .policy_release_target(record, lock$Bioconductor$Version))) {
    "match"
  } else "different"
  # Derive the installed release from observed metadata, never from the
  # requested target or the worker's Bioconductor setting.
  release <- character()
  if (length(desc)) {
    if (identical(record$Package, "BiocVersion")) {
      release <- sub("^([0-9]+[.][0-9]+).*", "\\1", unname(desc["Version"]))
    }
    repo <- unname(desc["Repository"])
    if (grepl("^Bioconductor [0-9]+[.][0-9]+$", repo)) release <- c(release, sub("^Bioconductor ", "", repo))
    remote <- unname(desc["RemoteRepos"])
    url <- "^https?://bioconductor[.]org/packages/([0-9]+[.][0-9]+)/.*"
    if (grepl(url, remote)) release <- c(release, sub(url, "\\1", remote))
    branch <- unname(desc["git_branch"])
    if (grepl("^RELEASE_[0-9]+_[0-9]+$", branch)) {
      release <- c(release, chartr("_", ".", sub("^RELEASE_", "", branch)))
    }
  }
  list(identity = .fidelity_summary(c(version, source, checksum, cache)), version = version,
       source = source, checksum = checksum, cache_hash = cache, platform = platform,
       bioconductor = unique(release))
}

.fidelity_report <- function(evidence, r, bioc) {
  current <- as.character(getRversion())
  releases <- unique(unlist(lapply(evidence, "[[", "bioconductor"), use.names = FALSE))
  comparison <- if (!length(releases)) .fidelity_compare(bioc, NULL) else
    .fidelity_summary(vapply(releases, function(x) .fidelity_compare(bioc, x), ""))
  list(package_identity = .fidelity_summary(vapply(evidence, "[[", "", "identity")),
       r_version = list(locked = r, current = current, status = .fidelity_compare(r, current)),
       bioconductor = list(locked = bioc, observed = I(as.character(releases)), status = comparison),
       platform = list(current = R.version$platform,
                       status = .fidelity_summary(vapply(evidence, "[[", "", "platform"))))
}
