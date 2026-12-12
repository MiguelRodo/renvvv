.release_download <- function(url, dest) {
  status <- utils::download.file(url, dest, mode = "wb", quiet = TRUE, method = "libcurl")
  if (status != 0L) stop("Release download failed.", call. = FALSE)
}

.release_https <- function(url) {
  is.character(url) && length(url) == 1L &&
    grepl("^https://[[:alnum:]][[:alnum:].-]*/[^?#[:space:]]+$", url)
}

.release_catalogue <- function(catalogue = NULL, repo = NULL) {
  if (!is.null(repo)) {
    if (!is.null(catalogue)) stop("Supply repo or catalogue, not both.")
    if (!is.character(repo) || length(repo) != 1L ||
        !grepl("^[a-zA-Z0-9-]+/[a-zA-Z0-9_.-]+$", repo) || basename(repo) %in% c(".", ".."))
      stop("Expected a GitHub repo in owner/name form.")
    catalogue <- paste0("https://raw.githubusercontent.com/", repo, "/HEAD/releases.json")
  }
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Release catalogues require jsonlite.")
  if (!is.character(catalogue) || length(catalogue) != 1L || is.na(catalogue)) {
    stop("Supply one trusted local catalogue file or HTTPS URL.")
  }
  if (.release_https(catalogue)) {
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path))
    tryCatch(.release_download(catalogue, path), error = function(e) {
      stop("Cannot read the catalogue at ", catalogue, ". Check visibility and URL. ",
           conditionMessage(e), call. = FALSE)
    })
  } else {
    if (!file.exists(catalogue) || dir.exists(catalogue)) {
      stop("Supply a trusted local catalogue file or HTTPS URL.")
    }
    path <- normalizePath(catalogue, mustWork = TRUE)
  }
  data <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(data) || anyDuplicated(names(data)) || !identical(data[["schema"]], 1L) ||
      !is.list(data[["assets"]]) || !is.null(names(data$assets)) ||
      !all(vapply(data$assets, function(a) is.list(a) && !anyDuplicated(names(a)), FALSE))) {
    stop("Invalid release catalogue. Expected schema 1 and an assets array.")
  }
  if (!is.null(repo)) {
    prefix <- tolower(paste0("https://github.com/", repo, "/releases/download/"))
    for (a in data$assets) {
      if (identical(a$status, "published") && !isTRUE(startsWith(tolower(a$url), prefix)))
        stop("Published asset is outside the requested GitHub repository.")
    }
  }
  data$assets
}

# A repository name alone cannot identify a Git pin or a nonstandard mirror.
.release_matches <- function(asset, record) {
  if (is.null(record)) return(TRUE)
  if (!identical(record$Package, asset$package) || !identical(record$Version, asset$version) ||
      !is.null(record$Path)) return(FALSE)
  if (.policy_git(record)) {
    if (asset$source %in% c("CRAN", "Bioconductor") ||
        !identical(record$RemoteSha, asset$revision) || !is.null(record$RemoteSubdir)) return(FALSE)
    repo <- sub("@.*$", "", asset$source)
    url <- paste0("https://github.com/", repo)
    if (!is.null(record$RemoteUrl) && !record$RemoteUrl %in% c(url, paste0(url, ".git"))) return(FALSE)
    if (identical(tolower(record$Source), "git") && !is.null(record$RemoteUrl)) return(TRUE)
    return(identical(tolower(record$Source), "github") &&
             (is.null(record$RemoteHost) || record$RemoteHost %in% c("github.com", "api.github.com")) &&
             identical(paste(record$RemoteUsername, record$RemoteRepo, sep = "/"), repo))
  }
  if (!is.null(record$RemoteType) && !record$RemoteType %in% c("standard", "cran", "bioc")) return(FALSE)
  if (!is.null(record$RemoteSha) && !identical(record$RemoteSha, asset$version)) return(FALSE)
  if (!is.null(record$git_last_commit) &&
      (!isTRUE(grepl("^[[:xdigit:]]{7,40}$", record$git_last_commit)) ||
       !startsWith(asset$revision, record$git_last_commit))) return(FALSE)
  if (asset$source == "CRAN") {
    return(identical(record$Source, "Repository") &&
             (isTRUE(record$Repository %in% c("CRAN", "PPM", "RSPM")) ||
                .policy_cran_mirror(record$Repository)) &&
             (is.null(record$RemoteRepos) || .policy_cran_mirror(record$RemoteRepos)))
  }
  if (asset$source != "Bioconductor") return(FALSE)
  url <- paste0("https://bioconductor.org/packages/", asset$bioc, "/bioc")
  (identical(record$Source, "Bioconductor") ||
     (identical(record$Source, "Repository") && identical(record$Repository, url))) &&
    (is.null(record$Repository) || record$Repository %in% c(url, paste("Bioconductor", asset$bioc))) &&
    (is.null(record$RemoteRepos) || identical(record$RemoteRepos, url))
}

.release_validate <- function(asset) {
  required <- c("package", "version", "source", "revision", "source_url", "source_sha256",
                "os", "distro", "arch", "r_patch", "reviewer", "sha256", "status", "url")
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  if (!all(vapply(asset[required], scalar, FALSE)) || !"bioc" %in% names(asset) ||
      (!is.null(asset$bioc) && (!scalar(asset$bioc) || !grepl("^[0-9]+[.][0-9]+$", asset$bioc))) ||
      !grepl("^[a-zA-Z][a-zA-Z0-9.]*$", asset$package) ||
      !grepl("^[0-9]+([.-][0-9]+)+$", asset$version) ||
      !all(grepl("^[[:xdigit:]]{64}$", c(asset$sha256, asset$source_sha256))) ||
      !.release_https(asset$source_url)) stop("Invalid release asset metadata or checksum.")
  if (asset$source %in% c("Bioconductor", "CRAN")) {
    if ((asset$source == "Bioconductor" && is.null(asset$bioc)) ||
        !(asset$revision %in% c(asset$version, asset$source_sha256) ||
          grepl("^[[:xdigit:]]{40}$", asset$revision))) stop("Invalid repository revision.")
  } else {
    repo <- sub("@.*$", "", asset$source)
    if (!grepl("^[a-zA-Z0-9-]+/[a-zA-Z0-9_.-]+@[[:xdigit:]]{40}$", asset$source) ||
        basename(repo) %in% c(".", "..") ||
        !identical(asset$source, paste0(repo, "@", asset$revision)) ||
        !identical(asset$source_url, paste0("https://codeload.github.com/", repo,
                                            "/tar.gz/", asset$revision))) stop("Invalid Git source pin.")
  }
  if (!.release_asset_url(asset$url, asset$package, asset$version)) {
    stop("Expected a versioned GitHub release asset URL for ", asset$package, "-", asset$version, ".")
  }
}

.release_asset_url <- function(url, package, version) {
  if (!.release_https(url) || is.null(package) || is.null(version)) return(FALSE)
  tag <- paste(package, version, sep = "-")
  prefix <- paste0(package, "_", version, "-")
  host <- "^https://github[.]com/[a-zA-Z0-9-]+/[a-zA-Z0-9_.-]+/releases/download/"
  identity <- sub(host, "", dirname(url))
  # Immutable releases can add a target under a fresh, numbered identity.
  !grepl("/[.]{1,2}/", url) &&
    identical(sub("-r([2-9]|[1-9][0-9]+)$", "", identity), tag) &&
    grepl(host, url) && startsWith(basename(url), prefix) &&
    grepl("^[a-zA-Z0-9_.-]+[.]tar[.]gz$", substring(basename(url), nchar(prefix) + 1L))
}

.release_choices <- function(assets, package, version = NULL, record = NULL) {
  platform <- .provider_platform(NULL, character())
  bioc <- Sys.getenv("R_BIOC_VERSION", unset = platform$bioc)
  if (!is.na(platform$bioc) && !identical(platform$bioc, bioc))
    stop("Conflicting Bioconductor versions in the current environment.")
  target <- list(os = tolower(platform$os), distro = platform$distro, arch = platform$arch,
                 r_patch = as.character(getRversion()), bioc = if (!is.na(bioc)) bioc)
  candidates <- Filter(function(a) identical(a$package, package) &&
    identical(a$status, "published") && identical(a[["redistribution_approved"]], TRUE), assets)
  reason <- "no approved published assets for this package"
  if (!is.null(version) && length(candidates)) {
    reason <- paste("available approved versions", paste(unique(vapply(candidates, `[[`, "", "version")),
                                                         collapse = ", "))
    candidates <- Filter(function(a) identical(a$version, version), candidates)
  }
  rows <- lapply(candidates, function(a) {
    .release_validate(a)
    different <- names(target)[!vapply(names(target), function(k) identical(a[[k]], target[[k]]), FALSE)]
    if (platform$os != "Linux") different <- union(different, "Linux required")
    if (!.release_matches(a, record)) different <- c(different, "source revision")
    list(asset = a, reason = paste(different, collapse = ", "))
  })
  if (length(rows)) {
    rows <- rows[order(numeric_version(vapply(rows, function(x) x$asset$version, "")), decreasing = TRUE)]
    reason <- paste("incompatible", paste(unique(vapply(rows, `[[`, "", "reason")), collapse = " / "))
  }
  list(rows = rows, reason = reason)
}

.release_select <- function(assets, package, version, record = NULL, optional = FALSE) {
  choices <- .release_choices(assets, package, version, record)
  matches <- Filter(function(x) !nzchar(x$reason), choices$rows)
  if (!length(matches)) {
    if (optional) return(NULL)
    stop("No approved compatible binary for ", package, "@", if (is.null(version)) "latest" else version,
         " (", choices$reason, ").", call. = FALSE)
  }
  best <- matches[[1L]]$asset
  if (length(matches) > 1L && utils::compareVersion(matches[[2L]]$asset$version, best$version) == 0L)
    stop("Ambiguous release catalogue matches for ", package, "@", best$version, ".")
  best
}

#' List approved GitHub Release binaries for this R environment
#'
#' Reads releases.json at the root of the default branch. No binary is downloaded.
#' @param package One package name without a version.
#' @param repo GitHub repository in owner/name form. Supply this or `catalogue`.
#' @param catalogue Trusted local schema 1 JSON file or HTTPS URL.
#' @param compatible_only If false, include other approved targets with reasons.
#' @return A data frame sorted by decreasing package version.
#' @examples
#' \dontrun{
#' renv3_github_release_binaries("examplePkg", repo = "example/binaries")
#' }
#' @export
#' @rdname renvvv_github_release_binaries
#' @aliases renvvv_github_release_binaries
renv3_github_release_binaries <- function(package, repo = NULL, catalogue = NULL,
                                           compatible_only = TRUE) {
  if (!is.character(package) || length(package) != 1L || !grepl("^[A-Za-z][A-Za-z0-9.]*$", package))
    stop("Supply one package name without a version.")
  choices <- .release_choices(.release_catalogue(catalogue, repo), package)
  rows <- choices$rows
  if (compatible_only) rows <- Filter(function(x) !nzchar(x$reason), rows)
  if (!length(rows)) message("No matching binaries for ", package, " (", choices$reason, ").")
  fields <- c("package", "version", "r_patch", "bioc", "os", "distro", "arch", "source",
              "revision", "url", "sha256", "source_url", "source_sha256")
  out <- lapply(fields, function(key) vapply(rows, function(row) {
    value <- row$asset[[key]]
    if (is.null(value)) NA_character_ else value
  }, ""))
  out <- as.data.frame(stats::setNames(out, fields), stringsAsFactors = FALSE)
  out$reason <- vapply(rows, `[[`, "", "reason")
  out$compatible <- !nzchar(out$reason)
  out
}

.release_fetch <- function(asset, directory) {
  asset <- .release_select(list(asset), asset$package, asset$version)
  directory <- normalizePath(directory, mustWork = TRUE)
  tmp <- tempfile("release-", tmpdir = directory)
  if (!dir.create(tmp, mode = "0700")) stop("Cannot create release staging directory.")
  on.exit(.recovery_cleanup(tmp))
  archive <- file.path(tmp, "asset.tar.gz")
  .release_download(asset$url, archive)
  if (!identical(.policy_sha256(archive), tolower(asset$sha256))) {
    stop("Release SHA256 checksum mismatch or verifier unavailable.")
  }

  # A published checksum does not make links, special files or traversal safe.
  # Inspect both member types and names before extracting even DESCRIPTION.
  listing <- system2("tar", c("-tvzf", shQuote(archive)), stdout = TRUE, stderr = TRUE,
                     env = "LC_ALL=C")
  root <- paste0(asset$package, "/")
  members <- utils::untar(archive, list = TRUE, tar = "internal")
  files <- substring(members, nchar(root) + 1L)
  if (!is.null(attr(listing, "status")) || length(listing) != length(members) ||
      !all(grepl("^[-d]", listing)) || !all(startsWith(members, root)) ||
      any(grepl("(^|/)[.]{1,2}(/|$)|//|[[:cntrl:]]", members)) ||
      any(grepl("\\\\", members)) || anyDuplicated(members) ||
      !all(c("DESCRIPTION", "Meta/package.rds") %in% files)) {
    stop("Unsafe or incomplete release binary archive.")
  }
  member <- paste0(root, "DESCRIPTION")
  utils::untar(archive, files = member, exdir = tmp, tar = "internal")
  dcf <- read.dcf(file.path(tmp, member))
  if (nrow(dcf) != 1L) stop("Invalid binary DESCRIPTION.")
  desc <- dcf[1L, ]
  expected <- c(Package = asset$package, Version = asset$version,
                "X-Binary-Source" = asset$source, "X-Binary-Revision" = asset$revision,
                "X-Binary-Source-SHA256" = asset$source_sha256)
  if (!identical(desc[names(expected)], expected)) stop("Release binary source provenance mismatch.")
  git <- !asset$source %in% c("CRAN", "Bioconductor")
  if (git) {
    repo <- paste(desc["RemoteUsername"], desc["RemoteRepo"], sep = "/")
    if (!identical(unname(desc["RemoteSha"]), asset$revision) ||
        !identical(unname(desc["RemoteType"]), "github") ||
        (!is.na(desc["RemoteHost"]) && !desc["RemoteHost"] %in% c("github.com", "api.github.com")) ||
        !identical(repo, sub("@.*$", "", asset$source))) stop("Conflicting Git provenance.")
  } else if ((!is.na(desc["RemoteSha"]) && desc["RemoteSha"] != asset$version) ||
             (!is.na(desc["RemoteType"]) && !desc["RemoteType"] %in% c("standard", "cran", "bioc"))) {
    stop("Conflicting binary source provenance.")
  }
  if (!.policy_built(desc, files) ||
      !startsWith(desc["Built"], paste0("R ", asset$r_patch, ";")) ||
      (grepl("^[^;]+; *;", desc["Built"]) && !.policy_pure(files))) {
    stop("Incompatible release binary build.")
  }
  dest <- file.path(directory, paste0(asset$package, "_", asset$version, ".tar.gz"))
  if (!.recovery_absent(dest) || !file.rename(archive, dest)) stop("Cannot stage verified local archive.")
  dest
}

#' @export
renvvv_github_release_binaries <- renv3_github_release_binaries
