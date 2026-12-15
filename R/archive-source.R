# When a package is no longer in the current index (including R-version
# filtering), renv's archive fallback may cache a build with Repository: CRAN
# but no RemoteRepos URL. That label is not proof of origin. It is only a
# signal to try a fresh, exact archive from the locked mirror.
.policy_archive_retry <- function(record, origin, dir) {
  selected <- isTRUE(origin %in% .repository_override())
  if (!identical(record$Source, "Repository") || !is.null(record$Path) ||
      any(grepl("^Remote(?!s$)|^git_", names(record), perl = TRUE)) ||
      (!selected && !isTRUE(origin %in% c("https://cloud.r-project.org", "https://cran.r-project.org",
                                           "https://cran.rstudio.com")))) return(NULL)
  unlabeled <- function(desc, pkg, path) {
    identical(unname(desc["Package"]), pkg) &&
      identical(unname(desc["Version"]), record$Version) &&
      (identical(unname(desc["Repository"]), "CRAN") ||
         (selected && (is.na(desc["Repository"]) || desc["Repository"] %in%
                       c(record$Repository, origin)))) &&
      !any(grepl("^Remote(?!s$)", names(desc), perl = TRUE))
  }
  if (!selected && !length(.recovery_cache_entries(record, origin, unlabeled))) return(NULL)
  .policy_source_file(record, origin, dir, archive = TRUE, valid = unlabeled,
                      label = if (selected) record$Repository else "CRAN")
}

# A Linux src/contrib URL can deliver a binary. Give renv the very same
# archive we inspected, including for repositories that change between reads.
.policy_source_file <- function(record, origin, dir, archive, valid, label) {
  pkg <- record$Package
  file <- paste0(pkg, "_", record$Version, ".tar.gz")
  url <- if (archive) paste(origin, "src/contrib/Archive", pkg, file, sep = "/") else
    paste(origin, "src/contrib", file, sep = "/")
  tmp <- tempfile("source-", tmpdir = dir)
  if (!dir.create(tmp, mode = "0700")) stop("Cannot stage archived source.")
  path <- file.path(tmp, file)
  tryCatch({
    if (suppressWarnings(.policy_archive_download(url, path)) != 0L) return(NULL)
    if (!is.null(record$SHA256) && !identical(.policy_sha256(path), tolower(record$SHA256))) {
      stop("SHA256 checksum mismatch for ", pkg)
    }
    if (!is.null(record$MD5sum) && !identical(unname(tools::md5sum(path)), tolower(record$MD5sum))) {
      stop("MD5 checksum mismatch for ", pkg)
    }
    member <- paste0(pkg, "/DESCRIPTION")
    files <- utils::untar(path, list = TRUE, tar = "internal")
    if (sum(files == member) != 1L || paste0(pkg, "/Meta/package.rds") %in% files) return(NULL)
    utils::untar(path, files = member, exdir = tmp, tar = "internal")
    desc <- read.dcf(file.path(tmp, member))[1L, ]
    if (!valid(desc, pkg, NULL) || !is.na(desc["Built"])) return(NULL)
    list(Source = "Local", Path = path, Cacheable = FALSE, RemoteType = "standard",
         RemoteRepos = origin, RemoteReposName = label)
  }, error = function(e) {
    if (.recovery_fatal(e)) stop(e)
    cli::cli_alert_info("Cannot verify archived source for {pkg}.")
    NULL
  })
}

.policy_archive_download <- function(url, path) {
  utils::download.file(url, path, mode = "wb", quiet = TRUE)
}

.policy_verify_sources <- function(plan, dir) {
  for (pkg in names(plan$acquisition)[plan$acquisition == "source"]) {
    record <- plan$requested[[pkg]]
    if (.policy_git(record) || !is.null(plan$records[[pkg]]$Path) || pkg %in% plan$blocked) next
    origin <- plan$repo_of[[pkg]]
    valid <- function(desc, pkg, path) {
      identical(unname(desc["Package"]), pkg) && identical(unname(desc["Version"]), record$Version) &&
        (is.na(desc["RemoteRepos"]) || identical(.recovery_url(unname(desc["RemoteRepos"])), origin)) &&
        (is.na(desc["RemoteType"]) || desc["RemoteType"] %in% c("standard", "cran", "bioc"))
    }
    for (archive in c(FALSE, TRUE)) {
      source <- .policy_source_file(record, origin, dir, archive, valid, origin)
      if (!is.null(source)) break
    }
    if (is.null(source)) {
      plan$acquisition[pkg] <- "unknown"
      plan$blocked <- union(plan$blocked, pkg)
    } else {
      plan$records[[pkg]][names(source)] <- source
    }
  }
  plan
}
