.populate_bioc_validate <- function(bioc) {
  if (!is.character(bioc) || length(bioc) != 1L || !grepl("^[0-9]+[.][0-9]+$", bioc)) {
    stop("bioc must be a numeric release string, e.g. '3.20'.")
  }
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    stop("BiocManager is required to verify the requested Bioconductor release.")
  }
  # A forced version bypasses BiocManager's R compatibility checks.
  forced <- Sys.getenv("R_BIOC_VERSION", unset = NA_character_)
  if (!is.na(forced)) {
    Sys.unsetenv("R_BIOC_VERSION")
    on.exit(Sys.setenv(R_BIOC_VERSION = forced))
  }
  diagnosis <- "BIOCONDUCTOR_ONLINE_VERSION_DIAGNOSIS"
  if (!isTRUE(as.logical(getOption(diagnosis, Sys.getenv(diagnosis, "TRUE"))))) {
    stop("Cannot verify Bioconductor compatibility with version diagnosis disabled.")
  }
  old <- options(repos = c(CRAN = "@CRAN@"))
  on.exit(options(old), add = TRUE)
  repos <- BiocManager::repositories(version = bioc, type = "source")
  if (!identical(repos[["BioCsoft"]], .policy_bioc_repos(bioc)[["BioCsoft"]])) {
    stop("Cannot verify official repositories for Bioconductor ", bioc)
  }
}

.populate_bioc_index <- function(repos) {
  utils::available.packages(repos = repos, type = "source",
                            fields = c("git_url", "git_branch", "git_last_commit"))
}

# BiocVersion commonly retains a development marker. When the index omits
# the revision, read it from the indexed release tarball before cache reuse.
.populate_bioc_marker <- function(row) {
  tmp <- tempfile("bioc-")
  if (!dir.create(tmp, mode = "0700")) stop("Cannot stage BiocVersion.")
  on.exit(unlink(tmp, recursive = TRUE))
  file <- paste0("BiocVersion_", row["Version"], ".tar.gz")
  path <- file.path(tmp, file)
  if (.policy_archive_download(paste(row["Repository"], file, sep = "/"), path) != 0L ||
      !identical(unname(tools::md5sum(path)), unname(row["MD5sum"]))) {
    stop("Cannot verify BiocVersion source.")
  }
  member <- "BiocVersion/DESCRIPTION"
  utils::untar(path, files = member, exdir = tmp, tar = "internal")
  desc <- read.dcf(file.path(tmp, member))[1L, ]
  if (!identical(desc[c("Package", "Version")], row[c("Package", "Version")])) {
    stop("BiocVersion source differs from its index.")
  }
  desc[c("git_url", "git_branch", "git_last_commit")]
}

.populate_bioc <- function(lock, bioc = NULL) {
  locked <- lock$Bioconductor$Version
  if (is.null(locked)) {
    if (!is.null(bioc)) stop("Release selection requires a locked Bioconductor release.")
    return(list(lock = lock, report = NULL))
  }
  if (!isTRUE(grepl("^[0-9]+[.][0-9]+$", locked))) stop("Invalid Bioconductor release.")
  if (!is.null(bioc)) .populate_bioc_validate(bioc)
  migrate <- !is.null(bioc) && !identical(bioc, locked)
  report <- list(locked = locked, target = if (migrate) bioc else locked,
                 migrated = migrate, substitutions = list())
  if (!migrate) {
    .strategy("Keeping locked Bioconductor ", locked, ". Release migration requires explicit selection.")
    return(list(lock = lock, report = report))
  }

  if (utils::compareVersion(bioc, locked) < 0L) stop("Cannot downgrade the locked Bioconductor release.")
  old <- .policy_bioc_repos(locked)
  new <- .policy_bioc_repos(bioc)
  repos <- .recovery_scope(list(R = lock$R), required = TRUE)
  channels <- match(repos, old)
  if (any(is.na(channels) & (names(repos) %in% names(old) |
                             startsWith(repos, "https://bioconductor.org/packages/")))) {
    stop("Mixed or unsupported Bioconductor repositories.")
  }
  packages <- lock$Packages
  origins <- vapply(packages, function(rec) {
    if (.policy_git(rec)) return(NA_character_)
    url <- .recovery_record_repository(rec, repos)
    if (identical(rec$Source, "Bioconductor")) {
      url <- .policy_bioc_source(rec, locked)
      if (!is.null(rec$Repository) && !identical(rec$Repository, paste("Bioconductor", locked))) {
        stop("Unsupported Bioconductor repository for ", rec$Package)
      }
    } else if (!identical(rec$Source, "Repository") || !url %in% old) {
      if (any(startsWith(c("", rec$Repository, rec$RemoteRepos), "https://bioconductor.org/packages/")) ||
          identical(rec$RemoteType, "bioc")) stop("Unknown Bioconductor origin for ", rec$Package)
      return(NA_character_)
    }
    if (url == old[["BioCcontainers"]]) url <- old[["BioCsoft"]]
    allowed <- c(url, if (url == old[["BioCsoft"]]) old[["BioCcontainers"]])
    if (!is.null(rec$Path) || !is.null(rec$RemoteUrl) ||
        (!is.null(rec$git_url) && !startsWith(rec$git_url, "https://git.bioconductor.org/")) ||
        (!is.null(rec$RemoteType) && !rec$RemoteType %in% c("standard", "bioc")) ||
        (!is.null(rec$RemoteRepos) && !rec$RemoteRepos %in% allowed) ||
        (!is.null(rec$RemoteSha) && !identical(rec$RemoteSha, rec$Version))) {
      stop("Unsupported Bioconductor origin for ", rec$Package)
    }
    unname(new[match(url, old)])
  }, "")
  origins <- origins[!is.na(origins)]
  if (!length(origins)) stop("No locked Bioconductor packages to migrate.")
  index <- .populate_bioc_index(unique(origins))
  for (pkg in names(origins)) {
    if (!identical(packages[[pkg]]$Package, pkg) ||
        !isTRUE(grepl("^[0-9]+([.-][0-9]+)+$", packages[[pkg]]$Version))) {
      stop("Invalid locked Bioconductor package or version: ", pkg)
    }
    origin <- origins[[pkg]]
    i <- which(index[, "Package"] == pkg &
                 index[, "Repository"] == utils::contrib.url(origin, type = "source"))
    if (!length(i)) {
      # Leave the node in the dependency graph, with no installable origin.
      # Falling back to the old source here would mix two Bioconductor releases.
      reason <- paste("No verified source for", pkg, "in Bioconductor", bioc)
      report$unavailable[[pkg]] <- reason
      lock$Packages[[pkg]] <- list(Package = pkg, Version = packages[[pkg]]$Version,
                                   Source = "Unavailable")
      .strategy(reason, ". Continuing with independent packages.")
      next
    }
    if (length(i) != 1L) stop("Ambiguous source for ", pkg, " in Bioconductor ", bioc)
    row <- index[i, ]
    version <- unname(row["Version"])
    if (!grepl("^[0-9]+([.-][0-9]+)+$", version) ||
        (pkg == "BiocVersion" && !startsWith(version, paste0(bioc, ".")))) {
      stop("Invalid target version for ", pkg)
    }
    if (utils::compareVersion(version, packages[[pkg]]$Version) < 0L) {
      stop("Target Bioconductor release would downgrade ", pkg)
    }
    git <- c("git_url", "git_branch", "git_last_commit")
    if (pkg == "BiocVersion" && anyNA(row[git])) row[git] <- .populate_bioc_marker(row)
    fields <- intersect(names(row), c("Package", "Version", "Depends", "Imports", "LinkingTo", git))
    rec <- as.list(row[fields[!is.na(row[fields])]])
    rec$Source <- "Bioconductor"
    rec$Repository <- paste("Bioconductor", bioc)
    rec$RemoteRepos <- origin
    if (pkg == "BiocVersion" && (anyNA(row[git]) ||
        !.policy_bioc_branch(row[c("Version", git)], rec, origin, bioc))) {
      stop("Cannot verify BiocVersion release marker.")
    }
    rec$Requirements <- setdiff(.policy_deps(rec)$package, c("R", .recovery_base_packages()))
    lock$Packages[[pkg]] <- rec
    report$substitutions[[pkg]] <- list(package = pkg, from = packages[[pkg]]$Version,
                                        to = version, origin = origin)
  }
  repos[!is.na(channels)] <- new[channels[!is.na(channels)]]
  lock$R$Repositories <- as.list(repos)
  lock$Bioconductor$Version <- bioc
  .strategy("Migrating Bioconductor ", locked, " to ", bioc,
            " in memory. Successful migrations count as substitutions. The lockfile is unchanged.")
  list(lock = lock, report = report)
}
