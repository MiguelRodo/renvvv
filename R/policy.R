# The policy changes a disposable plan only. Keep requested identities separate
# from the plan so publication still checks the original source (including pins).
.policy_validate <- function(binary_policy) {
  if (!is.null(binary_policy) && !identical(binary_policy, "exact") &&
      !identical(binary_policy, "exact_or_newer")) {
    stop("binary_policy must be 'exact' or 'exact_or_newer'.", call. = FALSE)
  }
}

# NeedsCompilation describes the source tarball. A package can declare
# "yes" and ship no native code (e.g. tidyselect 1.2.1). Only accept that
# exception after inspecting the installed payload or binary archive.
.policy_pure <- function(files) {
  all(c("DESCRIPTION", "Meta/package.rds") %in% files) &&
    !anyNA(files) &&
    !any(grepl("(^|/)(libs|bin|exec|[.][.])(/|$)|[.](so([.][0-9]+)*|dll|dylib|o|a|exe)$",
               files, ignore.case = TRUE))
}

.policy_installed_files <- function(path) {
  if (is.null(path) || !dir.exists(path)) return(NULL)
  files <- list.files(path, all.files = TRUE, recursive = TRUE, include.dirs = TRUE, no.. = TRUE)
  if (any(nzchar(Sys.readlink(file.path(path, files)), keepNA = TRUE), na.rm = TRUE)) return(NULL)
  files
}

.policy_built <- function(desc, files = NULL) {
  built <- unname(desc["Built"])
  if (is.na(built)) return(FALSE)
  parts <- trimws(strsplit(built, ";", fixed = TRUE)[[1L]])
  series <- paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = ".")
  # On glibc Linux a conda build and the corresponding pc build have the
  # same target ABI. Keep distro selection in discovery and renv's cache key.
  abi <- function(x) sub("^x86_64-conda-linux-gnu$", "x86_64-pc-linux-gnu", x)
  length(parts) >= 4L && startsWith(parts[1L], paste0("R ", series, ".")) &&
    (abi(parts[2L]) == abi(R.version$platform) ||
       (!nzchar(parts[2L]) &&
        (!identical(unname(desc["NeedsCompilation"]), "yes") || .policy_pure(files)))) &&
    parts[4L] == .Platform$OS.type
}

.policy_git <- function(record) {
  any(tolower(c(record$Source, record$RemoteType)) %in% c("git", "github", "gitlab", "bitbucket"))
}

.policy_git_conflict <- function(desc, record) {
  type <- tolower(unname(desc["RemoteType"]))
  providers <- c("github", "gitlab", "bitbucket")
  pinned <- intersect(tolower(c(record$Source, record$RemoteType)), providers)
  (!is.na(type) && !type %in% c("git", providers)) ||
    (type %in% providers && any(pinned != type)) ||
    (is.null(record$RemoteSubdir) && !is.na(desc["RemoteSubdir"]) && nzchar(desc["RemoteSubdir"]))
}

# These endpoints publish the same public CRAN release stream. Never
# generalize this across snapshots, custom repositories, or PPM /all.
.policy_cran_mirror <- function(url) {
  isTRUE(grepl(paste0(
    "^https://((cloud[.]r-project[.]org|cran[.](r-project[.]org|rstudio[.]com))|",
    "(packagemanager[.](posit[.]co|rstudio[.]com)|p3m[.]dev)/cran/(__linux__/[a-z]+/)?latest)/?$"
  ), url))
}

.policy_bioc_repos <- function(bioc, repositories = NULL) {
  urls <- paste0("https://bioconductor.org/packages/", bioc, "/",
                 c("bioc", "data/annotation", "data/experiment", "workflows", "books",
                   "container-binaries/bioconductor_docker"))
  names(urls) <- c("BioCsoft", "BioCann", "BioCexp", "BioCworkflows", "BioCbooks", "BioCcontainers")
  labels <- intersect(names(urls), names(repositories))
  if (length(labels)) urls[labels] <- repositories[labels]
  urls
}

.policy_bioc_source <- function(record, bioc, repositories = NULL) {
  urls <- .policy_bioc_repos(bioc, repositories)
  if (isTRUE(record$Repository %in% setdiff(names(urls), "BioCcontainers"))) {
    return(urls[[record$Repository]])
  }
  remote <- record$RemoteRepos
  if (isTRUE(remote %in% urls) && remote != urls[["BioCcontainers"]]) return(remote)
  if (isTRUE(grepl("/data/annotation/", record$git_url))) return(urls[["BioCann"]])
  if (isTRUE(grepl("/data/experiment/", record$git_url))) return(urls[["BioCexp"]])
  urls[["BioCsoft"]]
}

.policy_is_bioc <- function(record, repository, bioc, repositories) {
  identical(record$Source, "Bioconductor") ||
    (!is.null(bioc) && .policy_bioc_origin(repository, .policy_bioc_repos(bioc, repositories)))
}

.policy_bioc_origin <- function(repository, channels) {
  repository %in% channels || isTRUE(startsWith(repository, "https://bioconductor.org/"))
}

# NA distinguishes missing or malformed revision evidence from a known conflict.
.policy_bioc_identity <- function(desc, record, bioc) {
  if (!is.null(bioc) && isTRUE(startsWith(desc["Repository"], "Bioconductor ")) &&
      desc["Repository"] != paste("Bioconductor", bioc)) return(FALSE)
  for (field in c("git_url", "git_branch")) {
    if (!is.null(record[[field]]) && !is.na(desc[field]) &&
        !identical(record[[field]], unname(desc[field]))) return(FALSE)
  }
  if (is.null(record$git_last_commit)) return(TRUE)
  expected <- tolower(record$git_last_commit)
  actual <- tolower(unname(desc["git_last_commit"]))
  if (length(expected) != 1L || !all(grepl("^[[:xdigit:]]{7,40}$", c(expected, actual)))) return(NA)
  startsWith(expected, actual) || startsWith(actual, expected)
}

# Crossing transports or accepting a development marker left on a release
# tarball requires the exact upstream revision, even on a release branch.
.policy_bioc_branch <- function(desc, record, repository, bioc, repositories = NULL) {
  branch <- unname(desc["git_branch"])
  release <- paste0("RELEASE_", chartr(".", "_", bioc))
  urls <- .policy_bioc_repos(bioc, repositories)
  software <- urls[c("BioCsoft", "BioCcontainers")]
  origins <- c(record$RemoteRepos, unname(desc["RemoteRepos"]))
  origins <- origins[!is.na(origins)]
  allowed <- if (repository %in% software) software else repository
  if (!repository %in% urls || any(!origins %in% allowed) ||
      (identical(record$Source, "Bioconductor") && !is.null(record$Repository) &&
       !record$Repository %in% c(paste("Bioconductor", bioc), repository, names(urls)[urls == repository])) ||
      !isTRUE(.policy_bioc_identity(desc, record, bioc)) ||
      (!is.null(record$RemoteSha) && !identical(record$RemoteSha, record$Version)) ||
      (identical(record$Package, "BiocVersion") &&
       !isTRUE(startsWith(unname(desc["Version"]), paste0(bioc, "."))))) return(FALSE)
  container <- urls[["BioCcontainers"]] %in% c(origins, repository)
  if (!container && (is.na(branch) || branch == release)) {
    return(TRUE)
  }
  branch %in% c(release, "master", "devel") && repository %in% software &&
    identical(record$Source, "Bioconductor") &&
    (is.na(desc["Repository"]) || identical(unname(desc["Repository"]), paste("Bioconductor", bioc))) &&
    is.null(record$RemoteUrl) && is.na(desc["RemoteUrl"]) &&
    (is.null(record$RemoteType) || record$RemoteType %in% c("bioc", "standard")) &&
    identical(unname(desc["Version"]), record$Version) &&
    identical(record$git_url, paste0("https://git.bioconductor.org/packages/", record$Package)) &&
    identical(unname(desc["git_url"]), record$git_url) &&
    identical(branch, record$git_branch) &&
    isTRUE(grepl("^[[:xdigit:]]{7,40}$", record$git_last_commit)) &&
    identical(unname(desc["git_last_commit"]), record$git_last_commit)
}

# URL records from explicit release installs are exact transport pins.
# Never treat a repository label or upstream Git fields as a fallback.
.policy_release_url <- function(record) {
  identical(record$Source, "URL") && identical(record$RemoteType, "url") &&
    is.null(record$Path) && is.null(record$RemoteSubdir) &&
    .release_asset_url(record$RemoteUrl, record$Package, record$Version) &&
    identical(record$RemotePkgRef, paste0("url::", record$RemoteUrl))
}

# Only the catalogue builder's standard Linux target suffix is interpretable.
# Other publishers' filenames carry no target information we can rely on.
.policy_release_target <- function(record, bioc) {
  file <- basename(record$RemoteUrl)
  pattern <- "-linux-([a-z0-9._]+)-([a-zA-Z0-9_]+)-R([0-9.]+)-(plain|Bioc[0-9.]+)[.]tar[.]gz$"
  target <- regmatches(file, regexec(pattern, file))[[1L]]
  if (!length(target)) return(TRUE)
  platform <- .provider_platform(NULL, character())
  releases <- unique(c(bioc, platform$bioc, Sys.getenv("R_BIOC_VERSION", unset = NA_character_)))
  platform$os == "Linux" && identical(target[2L], platform$distro) &&
    identical(target[3L], platform$arch) && identical(target[4L], as.character(getRversion())) &&
    (target[5L] == "plain" || identical(releases[!is.na(releases)], sub("^Bioc", "", target[5L])))
}

.policy_archive_pinned <- function(record) {
  identical(record$Source, "Repository") && !.policy_git(record) &&
    (!is.null(record$SHA256) || !is.null(record$MD5sum))
}

# renv copies these fields into DESCRIPTION for verified archives.
.policy_archive_fields <- function(record) {
  keys <- intersect(c("SHA256", "MD5sum"), names(record))
  fields <- lapply(record[keys], tolower)
  if (length(keys)) names(fields) <- paste0("RemoteArchive", keys)
  fields
}

# The archive may have left the cellar since installation. A missing
# digest is unverified, whereas a recorded mismatch is a known conflict.
.policy_archive_identity <- function(desc, record) {
  if (!isTRUE(record$Source %in% c("Local", "Cellar", "Repository")) ||
      .policy_git(record) || !identical(unname(desc["Version"]), record$Version)) return(TRUE)
  fields <- .policy_archive_fields(record)
  all(vapply(names(fields), function(key) tolower(desc[key]) == fields[[key]], FALSE))
}

.policy_origin <- function(desc, record, repository, bioc, path = NULL, repositories = NULL) {
  if (!identical(unname(desc["Package"]), record$Package) ||
      !.policy_built(desc, .policy_installed_files(path)) ||
      !isTRUE(.policy_archive_identity(desc, record))) return(FALSE)
  .policy_source_matches(desc, record, repository, bioc, path, repositories)
}

.policy_source_matches <- function(desc, record, repository, bioc, path, repositories) {
  if (identical(record$Source, "Local") && identical(record$RemoteType, "local")) {
    return(!is.na(record$RemoteUrl) && identical(unname(desc["Version"]), record$Version) &&
             identical(unname(desc["RemoteType"]), "local") &&
             identical(unname(desc["RemoteUrl"]), record$RemoteUrl))
  }
  if (identical(record$Source, "URL")) {
    fields <- c("Version", "RemoteType", "RemoteUrl", "RemotePkgRef",
                "X-Binary-Source", "X-Binary-Revision", "X-Binary-Source-SHA256")
    return(.policy_release_url(record) && .policy_release_target(record, bioc) &&
             all(vapply(fields, function(key) {
               !is.na(desc[key]) && (is.null(record[[key]]) || identical(record[[key]], unname(desc[key])))
             }, FALSE)))
  }
  # R supplies recommended packages without renv's RemoteRepos field.
  # A CRAN label alone never authenticates a cache or project entry.
  if (!is.null(path) && identical(record$Source, "Repository") &&
      .policy_cran_mirror(repository) && identical(unname(desc["Repository"]), "CRAN") &&
      identical(unname(desc["Priority"]), "recommended") &&
      identical(unname(desc["Version"]), record$Version) &&
      !any(startsWith(names(desc), "Remote")) && !any(startsWith(names(record), "Remote")) &&
      dir.exists(file.path(.Library, record$Package)) &&
      identical(normalizePath(path), normalizePath(file.path(.Library, record$Package)))) {
    return(TRUE)
  }
  if (.policy_git(record)) {
    if (.policy_git_conflict(desc, record)) return(FALSE)
    sha <- record$RemoteSha
    fields <- intersect(names(record), c("RemoteUrl", "RemoteHost", "RemoteRepo",
                                         "RemoteUsername", "RemoteSubdir"))
    return(length(sha) == 1L && grepl("^[[:xdigit:]]{40}$", sha) &&
             identical(unname(desc["Version"]), record$Version) &&
             identical(unname(desc["RemoteSha"]), sha) &&
             length(fields) > 0L && all(vapply(fields, function(f) {
               identical(unname(desc[f]), record[[f]])
             }, FALSE)))
  }
  if (!is.na(desc["RemoteType"]) && !desc["RemoteType"] %in% c("standard", "cran", "bioc")) {
    return(FALSE)
  }
  if (!is.na(desc["RemoteSha"]) && desc["RemoteSha"] != desc["Version"]) return(FALSE)
  if (!is.null(bioc) && !is.na(repository) &&
      .policy_is_bioc(record, repository, bioc, repositories)) {
    if (!.policy_bioc_branch(desc, record, repository, bioc, repositories)) return(FALSE)
    if (is.na(desc["RemoteRepos"])) {
      return(repository %in% .policy_bioc_repos(bioc) &&
               identical(unname(desc["Repository"]), paste("Bioconductor", bioc)))
    }
    return(TRUE)
  }
  if (.policy_cran_mirror(repository) && .policy_cran_mirror(desc["RemoteRepos"])) {
    repository <- .recovery_url(unname(desc["RemoteRepos"]))
  }
  .recovery_same_origin(desc, record$Package, repository)
}

.policy_deps <- function(record) {
  fields <- record[intersect(.strong_fields, names(record))]
  .recovery_hard_deps(unlist(lapply(fields, .dependency_entries), use.names = FALSE))
}

# tools gained SHA256 in R 4.5. Use the system utility when available
# on older images. A missing verifier must never bypass a supplied hash.
.policy_sha256 <- function(path) {
  if ("sha256sum" %in% getNamespaceExports("tools")) {
    return(unname(getExportedValue("tools", "sha256sum")(path)))
  }
  program <- Sys.which(c("sha256sum", "shasum"))
  program <- program[nzchar(program)]
  if (!length(program)) return(NULL)
  args <- c(if (names(program)[1L] == "shasum") c("-a", "256"), shQuote(path))
  output <- system2(program[[1L]], args, stdout = TRUE)
  if (!is.null(attr(output, "status")) || length(output) != 1L) return(NULL)
  sub("[[:space:]].*$", "", output)
}

.policy_archive <- function(row, provider, agent, dir, git_record = NULL) {
  package <- unname(row["Package"])
  version <- unname(row["Version"])
  request <- .binary_request(row, provider)
  if (is.null(request)) return(NULL)
  ext <- request$ext
  path <- file.path(dir, request$name)
  cached <- .binary_cached(request)
  if (!is.null(cached)) {
    if (!file.copy(cached, path, overwrite = TRUE)) stop("Cannot stage downloaded binary.")
  } else {
    old <- options(HTTPUserAgent = agent)
    on.exit(options(old))
    reason <- "Download failed."
    status <- withCallingHandlers(.policy_archive_download(request$url, path), warning = function(w) {
      message <- conditionMessage(w)
      if (grepl("could not connect|couldn't connect|connection refused", message, ignore.case = TRUE)) {
        reason <<- "Could not connect to the server."
      } else if (grepl("timeout|timed out", message, ignore.case = TRUE)) {
        reason <<- "Download timed out."
      } else if (grepl("HTTP [45][0-9]{2}", message)) {
        reason <<- paste0(regmatches(message, regexpr("HTTP [45][0-9]{2}", message)), ".")
      }
      invokeRestart("muffleWarning")
    })
    if (status != 0L) {
      .strategy("Binary unavailable for ", package, " ", version, ". ", reason, " Checking other candidates.")
      return(NULL)
    }
  }
  # Evict failed transfers before checking them so a bad file cannot poison a retry.
  if (!is.null(cached)) .binary_transfers[[request$key]] <- NULL
  if (!is.na(row["SHA256"])) {
    sha <- .policy_sha256(path)
    if (is.null(sha)) return(NULL)
    if (sha != tolower(row["SHA256"])) {
      stop("SHA256 checksum mismatch for ", package)
    }
  } else if (!is.na(row["MD5sum"]) && tools::md5sum(path) != row["MD5sum"]) {
    stop("MD5 checksum mismatch for ", package)
  }
  if (!is.null(request$key)) {
    if (is.null(cached)) {
      cached <- tempfile("renvvv-verified-")
      if (!file.copy(path, cached)) cached <- NULL
    }
    .binary_transfers[[request$key]] <- cached
  }
  member <- paste0(package, "/DESCRIPTION")
  tmp <- tempfile(tmpdir = dir)
  dir.create(tmp)
  on.exit(.recovery_cleanup(tmp), add = TRUE)
  if (ext == ".zip") {
    utils::unzip(path, files = member, exdir = tmp)
  } else {
    utils::untar(path, files = member, exdir = tmp)
  }
  contents <- function() {
    files <- if (ext == ".zip") utils::unzip(path, list = TRUE)$Name else utils::untar(path, list = TRUE)
    if (!all(startsWith(files, paste0(package, "/"))) || any(grepl("\\\\", files))) return(NULL)
    substring(files, nchar(package) + 2L)
  }
  desc <- read.dcf(file.path(tmp, member))[1L, ]
  if (!identical(unname(desc["Package"]), package) || !identical(unname(desc["Version"]), version) ||
      !.policy_built(desc, contents()) || (!is.na(desc["RemoteType"]) &&
        !desc["RemoteType"] %in% c("standard", "cran", "bioc") &&
        (is.null(git_record) || !.policy_origin(desc, git_record, NA_character_, NULL)))) return(NULL)
  list(path = path, desc = desc)
}

.binary_candidates <- function(record, origin, providers, acceptable) {
  p <- providers$providers
  candidates <- list()
  for (i in which(p$selected & (p$origin == origin | startsWith(p$name, "extra")))) {
    index <- providers$indexes[[p$name[i]]]
    if (is.null(index) || !nrow(index)) next
    for (j in which(index[, "Package"] == record$Package)) {
      row <- index[j, ]
      if (!identical(p$origin[i], origin) &&
          (!identical(.recovery_url(unname(row["BinaryOrigin"])), origin) ||
           !isTRUE(grepl("^[[:xdigit:]]{64}$", row["SHA256"])))) next
      version <- unname(row["Version"])
      if (acceptable(version)) {
        candidates[[length(candidates) + 1L]] <- list(i = i, row = row, version = version)
      }
    }
  }
  if (!length(candidates)) return(NULL)
  versions <- vapply(candidates, function(x) x$version, "")
  candidates[order(numeric_version(versions))]
}

.policy_binary <- function(record, origin, providers, acceptable, compatible, dir, bioc, repositories = NULL) {
  p <- providers$providers
  for (candidate in .binary_candidates(record, origin, providers, acceptable)) {
    provider <- p[candidate$i, ]
    archive <- tryCatch(.policy_archive(candidate$row, provider, providers$user_agent, dir,
                                       if (.policy_git(record)) record),
                        error = function(e) {
      if (.recovery_fatal(e)) stop(e)
      .strategy("Binary unavailable for ", record$Package, ". Checking other candidates.")
      NULL
    })
    if (is.null(archive) || !compatible(archive$desc)) next
    desc <- archive$desc
    if (!is.na(desc["RemoteRepos"]) && !.recovery_url(desc["RemoteRepos"]) %in%
        c(origin, .recovery_url(provider$url))) next
    if (!is.null(bioc) && .policy_is_bioc(record, origin, bioc, repositories) &&
        !.policy_bioc_branch(desc, record, origin, bioc, repositories)) next
    return(archive)
  }
  NULL
}

# A named mirror can omit the release, but it cannot select a conflicting one.
.policy_bioc_mirror_matches <- function(url, bioc) {
  release <- regmatches(url, regexec("/packages/([0-9]+[.][0-9]+)(/|$)", url))[[1L]]
  !length(release) || release[2L] == bioc
}

.policy_record_repository <- function(rec, repositories, bioc = NULL, pak_channel = NULL) {
  if (.policy_git(rec) || !is.null(rec$Path)) return(NA_character_)
  if (identical(rec$Source, "Bioconductor") && !is.null(bioc)) {
    url <- .policy_bioc_source(rec, bioc, repositories)
    if (!is.null(rec$Repository) && !rec$Repository %in%
        c(paste("Bioconductor", bioc), url, names(repositories)[repositories == url])) return(NA_character_)
    if (!.policy_bioc_mirror_matches(url, bioc)) return(NA_character_)
    if (!is.null(rec$RemoteRepos) && !identical(.recovery_url(rec$RemoteRepos), url) &&
        !(identical(url, .policy_bioc_repos(bioc)[["BioCsoft"]]) &&
          identical(rec$RemoteRepos, .policy_bioc_repos(bioc)[["BioCcontainers"]]))) return(NA_character_)
    return(url)
  }
  if (!identical(rec$Source, "Repository")) return(NA_character_)
  url <- .recovery_record_repository(rec, repositories)
  if (!is.null(pak_channel) && identical(rec$Package, "pak") && identical(R.version$os, "linux-gnu") &&
      identical(rec$Repository, pak_channel)) url <- pak_channel
  if (is.na(url) && (isTRUE(rec$Repository %in% c("PPM", "RSPM")) ||
                     .policy_cran_mirror(rec$Repository)) &&
      .policy_cran_mirror(repositories["CRAN"])) url <- unname(repositories["CRAN"])
  if (!is.null(bioc)) {
    if (!is.na(url) && .policy_is_bioc(rec, url, bioc, repositories) &&
        !.policy_bioc_mirror_matches(url, bioc)) return(NA_character_)
    prefix <- paste0("https://bioconductor.org/packages/", bioc, "/")
    if (identical(rec$Repository, paste0(prefix, "container-binaries/bioconductor_docker")) ||
        identical(url, paste0(prefix, "container-binaries/bioconductor_docker"))) {
      url <- paste0(prefix, "bioc")
    }
  }
  if (!is.na(url) && grepl("/container-binaries/", url)) return(NA_character_)
  if (!is.null(rec$RemoteSha) && !identical(rec$RemoteSha, rec$Version)) return(NA_character_)
  if (!is.null(rec$RemoteRepos) && !identical(.recovery_url(rec$RemoteRepos), url) &&
      !(.policy_cran_mirror(url) && .policy_cran_mirror(rec$RemoteRepos))) return(NA_character_)
  url
}

# The project's renv is a fixed dependency, never a publication candidate.
# Validate the copy in the target library, not the worker's provisioning tool.
.policy_project_renv <- function(record, library, repositories) {
  if (is.null(library) || !identical(record$Package, "renv")) return(NULL)
  path <- file.path(library, "renv")
  file <- file.path(path, "DESCRIPTION")
  if (!file.exists(file)) return(NULL)
  desc <- tryCatch(read.dcf(file)[1L, ], error = function(e) NULL)
  if (!identical(unname(desc["Version"]), record$Version) ||
      !.policy_pin_matches(record, desc, path)) return(NULL)
  url <- .policy_record_repository(record, repositories)
  local <- attr(record, "renvvv.pin_repos", exact = TRUE)
  if (is.na(url) && length(local)) url <- .policy_record_repository(record, local)
  if (!.policy_git(record)) {
    if (is.na(url)) return(NULL)
    # A CRAN bootstrap may have only the repository label in DESCRIPTION.
    if (.policy_cran_mirror(url) && identical(unname(desc["Repository"]), "CRAN") &&
        is.na(desc["RemoteRepos"])) desc["RemoteRepos"] <- url
  }
  if (.policy_origin(desc, record, url, NULL, path)) normalizePath(path, winslash = "/")
}

# pak bootstrap installs can leave a literal stable channel in a project
# record without adding it to R$Repositories. This channel is binary-only.
.policy_pak_index <- function(origin) {
  providers <- .binary_providers(character(), bioc = NA_character_, extra = origin)
  providers$providers$name <- "pakStable"
  index <- providers$indexes$extra
  if (is.null(index)) return(providers)
  # The official index uses a relative Path outside src/contrib. Resolve
  # only its fixed layout, never arbitrary traversal or DownloadURL values.
  target <- paste0("linux-gnu/", R.version$arch)
  filename <- paste0("pak_", index[, "Version"], "_R-", sub("[.]", "-", providers$platform$r),
                     "_", R.version$arch, "-linux-gnu.tar.gz")
  valid <- index[, "Package"] == "pak" & index[, "File"] == filename &
    index[, "Path"] == paste0("../../../../../", target) &
    grepl("^[[:xdigit:]]{64}$", index[, "Sha256"])
  index <- index[which(valid), , drop = FALSE]
  if (!nrow(index)) {
    providers$providers$selected <- FALSE
    providers$providers$reason <- "unrecognized stable pak index"
  }
  index[, "Repository"] <- paste0("https://r-lib.github.io/p/pak/stable/", target)
  index[, "Path"] <- NA_character_
  index[, "SHA256"] <- index[, "Sha256"]
  providers$indexes <- list(pakStable = index)
  providers
}

.policy_repositories <- function(lock, fallback = getOption("repos")) {
  repositories <- unlist(lock$R$Repositories)
  if (is.null(repositories)) repositories <- fallback
  repositories <- vapply(repositories, .recovery_url, "")
  if (!"CRAN" %in% names(repositories) && "PPM" %in% names(repositories) &&
      .policy_cran_mirror(repositories[["PPM"]]) &&
      startsWith(repositories[["PPM"]], "https://packagemanager.")) {
    repositories["CRAN"] <- repositories[["PPM"]]
  } else if (identical(names(repositories), "REPO_NAME") &&
             .policy_cran_mirror(repositories) &&
             !grepl("/__linux__/", repositories, fixed = TRUE)) {
    repositories["CRAN"] <- repositories[[1L]]
  }
  repositories
}

.policy_pending <- function(records, skip, deps = lapply(records, .policy_deps)) {
  pending <- setdiff(names(records), skip)
  repeat {
    needed <- unique(unlist(lapply(records[pending], .deps_from_requirements_pkg)))
    pending_deps <- unlist(lapply(deps[pending], "[[", "package"))
    more <- intersect(setdiff(c(needed, pending_deps), pending), names(records))
    if (!length(more)) break
    pending <- c(pending, more)
  }
  pending
}

.policy_plan <- function(lock, library, policy, prefer_binaries, skip, dir, followup = NULL) {
  rules <- getOption("renvvv.package.policy")
  lock <- .policy_apply_pins(lock)
  repositories <- .policy_repositories(lock)
  override <- .repository_override()
  settings <- getOption("renvvv.provider.settings", .provider_settings())
  type <- getOption("renvvv.provider.type", .provider_type())
  if (identical(type, "source")) prefer_binaries <- FALSE
  # Apply the same URL, name and version validation as staged recovery.
  .recovery_scope(list(R = list(Repositories = repositories)), required = TRUE)
  records <- lock$Packages[setdiff(names(lock$Packages), "renv")]
  bioc <- lock$Bioconductor$Version
  if (!is.null(bioc) && !grepl("^[0-9]+\\.[0-9]+$", bioc)) stop("Invalid Bioconductor release.")
  pak_channel <- paste0("https://r-lib.github.io/p/pak/stable/source/linux-gnu/", R.version$arch)
  repo_of <- vapply(names(records), function(pkg) {
    rec <- records[[pkg]]
    if (!grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg) || !identical(rec$Package, pkg) ||
        length(rec$Version) != 1L || !grepl("^[0-9]+([.-][0-9]+)+$", rec$Version)) {
      stop("Invalid locked package or version: ", pkg)
    }
    if (.policy_release_url(rec)) {
      if (!.policy_release_target(rec, bioc)) return(NA_character_)
      return(rec$RemoteUrl)
    }
    if (identical(rec$Source, "Bioconductor") && !settings$bioc) return(NA_character_)
    .policy_record_repository(rec, repositories, bioc, pak_channel)
  }, "")
  pin_version <- lock$Packages[["renv"]]$Version
  pin <- .policy_project_renv(lock$Packages[["renv"]], library, repositories)
  bootstrap <- attr(lock, "renvvv.bootstrap", exact = TRUE)
  if (policy == "exact_or_newer" && !is.null(bootstrap) && !is.null(library) &&
      !"renv" %in% names(lock$Packages) &&
      identical(bootstrap$installed, .pkg_installed_version("renv", library)) &&
      identical(bootstrap$path, normalizePath(file.path(library, "renv"), winslash = "/"))) {
    pin <- bootstrap$path
    pin_version <- bootstrap$installed
  }
  binary_only <- names(repo_of)[names(repo_of) == "pak" & repo_of %in% pak_channel]
  pak_index <- NULL
  matches <- function(desc, pkg, path) {
    if (pkg == "renv") return(!is.null(pin) && identical(normalizePath(path, winslash = "/"), pin))
    !is.null(records[[pkg]]) &&
      .policy_pin_matches(records[[pkg]], desc, path) &&
      .policy_origin(desc, records[[pkg]], repo_of[[pkg]], bioc, path, repositories)
  }
  deps <- lapply(records, .policy_deps)
  discovery <- attr(lock, "renvvv.discovery", exact = TRUE)
  project <- discovery$constraints
  versions <- vapply(records, "[[", "", "Version")
  if (!is.null(pin)) versions["renv"] <- pin_version
  base <- .recovery_base_packages()
  local <- attr(lock, "renvvv.local", exact = TRUE)
  local_failures <- character()
  choices <- records
  acquisition <- stats::setNames(rep("unknown", length(records)), names(records))
  reuse <- character()
  providers <- NULL
  releases <- if (is.null(library)) getOption("renvvv.release_provider")
  if (is.null(library)) followup <- getOption("renvvv.warm_missing")
  binary_only <- union(binary_only, names(releases$assets))
  if (identical(type, "binary")) binary_only <- names(records)
  if (identical(type, "source")) {
    binary_only <- union(binary_only, names(repo_of)[grepl("/__linux__/|/bin/linux/", repo_of) |
                                                   vapply(records, .policy_release_url, FALSE)])
  }
  pending <- .policy_pending(records, skip, deps)
  permitted <- getOption("renvvv.provision.allowed_repos")
  if (!is.null(permitted)) {
    if (any(!is.na(repo_of[pending]) & !repo_of[pending] %in% permitted)) {
      stop("Explicit repos exclude a locked package origin under binary_policy.", call. = FALSE)
    }
    repositories <- repositories[repositories %in% permitted]
    if (!length(repositories)) repositories <- getOption("repos")
  }
  # Plan prerequisites first. A candidate can also introduce an edge absent
  # from the lock. Revisit just the clients waiting on a changed version.
  deferred <- setdiff(discovery$restored, c(pending, rules$skip))
  if (!is.null(permitted)) deferred <- deferred[repo_of[deferred] %in% permitted]
  rejected <- absent_clients <- character()
  conflicts <- list()
  waiting <- upgrades <- unavailable <- rejected_versions <- list()
  if (policy == "exact_or_newer" && !is.null(library)) {
    upgrades <- attr(lock, "renvvv.upgrades", exact = TRUE)
    if (is.null(upgrades)) upgrades <- list()
  }
  if (policy == "exact_or_newer") {
    edges <- lapply(names(records), function(pkg) {
      union(.deps_from_requirements_pkg(records[[pkg]]), deps[[pkg]]$package)
    })
    pending <- pending[.order_by_deps(pending, stats::setNames(edges, names(records)))]
    # A newer client can introduce a dependency absent from its locked
    # record. Inspect the target copies first, without acquiring skipped roots.
    if (length(pending) && !is.null(library)) {
      pending <- union(intersect(names(records), rules$skip), pending)
    }
  }
  progress <- .strategy_timer()
  total <- length(pending)
  verified <- 0L
  acquiring <- FALSE
  checking <- if (renv::config$cache.enabled()) "Checking installed packages and cache" else
    "Checking installed packages"
  report <- function(stage, force = FALSE) {
    progress(stage, ". Pending ", length(pending) + length(batch), " of ", total,
             ", installed ", sum(acquisition == "installed"), ", cache hits ", sum(acquisition == "cache"),
             ", binary archives verified ", verified, ", source candidates ", sum(acquisition == "source"),
             force = force)
  }
  # Only batch exact misses after the normal local checks. Revisit them in
  # order for verification. Never speculate about dependency upgrades.
  batch <- list()
  tried <- character()
  parallel <- policy == "exact" && capabilities("libcurl")
  while (length(pending) || length(batch)) {
    if (length(batch) && (!length(pending) || length(batch) == 8L)) {
      n <- .binary_fetch(batch, providers$user_agent)
      if (n < length(batch)) .strategy("Retrying ", length(batch) - n, " failed binary transfers individually.")
      pending <- c(names(batch), pending)
      batch <- list()
    }
    report(if (acquiring) "Checking local packages and acquiring binaries" else checking)
    pkg <- pending[[1L]]
    pending <- pending[-1L]
    rec <- records[[pkg]]
    origin <- repo_of[[pkg]]
    git <- .policy_git(rec)
    url <- .policy_release_url(rec)
    portable <- pkg %in% names(local)
    if (portable && !git && !identical(rec$Source, "Repository")) {
      rec$Source <- "Local"
      rec$RemoteType <- "local"
      rec$RemoteUrl <- local[[pkg]]
      records[[pkg]] <- rec
    }
    if (!portable && is.na(origin) && (!git || !isTRUE(grepl("^[[:xdigit:]]{40}$", rec$RemoteSha)))) next
    first_visit <- acquisition[[pkg]] == "unknown"
    bound <- upgrades[[pkg]]
    limits <- which(project$package == pkg & nzchar(project$operator))
    # Keep the initial locked baseline available until a repair is needed.
    # Discovery handles unmet project minima independently of client repairs.
    if (isTRUE(discovery$locked) && is.null(bound)) {
      limits <- limits[!project$operator[limits] %in% c(">", ">=")]
    }
    needs <- NULL
    acceptable <- function(version) {
      if (!pkg %in% rules$skip && !is.null(bound) &&
          !.recovery_version_ok(version, bound$operator, bound$version)) return(FALSE)
      if (!pkg %in% rules$skip && length(limits) && !all(vapply(limits, function(i) {
        .recovery_version_ok(version, project$operator[i], project$version[i])
      }, FALSE))) return(FALSE)
      if (!grepl("^[0-9]+([.-][0-9]+)+$", version)) return(FALSE)
      if (!.policy_allows(rec, version, required = .policy_required(bound))) {
        rejected <<- union(rejected, pkg)
        return(FALSE)
      }
      if (identical(version, rec$Version) || pkg %in% rules$skip) return(TRUE)
      if (portable || git || url || policy == "exact" || utils::compareVersion(version, rec$Version) <= 0L) return(FALSE)
      if (length(followup) && !pkg %in% followup && is.null(bound)) return(FALSE)
      # Reverse constraints matter too: an upgrade can break an exact consumer.
      all(vapply(deps[setdiff(names(deps), absent_clients)], function(d) {
        all(vapply(which(d$package == pkg & nzchar(d$operator)), function(i) {
          .recovery_version_ok(version, d$operator[i], d$version[i])
        }, FALSE))
      }, FALSE))
    }
    compatible <- function(desc) {
      d <- .policy_deps(desc)
      if (any(!d$package %in% c(names(versions), base, "R"))) return(FALSE)
      for (i in which(nzchar(d$operator))) {
        name <- d$package[i]
        version <- if (name == "R") as.character(getRversion()) else versions[name]
        if (!is.na(version) && !.recovery_version_ok(version, d$operator[i], d$version[i])) {
          waiting[[name]] <<- union(waiting[[name]], pkg)
          # Revisit a working prerequisite only when this candidate actually
          # needs a higher version and no compatible client is selected.
          if (policy == "exact_or_newer" && !is.null(library) &&
              d$operator[i] %in% c(">=", ">") && is.null(needs) &&
              name %in% names(records) &&
              .upgradeable(records[[name]]) && !name %in% names(local) &&
              !unname(desc["Version"]) %in% rejected_versions[[pkg]] &&
              (name %in% deferred || !is.null(upgrades[[name]]) ||
               acquisition[[name]] %in% c("installed", "cache", "binary") ||
               (acquisition[[name]] == "source" && (!length(followup) || name %in% followup)))) {
            needs <<- list(package = name, client = pkg, operator = d$operator[i],
                           version = d$version[i], candidate = unname(desc["Version"]))
          }
          return(FALSE)
        }
      }
      TRUE
    }
    desc <- NULL
    installed <- if (!is.null(library)) .recovery_description(file.path(library, pkg), pkg)
    if (!is.null(installed) && matches(installed, pkg, file.path(library, pkg)) &&
        acceptable(unname(installed["Version"])) && compatible(installed)) {
      desc <- installed
      reuse[pkg] <- file.path(library, pkg)
      acquisition[pkg] <- "installed"
    }
    # A hard skip may satisfy an edge only from the target library.
    if (pkg %in% rules$skip) {
      # Test each edge against the immutable copy. The strongest requested
      # upgrade must not make this copy unavailable to compatible clients.
      for (request in .upgrade_requests(bound)) {
        if (!is.null(desc) && .recovery_version_ok(desc["Version"], request$operator, request$version)) next
        conflicts[[request$client]] <- pkg
        unavailable[[request$client]] <- request
      }
      if (is.null(desc)) next
    }
    # renv::restore() includes .Library in its snapshot and does nothing
    # when a bundled package already matches, even with rebuild = TRUE.
    bundled <- file.path(.Library, pkg)
    if (is.null(desc) && !is.null(library) && !git && .policy_cran_mirror(origin) &&
        pkg %in% base && file.exists(file.path(bundled, "DESCRIPTION"))) {
      installed <- read.dcf(file.path(bundled, "DESCRIPTION"))[1L, ]
      if (identical(unname(installed["Priority"]), "recommended") &&
          identical(unname(installed["Version"]), rec$Version) &&
          acceptable(unname(installed["Version"])) && matches(installed, pkg, bundled) && compatible(installed)) {
        desc <- installed
        reuse[pkg] <- bundled
        acquisition[pkg] <- "installed"
      }
    }
    if (is.null(desc)) {
      cached <- .recovery_cache_candidates(rec)
      for (i in order(numeric_version(names(cached)))) {
        if (!acceptable(names(cached)[i])) next
        if (pkg %in% followup && identical(names(cached)[i], rec$Version)) next
        entry <- cached[[i]]
        if (!matches(entry$desc, pkg, entry$path) || !compatible(entry$desc)) next
        desc <- entry$desc
        reuse[pkg] <- entry$path
        acquisition[pkg] <- "cache"
        break
      }
    }
    if (portable) {
      if (is.null(desc) && pkg %in% binary_only) {
        local_failures[pkg] <- "A local source cannot satisfy a binary-only request."
        next
      }
      if (is.null(desc)) {
        path <- tryCatch(suppressWarnings(.local_archive(rec, local[[pkg]], dir, origin)), error = function(e) {
          if (.recovery_fatal(e)) stop(e)
          NULL
        })
        if (is.null(path)) {
          local_failures[pkg] <- if (git) {
            "Missing checkout, mismatched origin or unavailable Git commit. Supply the full locked SHA."
          } else if (identical(rec$Source, "Repository")) {
            "Cannot verify cellar archive. Supply the locked repository URL in DESCRIPTION or a lock checksum."
          } else "Missing or mismatched local package source or cellar archive."
          next
        }
        if (identical(rec$Source, "Repository")) {
          rec$RemoteType <- "standard"
          rec$RemoteRepos <- origin
        }
        if (!git) {
          fields <- .policy_archive_fields(rec)
          rec[names(fields)] <- fields
        }
        rec$Path <- path
        rec$Source <- "Local"
        rec$Cacheable <- FALSE
        acquisition[pkg] <- if (git) "git_checkout" else if (identical(lock$Packages[[pkg]]$Source, "Local"))
          "local" else "cellar"
      }
      rec$Requirements <- unique(c(.deps_from_requirements_pkg(rec), deps[[pkg]]$package))
      choices[[pkg]] <- rec
      next
    }
    if (url) {
      if (is.null(desc) && !identical(type, "source")) acquisition[pkg] <- "binary"
      rec$Requirements <- unique(c(.deps_from_requirements_pkg(rec), deps[[pkg]]$package))
      choices[[pkg]] <- rec
      next
    }
    if (!git) {
      rec$Source <- "Repository"
      rec$Repository <- origin
      rec[grepl("^Remote", names(rec))] <- NULL
    }
    release <- releases$assets[[pkg]]
    if (is.null(desc) && prefer_binaries && !.policy_archive_pinned(rec) &&
        (!git || !is.null(release))) {
      if (!is.null(release)) {
        selected <- releases$provider
        origin <- releases$origins[[pkg]]
      } else if (identical(origin, pak_channel)) {
        pak_index <- .policy_pak_index(origin)
        selected <- pak_index
      } else {
        if (is.null(providers)) {
          discover <- getOption("renvvv.providers", function() {
            .binary_providers(repositories, bioc, explicit = !is.null(override))
          })
          providers <- discover()
          # Keep every version and the original order for retries and ties.
          providers$indexes <- lapply(providers$indexes, function(index) {
            index[index[, "Package"] %in% names(records), , drop = FALSE]
          })
        }
        selected <- providers
      }
      candidate <- if (length(followup)) function(v) {
        !identical(v, rec$Version) && acceptable(v)
      } else acceptable
      if (!acquiring) {
        acquiring <- TRUE
        progress("Acquiring and verifying binary archives", force = TRUE)
      }
      if (parallel && !pkg %in% tried && !git && !identical(origin, pak_channel)) {
        first <- .binary_candidates(records[[pkg]], origin, selected, candidate)
        if (length(first)) {
          request <- .binary_request(first[[1L]]$row, selected$providers[first[[1L]]$i, ])
          if (!is.null(request$key) && is.null(.binary_cached(request))) {
            tried <- c(tried, pkg)
            batch[[pkg]] <- request
            next
          }
        }
      }
      archive <- .policy_binary(records[[pkg]], origin, selected, candidate, compatible, dir, bioc,
                                repositories)
      if (is.null(archive) && !is.null(release)) stop("Rejected staged release for ", pkg)
      if (!is.null(archive)) {
        verified <- verified + 1L
        desc <- archive$desc
        # A Repository record makes renv 1.3 resolve the URL again before
        # consulting Path. Use the verified local archive as the transport.
        rec$Source <- "Local"
        rec$Path <- archive$path
        if (!git) {
          rec$RemoteRepos <- origin
          rec$RemoteReposName <- origin
          rec$RemoteType <- "standard"
        }
        acquisition[pkg] <- "binary"
      }
    }
    if (is.null(desc) && is.null(needs) && !is.null(bound) && !pkg %in% binary_only && !is.null(dir)) {
      # A project minimum can require a source version unavailable in cache.
      index <- tryCatch(suppressWarnings(utils::available.packages(repos = origin, type = "source")),
                        error = function(e) {
                          if (.recovery_fatal(e)) stop(e)
                          NULL
                        })
      if (pkg %in% rownames(index) &&
          isTRUE(index[pkg, "Repository"] == utils::contrib.url(origin, type = "source")) &&
          acceptable(index[pkg, "Version"]) && compatible(index[pkg, ])) {
        desc <- index[pkg, ]
        acquisition[pkg] <- "source"
      }
    }
    if (is.null(desc) && !is.null(needs)) {
      previous <- upgrades[[needs$package]]
      merged <- .upgrade_bound(previous, needs)
      upgrades[[needs$package]] <- merged
      if (!identical(previous, merged)) pending <- union(needs$package, pending)
    }
    if (is.null(desc) && !is.null(bound)) {
      if (.policy_required(bound) && pkg %in% rejected) conflicts[[bound$client]] <- pkg
      # Reject only the candidate that needed this floor. Other versions
      # of that client can require less, even when it was the sole client.
      client <- bound$client
      if (is.null(needs) && client != "DESCRIPTION" && length(bound$candidate) &&
          !bound$candidate %in% rejected_versions[[client]]) {
        rejected_versions[[client]] <- union(rejected_versions[[client]], bound$candidate)
        requests <- .upgrade_requests(bound)
        if (identical(records[[client]]$Version, bound$candidate)) {
          unavailable[[client]] <- requests[[client]]
          # An absent, rejected discovery cannot veto a surviving client's retry.
          if (client %in% discovery$roots && .policy_git(records[[client]]) &&
              .recovery_absent(file.path(library, client))) {
            absent_clients <- union(absent_clients, client)
          }
        }
        requests[[client]] <- NULL
        weaker <- Reduce(.upgrade_bound, requests, init = NULL)
        upgrades[[pkg]] <- weaker
        pending <- union(intersect(c(pkg, client), names(records)), pending)
      }
      next
    }
    if (!is.null(bound) && acquisition[[pkg]] %in% c("source", "binary")) {
      reuse <- reuse[names(reuse) != pkg]
    }
    if (!is.null(desc)) {
      selected <- unname(desc["Version"])
      if (!identical(selected, rec$Version)) rec$Hash <- NULL
      # An unrecorded edge can be seen before its verified prerequisite.
      # Wake waiting clients on verification too, including an installed
      # client whose own upgrade was waiting on a deeper dependency.
      if (!identical(selected, versions[[pkg]]) ||
          (first_visit && acquisition[[pkg]] %in% c("installed", "cache", "binary"))) {
        versions[pkg] <- selected
        pending <- union(pending, waiting[[pkg]])
        waiting[[pkg]] <- NULL
      }
      rec$Version <- selected
      deps[[pkg]] <- d <- .policy_deps(desc)
      # A previously selected higher floor may already satisfy this client.
      # Retain it as another reason to publish the shared prerequisite.
      for (i in which(d$package %in% names(upgrades) & d$operator %in% c(">", ">="))) {
        name <- d$package[i]
        have <- .pkg_installed_version(name, library)
        if (is.na(have)) have <- records[[name]]$Version
        if (!.recovery_version_ok(have, d$operator[i], d$version[i])) {
          upgrades[[name]] <- .upgrade_bound(upgrades[[name]], list(
            package = name, client = pkg, candidate = selected,
            operator = d$operator[i], version = d$version[i]))
        }
      }
    } else {
      if (!pkg %in% binary_only && !isTRUE(grepl("/__linux__/", origin))) acquisition[pkg] <- "source"
      if (first_visit && acquisition[[pkg]] == "source") {
        pending <- union(pending, waiting[[pkg]])
        waiting[[pkg]] <- NULL
      }
    }
    rec$Requirements <- unique(c(if (is.null(desc)) .deps_from_requirements_pkg(rec), deps[[pkg]]$package))
    choices[[pkg]] <- rec
  }
  if (is.null(library) && length(followup)) {
    # Never recompile a failed source during optional cache enrichment.
    binary_only <- names(records)
    acquisition[acquisition == "source"] <- "unknown"
  }
  if (total) report("Candidate planning complete", force = TRUE)
  upgrades <- Filter(function(bound) {
    version <- choices[[bound$package]]$Version
    .recovery_version_ok(version, bound$operator, bound$version)
  }, upgrades)
  forbidden <- Filter(function(pkg) {
    (pkg %in% rules$skip && acquisition[[pkg]] != "installed") ||
      !.policy_allows(records[[pkg]], choices[[pkg]]$Version, .policy_required(upgrades[[pkg]]))
  }, names(records))
  # A rejected alternative must not block a different version of its client.
  blocked_upgrades <- Filter(function(request) {
    identical(choices[[request$client]]$Version, request$candidate)
  }, unavailable)
  for (client in names(blocked_upgrades)) {
    request <- blocked_upgrades[[client]]
    blocked_upgrades[[client]]$reason <- paste("cannot satisfy", request$operator, request$version)
    acquisition[client] <- "unknown"
  }
  for (pkg in names(upgrades)) {
    upgrades[[pkg]]$before <- .pkg_installed_version(pkg, library)
  }
  list(records = choices, requested = records, upgrades = upgrades, repositories = repositories,
       rejected = union(rejected, forbidden), conflicts = conflicts,
       blocked_upgrades = blocked_upgrades,
       repo_of = repo_of, matches = matches, pin = pin, acquisition = acquisition, reuse = reuse,
       providers = rbind(providers$providers, pak_index$providers), policy = policy,
       local_failures = local_failures, binary_only = binary_only, bioc = bioc,
       blocked = union(forbidden, names(acquisition)[acquisition == "unknown" &
         (is.na(repo_of) | names(repo_of) %in% c(binary_only, names(local_failures)))]))
}


# Give pak the plain repository closures before looking for native binaries.
# The full plan below rechecks publications alongside the original cache hits.
.policy_pak_first <- function(lock, library, project, binary_policy, report, skip, replace, split_depth, dir) {
  # A newer local candidate must not displace a locked version on the exact pass.
  plan <- .policy_plan(lock, library, binary_policy, FALSE, skip, dir)
  # With a complete local plan there are no acquisitions or intervening
  # writes. Reuse it for staging, which rechecks the actual packages.
  if (all(plan$acquisition %in% c("cache", "installed"))) return(list(plan = plan))
  batch <- .recovery_pak_sources(plan)
  if (!length(batch)) return(NULL)
  plan$pak_only <- TRUE
  plan$sources <- new.env(parent = emptyenv())
  .recovery_run(lock, library, "exact", "pak", split_depth = split_depth,
                skip = setdiff(names(plan$records), batch), project = project,
                report = report, replace = replace, plan = plan)
}

.policy_run <- function(lock, library, project, binary_policy, prefer_binaries,
                        report, skip = character(), replace = TRUE, split_depth = 3L, previous = NULL,
                        backend = "native") {
  dir <- tempfile("renvvv-binaries-")
  if (!dir.create(dir, mode = "0700")) stop("Cannot create the binary staging directory.")
  on.exit(.recovery_cleanup(dir))
  if (length(attr(lock, "renvvv.local"))) {
    # Local source downloads can share renv's package/version destination
    # across checkouts. Keep intermediate archives out of the shared store.
    source <- Sys.getenv("RENV_PATHS_SOURCE", unset = NA)
    on.exit(if (is.na(source)) Sys.unsetenv("RENV_PATHS_SOURCE") else
      Sys.setenv(RENV_PATHS_SOURCE = source), add = TRUE)
    Sys.setenv(RENV_PATHS_SOURCE = file.path(dir, "source"))
  }
  unresolved <- names(previous$states)[previous$states != "exact"]
  type <- getOption("renvvv.provider.type")
  pak_first <- backend == "pak" && prefer_binaries &&
    !is.null(library) && is.null(previous) && is.null(type)
  if (is.null(previous)) {
    if (identical(type, "source")) prefer_binaries <- FALSE
    .strategy(if (renv::config$cache.enabled()) "Check installed packages and cache entries first. " else
                "Check installed packages first. ",
              if (pak_first) "Try pak before native binary discovery for unresolved packages." else
                if (identical(type, "binary")) "Only verified binaries may be acquired." else
                if (prefer_binaries) "Prefer verified binaries before building locked sources." else
                "Binary discovery disabled. Use locked sources for misses.")
  }
  early <- NULL
  if (pak_first) {
    early <- .policy_pak_first(lock, library, project, binary_policy, report, skip, replace, split_depth, dir)
    backend <- "native"
  }
  plan <- early$plan
  if (is.null(plan)) {
    plan <- .policy_plan(lock, library, binary_policy, prefer_binaries, skip, dir, unresolved)
  }
  if (!is.null(previous)) {
    plan <- .restore_alternatives(plan, previous, unresolved)
    if (is.null(plan)) return(previous)
  }
  plan$blocked <- union(plan$blocked, names(plan$blocked_upgrades))
  warming <- is.null(library)
  verify_sources <- identical(type, "source") || !is.null(.repository_override())
  plan <- .policy_prepare_archives(plan, dir, warming, verify_sources)
  .strategy("Planned candidates by source. Local ",
            length(plan$reuse) + sum(plan$acquisition %in% c("local", "cellar", "git_checkout")), ", binary ",
            sum(plan$acquisition == "binary"), ", source ", sum(plan$acquisition == "source"),
            ". Verify before publication.")
  if (!warming) {
    plan$sources <- new.env(parent = emptyenv())
    plan$sources$published <- early$published
  }
  # renv can infer Bioconductor from biocViews even for a local archive.
  # Supplying just the approved release origins prevents an implicit
  # BiocManager installation before offline verification.
  bioc <- character()
  if (!is.null(lock$Bioconductor$Version)) {
    urls <- .policy_bioc_repos(lock$Bioconductor$Version, plan$repositories)
    selected <- plan$repo_of[plan$acquisition != "unknown"]
    bioc <- urls[urls %in% selected]
  }
  # Snapshotting a linked prerequisite also needs the release setting.
  # The separate restore override would bootstrap BiocManager unconditionally.
  old <- options(pkgType = "source", renv.config.install.shortcuts = FALSE,
                 renv.settings.bioconductor.version = lock$Bioconductor$Version,
                 renv.bioconductor.version = NULL, renv.bioconductor.repos = bioc)
  on.exit(options(old), add = TRUE)
  attempt <- function(selected = "native") {
    .recovery_run(lock, library, if (warming) "prewarm" else "exact", selected,
                  skip = skip, project = project, report = report, split_depth = split_depth,
                  replace = !warming && replace, plan = plan)
  }
  run <- attempt(backend)
  # An archive can pass metadata checks and still fail to load (e.g. a
  # missing shared library). Retry failed alternatives once at locked source.
  failed <- names(run$states)[!grepl("^(exact|different@|substituted@)", run$states)]
  retry <- Filter(function(pkg) {
    if (pkg %in% getOption("renvvv.package.policy")$skip ||
        pkg %in% names(run$blocked_upgrades) ||
        pkg %in% names(attr(lock, "renvvv.local")) || pkg %in% plan$binary_only ||
        .policy_release_url(plan$records[[pkg]])) return(FALSE)
    # Keep a dependent's selected archive when only a prerequisite failed.
    if (length(intersect(setdiff(run$closures[[pkg]], pkg), failed))) return(FALSE)
    plan$acquisition[[pkg]] == "binary" ||
      (plan$acquisition[[pkg]] %in% c("cache", "installed") &&
       !.policy_git(plan$records[[pkg]]) && !warming)
  }, failed)
  candidates <- if (!warming && is.null(previous) && !verify_sources) {
    setdiff(failed[plan$acquisition[failed] == "source"], run$source_failures)
  }
  archives <- lapply(plan$requested[candidates], function(record) {
    .policy_archive_retry(record, plan$repo_of[[record$Package]], dir)
  })
  retry <- union(retry, names(Filter(Negate(is.null), archives)))
  if (is.null(previous) && length(retry)) {
    .strategy("Retrying ", length(retry), " locked sources with native renv after verification failed.")
    for (pkg in retry) {
      rec <- plan$requested[[pkg]]
      rec$Source <- "Repository"
      rec$Repository <- plan$repo_of[[pkg]]
      rec[grepl("^Remote", names(rec))] <- NULL
      rec$Requirements <- unique(c(.deps_from_requirements_pkg(rec), .policy_deps(rec)$package))
      # Never replace a shared entry which has failed validation.
      if (!warming && rec$Version == plan$records[[pkg]]$Version &&
          length(.recovery_cache_entries(rec, rec$Repository, plan$matches))) {
        rec$Cacheable <- FALSE
      }
      if (length(archives[[pkg]])) rec[names(archives[[pkg]])] <- archives[[pkg]]
      plan$records[[pkg]] <- rec
      plan$acquisition[pkg] <- "source"
    }
    plan$reuse <- plan$reuse[!names(plan$reuse) %in% retry]
    first <- run$rows
    if (!warming) {
      # Failed packages may pull successful dependencies back into the stage.
      # Link the verified entries instead of acquiring them again.
      ready <- Filter(function(pkg) {
        identical(first[[pkg]]$version, plan$records[[pkg]]$Version)
      }, setdiff(names(run$states), failed))
      plan$reuse[ready] <- file.path(normalizePath(library), ready)
    }
    plan <- .policy_prepare_archives(plan, dir, warming, verify_sources)
    run <- attempt()
    # A retry sees the first publication as pre-existing. Keep the new
    # verification evidence but report publication relative to the caller.
    for (pkg in intersect(names(first), names(run$rows))) {
      if (run$rows[[pkg]]$publication == "retained") {
        run$rows[[pkg]]$publication <- first[[pkg]]$publication
      }
    }
  }
  for (pkg in early$published) {
    if (identical(run$rows[[pkg]]$publication, "retained")) {
      run$rows[[pkg]]$publication <- if (pkg %in% early$replaced) "replaced" else "installed"
      plan$acquisition[pkg] <- "source"
    }
  }
  run$rejected <- plan$rejected
  run$conflicts <- plan$conflicts
  run$upgrades <- plan$upgrades
  run$local_failures <- plan$local_failures
  run$providers <- plan$providers
  run$acquisition <- plan$acquisition
  run$origin <- plan$repo_of
  for (pkg in names(plan$records)) {
    if (pkg %in% names(plan$reuse) && .policy_cran_mirror(plan$repo_of[[pkg]]) &&
        plan$acquisition[[pkg]] %in% c("installed", "cache")) {
      desc <- read.dcf(file.path(plan$reuse[[pkg]], "DESCRIPTION"))[1L, ]
      if (.policy_cran_mirror(desc["RemoteRepos"])) run$origin[pkg] <- unname(desc["RemoteRepos"])
    }
    if (.policy_git(plan$records[[pkg]]) && !is.null(plan$records[[pkg]]$RemoteSha)) {
      run$origin[pkg] <- plan$records[[pkg]]$RemoteSha
    }
  }
  run
}

.policy_result <- function(result, run) {
  result$providers <- run$providers
  result$packages <- lapply(result$packages, function(row) {
    pkg <- row$package
    if (pkg %in% names(run$local_failures) && row$outcome != "skipped") {
      row$reason <- run$local_failures[[pkg]]
    }
    rules <- getOption("renvvv.package.policy")
    if (row$outcome != "skipped" && run$outcomes[pkg] %in% c("blocked", "failed")) {
      unavailable <- intersect(run$closures[[pkg]], rules$skip)
      unavailable <- unavailable[run$states[unavailable] != "exact"]
      if (!is.null(run$conflicts[[pkg]])) {
        row$recovery$blocked_by <- run$conflicts[[pkg]]
        row$policy_failure <- paste("Required upgrade forbidden by policy for", run$conflicts[[pkg]])
        row$outcome <- "dependency_blocked"
      } else if (length(unavailable)) {
        row$policy_failure <- paste("Requires skipped dependency", unavailable[1L])
        row$recovery$blocked_by <- unavailable
        row$outcome <- "dependency_blocked"
      } else if (pkg %in% names(rules$pins)) {
        row$policy_failure <- "Could not verify the required package identity."
      } else if (pkg %in% run$rejected) {
        # Refusing an out-of-bounds candidate honours the cap. Only a
        # retained copy outside it is a mandatory movement violation.
        row$reason <- "No verified version within the movement limit."
        if (!is.null(row$after) && !.policy_allows(list(Package = pkg), row$after$version)) {
          row$policy_failure <- row$reason
        }
      }
      if (!is.null(row$policy_failure)) row$reason <- row$policy_failure
    }
    bound <- run$upgrades[[pkg]]
    replaced <- identical(row$recovery$publication, "replaced") &&
      row$outcome %in% c("installed", "updated", "substituted")
    if (!is.null(bound) && (replaced || identical(row$outcome, "substituted"))) {
      row$reason <- paste(bound$client, "requires", pkg, bound$operator, bound$version)
      if (replaced && !is.na(bound$before)) {
        row$reason <- paste0(row$reason, " (", bound$before, " -> ", row$after$version, ")")
      }
    }
    row$requested_version <- row$requested$version
    row$actual_version <- if (is.null(row$after)) NA_character_ else row$after$version
    row$acquisition <- if (row$outcome == "skipped") "skipped" else if (is.null(row$after)) {
      "missing"
    } else if (identical(row$recovery$publication, "retained")) "installed" else run$acquisition[[pkg]]
    row$origin <- if (identical(row$recovery$origin, "verified")) run$origin[[pkg]] else NA_character_
    row
  })
  result
}

.policy_backend <- function(selection) {
  if (selection$selected != "native") {
    selection$selected <- "native"
    selection$reason <- "binary_policy requires native renv to preserve selected archive paths"
    .strategy_backend(selection)
  }
  selection
}
