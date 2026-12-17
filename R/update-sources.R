# Only pass references to pak when the lock identifies their source. In
# particular, pak's user/repo syntax always means the public GitHub API.
.update_pak_reason <- function(record, name, bioc) {
  if (!identical(record$Package, name)) return("missing or inconsistent package identity")
  if (identical(record$Source, "Repository") && is.null(record$RemoteUsername) &&
      is.null(record$RemoteType) && !grepl("bioc", tolower(c(record$Repository, "")[1L]))) {
    return(NULL)
  }
  if (identical(record$Source, "Bioconductor") && is.null(record$RemoteUsername) &&
      (is.null(record$RemoteType) || identical(record$RemoteType, "bioc"))) {
    if (!isTRUE(grepl("^[0-9]+[.][0-9]+$", bioc))) return("unknown Bioconductor release")
    if (!requireNamespace("callr", quietly = TRUE)) return("cannot isolate pak's Bioconductor release")
    return(NULL)
  }
  .update_github_reason(record, public = TRUE)
}

.update_scalar <- function(x, pattern) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl(pattern, x)
}

.update_git_valid <- function(record) {
  ref <- record$RemoteRef
  sha <- record$RemoteSha
  if (!.update_scalar(record$RemoteUrl, "^((https?|git|ssh|file)://|git@)[^[:space:]]+$") ||
      !.update_subdir_valid(record$RemoteSubdir) ||
      (!is.null(sha) && !.update_scalar(sha, "^[[:xdigit:]]{40}$"))) return(FALSE)
  if (is.null(ref)) return(TRUE)
  if (!.update_scalar(ref, "^[A-Za-z0-9_][A-Za-z0-9_./-]*$") ||
      grepl("[.][.]|/[.]|//|[./]$|[.]lock(/|$)", ref)) return(FALSE)
  if (grepl("^[[:xdigit:]]{7,40}$", ref)) return(!is.null(sha) && startsWith(sha, ref))
  !startsWith(ref, "refs/tags/") || !is.null(sha)
}

.update_subdir_valid <- function(x) {
  is.null(x) || .update_scalar(x, "^[A-Za-z0-9_-][A-Za-z0-9_.-]*(/[A-Za-z0-9_-][A-Za-z0-9_.-]*)*$")
}

.update_github_reason <- function(record, public = FALSE) {
  if (!identical(record$Source, "GitHub") ||
      !identical(record$RemoteType, "github") ||
      !.update_scalar(record$RemoteHost, "^[a-zA-Z0-9.-]+(:[0-9]+)?$") ||
      (public && !identical(record$RemoteHost, "api.github.com"))) return("unsupported or ambiguous remote source")
  if (!.update_scalar(record$RemoteUsername, "^[A-Za-z0-9-]+$") ||
      !.update_scalar(record$RemoteRepo, "^[A-Za-z0-9_.-]+$") ||
      !.update_subdir_valid(record$RemoteSubdir) ||
      !.update_scalar(record$RemoteRef, "^[A-Za-z0-9_][A-Za-z0-9_./-]*$") ||
      !.update_scalar(record$RemoteSha, "^[[:xdigit:]]{40}$")) return("incomplete or ambiguous GitHub metadata")
  if (isTRUE(grepl("@[*]", record$RemotePkgRef))) return("ambiguous GitHub release alias")
  if (grepl("^[[:xdigit:]]{7,40}$", record$RemoteRef) &&
      !startsWith(record$RemoteSha, record$RemoteRef)) return("conflicting GitHub commit")
  NULL
}

# pak keeps a persistent helper process. Changing R_BIOC_VERSION in the
# caller and unsetting it later can leave the helper on the wrong release.
.update_pak_bioc <- function(args, bioc) {
  callr::r(function(args, bioc, mirror) {
    Sys.setenv(R_BIOC_VERSION = bioc, PKG_USE_BIOCONDUCTOR = "true")
    options(pkg.use_bioconductor = TRUE, BioC_mirror = mirror,
            renv.config.pak.enabled = TRUE, renv.config.auto.snapshot = FALSE)
    do.call(renv::update, args)
  }, args = list(args, bioc, getOption("BioC_mirror", "https://bioconductor.org")),
  repos = getOption("repos"), user_profile = FALSE, system_profile = FALSE)
}

# Verify pak's direct resolution against both the lock and the installed
# DESCRIPTION. A bioc:: request alone does not disambiguate a name collision.
.update_pak_verified <- function(result, name, record, stage, bioc) {
  if (!is.list(result)) return(FALSE)
  i <- which(result$direct & result$package == name)
  path <- file.path(stage, name, "DESCRIPTION")
  if (length(i) != 1L || length(result$metadata) < i || length(result$version) < i ||
      !file.exists(path)) return(FALSE)
  d <- as.list(read.dcf(path)[1L, ])
  meta <- as.list(result$metadata[[i]])
  if (!identical(d$Package, name) || !identical(d$Version, result$version[[i]])) return(FALSE)
  if (identical(record$Source, "Bioconductor")) {
    if (!is.null(result$mirror) && !identical(result$mirror[[i]], d$RemoteRepos)) return(FALSE)
    if (!is.null(result$repotype) && !identical(result$repotype[[i]], "bioc")) return(FALSE)
    return(identical(meta$RemoteType, "bioc") && identical(d$RemoteType, "bioc") &&
           identical(meta$RemoteRepos, d$RemoteRepos) && .update_bioc_url(d$RemoteRepos, bioc) &&
           .update_source_matches(dirname(path), record, bioc))
  }
  fields <- c("RemoteType", "RemoteHost", "RemoteUsername", "RemoteRepo", "RemoteSubdir",
              "RemoteRef", "RemoteSha")
  all(vapply(fields, function(key) identical(meta[[key]], d[[key]]), TRUE)) &&
    .update_source_matches(dirname(path), record, bioc)
}

.update_bioc_url <- function(url, bioc) {
  root <- sub("/+$", "", getOption("BioC_mirror", "https://bioconductor.org"))
  urls <- paste0(root, "/packages/", bioc, "/", c("bioc", "data/annotation",
                                                    "data/experiment", "workflows", "books"))
  isTRUE(url %in% urls)
}

# With no project lockfile, native update can still consult installed
# records. Never substitute another library or an absent explicit file.
.update_installed_records <- function(args) {
  lib <- .provision_library(.provision_target_args(args)$library)
  names <- list.files(lib)
  files <- file.path(lib, names, "DESCRIPTION")
  present <- file.exists(files)
  stats::setNames(lapply(files[present], function(path) {
    d <- as.list(read.dcf(path)[1L, ])
    d$Source <- switch(.recovery_origin(dirname(path)), repository = "Repository",
                       bioconductor = "Bioconductor", d$RemoteType)
    if (identical(d$RemoteType, "github")) d$Source <- "GitHub"
    d
  }), names[present])
}

# Native retries and transitive changes must not circumvent the source checks
# on a direct request. Native renv may only record Repository or git_branch.
.update_source_matches <- function(path, record, bioc) {
  if (!.update_supported(record)) return(FALSE)
  if (identical(record$Source, "Repository")) return(identical(.recovery_origin(path), "repository"))
  d <- as.list(read.dcf(file.path(path, "DESCRIPTION"))[1L, ])
  if (record$Source %in% c("git", "Git")) {
    return(.update_git_location_matches(record, d) &&
             isTRUE(grepl("^[[:xdigit:]]{40}$", d$RemoteSha)) &&
             (is.null(record$RemoteRef) ||
               (identical(d$RemoteRef, record$RemoteRef) && .update_branch_tip(record, d$RemoteSha))))
  }
  if (identical(record$Source, "Bioconductor")) {
    if (.recovery_origin(path) != "bioconductor") return(FALSE)
    if (is.null(bioc)) return(TRUE)
    if (!is.null(d$git_branch) && startsWith(d$git_branch, "RELEASE_") &&
        !identical(d$git_branch, paste0("RELEASE_", chartr(".", "_", bioc)))) return(FALSE)
    if (!is.null(d$RemoteRepos)) {
      if (!.update_bioc_url(d$RemoteRepos, bioc)) return(FALSE)
    } else if (!identical(d$Repository, paste("Bioconductor", bioc)) &&
               !identical(d$git_branch, paste0("RELEASE_", chartr(".", "_", bioc)))) return(FALSE)
    return(is.null(d$Repository) || !startsWith(d$Repository, "Bioconductor ") ||
           identical(d$Repository, paste("Bioconductor", bioc)))
  }
  if (isTRUE(grepl("@[*]", record$RemotePkgRef)) &&
      !identical(d$RemoteSha, record$RemoteSha)) return(FALSE)
  if (!.update_github_location_matches(record, d) ||
      !.update_scalar(d$RemoteSha, "^[[:xdigit:]]{40}$")) return(FALSE)
  ref <- record$RemoteRef
  pinned <- identical(d$RemoteSha, record$RemoteSha)
  if (identical(d$RemoteRef, ref)) {
    return(.update_branch_tip(record, d$RemoteSha))
  }
  # renv can resolve implicit HEAD to a branch or expand a commit prefix.
  # A different ref spelling needs the exact locked commit.
  if (!pinned) return(FALSE)
  if (identical(ref, "HEAD")) {
    return(.update_scalar(d$RemoteRef, "^[A-Za-z0-9_][A-Za-z0-9_./-]*$") &&
             !grepl("^refs/|^[[:xdigit:]]{7,40}$", d$RemoteRef))
  }
  .update_scalar(ref, "^[[:xdigit:]]{7,39}$") && startsWith(d$RemoteSha, ref) &&
    identical(d$RemoteRef, d$RemoteSha)
}

# An unqualified Git ref may name either a tag or a branch. Only
# consult git if the update resolved a different SHA. Do not guess from the name.
.update_branch_tip <- function(record, sha) {
  ref <- record$RemoteRef
  if (identical(sha, record$RemoteSha)) return(TRUE)
  if (is.null(ref)) return(FALSE)
  if (identical(ref, "HEAD") || startsWith(ref, "refs/heads/")) return(TRUE)
  if (startsWith(ref, "refs/") || grepl("^[[:xdigit:]]{7,40}$", ref)) return(FALSE)
  git <- Sys.which("git")
  if (!nzchar(git)) return(FALSE)
  url <- if (identical(record$Source, "GitHub")) {
    if (!is.null(.update_github_reason(record, public = TRUE))) return(FALSE)
    paste0("https://github.com/", record$RemoteUsername, "/", record$RemoteRepo, ".git")
  } else record$RemoteUrl
  head <- paste0("refs/heads/", ref)
  # On Windows system2(env = ...) requires the executable to parse assignments.
  old <- Sys.getenv("GIT_TERMINAL_PROMPT", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("GIT_TERMINAL_PROMPT") else
    Sys.setenv(GIT_TERMINAL_PROMPT = old), add = TRUE)
  Sys.setenv(GIT_TERMINAL_PROMPT = "0")
  lines <- tryCatch(suppressWarnings(system2(git, c("ls-remote", "--refs",
    shQuote(url), shQuote(head), shQuote(paste0("refs/tags/", ref))),
    stdout = TRUE, stderr = FALSE, timeout = 15)),
    error = function(e) character())
  identical(lines, paste(sha, head, sep = "\t"))
}
