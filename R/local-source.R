# renv 1.3.1's staged restore resolves Path against the working directory.
# Resolve project records before entering a private staging library.
.local_sources <- function(project, lock, git_sources) {
  if (!is.null(git_sources) && (!is.character(git_sources) || is.null(names(git_sources)) ||
      anyNA(git_sources) || any(!nzchar(git_sources)) || anyDuplicated(names(git_sources)) ||
      any(!names(git_sources) %in% names(Filter(.policy_git, lock$Packages))))) {
    stop("git_sources must name a checkout path for each selected Git package.")
  }
  if (!length(lock$Packages)) return(character())
  if (is.null(project)) project <- renv::project(default = getwd())
  project <- normalizePath(project, winslash = "/", mustWork = FALSE)
  root <- .project_renv_root(project)
  cellar <- file.path(root, c("cellar", "local"))
  has_cellar <- any(dir.exists(cellar))
  finder <- get0("renv_retrieve_cellar_find", asNamespace("renv"), inherits = FALSE)
  paths <- character()
  for (pkg in names(lock$Packages)) {
    if (!grepl("^[a-zA-Z][a-zA-Z0-9.]*$", pkg) || pkg == "renv") next
    rec <- lock$Packages[[pkg]]
    path <- NULL
    if (pkg %in% names(git_sources)) {
      path <- git_sources[[pkg]]
    } else if (identical(rec$Source, "Local") && !.policy_git(rec)) {
      path <- if (!is.null(rec$Path)) rec$Path else rec$RemoteUrl
      if (is.null(path)) path <- NA_character_
    } else if (identical(rec$Source, "Cellar") ||
               (has_cellar && identical(rec$Source, "Repository") && is.null(rec$Path) && !.policy_git(rec))) {
      # Only the project's own cellar is portable. Never use a working
      # directory RemoteUrl or borrow a user's unrelated global archive.
      rec$RemoteUrl <- NULL
      file <- if (is.function(finder)) tryCatch(unname(finder(rec, project)), error = function(e) NULL)
      if (length(file) && dirname(file) %in% c(cellar, file.path(cellar, pkg))) {
        path <- file
      } else if (identical(rec$Source, "Cellar")) path <- NA_character_
    }
    if (is.null(path)) next
    if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
      paths[pkg] <- NA_character_
      next
    }
    if (!grepl("^([~/\\\\]|[[:alpha:]]:[/\\\\])", path)) path <- file.path(project, path)
    paths[pkg] <- normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  paths
}

.local_git_archive <- function(record, path, dest) {
  sha <- record$RemoteSha
  if (!isTRUE(grepl("^[[:xdigit:]]{40}$", sha)) ||
      !file.exists(file.path(path, ".git")) || !nzchar(Sys.which("git"))) return(FALSE)
  old <- Sys.getenv("GIT_ALLOW_PROTOCOL", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("GIT_ALLOW_PROTOCOL") else Sys.setenv(GIT_ALLOW_PROTOCOL = old))
  # Partial clones must not fetch missing objects from the original host.
  Sys.setenv(GIT_ALLOW_PROTOCOL = "")
  git <- function(...) {
    result <- system2("git", vapply(c("--no-replace-objects", "-C", path, ...), shQuote, ""),
                      stdout = TRUE, stderr = FALSE)
    if (!is.null(attr(result, "status"))) stop("Git source unavailable.")
    result
  }
  root <- normalizePath(git("rev-parse", "--show-toplevel"), winslash = "/", mustWork = TRUE)
  if (!identical(root, path)) return(FALSE)
  url <- record$RemoteUrl
  if (is.null(url) && identical(record$RemoteHost, "api.github.com") &&
      !is.null(record$RemoteUsername) && !is.null(record$RemoteRepo)) {
    url <- paste("https://github.com", record$RemoteUsername, record$RemoteRepo, sep = "/")
  }
  origin <- git("config", "--local", "--get", "remote.origin.url")
  if (!length(url) || !nzchar(url) || !identical(sub("[.]git$", "", origin), sub("[.]git$", "", url)) ||
      !identical(git("cat-file", "-t", sha), "commit")) return(FALSE)
  tree <- sha
  if (!is.null(record$RemoteSubdir)) {
    subdir <- record$RemoteSubdir
    if (!grepl("^[a-zA-Z0-9._/-]+$", subdir) || grepl("(^|/)[.][.](/|$)", subdir)) return(FALSE)
    tree <- paste0(sha, ":", subdir)
  }
  if (any(grepl("^(120000|160000) ", git("ls-tree", "-r", tree)))) return(FALSE)
  git("archive", "--format=tar.gz", paste0("--prefix=", record$Package, "/"),
      paste0("--output=", dest), tree)
  TRUE
}

.local_archive <- function(record, path, dir, origin = NULL) {
  if (is.na(path) || !file.exists(path)) return(NULL)
  pkg <- record$Package
  scratch <- tempfile("local-", tmpdir = dir)
  if (!dir.create(scratch, mode = "0700")) stop("Cannot stage local source.")
  archive <- file.path(scratch, paste0(pkg, "_", record$Version, ".tar.gz"))
  if (.policy_git(record)) {
    if (!.local_git_archive(record, path, archive)) return(NULL)
  } else if (dir.exists(path)) {
    if (!file.exists(file.path(path, "DESCRIPTION"))) return(NULL)
    # A directory Path is treated as a tarball by renv 1.3.1's graph restore.
    old <- setwd(scratch)
    on.exit(setwd(old), add = TRUE)
    status <- system2(file.path(R.home("bin"), "R"),
                      c("CMD", "build", "--no-build-vignettes", "--no-manual", shQuote(path)),
                      stdout = FALSE, stderr = FALSE)
    if (status != 0L || !file.exists(archive)) return(NULL)
  } else {
    if (!endsWith(path, ".tar.gz") || !file.copy(path, archive)) return(NULL)
  }
  if (!is.null(record$SHA256) && !identical(.policy_sha256(archive), tolower(record$SHA256))) {
    stop("SHA256 checksum mismatch for ", pkg)
  }
  if (!is.null(record$MD5sum) && !identical(unname(tools::md5sum(archive)), tolower(record$MD5sum))) {
    stop("MD5 checksum mismatch for ", pkg)
  }
  member <- paste0(pkg, "/DESCRIPTION")
  content <- utils::untar(archive, list = TRUE, tar = "internal")
  if (any(!startsWith(content, paste0(pkg, "/")) | grepl("(^|/)[.][.](/|$)", content)) ||
      sum(content == member) != 1L) return(NULL)
  utils::untar(archive, files = member, exdir = scratch, tar = "internal")
  if (.recovery_is_link(file.path(scratch, member))) return(NULL)
  desc <- read.dcf(file.path(scratch, member))[1L, ]
  if (!identical(unname(desc["Package"]), pkg) || !identical(unname(desc["Version"]), record$Version) ||
      !is.na(desc["Built"])) return(NULL)
  if (identical(record$Source, "Repository") &&
      (is.na(origin) || (is.null(record$MD5sum) && is.null(record$SHA256) &&
                         !.recovery_same_origin(desc, pkg, origin)))) return(NULL)
  archive
}
