# Only the bytes are reusable. Recheck the index digest, installed metadata
# and policy in .policy_archive on every use, including after interruption.
.binary_transfers <- new.env(parent = emptyenv())

.binary_request <- function(row, provider) {
  ext <- switch(provider$type, source = ".tar.gz", win.binary = ".zip", ".tgz")
  name <- paste0(row["Package"], "_", row["Version"], ext)
  file <- if (is.na(row["File"])) name else row["File"]
  if (!is.na(row["Path"])) file <- paste(row["Path"], file, sep = "/")
  if (!grepl("^[a-zA-Z0-9_./+-]+$", file) || grepl("(^|/)\\.\\.(/|$)", file)) return(NULL)
  url <- paste0(.recovery_url(row["Repository"]), "/", file)
  digest <- if (!is.na(row["SHA256"])) row["SHA256"] else row["MD5sum"]
  key <- if (is.null(getOption("renv.download.override")) && is.null(getOption("renv.download.headers")) &&
             grepl("^https://", url) && isTRUE(grepl("^([[:xdigit:]]{32}|[[:xdigit:]]{64})$", digest)))
    paste(digest, url)
  list(url = url, name = name, ext = ext, key = key)
}

.binary_fetch <- function(requests, agent) {
  old <- options(HTTPUserAgent = agent)
  on.exit(options(old))
  urls <- vapply(requests, `[[`, "", "url")
  paths <- tempfile("renvvv-download-", fileext = rep(".part", length(urls)))
  # Never reuse a partial transfer. Older libcurl backends may only supply
  # an aggregate failure, in which case retry individually on demand.
  status <- tryCatch(suppressWarnings(.binary_download(unname(urls), paths)), error = function(e) {
    if (.recovery_fatal(e)) stop("Binary transfer integrity check failed or access is denied.")
    1L
  })
  codes <- attr(status, "retvals")
  if (is.null(codes)) codes <- rep(status, length(urls))
  ok <- codes == 0L & file.exists(paths)
  unlink(paths[!ok])
  for (i in which(ok)) .binary_transfers[[requests[[i]]$key]] <- paths[i]
  invisible(sum(ok))
}

.binary_cached <- function(request) {
  if (is.null(request$key)) return(NULL)
  path <- .binary_transfers[[request$key]]
  if (length(path) && file.exists(path)) path
}

.binary_download <- function(urls, paths) {
  utils::download.file(urls, paths, method = "libcurl", mode = "wb", quiet = TRUE)
}
