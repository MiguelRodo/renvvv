# Binary repositories are transports. Only known mirrors can stand in for
# another URL in a lockfile. A custom provider is its own origin.
.provider_platform <- function(bioc, repos, os = Sys.info()[["sysname"]],
                               os_release_path = "/etc/os-release") {
  series <- function(x) sub("^([0-9]+[.][0-9]+).*", "\\1", as.character(x))
  if (is.null(bioc)) {
    urls <- grep("^https://bioconductor[.]org/packages/[0-9]+[.][0-9]+/", repos, value = TRUE)
    bioc <- if (length(urls)) {
      sub("^.*/packages/([0-9]+[.][0-9]+)/.*", "\\1", unname(urls[1L]))
    } else {
      Sys.getenv("BIOCONDUCTOR_VERSION", unset = tryCatch(
        series(utils::packageVersion("BiocVersion")), error = function(e) NA_character_
      ))
    }
  }
  if (!is.character(bioc) || length(bioc) != 1L ||
      (!is.na(bioc) && !grepl("^[0-9]+[.][0-9]+$", bioc))) {
    stop("bioc must be a numeric release string, e.g. '3.20'.")
  }
  list(os = os, distro = if (os == "Linux") .detect_linux_p3m_codename(os_release_path),
       arch = R.version$arch, r = series(getRversion()), bioc = bioc,
       type = switch(os, Windows = "win.binary", Darwin = .Platform$pkgType, "source"))
}

.provider_urls <- function(profile, urls) {
  if (!is.character(profile) || length(profile) != 1L ||
      !grepl("^[a-z][a-z0-9_]*$", profile)) stop("Invalid provider profile.")
  if (profile == "none") return(character())
  if (!profile %in% c("auto", "custom")) {
    key <- paste0("RENVVV_PROVIDER_", toupper(profile), "_URLS")
    if (!length(urls) || identical(urls, "")) urls <- Sys.getenv(key)
    if (!nzchar(urls[1L])) stop("Unconfigured provider profile. Set ", key, " or RENVVV_PROVIDER_URLS.")
  }
  if (!length(urls) || identical(urls, "")) {
    if (profile == "custom") stop("The custom provider profile requires URLs.")
    return(character())
  }
  urls <- trimws(unlist(strsplit(urls, ",", fixed = TRUE)))
  if (anyNA(urls) || any(!grepl("^(https?://[^/]+|file:///.)", urls)) ||
      any(grepl("[?#[:space:]]|://[^/]*@", urls))) {
    stop("Use HTTP(S) or file:/// provider URLs without credentials, queries or fragments.")
  }
  unique(sub("/+$", "", urls))
}

.provider_agent <- function(agent) {
  if (isTRUE(startsWith(as.character(agent), "R/"))) return(agent)
  sprintf("R/%s R (%s %s %s %s)", getRversion(), getRversion(),
          R.version$platform, R.version$arch, R.version$os)
}

.provider_index <- function(url, platform) {
  index <- suppressWarnings(utils::available.packages(
    repos = url, type = platform$type, fields = c("Built", "Platform", "Path", "SHA256", "Sha256", "BinaryOrigin"),
    filters = c("R_version", "OS_type", "subarch")
  ))
  # Recent R versions append the per-file Path to Repository.
  # R-universe uses Path for a checksum-addressed file, not a directory.
  # Use its standard filename endpoint and retain SHA256 for verification.
  if (grepl("[.]r-universe[.]dev(/|$)", url)) {
    file <- paste0(index[, "Package"], "_", index[, "Version"],
                   switch(platform$type, source = ".tar.gz", win.binary = ".zip", ".tgz"))
    path <- paste0(file, "?sha256=", index[, "SHA256"], "&file=")
    index[which(index[, "Path"] == path), "Path"] <- NA_character_
  }
  index[, "Repository"] <- utils::contrib.url(url, platform$type)
  index
}

.provider_candidates <- function(repos, platform, image, extra, explicit) {
  linux <- platform$os == "Linux"
  distro <- platform$distro
  bioc <- platform$bioc
  providers <- data.frame(name = character(), url = character(), origin = character(),
                          type = character(), reason = character(), selected = logical())
  add <- function(name, url, origin = url, reason = "") {
    if (url %in% providers$url) return()
    providers <<- rbind(providers, data.frame(
      name = name, url = unname(url), origin = unname(origin),
      type = platform$type, reason = reason, selected = FALSE
    ))
  }
  universe <- function(name, url) {
    root <- url
    reason <- ""
    if (linux && grepl("^https://[a-zA-Z0-9.-]+[.]r-universe[.]dev$", url)) {
      if (is.null(distro)) {
        reason <- "unsupported Linux distribution"
      } else {
        url <- paste0(url, "/bin/linux/", distro, "-", platform$arch, "/", platform$r)
      }
    }
    add(name, url, root, reason)
  }
  settings <- getOption("renvvv.provider.settings", .provider_settings())
  public <- !length(repos) || "BioCsoft" %in% names(repos) ||
    any(vapply(repos, .policy_cran_mirror, FALSE))
  if (!explicit && settings$bioc && public && !is.na(bioc)) {
    base <- paste0("https://bioconductor.org/packages/", bioc)
    source <- paste0(base, "/bioc")
    if (!"BioCsoft" %in% names(repos)) repos["BioCsoft"] <- source
    if (repos[["BioCsoft"]] == source) {
      container <- paste0(base, "/container-binaries/bioconductor_docker")
      if (linux && (container %in% image ||
          (Sys.getenv("BIOCONDUCTOR_VERSION") == bioc &&
           Sys.getenv("BIOCONDUCTOR_NAME") == "bioconductor_docker" &&
           Sys.getenv("BIOCONDUCTOR_USE_CONTAINER_REPOSITORY") == "TRUE"))) {
        add("BioCcontainer", container, source)
      }
      universe("BioCrelease", "https://bioc-release.r-universe.dev")
      providers$origin[providers$name == "BioCrelease"] <- source
    }
  }
  for (url in unique(repos)) {
    # Explicit enterprise PPM paths retain their own host and origin.
    if (grepl("^https?://[^/?#@]+/[^?#]+/__linux__/", url)) {
      if (linux) {
        compatible <- !is.null(distro) && grepl(paste0("/__linux__/", distro, "/"), url)
        add("PPM", url, reason = if (!compatible) "different Linux distribution" else "")
      }
    } else if (!explicit && linux && settings$ppm && !url %in% settings$ignored &&
               .policy_cran_mirror(url)) {
      if (is.null(distro) || platform$arch != "x86_64") {
        add("PPM", url, reason = "unsupported distribution or architecture")
      } else {
        ppm <- paste0("https://packagemanager.posit.co/cran/__linux__/", distro, "/latest")
        if (!ppm %in% settings$ignored) add("PPM", ppm, url)
      }
    } else if (!linux || grepl("[.]r-universe[.]dev$|/bin/linux/|^file:///", url)) {
      universe("repository", url)
    }
  }
  if (!explicit) {
    for (url in extra) {
      universe("extra", url)
      # A universe has a separate source root even when the platform path
      # is missing or returns only sources. Never treat an arbitrary custom
      # URL that failed validation as a usable source mirror.
      if (grepl("^https://[a-zA-Z0-9.-]+[.]r-universe[.]dev$", url) && !url %in% repos) {
        repos <- c(repos, extraSource = url)
      }
    }
  }
  providers$name <- make.unique(providers$name)
  if (!is.null(names(repos))) names(repos) <- make.unique(names(repos))
  list(providers = providers, sources = repos)
}

#' Discover binary providers without changing repository options
#'
#' @param repos Named source repositories, including any image defaults.
#' @param bioc Bioconductor release string. By default use the repository
#'   version, image configuration or installed BiocVersion, when available.
#' @param profile One of `auto` (generic), `none` (ignore additional providers),
#'   `custom` (requires `urls`) or an alias configured via `RENVVV_PROVIDER_NAME_URLS`.
#' @param urls Additional repository roots, as a vector or comma-separated.
#'   Explicit URLs replace the profile's additional repositories.
#' @return A list with `platform`, a `providers` data frame of decisions and
#'   fallback reasons, `indexes` keyed by provider name, ordered `repos`
#'   including source fallbacks, and the `user_agent` used for PPM.
#'   Discovery checks indexes. PPM may still serve source for individual packages.
#' @examples
#' renv3_providers(repos = character(), bioc = NA_character_, profile = "none")$platform
#' @export
#' @rdname renvvv_providers
#' @aliases renvvv_providers
renv3_providers <- function(repos = getOption("repos"), bioc = NULL,
                             profile = Sys.getenv("RENVVV_PROVIDER_PROFILE", "auto"),
                             urls = Sys.getenv("RENVVV_PROVIDER_URLS")) {
  override <- if (missing(repos)) .repository_override()
  if (!is.null(override)) repos <- override
  .binary_providers(repos, bioc, explicit = !is.null(override),
                    extra = .provider_urls(profile, urls))
}

#' @export
renvvv_providers <- renv3_providers

.binary_providers <- function(repos, bioc = NULL, image = getOption("repos"),
                              explicit = FALSE, platform = .provider_platform(bioc, repos),
                              extra = .provider_urls(Sys.getenv("RENVVV_PROVIDER_PROFILE", "auto"),
                                                     Sys.getenv("RENVVV_PROVIDER_URLS"))) {
  repos <- sub("/+$", "", unlist(repos))
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  candidates <- .provider_candidates(repos, platform, sub("/+$", "", image), extra, explicit)
  providers <- candidates$providers
  indexes <- list()
  agent <- getOption("HTTPUserAgent")
  if (platform$os == "Linux") agent <- .provider_agent(agent)
  old <- options(HTTPUserAgent = agent, timeout = min(getOption("timeout", 60), 10))
  on.exit(options(old))
  progress <- .strategy_timer()
  eligible <- which(!nzchar(providers$reason))
  for (j in seq_along(eligible)) {
    i <- eligible[j]
    progress("Loading binary provider index ", j, " of ", length(eligible))
    name <- providers$name[i]
    index <- tryCatch(.provider_index(providers$url[i], platform), error = function(e) NULL)
    reason <- ""
    if (is.null(index) || !nrow(index)) {
      reason <- "index unavailable or empty"
    } else if (name == "BioCrelease" &&
               !any(index[, "Package"] == "BiocVersion" &
                    startsWith(index[, "Version"], paste0(platform$bioc, ".")), na.rm = TRUE)) {
      reason <- "BiocVersion does not match the requested release"
    } else {
      built <- index[, "Built"]
      valid <- startsWith(built, paste0("R ", platform$r, "."))
      if (platform$os != "Linux" || startsWith(name, "PPM") || name == "BioCcontainer") {
        valid[is.na(built)] <- TRUE
      }
      target <- index[, "Platform"]
      # PACKAGES.rds may omit Platform even for compiled R-universe builds.
      triple <- sub("^[^;]+; *([^;]*);.*$", "\\1", built)
      use <- which(is.na(target) & grepl("^[A-Za-z0-9_]+-", triple))
      target[use] <- triple[use]
      valid <- valid & (is.na(target) | startsWith(target, paste0(platform$arch, "-")))
      index <- index[which(valid), , drop = FALSE]
      if (nrow(index)) {
        indexes[[name]] <- index
        providers$selected[i] <- TRUE
        reason <- if (startsWith(name, "PPM")) "mixed binary/source index" else "compatible index"
      } else reason <- "no compatible binaries"
    }
    providers$reason[i] <- reason
  }
  selected <- providers[providers$selected, ]
  binaries <- stats::setNames(selected$url, selected$name)
  sources <- candidates$sources
  binaries <- binaries[!binaries %in% sources]
  names(binaries) <- make.unique(c(names(sources), names(binaries)))[
    length(names(sources)) + seq_along(binaries)
  ]
  repos <- c(binaries, sources)
  # Keep configured labels when an image binary URL is already present,
  # but search it before its source and any fallback providers.
  priority <- match(selected$url, repos)
  repos <- repos[c(priority, setdiff(seq_along(repos), priority))]
  if (length(eligible)) {
    progress("Selected ", length(indexes), " of ", length(eligible), " binary provider indexes", force = TRUE)
  }
  list(platform = platform, providers = providers, indexes = indexes, repos = repos,
       user_agent = agent)
}
