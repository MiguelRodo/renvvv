.release_fixture <- function(directory) {
  skip_if_not_installed("jsonlite")
  platform <- .provider_platform(NULL, character())
  skip_if_not(platform$os == "Linux" && !is.null(platform$distro))
  pkg <- "catalogueDemo"
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  directory <- normalizePath(directory)
  old <- setwd(directory)
  on.exit(setwd(old))
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create("builder")
  digest <- strrep("a", 64)
  writeLines(c("Package: catalogueDemo", "Version: 1.0.0", "License: MIT",
               "Title: Demonstration", "Description: Test release builds.",
               "Author: Test", "Maintainer: Test <test@example.org>",
               "X-Binary-Source: CRAN", "X-Binary-Revision: 1.0.0",
               paste("X-Binary-Source-SHA256:", digest)), file.path(pkg, "DESCRIPTION"))
  writeLines("export(value)", file.path(pkg, "NAMESPACE"))
  writeLines("value <- function() 1", file.path(pkg, "R", "value.R"))
  stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", "builder", pkg),
                    stdout = FALSE, stderr = FALSE) == 0L)
  setwd("builder")
  archive <- file.path(directory, "demo.tar.gz")
  utils::tar(archive, pkg, compression = "gzip", tar = "internal")
  sha <- .policy_sha256(archive)
  skip_if(is.null(sha), "SHA256 unavailable")
  asset <- list(package = pkg, version = "1.0.0", source = "CRAN", revision = "1.0.0",
                source_url = "https://example.org/src/contrib/catalogueDemo_1.0.0.tar.gz",
                source_sha256 = digest, os = "linux", distro = platform$distro,
                arch = platform$arch, r_patch = as.character(getRversion()), bioc = NULL,
                redistribution_approved = TRUE, reviewer = "maintainer", sha256 = sha,
                status = "published",
                url = paste0("https://github.com/community/builds/releases/download/",
                             "catalogueDemo-1.0.0/catalogueDemo_1.0.0-linux-", platform$distro,
                             "-", platform$arch, "-R", getRversion(), "-plain.tar.gz"))
  catalogue <- file.path(directory, "releases.json")
  jsonlite::write_json(list(schema = 1L, assets = list(asset)), catalogue,
                       auto_unbox = TRUE, null = "null")
  list(asset = asset, archive = archive, catalogue = catalogue)
}
