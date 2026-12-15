test_that("probe real indexes and retain the origin when a binary is unavailable", {
  tmp <- tempfile()
  on.exit(unlink(tmp, recursive = TRUE))
  root <- file.path(tmp, "src", "contrib")
  dir.create(root, recursive = TRUE)
  url <- paste0("file://", if (.Platform$OS.type == "windows") "/",
                normalizePath(tmp, winslash = "/"))
  platform <- list(os = "Linux", arch = "x86_64", distro = "jammy",
                   r = "4.3", bioc = NA_character_, type = "source")
  source <- c(CRAN = "https://example.invalid/private")
  probe <- function() .binary_providers(source, extra = url, platform = platform)
  old <- options()[c("repos", "HTTPUserAgent", "timeout")]
  expect_false(probe()$providers$selected)
  writeLines(c("Package: fixture", "Version: 1.0", "Built: R 4.3.2; ; ; unix",
               "Platform: x86_64-pc-linux-gnu", "BinaryOrigin: https://example.org", "",
               "Package: wrong", "Version: 1.0", "Built: R 4.2.0; ; ; unix", "",
               "Package: arch", "Version: 1.0", "Built: R 4.3.0; ; ; unix",
               "Platform: aarch64-pc-linux-gnu", "",
               "Package: plain", "Version: 1.0"), file.path(root, "PACKAGES"))
  plan <- probe()
  expect_identical(plan$providers$origin, url)
  expect_identical(plan$repos, c(extra = url, source))
  expect_identical(unname(plan$indexes$extra[, "Package"]), "fixture")
  expect_identical(unname(plan$indexes$extra[, "BinaryOrigin"]), "https://example.org")
  expect_identical(options()[names(old)], old)
  expect_identical(.binary_providers(source, explicit = TRUE, platform = platform,
                                     extra = url)$repos, source)
  expect_identical(.provider_urls("none", url), character())
  key <- "RENVVV_PROVIDER_COMMUNITY_URLS"
  previous <- Sys.getenv(key, unset = NA_character_)
  on.exit(if (is.na(previous)) Sys.unsetenv(key) else
    Sys.setenv(RENVVV_PROVIDER_COMMUNITY_URLS = previous), add = TRUE)
  Sys.unsetenv(key)
  expect_error(.provider_urls("community", ""), "Unconfigured")
  Sys.setenv(RENVVV_PROVIDER_COMMUNITY_URLS = "https://example.org")
  expect_identical(.provider_urls("community", ""), "https://example.org")
  expect_identical(.provider_urls("community", url), url)
  expect_identical(.provider_urls("custom", paste0(url, ",https://example.org")),
                   c(url, "https://example.org"))
  expect_error(.provider_urls("custom", "https://secret@host/"), "credentials")
  expect_error(.provider_urls("custom", ""), "requires")
})

test_that("image repositories precede the matching release and never use devel", {
  container <- "https://bioconductor.org/packages/3.24/container-binaries/bioconductor_docker"
  p <- list(os = "Linux", arch = "x86_64", distro = "resolute", r = "4.6",
            bioc = "3.24", type = "source")
  testthat::local_mocked_bindings(.provider_index = function(url, platform) {
    rbind(BiocVersion = c(Package = "BiocVersion", Version = "3.24.0",
                          Built = "R 4.6.2; ; ; unix", Platform = "x86_64-pc-linux-gnu"))
  })
  probe <- function() .binary_providers(character(), platform = p, extra = character(),
                                         image = container)
  expect_identical(unname(probe()$repos), c(container,
    "https://bioc-release.r-universe.dev/bin/linux/resolute-x86_64/4.6",
    "https://bioconductor.org/packages/3.24/bioc"))
  image <- c(BioCsoft = "https://bioconductor.org/packages/3.24/bioc", BioCcontainers = container)
  configured <- .binary_providers(image, platform = p, extra = character(), image = image)
  expect_identical(names(configured$repos), c("BioCcontainers", "BioCrelease", "BioCsoft"))
  p$bioc <- "3.25"
  expect_match(probe()$providers$reason, "does not match")
  expect_identical(probe()$repos, c(BioCsoft = "https://bioconductor.org/packages/3.25/bioc"))
  p$distro <- NULL
  expect_match(probe()$providers$reason, "unsupported")
  p$bioc <- NA_character_
  for (os in c("Windows", "Darwin")) {
    p$os <- os
    p$type <- if (os == "Windows") "win.binary" else "mac.binary.big-sur-x86_64"
    plan <- .binary_providers(c(CRAN = "https://example.com"), platform = p,
                              extra = character())
    expect_true(plan$providers$selected)
    expect_identical(plan$providers$type, p$type)
  }
})

test_that("legacy public CRAN endpoints keep their origin when selecting Linux binaries", {
  platform <- list(os = "Linux", arch = "x86_64", distro = "jammy",
                   r = "4.3", bioc = NA_character_, type = "source")
  candidates <- function(url) {
    .provider_candidates(url, platform, character(), character(), FALSE)$providers
  }
  legacy <- "https://packagemanager.rstudio.com/cran/latest"
  expect_identical(candidates(legacy)$origin, legacy)
  expect_identical(candidates(legacy)$url, "https://packagemanager.posit.co/cran/__linux__/jammy/latest")
  binary <- sub("cran/", "cran/__linux__/jammy/", legacy)
  expect_identical(candidates(binary)$url, binary)
  expect_equal(nrow(candidates(sub("cran/", "all/", legacy))), 0L)
  expect_equal(nrow(candidates(sub("latest", "2021-01-01", legacy))), 0L)
})

test_that("unavailable R-universe binaries retain source and preserve a named PPM lock", {
  platform <- list(os = "Linux", arch = "x86_64", distro = "jammy",
                   r = "4.3", bioc = NA_character_, type = "source")
  testthat::local_mocked_bindings(.provider_index = function(url, platform) {
    if (grepl("r-universe", url)) return(NULL)
    rbind(pkg = c(Package = "pkg", Version = "1.0", Built = NA_character_, Platform = NA_character_))
  })
  ppm <- c(PPM = "https://packagemanager.posit.co/cran/latest")
  extra <- "https://example.r-universe.dev"
  plan <- .binary_providers(ppm, platform = platform, extra = extra)
  expect_identical(plan$repos[["PPM"]], unname(ppm))
  expect_identical(plan$providers$origin[1L], unname(ppm))
  expect_identical(plan$repos[["extraSource"]], extra)
  expect_false(anyDuplicated(names(plan$repos)) > 0L)
  expect_match(plan$providers$reason[2L], "unavailable")
})
