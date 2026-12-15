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
  old <- options(renv.config.ppm.enabled = TRUE)
  on.exit(options(old), add = TRUE)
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
  old <- options(renv.config.ppm.enabled = TRUE)
  on.exit(options(old), add = TRUE)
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

test_that("PPM and Bioconductor settings are resolved before any index probes", {
  old <- options(renv.config.ppm.enabled = NULL, renv.settings.ppm.enabled = NULL,
                 renv.settings.ppm.ignored.urls = NULL, renv.settings.bioconductor.enabled = TRUE)
  vars <- c("RENV_CONFIG_PPM_ENABLED", "RENV_PPM_ENABLED", "RENV_RSPM_ENABLED")
  before <- Sys.getenv(vars, unset = NA)
  Sys.unsetenv(vars)
  on.exit({
    options(old)
    Sys.unsetenv(vars)
    if (any(!is.na(before))) do.call(Sys.setenv, as.list(before[!is.na(before)]))
  })
  seen <- character()
  testthat::local_mocked_bindings(.provider_index = function(url, platform) {
    seen <<- c(seen, url)
    NULL
  })
  platform <- list(os = "Linux", arch = "x86_64", distro = "noble",
                   r = "4.6", bioc = NA_character_, type = "source")
  cran <- c(CRAN = "https://cloud.r-project.org")
  ppm <- "https://packagemanager.posit.co/cran/__linux__/noble/latest"
  probes <- function(repos = cran) {
    seen <<- character()
    .binary_providers(repos, platform = platform, extra = character())
    seen
  }
  expect_identical(probes(), ppm)
  Sys.setenv(RENV_CONFIG_PPM_ENABLED = "FALSE")
  expect_length(probes(), 0L)
  expect_identical(probes(c(PPM = ppm)), ppm)
  private <- "https://ppm.example.invalid/team/__linux__/noble/latest"
  expect_identical(probes(c(Team = private)), private)
  options(renv.config.ppm.enabled = TRUE)
  expect_identical(probes(), ppm)
  options(renv.config.ppm.enabled = FALSE)
  expect_length(probes(), 0L)
  options(renv.config.ppm.enabled = TRUE, renv.settings.ppm.enabled = FALSE)
  if (is.function(renv::settings$ppm.enabled)) expect_length(probes(), 0L)
  options(renv.settings.ppm.enabled = NULL, renv.settings.ppm.ignored.urls = paste0(cran, "/"))
  if (is.function(renv::settings$ppm.ignored.urls)) expect_length(probes(), 0L)
  platform$bioc <- "3.20"
  expect_length(probes(c(CRAN = "https://example.invalid/combined")), 0L)
  options(renv.config.ppm.enabled = FALSE, renv.settings.bioconductor.enabled = FALSE)
  if (is.function(renv::settings$bioconductor.enabled)) expect_length(probes(), 0L)
})

test_that("type constraints survive operation planning and suppress automatic delegation", {
  sb <- .recovery_sandbox()
  opts <- options(pkgType = "source", renv.config.ppm.enabled = TRUE, renv.config.pak.enabled = NULL,
                  renvvv.provision_renv = TRUE, repos = c(CRAN = "https://cloud.r-project.org"))
  on.exit(options(opts))
  seen <- character()
  testthat::local_mocked_bindings(
    .backend_engine = function(...) stop("unexpected worker bootstrap"),
    .backend_pak_problem = function(...) "no cache integration",
    .provider_index = function(url, ...) seen <<- c(seen, url),
    .renv_install_robust_impl = function(args_install, selection, ...) {
      expect_identical(selection$selected, "native")
      expect_identical(args_install$type, "source")
      expect_identical(getOption("renvvv.provider.type"), "source")
      expect_true(renv::config$ppm.enabled())
      TRUE
    }
  )
  expect_true(renv3_install("fixture", args_install = list(type = "source", project = sb$project,
                                                            library = sb$library)))
  expect_length(seen, 0L)
  expect_true(renv::config$ppm.enabled())
  expect_null(getOption("renvvv.provider.type"))
  options(renv.config.ppm.enabled = FALSE)
  private <- c(Team = "https://ppm.example.invalid/team/__linux__/noble/latest")
  expect_error(renv3_install("fixture", args_install = list(type = "source", repos = private)),
               "supply a source repository")
  lock <- list(R = list(Repositories = as.list(private)), Packages = list(
    fixture = list(Package = "fixture", Version = "1.0", Source = "Repository", Repository = "Team")
  ))
  prior <- options(renvvv.provider.type = "source")
  on.exit(options(prior), add = TRUE)
  plan <- .policy_plan(lock, sb$library, "exact", TRUE, character(), sb$root)
  expect_identical(plan$blocked, "fixture")
  expect_length(seen, 0L)
  for (os in c("Windows", "Darwin")) {
    expect_identical(.binary_options(os), list())
    expect_identical(.provider_type("binary", os), "binary")
  }
})

test_that("automatic workers receive the effective PPM decision without ambient URLs", {
  sb <- .recovery_sandbox()
  opts <- options(renv.config.pak.enabled = NULL, renv.config.ppm.enabled = FALSE,
                  renvvv.provision_renv = TRUE, renv.config.repos.override = NULL)
  on.exit(options(opts))
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(scratch) list(library = scratch, backend = "pak"),
    renvvv_provision = function(engine, repos = NULL, ...) {
      expect_null(repos)
      expect_false(engine$ppm_enabled)
      list(engine = engine, result = TRUE)
    },
    .renv_install_robust_impl = function(...) stop("unexpected native install")
  )
  expect_true(renv3_install("fixture", args_install = list(project = sb$project)))
  expect_false(renv::config$ppm.enabled())
  if (.Platform$pkgType == "source") {
    expect_error(renv3_install("fixture", args_install = list(type = "binary")),
                 "can compile source")
  }
})

test_that("direct binary pins are rejected even on native binary platforms", {
  sb <- .recovery_sandbox()
  calls <- 0L
  testthat::local_mocked_bindings(.backend_delegate = function(...) {
    calls <<- calls + 1L
    stop("unexpected delegation")
  })
  for (type in c("binary", "win.binary", "mac.binary.big-sur-x86_64")) {
    args <- list(library = sb$library, project = sb$project, type = type)
    expect_error(renv3_install(c("other", "pinned@1.0"), args_install = args), "binary-only")
  }
  expect_identical(calls, 0L)
  expect_length(list.files(sb$library), 0L)
})
