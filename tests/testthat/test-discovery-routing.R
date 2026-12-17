test_that("lockless discovery preserves the caller's native and repository policies", {
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.config.repos.override = NULL, repos = c(CRAN = .empty_repo()),
                 renv.download.headers = NULL, renv.download.override = NULL,
                 renv.auth = NULL, renv.auth.plain = NULL,
                 renvvv.providers = NULL)
  on.exit(options(old), add = TRUE)
  vars <- c("RENVVV_PROVIDER_PROFILE", "RENVVV_PROVIDER_URLS", "RENVVV_PROVIDER_TEAM_URLS",
            "RENV_PATHS_LOCKFILE")
  previous <- Sys.getenv(vars, unset = NA)
  on.exit({
    Sys.unsetenv(vars)
    if (any(!is.na(previous))) do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
  }, add = TRUE)
  Sys.unsetenv(vars)
  desc <- file.path(sb$project, "DESCRIPTION")
  calls <- character()
  selected_repos <- NULL
  index <- .provider_index
  testthat::local_mocked_bindings(
    .init_bare = function(...) NULL,
    .backend_pak_problem = function(...) {
      if (!nzchar(Sys.getenv("RENV_PATHS_LOCKFILE"))) stop("unexpected pak probe")
      "no cache integration"
    },
    .backend_engine = function(...) stop("unexpected worker bootstrap"),
    .provider_index = function(url, platform) {
      if (startsWith(url, "file:///")) index(url, platform)
    },
    .renv_install_cached = function(...) character(),
    .renv_install_robust_impl = function(selection, packages, ...) {
      expect_identical(packages, "plain")
      expect_false(getOption("renv.config.pak.enabled"))
      selected_repos <<- getOption("repos")
      calls <<- c(calls, selection$selected)
      TRUE
    },
    .restore_scan = function(...) list(records = list(
      plain = list(Package = "plain", Version = "1.0", Source = "Repository", Repository = "CRAN")
    )),
    .recovery_restore = function(selection, ...) {
      calls <<- c(calls, selection$selected)
      list(status = "complete", attempts = 0L, effective_backends = character())
    }
  )
  check <- function(backend = "auto", staged = TRUE) {
    calls <<- character()
    if (file.exists(desc)) unlink(desc)
    writeLines("library(plain)", file.path(sb$project, "analysis.R"))
    renv3_init(sb$project, snapshot = FALSE, details = TRUE, backend = backend)
    expect_identical(calls, "native")
    if (staged) {
      writeLines(c("Package: demo", "Version: 1.0", "Imports: plain", "Remotes: unused=user/repo"), desc)
      renv3_init(sb$project, snapshot = FALSE, details = TRUE, backend = backend)
      expect_identical(calls, rep("native", 3))
    }
  }
  check("native")
  hook <- function(...) stop("unexpected download")
  options(renv.download.headers = hook)
  check()
  expect_identical(getOption("renv.download.headers"), hook)
  options(renv.download.headers = NULL, renv.download.override = hook)
  check()
  expect_identical(getOption("renv.download.override"), hook)
  options(renv.download.override = NULL, renv.auth = hook)
  check()
  options(renv.auth = NULL, renv.auth.plain = hook)
  check()
  options(renv.auth.plain = NULL)
  Sys.setenv(RENV_PATHS_CACHE = paste(sb$cache, "./shared", sep = .Platform$path.sep))
  check()
  Sys.setenv(RENV_PATHS_CACHE = sb$cache)
  options(renvvv.providers = hook)
  check()
  options(renvvv.providers = NULL)
  universe <- "https://sample.r-universe.dev"
  Sys.setenv(RENVVV_PROVIDER_PROFILE = "team", RENVVV_PROVIDER_TEAM_URLS = universe)
  check()
  expect_identical(selected_repos[["extraSource"]], universe)
  provider <- .recovery_file_url(sb$root)
  type <- .provider_platform(NULL, getOption("repos"))$type
  contrib <- utils::contrib.url(sb$root, type)
  dir.create(contrib, recursive = TRUE)
  writeLines(c("Package: plain", "Version: 1.0", paste0("Built: R ", getRversion(), "; ; ; unix")),
             file.path(contrib, "PACKAGES"))
  Sys.setenv(RENVVV_PROVIDER_PROFILE = "custom", RENVVV_PROVIDER_URLS = provider)
  check()
  expect_identical(selected_repos[["extra"]], provider)
  expect_identical(rownames(utils::available.packages(repos = selected_repos["extra"], type = type)), "plain")
  Sys.setenv(RENVVV_PROVIDER_PROFILE = "none")
  expect_null(.backend_session_reason(TRUE))
  for (path in c(file.path(sb$root, "outside.lock"), "../outside.lock")) {
    Sys.setenv(RENV_PATHS_LOCKFILE = path)
    check(staged = FALSE)
    expect_false(file.exists(renv::paths$lockfile(project = sb$project)))
  }
})

test_that("configured cellar archives remain available after a cache miss", {
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  cellar <- file.path(sb$root, "archives")
  dir.create(cellar)
  dir.create("dcCellar/R", recursive = TRUE)
  writeLines(c("Package: dcCellar", "Version: 1.0.0", "Title: Cellar Test", "Description: Local.",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: CC0"),
             "dcCellar/DESCRIPTION")
  writeLines("export(fixture)", "dcCellar/NAMESPACE")
  writeLines("fixture <- function() 'cellar'", "dcCellar/R/fixture.R")
  utils::tar(file.path(cellar, "dcCellar_1.0.0.tar.gz"), "dcCellar", compression = "gzip", tar = "internal")
  unlink("dcCellar", recursive = TRUE)
  previous <- Sys.getenv("RENV_PATHS_CELLAR", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("RENV_PATHS_CELLAR") else
    Sys.setenv(RENV_PATHS_CELLAR = previous), add = TRUE)
  Sys.setenv(RENV_PATHS_CELLAR = cellar)
  opts <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                  renv.config.repos.override = NULL, repos = c(CRAN = .empty_repo()))
  on.exit(options(opts), add = TRUE)
  testthat::local_mocked_bindings(
    .init_bare = function(...) NULL,
    .backend_pak_problem = function(...) "no cache integration",
    .backend_engine = function(...) stop("unexpected bootstrap")
  )
  for (activated in c(TRUE, FALSE)) {
    sb <- .recovery_sandbox()
    writeLines("library(dcCellar)", file.path(sb$project, "analysis.R"))
    if (activated) {
      dir.create(file.path(sb$project, "renv"))
      writeLines("# existing project", file.path(sb$project, "renv/activate.R"))
    }
    result <- renv3_init(sb$project, snapshot = FALSE, details = TRUE, ncpus = 1L)
    expect_identical(result$status, "complete")
    expect_identical(result$selected_backend, "native")
    lib <- renv::paths$library(project = sb$project)
    expect_identical(.pkg_installed_version("dcCellar", lib), "1.0.0")
    expect_identical(.recovery_run_fixture(lib, "dcCellar"), "cellar")
    expect_false(file.exists(file.path(lib, "renv")))
    expect_false(file.exists(file.path(sb$project, "renv.lock")))
  }
})

test_that("named Bioconductor mirrors and their clients stay out of pak batches", {
  sb <- .recovery_sandbox()
  repos <- list(BioCsoft = "https://mirror.invalid/packages/3.20/bioc", CRAN = .empty_repo())
  pin <- list(Package = "dcProbe", Version = "1.0.0", Source = "Repository", Repository = "BioCsoft",
              git_branch = "RELEASE_3_20", git_last_commit = "43c716a")
  plain <- list(Package = "plain", Version = "1.0", Source = "Repository", Repository = "CRAN")
  client <- plain
  client$Package <- "client"
  client$Requirements <- "dcProbe"
  lock <- list(R = list(Repositories = repos), Bioconductor = list(Version = "3.20"),
               Packages = list(dcProbe = pin, client = client, plain = plain))
  plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  expect_identical(.recovery_pak_sources(plan), "plain")
})

test_that("native deferred retries can see verified pak publications", {
  sb <- .recovery_sandbox()
  records <- lapply(c("aEarly", "zLate"), function(pkg) {
    list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  })
  lock <- list(R = list(Repositories = list(CRAN = .empty_repo())),
               Packages = stats::setNames(records, c("aEarly", "zLate")))
  testthat::local_mocked_bindings(
    .policy_pak_first = function(...) list(published = "zLate"),
    .recovery_run = function(..., plan) {
      expect_identical(plan$sources$published, "zLate")
      list(states = c(aEarly = "exact", zLate = "exact"))
    }
  )
  .policy_run(lock, sb$library, sb$project, "exact_or_newer", TRUE, NULL, backend = "pak")
})
