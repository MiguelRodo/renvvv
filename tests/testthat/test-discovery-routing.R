test_that("lockless discovery preserves the caller's native and repository policies", {
  sb <- .recovery_sandbox()
  old <- options(renvvv.provision_renv = TRUE, renv.config.pak.enabled = NULL,
                 renv.config.repos.override = NULL, repos = c(CRAN = .empty_repo()),
                 renv.download.headers = NULL, renv.download.override = NULL,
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
  options(renv.download.override = NULL, renvvv.providers = hook)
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
  Sys.setenv(RENV_PATHS_LOCKFILE = file.path(sb$root, "outside.lock"))
  check(staged = FALSE)
  expect_false(file.exists(Sys.getenv("RENV_PATHS_LOCKFILE")))
})
