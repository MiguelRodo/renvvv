test_that("source retrieval sees dependencies in the active target library only", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  wd <- setwd(sb$project)
  paths <- .libPaths()
  on.exit({
    setwd(wd)
    .libPaths(paths)
  }, add = TRUE, after = FALSE)

  repo <- file.path(sb$root, "repo")
  contrib <- file.path(repo, "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  archive <- file.path(fx$workspace, "repo", "src", "contrib", "dcProbeUser_1.0.0.tar.gz")
  stopifnot(file.copy(archive, contrib))
  tools::write_PACKAGES(contrib, type = "source")
  args <- list(type = "source", repos = c(CRAN = .recovery_file_url(repo)))
  urls <- character()
  old <- options(renv.download.override = function(url, ...) {
    urls <<- c(urls, url)
    utils::download.file(url, ...)
  })
  on.exit(options(old), add = TRUE)
  for (explicit in c(FALSE, TRUE)) {
    target <- tempfile(tmpdir = sb$root)
    dir.create(target)
    utils::install.packages("dcProbe", lib = target, repos = c(CRAN = fx$repo),
                            type = "source", quiet = TRUE)
    .libPaths(c(target, paths))
    active <- .libPaths()
    if (explicit) args$library <- target
    result <- renv3_install("dcProbeUser", args_install = args, details = TRUE)
    expect_identical(.libPaths(), active)
    expect_identical(result$status, "complete")
    expect_identical(.recovery_run_fixture(target, "dcProbeUser"), "1.0.0")
  }

  expect_false(any(grepl("dcProbe_", urls, fixed = TRUE)))
  args$library <- sb$library
  result <- suppressMessages(renv3_install("dcProbeUser", args_install = args, details = TRUE))
  expect_identical(.libPaths(), active)
  expect_identical(result$status, "failed")
  expect_false(any(dir.exists(file.path(sb$library, c("dcProbe", "dcProbeUser")))))
})

test_that("source installs create the first selected library even without details", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  wd <- setwd(sb$project)
  paths <- .libPaths()
  on.exit({
    setwd(wd)
    .libPaths(paths)
  }, add = TRUE, after = FALSE)
  .libPaths(c(sb$library, paths))
  active <- .libPaths()
  target <- file.path(sb$root, "new", "target")
  args <- list(type = "source", repos = c(CRAN = fx$repo),
               library = c(target, sb$library))

  renv3_install("dcProbe", args_install = c(args, list(exclude = "dcProbe")))
  expect_false(dir.exists(target))
  renv3_install("dcProbe", args_install = args)
  expect_identical(.libPaths(), active)
  expect_false(dir.exists(file.path(sb$library, "dcProbe")))
  expect_identical(.recovery_run_fixture(target, "dcProbe"), "1.0.0")
})

test_that("source installs reject libraries that .libPaths would redirect", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  sb <- .recovery_sandbox()
  target <- file.path(sb$root, "lib[1]")
  dir.create(target)
  skip_if(identical(Sys.glob(target), target))
  paths <- .libPaths()
  args <- list(type = "source", repos = c(CRAN = .recovery_fixture()$repo),
               library = c(target, sb$library))
  sibling <- file.path(sb$root, "lib1")
  for (details in c(FALSE, TRUE)) {
    if (details) dir.create(sibling)
    expect_error(renv3_install("dcProbe", args_install = args, details = details),
                 "library.*glob")
    expect_identical(.libPaths(), paths)
    expect_false(any(dir.exists(file.path(c(target, sibling, sb$library), "dcProbe"))))
  }

  expect_error(.provision_ensure_library(c(sb$library, target)), "library.*glob")
  expect_error(.renv_install_cached("dcProbe", target), "library.*glob")

  project <- list(type = "source", project = target, exclude = "dcProbe")
  library <- renv::paths$library(project = target)
  renv3_install("dcProbe", args_install = project)
  expect_false(dir.exists(library))
  expect_error(.provision_ensure_library(library), "library.*glob")
  expect_false(dir.exists(library))
})

test_that("source installs preserve an excluded site library on success and failure", {
  skip_on_cran()
  skip_if_not("include.site" %in% names(formals(.libPaths)))
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  site <- file.path(sb$root, "site")
  dir.create(site)
  root <- getNamespaceInfo(asNamespace("renvvv"), "path")
  result <- callr::r(function(root, site, paths, args) {
    .libPaths(paths)
    if (length(list.files(file.path(root, "R"), pattern = "[.]R$"))) {
      pkgload::load_all(root, quiet = TRUE, helpers = FALSE)
    } else {
      loadNamespace("renvvv", lib.loc = dirname(root))
      # Unlike load_all(), loading the installed namespace leaves these imports lazy.
      loadNamespace("cli")
      loadNamespace("renv")
    }
    stopifnot(site %in% normalizePath(.Library.site, winslash = "/"))
    run <- function(pkg) {
      .libPaths(c(args$library, .Library), include.site = FALSE)
      before <- .libPaths()
      stopifnot(!site %in% before)
      result <- renvvv::renv3_install(pkg, args_install = args, details = TRUE)
      list(status = result$status, restored = identical(.libPaths(), before))
    }
    list(run("dcProbe"), run("dcBroken"))
  }, list(root, site, .libPaths(),
          list(project = sb$project, library = sb$library, type = "source", repos = c(CRAN = fx$repo))),
  env = c(callr::rcmd_safe_env(), R_LIBS_SITE = site), user_profile = FALSE, cmdargs = "--vanilla")
  expect_identical(result, list(list(status = "complete", restored = TRUE),
                                list(status = "failed", restored = TRUE)))
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "1.0.0")
})
