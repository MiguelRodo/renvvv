test_that("site reuse and hydration produce distinct, project-scoped runtimes", {
  skip_if_not(all(c("library", "sources") %in% names(formals(renv::hydrate))))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  project <- sb$project
  other <- file.path(sb$root, "other")
  site <- file.path(sb$root, "site")
  runtime <- file.path(sb$root, "runtime")
  dir.create(other)
  dir.create(site)
  old <- options(renv.config.pak.enabled = FALSE, renv.config.auto.snapshot = FALSE,
                 repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo,
                 renv.config.cache.enabled = TRUE, renv.config.cache.symlinks = FALSE)
  on.exit(options(old), add = TRUE)
  for (dir in c(project, other)) {
    minimum <- if (dir == project) "2.0.0" else "3.0.0"
    writeLines(c("Package: siteAnalysis", "Version: 1.0.0",
                 paste0("Imports: dcDep (>= ", minimum, ")")), file.path(dir, "DESCRIPTION"))
    renv::lockfile_write(fx$cases$right, file.path(dir, "renv.lock"))
  }
  files <- c(file.path(project, "renv.lock"), list.files(other, full.names = TRUE))
  before <- tools::md5sum(files)
  renv::restore(project = project, library = site, packages = "dcDep", strict = TRUE, prompt = FALSE)
  desc <- file.path(site, "dcDep", "DESCRIPTION")
  origin <- read.dcf(desc, fields = c("RemoteRepos", "Repository"))
  expect_true(fx$repo %in% origin)
  installed <- utils::packageVersion("dcDep", lib.loc = site)
  eligible <- function(dir) {
    req <- .policy_deps(as.list(read.dcf(file.path(dir, "DESCRIPTION"))[1L, ]))
    .recovery_version_ok(as.character(installed), req$operator, req$version)
  }
  expect_true(eligible(project))
  expect_false(eligible(other))

  renv::settings$external.libraries(site, project = project)
  external <- renv::settings$external.libraries(project = project)
  expect_identical(unname(external), site)
  renv::restore(project = project, library = c(sb$library, external), packages = "dcRight",
                exclude = "dcDep", strict = TRUE, prompt = FALSE)
  expect_false(dir.exists(file.path(sb$library, "dcDep")))
  expect_true(dir.exists(file.path(sb$library, "dcRight")))
  script <- file.path(sb$root, "probe.R")
  writeLines(c(
    "args <- commandArgs(TRUE)",
    ".libPaths(args)",
    "stopifnot(identical(find.package('dcDep'), file.path(tail(args, 1), 'dcDep')),",
    "          identical(find.package('dcRight'), file.path(args[1], 'dcRight')),",
    "          identical(dcRight::fixture(), '1.0.0'), identical(dcDep::fixture(), '2.0.0'),",
    "          !'renv' %in% loadedNamespaces())"
  ), script)
  probe <- function(paths) {
    # Exclude site packages at process startup, including on R 4.0.
    site <- Sys.getenv("R_LIBS_SITE", unset = NA)
    on.exit(if (is.na(site)) Sys.unsetenv("R_LIBS_SITE") else Sys.setenv(R_LIBS_SITE = site))
    Sys.setenv(R_LIBS_SITE = file.path(sb$root, "absent-site"))
    result <- system2(file.path(R.home("bin"), "Rscript"),
                      c("--vanilla", shQuote(script), shQuote(paths)), stdout = TRUE, stderr = TRUE)
    expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  }
  probe(c(sb$library, external))

  options(renv.config.cache.enabled = FALSE)
  hydrated <- renv::hydrate(project = project, packages = "dcRight",
                            sources = c(sb$library, site), library = runtime,
                            repos = .empty_repo(), prompt = FALSE)
  expect_setequal(names(hydrated$packages), c("dcRight", "dcDep"))
  expect_identical(unname(tools::md5sum(file.path(runtime, "dcDep", "DESCRIPTION"))),
                   unname(tools::md5sum(desc)))
  expect_identical(read.dcf(desc, fields = c("RemoteRepos", "Repository")), origin)
  expect_false(any(vapply(file.path(runtime, c("dcRight", "dcDep")), .recovery_is_link, FALSE)))
  expect_identical(tools::md5sum(files), before)
  expect_setequal(list.files(other, all.files = TRUE, no.. = TRUE), c("DESCRIPTION", "renv.lock"))
  expect_false(file.exists(file.path(project, ".Rprofile")))

  expect_true(any(basename(list.dirs(sb$cache)) == "dcDep"))
  unlink(c(site, sb$library, sb$cache), recursive = TRUE)
  expect_false(any(dir.exists(c(site, sb$library, sb$cache))))
  entries <- c(runtime, list.files(runtime, all.files = TRUE, recursive = TRUE,
                                   full.names = TRUE, include.dirs = TRUE, no.. = TRUE))
  modes <- file.mode(entries)
  on.exit(Sys.chmod(entries, modes), add = TRUE, after = FALSE)
  Sys.chmod(entries, ifelse(dir.exists(entries), "0555", "0444"))
  if (.Platform$OS.type == "unix" && Sys.info()[["user"]] != "root") {
    expect_true(all(file.access(entries, 2L) != 0L))
  }
  probe(runtime)
})
