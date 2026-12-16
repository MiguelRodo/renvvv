test_that("source root filters run before downloads and apply to retries", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  urls <- character()
  old <- options(renv.download.override = function(url, ...) {
    urls <<- c(urls, url)
    utils::download.file(url, ...)
  })
  on.exit(options(old), add = TRUE)
  omitted <- c("dcProbeUser", "dcProbe")
  for (filter in list(list(include = "dcZAfter"), list(exclude = "dcProbeUser"))) {
    urls <- character()
    library <- tempfile(tmpdir = sb$root)
    args <- c(list(project = sb$project, library = library, type = "source",
                   repos = c(CRAN = fx$repo)), filter)
    result <- renv3_install(c("dcProbeUser", "dcZAfter"), args_install = args, details = TRUE)
    expect_identical(result$status, "complete")
    expect_identical(result$packages[[1L]]$outcome, "skipped")
    expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
    expect_false(any(dir.exists(file.path(library, omitted))))
    expect_equal(nrow(renv3_cache_list(omitted)), 0L)
    expect_true(any(grepl("dcZAfter_", urls, fixed = TRUE)))
    expect_false(any(grepl("dcProbe", urls, fixed = TRUE)))
  }

  args$library <- tempfile(tmpdir = sb$root)
  result <- suppressMessages(renv3_install(c("dcProbeUser", "dcMissing", "dcZAfter"),
                                           args_install = args, details = TRUE))
  expect_identical(result$status, "partial")
  expect_gt(result$attempts, 1L)
  expect_false("dcProbeUser" %in% unlist(lapply(result$attempt_log, `[[`, "packages")))
  expect_false(any(grepl("dcProbe", urls, fixed = TRUE)))
  expect_false(any(dir.exists(file.path(args$library, omitted))))
  expect_equal(nrow(renv3_cache_list(omitted)), 0L)
  expect_identical(.recovery_run_fixture(args$library, "dcZAfter"), "1.0.0")
})

test_that("excluded roots remain available as pinned dependencies of selected clients", {
  skip_on_cran()
  skip_if_not("retrieve" %in% getNamespaceExports("renv"))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  args <- list(project = sb$project, library = sb$library, type = "source",
               repos = c(CRAN = fx$repo), exclude = "dcDep")
  path <- renv::paths$lockfile(project = sb$project)
  renv::lockfile_write(fx$cases$right, path)
  before <- tools::md5sum(path)
  result <- renv3_install(c("dcLeft", "dcDep@1.0.0"), args_install = args, details = TRUE)
  expect_identical(tools::md5sum(path), before)
  expect_identical(result$status, "complete")
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcLeft"), "1.0.0")
})

test_that("source filters use the declared GitHub package and isolate inaccessible pins", {
  skip_on_cran()
  skip_if_not("enrich" %in% names(formals(renv::record)))
  fx <- .recovery_fixture()
  sb <- .recovery_sandbox()
  sha <- strrep("a", 40L)
  ref <- "team/toolsRepo@v1"
  description <- file.path(fx$workspace, "dcProbe", "DESCRIPTION")
  archive <- file.path(fx$workspace, "repo", "src", "contrib", "dcProbe_1.0.0.tar.gz")
  calls <- character()
  pat <- Sys.getenv("GITHUB_PAT", unset = NA)
  Sys.setenv(GITHUB_PAT = "offline-fixture")
  on.exit(if (is.na(pat)) Sys.unsetenv("GITHUB_PAT") else Sys.setenv(GITHUB_PAT = pat), add = TRUE)
  old <- options(renv.download.override = function(url, destfile, ...) {
    calls <<- c(calls, url)
    if (startsWith(url, paste0(fx$repo, "/"))) return(utils::download.file(url, destfile, ...))
    if (!startsWith(url, "https://api.github.com/repos/team/toolsRepo/")) stop("Unavailable")
    if (endsWith(url, "/commits/v1")) {
      writeLines(sha, destfile)
    } else if (endsWith(url, paste0("/contents/DESCRIPTION?ref=", sha))) {
      file.copy(description, destfile)
    } else if (endsWith(url, paste0("/tarball/", sha))) {
      file.copy(archive, destfile)
    } else stop("Unavailable")
    0L
  })
  on.exit(options(old), add = TRUE)
  messages <- character()
  run <- function(packages, ..., library = tempfile(tmpdir = sb$root), details = TRUE) {
    calls <<- messages <<- character()
    args <- list(project = sb$project, library = library,
                 type = "source", repos = c(CRAN = fx$repo), ...)
    withCallingHandlers(renv3_install(packages, args_install = args, details = details),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  }
  direct <- run(ref)
  expect_identical(direct$status, "complete")
  expect_identical(direct$packages[[1L]]$package, "dcProbe")
  expect_identical(.recovery_run_fixture(direct$packages[[1L]]$library, "dcProbe"), "1.0.0")

  excluded <- run(c(ref, "dcZAfter"), exclude = "dcProbe")
  expect_identical(excluded$status, "complete")
  expect_identical(excluded$packages[[1L]]$package, "dcProbe")
  expect_identical(excluded$packages[[1L]]$outcome, "skipped")
  expect_false(any(grepl("/tarball/", calls, fixed = TRUE)))
  expect_false(dir.exists(file.path(excluded$packages[[1L]]$library, "dcProbe")))
  expect_identical(.recovery_run_fixture(excluded$packages[[1L]]$library, "dcZAfter"), "1.0.0")

  included <- run(c(ref, "dcMissing"), include = c("dcProbe", "dcMissing"))
  expect_identical(included$status, "partial")
  expect_identical(included$packages[[1L]]$package, "dcProbe")
  expect_identical(included$packages[[1L]]$outcome, "installed")
  expect_true("dcProbe" %in% unlist(lapply(included$attempt_log, `[[`, "packages")))
  expect_equal(sum(endsWith(calls, "/commits/v1")), 1L)
  expect_identical(.recovery_run_fixture(included$packages[[1L]]$library, "dcProbe"), "1.0.0")

  client <- run(c(ref, "dcProbeUser"), exclude = "dcProbe")
  expect_identical(client$status, "complete")
  expect_identical(.recovery_run_fixture(client$packages[[1L]]$library, "dcProbeUser"), "1.0.0")
  desc <- read.dcf(file.path(client$packages[[1L]]$library, "dcProbe", "DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteSha"]), sha)

  independent <- run(c("dcZAfter", "team/privatePkg@v1"), include = "dcZAfter")
  expect_identical(independent$status, "complete")
  expect_identical(.recovery_run_fixture(independent$packages[[1L]]$library, "dcZAfter"), "1.0.0")

  qualified <- run(c("dcZAfter", "cran::dcMissing"), include = "dcZAfter")
  expect_identical(qualified$status, "complete")
  expect_identical(qualified$attempts, 1L)
  expect_identical(qualified$packages[[2L]]$outcome, "skipped")
  expect_false(any(grepl("dcMissing", calls, fixed = TRUE)))
  expect_identical(.recovery_run_fixture(qualified$packages[[1L]]$library, "dcZAfter"), "1.0.0")

  required <- run(c("dcProbeUser", "cran::dcProbe"), include = "dcProbeUser")
  expect_identical(required$status, "complete")
  desc <- read.dcf(file.path(required$packages[[1L]]$library, "dcProbe", "DESCRIPTION"))
  expect_identical(unname(desc[1L, "RemoteRepos"]), fx$repo)

  blocked <- run(c("team/dcProbe@v1", "dcProbeUser", "dcZAfter"), exclude = "dcProbe")
  expect_identical(blocked$status, "partial")
  expect_false(any(dir.exists(file.path(blocked$packages[[1L]]$library, c("dcProbeUser", "dcProbe")))))
  expect_false(any(grepl("/dcProbe_", calls, fixed = TRUE)))
  expect_identical(.recovery_run_fixture(blocked$packages[[1L]]$library, "dcZAfter"), "1.0.0")

  target <- tempfile(tmpdir = sb$root)
  args <- list(project = sb$project, library = target, type = "source", repos = c(CRAN = fx$repo))
  for (conflict in list(c("dcDep@1.0.0", "dcDep@2.0.0"),
                        c("dcProbe=team/privateTools@v1", "dcProbe=team/toolsRepo@v1"),
                        c("dcProbe=team/toolsRepo@v1", "dcProbe@1.0.0"))) {
    expect_error(renv3_install(conflict, args_install = args, details = TRUE), "Conflicting source pins")
    expect_false(dir.exists(target))
  }

  # The declared name must remain blocked when the remote has no metadata
  # or when a different package is returned by a successful lookup.
  for (spec in c("dcProbe=team/privateTools@v1", "dcProbe = team/privateTools@v1",
                 "dcProbe=team/toolsRepo@v1")) {
    if (endsWith(spec, "toolsRepo@v1")) {
      description <- file.path(sb$root, "DESCRIPTION")
      writeLines(c("Package: otherTools", "Version: 1.0.0"), description)
    }
    blocked <- run(c(spec, "dcProbeUser", "dcZAfter"), include = c("dcProbeUser", "dcZAfter"))
    expect_identical(blocked$status, "partial")
    expect_identical(blocked$packages[[1L]]$package, "dcProbe")
    reason <- if (endsWith(spec, "toolsRepo@v1")) {
      "Git metadata does not match the declared package dcProbe."
    } else "Git metadata is unavailable for dcProbe."
    expect_identical(blocked$packages[[2L]]$reason, reason)
    expect_identical(blocked$attempt_log[[1L]]$error$message, reason)
    expect_true(any(grepl(reason, messages, fixed = TRUE)))
    expect_false(any(grepl("unresolved-remote-|team/|local source", messages)))
    library <- blocked$packages[[1L]]$library
    expect_false(any(dir.exists(file.path(library, c("dcProbe", "dcProbeUser", "otherTools")))))
    expect_false(any(grepl("/dcProbe_|/tarball/", calls)))
    expect_identical(.recovery_run_fixture(library, "dcZAfter"), "1.0.0")
  }

  # An installed public namesake cannot satisfy an unavailable Git dependency.
  warm <- tempfile(tmpdir = sb$root)
  expect_identical(run("dcProbe", library = warm)$status, "complete")
  desc <- file.path(warm, "dcProbe", "DESCRIPTION")
  before <- tools::md5sum(desc)
  blocked <- run(c("dcProbe=team/privateTools@v1", "dcProbeUser", "dcZAfter"),
                 exclude = "dcProbe", library = warm)
  expect_identical(blocked$status, "partial")
  expect_identical(blocked$packages[[1L]]$outcome, "skipped")
  expect_identical(blocked$packages[[2L]]$reason, "Git metadata is unavailable for dcProbe.")
  expect_false(any(grepl("/dcProbe_|/tarball/", calls)))
  expect_false(dir.exists(file.path(warm, "dcProbeUser")))
  expect_identical(tools::md5sum(desc), before)
  expect_identical(.recovery_run_fixture(warm, "dcProbe"), "1.0.0")
  expect_identical(.recovery_run_fixture(warm, "dcZAfter"), "1.0.0")

  # A matching installed client does not prove its Git dependency was resolved.
  expect_identical(run("dcProbeUser", library = warm)$status, "complete")
  refs <- c("dcProbe=team/privateTools@v1", "dcProbeUser@1.0.0")
  retained <- run(c(refs, "dcABefore"), exclude = "dcProbe", library = warm)
  expect_identical(retained$status, "partial")
  client <- retained$packages[[2L]]
  expect_identical(client$outcome, "failed_retained")
  expect_identical(client$reason, "Git metadata is unavailable for dcProbe.")
  expect_identical(client$before, client$after)
  expect_identical(client$attempts, 2L)
  expect_identical(.recovery_run_fixture(warm, "dcProbeUser"), "1.0.0")
  expect_identical(.recovery_run_fixture(warm, "dcABefore"), "1.0.0")
  expect_true(run(refs, exclude = "dcProbe", library = warm, details = FALSE))
  expect_true(any(grepl("1 installed with unresolved source requirements", messages, fixed = TRUE)))
  expect_false(any(grepl("reported an error, but", messages, fixed = TRUE)))

  # Git lookup succeeds, but both installs fail during lazy loading.
  sha <- strrep("b", 40L)
  utils::untar(archive, exdir = sb$root)
  description <- file.path(sb$root, "dcProbe", "DESCRIPTION")
  marker <- file.path(sb$root, "builds")
  writeLines(c(sprintf('cat("build\\n", file = "%s", append = TRUE)', marker),
               'stop("intentional Git build failure")'), file.path(sb$root, "dcProbe", "R", "fail.R"))
  archive <- file.path(sb$root, "broken.tar.gz")
  old_dir <- setwd(sb$root)
  tryCatch(utils::tar(archive, "dcProbe", compression = "gzip", tar = "internal"),
           finally = setwd(old_dir))
  retained <- run(c("dcProbe=team/toolsRepo@v1", "dcProbeUser@1.0.0", "dcPakIndependent"),
                  exclude = "dcProbe", library = warm)
  expect_identical(readLines(marker), c("build", "build"))
  expect_identical(retained$status, "partial")
  expect_identical(retained$packages[[2L]]$outcome, "failed_retained")
  expect_identical(tools::md5sum(desc), before)
  expect_identical(.recovery_run_fixture(warm, "dcProbeUser"), "1.0.0")
  expect_identical(.recovery_run_fixture(warm, "dcPakIndependent"), "1.0.0")

  # With "most", renv retrieves the suggested pin but can install both roots without it.
  suggested <- run(c("dcProbe=team/toolsRepo@v1", "dcSuggests", "dcZAfter"),
                   exclude = "dcProbe", dependencies = "most", transactional = FALSE)
  expect_identical(suggested$status, "partial")
  expect_identical(suggested$packages[[2L]]$outcome, "failed")
  expect_match(suggested$packages[[2L]]$reason, "dcProbe")
  expect_identical(.recovery_run_fixture(suggested$packages[[3L]]$library, "dcZAfter"), "1.0.0")

  # renv can reuse dcLeft and install its client despite the failed Git pin.
  warm <- tempfile(tmpdir = sb$root)
  expect_identical(run(c("dcDep@1.0.0", "dcLeft"), library = warm)$status, "complete")
  desc <- file.path(warm, "dcDep", "DESCRIPTION")
  before <- tools::md5sum(desc)
  sha <- strrep("c", 40L)
  utils::untar(file.path(fx$workspace, "repo", "src", "contrib", "Archive", "dcDep",
                         "dcDep_1.0.0.tar.gz"), exdir = sb$root)
  description <- file.path(sb$root, "dcDep", "DESCRIPTION")
  writeLines('#error "intentional Git build failure"', file.path(sb$root, "dcDep", "src", "fixture.c"))
  old_dir <- setwd(sb$root)
  tryCatch(utils::tar(archive, "dcDep", compression = "gzip", tar = "internal"),
           finally = setwd(old_dir))

  # The client installs into the first library using dcLeft from the second.
  refs <- c("dcDep=team/toolsRepo@v1", "dcLeftUser", "dcZAfter")
  args <- list(type = "source", repos = c(CRAN = fx$repo), exclude = "dcDep", transactional = FALSE)
  paths <- .libPaths()
  wd <- setwd(sb$project)
  tryCatch({
    .libPaths(c(sb$library, warm, paths))
    active <- .libPaths()
    split <- suppressMessages(renv3_install(refs, args_install = args, details = TRUE))
    expect_identical(.libPaths(), active)
  }, finally = {
    setwd(wd)
    .libPaths(paths)
  })
  expect_identical(split$status, "partial")
  expect_identical(split$packages[[2L]]$after$version, "1.0.0")
  expect_identical(split$packages[[2L]]$outcome, "failed")
  expect_match(split$packages[[2L]]$reason, "dcDep")
  expect_identical(split$packages[[3L]]$outcome, "installed")
  expect_identical(.recovery_run_fixture(sb$library, "dcZAfter"), "1.0.0")

  batch <- run(refs, exclude = "dcDep", transactional = FALSE, library = warm)
  expect_identical(batch$status, "partial")
  expect_identical(batch$packages[[1L]]$outcome, "skipped")
  # Depending on build order the client itself may fail while dcDep is unavailable.
  expect_true(batch$packages[[2L]]$outcome %in% c("failed", "dependency_blocked", "missing"))
  expect_match(batch$packages[[2L]]$reason, "dcDep")
  expect_identical(batch$packages[[3L]]$outcome, "installed")
  expect_identical(tools::md5sum(desc), before)
  expect_identical(.recovery_run_fixture(warm, "dcDep"), "1.0.0")
  expect_identical(.recovery_run_fixture(warm, "dcZAfter"), "1.0.0")

  unrelated <- run(c("dcProbe=team/privateTools@v1", "dcMissing"), include = "dcMissing")
  expect_match(unrelated$attempt_log[[1L]]$error$message, "dcMissing")
  expect_false(any(grepl("Git metadata", messages, fixed = TRUE)))
})
