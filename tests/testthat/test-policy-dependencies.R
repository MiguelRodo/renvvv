test_that("fallback resolves vctrs/rlang and processx/ps upgrades together", {
  skip_if_not(identical(Sys.info()[["sysname"]], "Linux"))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  contrib <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(contrib, recursive = TRUE)
  dir.create("builder")
  # Prefix names to avoid the real packages already loaded by testthat.
  build <- function(pkg, version, imports = NULL) {
    dir.create(file.path(pkg, "R"), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(paste("Package:", pkg), paste("Version:", version),
                 "Title: Fallback Fixture", "Description: Test dependency upgrades.",
                 "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT",
                 if (length(imports)) paste("Imports:", imports)), file.path(pkg, "DESCRIPTION"))
    writeLines(c("export(fixture)", if (length(imports))
      paste0("import(", sub(" .*", "", imports), ")")), file.path(pkg, "NAMESPACE"))
    writeLines(c(paste("fixture <- function()", shQuote(version)),
                 if (pkg %in% c("dcVctrs", "dcBad")) paste0(".onLoad <- function(...) if (file.exists(",
                   shQuote(file.path(sb$root, "fail-load")), ")) stop('broken client')")),
               file.path(pkg, "R", "f.R"))
    stopifnot(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "-l", "builder", pkg),
                      stdout = FALSE, stderr = FALSE) == 0L)
    wd <- setwd("builder")
    on.exit(setwd(wd))
    utils::tar(file.path(contrib, paste0(pkg, "_", version, ".tar.gz")), pkg,
               compression = "gzip", tar = "internal")
  }
  build("dcRlang", "1.1.4")
  build("dcPs", "1.8.1")
  build("dcProcessx", "3.8.4", "dcPs")
  build("dcGuard", "1.0.0", "dcRlang (== 1.1.4)")
  dir.create("exact")
  for (pkg in c("dcRlang", "dcPs", "dcProcessx")) {
    expect_true(file.copy(file.path("builder", pkg), "exact", recursive = TRUE))
    cat("RemoteRepos:", .recovery_file_url("repo"), "\n",
        file = file.path("exact", pkg, "DESCRIPTION"), append = TRUE)
    if (pkg != "dcPs") file.remove(list.files(contrib, full.names = TRUE, pattern = paste0("^", pkg, "_")))
  }
  build("dcRlang", "1.3.0")
  build("dcVctrs", "0.7.3", "dcRlang (>= 1.1.7)")
  build("dcPs", "1.9.3")
  build("dcProcessx", "3.9.0", "dcPs (>= 1.9.3)")
  tools::write_PACKAGES(contrib, type = "source", fields = "Built", latestOnly = FALSE)
  record <- function(pkg, version, requires = "R") {
    list(Package = pkg, Version = version, Requirements = requires,
         Source = "Repository", Repository = "CRAN")
  }
  repo <- .recovery_file_url("repo")
  opts <- options(renvvv.providers = function() {
    renv3_providers(c(CRAN = repo), bioc = NA_character_, profile = "none")
  })
  on.exit(options(opts), add = TRUE)
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = list(CRAN = repo)),
    Packages = list(dcVctrs = record("dcVctrs", "0.6.5", "dcRlang"),
                    dcProcessx = record("dcProcessx", "3.8.4", "dcPs"),
                    dcRlang = record("dcRlang", "1.1.4"), dcPs = record("dcPs", "1.8.1")))
  # A missing prerequisite outside the retry scope and a Git pin cannot move.
  pinned <- lock
  pinned$Packages$dcPs <- list(Package = "dcPs", Version = "1.8.1", Source = "git",
                               RemoteType = "git", RemoteUrl = "file:///fixture.git",
                               RemoteSha = strrep("a", 40))
  plan <- .policy_plan(pinned, sb$library, "exact_or_newer", TRUE, character(), sb$root,
                       followup = c("dcVctrs", "dcProcessx", "dcPs"))
  expect_identical(vapply(plan$records, `[[`, "", "Version"),
                   vapply(lock$Packages, `[[`, "", "Version"))
  expect_identical(plan$records$dcPs$RemoteSha, pinned$Packages$dcPs$RemoteSha)

  # A profile minimum cannot override an incompatible project upper bound.
  limited <- lock
  attr(limited, "renvvv.upgrades") <- list(dcRlang = list(
    package = "dcRlang", client = "DESCRIPTION", operator = ">=", version = "1.1.7"))
  attr(limited, "renvvv.discovery") <- list(
    constraints = data.frame(package = "dcRlang", operator = "<", version = "1.2.0"))
  plan <- .policy_plan(limited, "exact", "exact_or_newer", TRUE,
                       c("dcProcessx", "dcPs", "dcVctrs"), sb$root)
  expect_identical(plan$records$dcRlang$Version, "1.1.4")
  expect_length(plan$upgrades, 0L)

  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  expected <- c(dcVctrs = "0.7.3", dcRlang = "1.3.0", dcProcessx = "3.9.0", dcPs = "1.9.3")
  # Force a revisit when the newer processx introduces an unrecorded ps edge.
  warm_lock <- lock
  warm_lock$Packages$dcProcessx$Requirements <- NULL
  # Both ps binaries are available. A client seen first must be revisited
  # when the exact binary is verified, even if the lock omitted its edge.
  cold_restore <- function(records) {
    target <- .recovery_sandbox()
    pair <- lock
    pair$Packages <- records
    result <- renv3_restore(
      args_restore = list(lockfile = pair, library = target$library, project = target$project),
      binary_policy = "exact_or_newer", backend = "native", details = TRUE)
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    for (pkg in names(records)) {
      expect_identical(rows[[pkg]]$acquisition, "binary")
      expect_identical(.recovery_run_fixture(target$library, pkg), expected[[pkg]])
    }
    expect_match(rows$dcPs$reason, "dcProcessx requires dcPs >= 1.9.3", fixed = TRUE)
  }
  cold_restore(lock$Packages[c("dcPs", "dcProcessx")])
  cold_restore(warm_lock$Packages[c("dcProcessx", "dcPs")])

  for (policy in c("exact_then_newer", "exact_or_newer")) {
    target <- .recovery_sandbox()$library
    expect_true(all(file.copy(file.path("exact", c("dcRlang", "dcPs")), target, recursive = TRUE)))
    result <- suppressWarnings(renv3_restore(
      args_restore = list(lockfile = path, library = target, project = sb$project),
      binary_policy = policy, backend = "native", details = TRUE))
    rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
    for (pkg in names(expected)) {
      expect_identical(rows[[pkg]]$outcome, "substituted", info = paste(policy, pkg))
      expect_identical(.recovery_run_fixture(target, pkg), expected[[pkg]], info = paste(policy, pkg))
    }
    expect_match(rows$dcRlang$reason, "dcVctrs requires dcRlang >= 1.1.7", fixed = TRUE)
    expect_match(rows$dcPs$reason, "dcProcessx requires dcPs >= 1.9.3", fixed = TRUE)
    warm <- .policy_plan(warm_lock, target, "exact_or_newer", FALSE, character(), sb$root)
    expect_identical(unname(warm$acquisition), rep("installed", length(expected)))
    expect_identical(tools::md5sum(path), before)
  }

  # Only the alternative client is cached. Its prerequisite is available
  # only as a source package, and exceeds the implicit minor limit.
  cache_build <- function(pkg, version, origin) {
    entry <- file.path(renv::paths$cache(), pkg, version, strrep("a", 32))
    dir.create(entry, recursive = TRUE)
    expect_true(file.copy(file.path("builder", pkg), entry, recursive = TRUE))
    cat("RemoteRepos:", origin, "\n", file = file.path(entry, pkg, "DESCRIPTION"), append = TRUE)
  }
  source_dir <- file.path("source", "src", "contrib")
  dir.create(source_dir, recursive = TRUE)
  utils::tar(file.path(source_dir, "dcRlang_1.3.0.tar.gz"), "dcRlang", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(source_dir, type = "source")
  source_lock <- lock
  source_lock$R$Repositories$CRAN <- .recovery_file_url("source")
  source_lock$Packages <- lock$Packages[c("dcVctrs", "dcRlang")]
  source_lock$Packages$dcRlang$Version <- "0.1.4"
  restore_source <- function(policy, capped = FALSE) {
    target <- .recovery_sandbox()
    cache_build("dcVctrs", "0.7.3", source_lock$R$Repositories$CRAN)
    args <- list(project = target$project, library = target$library, lockfile = source_lock)
    call <- list(args_restore = args, binary_policy = policy, backend = "native",
                 prefer_binaries = FALSE, details = TRUE)
    if (capped) call$limit <- "minor"
    run <- suppressWarnings(do.call(renv3_restore, call))
    if (capped) {
      expect_false(dir.exists(file.path(target$library, "dcRlang")))
      expect_false(dir.exists(file.path(target$library, "dcVctrs")))
    } else {
      rows <- stats::setNames(run$packages, vapply(run$packages, `[[`, "", "package"))
      expect_identical(rows$dcRlang$acquisition, "source")
      expect_identical(rows$dcVctrs$acquisition, "cache")
      expect_identical(.recovery_run_fixture(target$library, "dcRlang"), "1.3.0")
      expect_identical(.recovery_run_fixture(target$library, "dcVctrs"), "0.7.3")
    }
  }
  for (policy in c("exact_then_newer", "exact_or_newer")) {
    restore_source(policy)
    if ("limit" %in% names(formals(renv3_restore))) restore_source(policy, TRUE)
  }

  build("dcBad", "1.0.0", "dcPs (>= 1.9.3)")
  cache_build("dcBad", "1.0.0", repo)
  # Build a client whose only usable prerequisite will be unavailable offline.
  build("dcPs", "2.0.0")
  build("dcHigher", "1.0.0", "dcPs (> 1.9.3)")
  cache_build("dcHigher", "1.0.0", repo)
  # The last run warmed this private cache. No network or index can help.
  expect_true(file.rename(contrib, paste0(contrib, "-offline")))
  testthat::local_mocked_bindings(available.packages = function(...) stop("offline"),
                                   .package = "utils")
  reduced <- lock
  reduced$Packages <- reduced$Packages[c("dcRlang", "dcPs")]
  renv::lockfile_write(reduced, path)
  before <- tools::md5sum(path)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRlang (>= 1.1.7)"),
             file.path(sb$project, "DESCRIPTION"))
  prepare <- function() {
    lib <- tempfile(tmpdir = sb$root)
    dir.create(lib)
    expect_true(all(file.copy(file.path("exact", c("dcRlang", "dcPs")), lib, recursive = TRUE)))
    lib
  }
  stale <- reduced
  stale$Packages$dcRlang <- NULL
  renv::lockfile_write(stale, path)
  stale_before <- tools::md5sum(path)
  lib <- prepare()
  repaired <- renv3_populate(sb$project, lib, prefer_binaries = FALSE)
  row <- Filter(function(row) row$package == "dcRlang", repaired$packages)[[1L]]
  expect_identical(row$recovery$publication, "replaced")
  expect_false(row$outcome == "substituted")
  expect_null(row$lockfile)
  expect_match(row$reason, "DESCRIPTION requires dcRlang >= 1.1.7 (1.1.4 -> 1.3.0)", fixed = TRUE)
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.3.0")
  expect_identical(tools::md5sum(path), stale_before)
  writeLines(c("Package: demo", "Version: 1.0"), file.path(sb$project, "DESCRIPTION"))
  lib <- prepare()
  renv3_populate(sb$project, lib, extra = "dcVctrs", prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.3.0")
  expect_identical(.recovery_run_fixture(lib, "dcVctrs"), "0.7.3")
  expect_identical(tools::md5sum(path), stale_before)
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRlang (>= 1.1.7)"),
             file.path(sb$project, "DESCRIPTION"))
  renv::lockfile_write(reduced, path)
  lib <- prepare()
  strict <- renv3_restore_exact(sb$project, lib, prefer_binaries = FALSE)
  expect_identical(strict$status, "complete")
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.1.4")
  args <- list(project = sb$project, library = lib, prefer_binaries = FALSE)
  if ("snapshot" %in% names(formals(renv3_setup))) args$snapshot <- FALSE
  setup <- do.call(renv3_setup, args)
  expect_identical(setup$phases$verify$status, "complete")
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.3.0")
  expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.8.1")
  expect_identical(tools::md5sum(path), before)

  guarded <- prepare()
  expect_true(file.copy("builder/dcGuard", guarded, recursive = TRUE))
  failed <- suppressWarnings(renv3_populate(sb$project, guarded, prefer_binaries = FALSE))
  expect_match(failed$scan$unresolved[["dcRlang"]], "1.1.7")
  expect_identical(.recovery_run_fixture(guarded, "dcGuard"), "1.0.0")
  expect_identical(.recovery_run_fixture(guarded, "dcRlang"), "1.1.4")

  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcVctrs"),
             file.path(sb$project, "DESCRIPTION"))
  lib <- prepare()
  extra <- renv3_restore_relaxed(sb$project, lib, prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.3.0")
  expect_identical(.recovery_run_fixture(lib, "dcVctrs"), "0.7.3")
  expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.8.1")
  expect_length(extra$effective_backends, 0L)
  expect_identical(tools::md5sum(path), before)

  blocked <- suppressWarnings(renv3_populate(sb$project, guarded, prefer_binaries = FALSE))
  row <- Filter(function(row) row$package == "dcVctrs", blocked$packages)[[1L]]
  expect_identical(row$recovery$blocked_by, "dcRlang")
  expect_match(row$reason, "dcGuard")
  expect_identical(.recovery_run_fixture(guarded, "dcGuard"), "1.0.0")
  expect_false(dir.exists(file.path(guarded, "dcVctrs")))

  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcVctrs, dcProcessx"),
             file.path(sb$project, "DESCRIPTION"))
  mixed <- suppressWarnings(renv3_populate(sb$project, guarded, prefer_binaries = FALSE))
  rows <- stats::setNames(mixed$packages, vapply(mixed$packages, `[[`, "", "package"))
  expect_match(rows$dcVctrs$reason, "dcGuard")
  expect_identical(.recovery_run_fixture(guarded, "dcRlang"), "1.1.4")
  expect_identical(.recovery_run_fixture(guarded, "dcGuard"), "1.0.0")
  for (pkg in c("dcPs", "dcProcessx")) {
    expect_identical(.recovery_run_fixture(guarded, pkg), expected[[pkg]])
    expect_false("dcRlang" %in% rows[[pkg]]$recovery$blocked_by)
  }
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcVctrs"),
             file.path(sb$project, "DESCRIPTION"))
  file.create("fail-load")
  lib <- prepare()
  failed <- suppressWarnings(renv3_populate(sb$project, lib, prefer_binaries = FALSE))
  expect_false(failed$status == "complete")
  expect_false(dir.exists(file.path(lib, "dcVctrs")))
  expect_identical(.recovery_run_fixture(lib, "dcRlang"), "1.1.4")
  expect_identical(tools::md5sum(path), before)
  file.remove("fail-load")

  for (imports in c("dcProcessx, dcHigher", "dcHigher, dcProcessx")) {
    writeLines(c("Package: demo", "Version: 1.0", paste("Imports:", imports)),
               file.path(sb$project, "DESCRIPTION"))
    lib <- prepare()
    shared <- suppressWarnings(renv3_populate(sb$project, lib, prefer_binaries = FALSE))
    rows <- stats::setNames(shared$packages, vapply(shared$packages, `[[`, "", "package"))
    expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.9.3")
    expect_identical(.recovery_run_fixture(lib, "dcProcessx"), "3.9.0")
    expect_false(dir.exists(file.path(lib, "dcHigher")))
    expect_identical(rows$dcHigher$outcome, "dependency_blocked")
    expect_identical(rows$dcHigher$recovery$blocked_by, "dcPs")
    expect_match(rows$dcPs$reason, "dcProcessx requires dcPs >= 1.9.3", fixed = TRUE)
    expect_identical(tools::md5sum(path), before)

    # The working dcPs must remain available to dcProcessx when dcHigher
    # needs a version that a hard skip forbids us to install.
    protected <- tempfile(tmpdir = sb$root)
    dir.create(protected)
    expect_true(file.copy(file.path(lib, "dcPs"), protected, recursive = TRUE))
    desc <- file.path(protected, "dcPs", "DESCRIPTION")
    original <- tools::md5sum(desc)
    skipped <- suppressWarnings(renv3_populate(sb$project, protected, prefer_binaries = FALSE,
                                              skip = "dcPs"))
    rows <- stats::setNames(skipped$packages, vapply(skipped$packages, `[[`, "", "package"))
    expect_identical(.recovery_run_fixture(protected, "dcProcessx"), "3.9.0")
    expect_identical(rows$dcHigher$outcome, "dependency_blocked")
    expect_identical(rows$dcHigher$recovery$blocked_by, "dcPs")
    expect_false(dir.exists(file.path(protected, "dcHigher")))
    expect_identical(tools::md5sum(desc), original)
    expect_identical(tools::md5sum(path), before)
  }

  pair <- lock
  pair$Packages <- pair$Packages[c("dcProcessx", "dcPs")]
  original <- pair$Packages
  pair$Packages$dcProcessx$Requirements <- NULL
  for (records in list(pair$Packages, rev(pair$Packages), original)) {
    pair$Packages <- records
    renv::lockfile_write(pair, path)
    before <- tools::md5sum(path)
    writeLines(c("Package: demo", "Version: 1.0", "Imports: dcProcessx (>= 3.9.0)"),
               file.path(sb$project, "DESCRIPTION"))
    lib <- prepare()
    expect_true(file.copy("exact/dcProcessx", lib, recursive = TRUE))
    nested <- renv3_populate(sb$project, lib, prefer_binaries = FALSE)
    rows <- stats::setNames(nested$packages, vapply(nested$packages, `[[`, "", "package"))
    for (pkg in names(pair$Packages)) {
      expect_identical(.recovery_run_fixture(lib, pkg), expected[[pkg]])
      expect_identical(rows[[pkg]]$actual_version, expected[[pkg]])
      expect_identical(rows[[pkg]]$outcome, "substituted")
    }
    expect_match(rows$dcProcessx$reason, "DESCRIPTION requires dcProcessx >= 3.9.0", fixed = TRUE)
    expect_match(rows$dcPs$reason, "dcProcessx requires dcPs >= 1.9.3", fixed = TRUE)
    expect_identical(tools::md5sum(path), before)
  }

  writeLines(c("Package: demo", "Version: 1.0",
               "Imports: dcProcessx (>= 3.9.0), dcPs (< 1.9.3)"),
             file.path(sb$project, "DESCRIPTION"))
  for (existing in c(FALSE, TRUE)) {
    lib <- prepare()
    if (existing) expect_true(file.copy("exact/dcProcessx", lib, recursive = TRUE))
    limited <- suppressWarnings(renv3_populate(sb$project, lib, prefer_binaries = FALSE))
    expect_false(limited$status == "complete")
    if (existing) expect_identical(.recovery_run_fixture(lib, "dcProcessx"), "3.8.4")
    expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.8.1")
    expect_identical(tools::md5sum(path), before)
  }

  lib <- prepare()
  expect_true(file.copy("builder/dcProcessx", lib, recursive = TRUE))
  cat("RemoteRepos:", repo, "\n", file = file.path(lib, "dcProcessx", "DESCRIPTION"), append = TRUE)
  marker <- file.path(lib, "dcProcessx", "retained")
  expect_true(file.create(marker))
  renv3_restore(args_restore = list(project = sb$project, library = lib),
                binary_policy = "exact_or_newer", backend = "native", prefer_binaries = FALSE)
  expect_true(file.exists(marker))
  expect_identical(.recovery_run_fixture(lib, "dcProcessx"), "3.9.0")
  expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.9.3")
  expect_identical(tools::md5sum(path), before)

  # With package controls the first pass cannot cross a major by default.
  # Only development discovery may use the project minimum to do so.
  if ("limit" %in% names(formals(renv3_populate))) {
    missing <- lock
    missing$Packages <- list(dcPs = record("dcPs", "0.8.1"))
    renv::lockfile_write(missing, path)
    before <- tools::md5sum(path)
    writeLines(c("Package: demo", "Version: 1.0", "Imports: dcPs (>= 1.9.3)"),
               file.path(sb$project, "DESCRIPTION"))
    lib <- tempfile(tmpdir = sb$root)
    dir.create(lib)
    suppressWarnings(renv3_restore(args_restore = list(project = sb$project, library = lib),
                                  backend = "native", prefer_binaries = FALSE))
    expect_false(dir.exists(file.path(lib, "dcPs")))
    for (operation in list(renv3_populate, renv3_setup)) {
      for (limit in list(NULL, "minor")) {
        lib <- tempfile(tmpdir = sb$root)
        dir.create(lib)
        args <- list(project = sb$project, library = lib, prefer_binaries = FALSE, limit = limit)
        if (identical(operation, renv3_setup)) args$snapshot <- FALSE
        actual <- suppressWarnings(do.call(operation, args))
        if (is.null(limit)) {
          expect_identical(actual$status, "complete")
          expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.9.3")
        } else {
          expect_false(dir.exists(file.path(lib, "dcPs")))
        }
        expect_identical(tools::md5sum(path), before)
      }
    }
  }

  # The exact prerequisite is cached too, but cannot satisfy the only client.
  cache <- file.path(renv::paths$cache(), "dcPs", "1.8.1", strrep("a", 32))
  dir.create(cache, recursive = TRUE)
  expect_true(file.copy("exact/dcPs", cache, recursive = TRUE))
  pair$Packages$dcProcessx$Requirements <- NULL
  for (records in list(pair$Packages, rev(pair$Packages))) {
    pair$Packages <- records
    renv::lockfile_write(pair, path)
    lib <- tempfile(tmpdir = sb$root)
    dir.create(lib)
    result <- renv3_restore(args_restore = list(lockfile = path, library = lib, project = sb$project),
                            binary_policy = "exact_or_newer", backend = "native", details = TRUE)
    expect_identical(unname(vapply(result$packages, `[[`, "", "outcome")), rep("substituted", 2L))
    expect_true(all(vapply(result$packages, function(row) row$acquisition == "cache", FALSE)))
    for (pkg in names(records)) expect_identical(.recovery_run_fixture(lib, pkg), expected[[pkg]])
  }

  # The first client to raise a shared minimum may fail its load probe.
  file.create("fail-load")
  pair$Packages$dcProcessx$Requirements <- "dcPs"
  pair$Packages$dcBad <- record("dcBad", "1.0.0", "dcPs")
  for (pkgs in list(c("dcBad", "dcProcessx"), c("dcProcessx", "dcBad"))) {
    pair$Packages <- pair$Packages[c("dcPs", pkgs)]
    lib <- tempfile(tmpdir = sb$root)
    dir.create(lib)
    shared <- suppressWarnings(renv3_restore(
      args_restore = list(lockfile = pair, library = lib, project = sb$project),
      binary_policy = "exact_or_newer", backend = "native", prefer_binaries = FALSE,
      details = TRUE))
    row <- Filter(function(row) row$package == "dcPs", shared$packages)[[1L]]
    expect_match(row$reason, "dcProcessx requires dcPs >= 1.9.3", fixed = TRUE)
    expect_false(dir.exists(file.path(lib, "dcBad")))
    expect_identical(.recovery_run_fixture(lib, "dcProcessx"), "3.9.0")
    expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.9.3")
  }

  if (nzchar(Sys.which("git")) && "enrich" %in% names(formals(renv::record))) {
    remote <- .recovery_git_fixture(imports = "dcPs (>= 3.0.0)", namespace = "import(dcPs)")
    remote$advance()
    renv::lockfile_write(reduced, path)
    before <- tools::md5sum(path)
    for (imports in c("dcProcessx, dcRemote", "dcRemote, dcProcessx")) {
      writeLines(c("Package: demo", "Version: 1.0", paste("Imports:", imports),
                   paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
                 file.path(sb$project, "DESCRIPTION"))
      lib <- prepare()
      shared <- suppressWarnings(renv3_populate(sb$project, lib, prefer_binaries = FALSE))
      rows <- stats::setNames(shared$packages, vapply(shared$packages, `[[`, "", "package"))
      expect_identical(rows$dcRemote$outcome, "dependency_blocked")
      expect_identical(rows$dcRemote$recovery$blocked_by, "dcPs")
      expect_false(dir.exists(file.path(lib, "dcRemote")))
      expect_identical(.recovery_run_fixture(lib, "dcProcessx"), "3.9.0")
      expect_identical(.recovery_run_fixture(lib, "dcPs"), "1.9.3")
      expect_identical(tools::md5sum(path), before)
    }
  }
})

test_that("a verified Git client can request a repository prerequisite repair", {
  skip_on_cran()
  skip_if_not("enrich" %in% names(formals(renv::record)))
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  remote <- .recovery_git_fixture(imports = "dcDep (>= 2.0.0)", namespace = "import(dcDep)")
  remote$advance()
  cases <- .recovery_fixture()$cases
  lock <- cases$left
  lock$Packages$dcLeft <- NULL
  warm <- cases$right
  warm$Packages$dcRight <- NULL
  renv3_restore_exact(sb$project, tempfile(tmpdir = sb$root), warm, prefer_binaries = FALSE)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  renv3_restore_exact(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "1.0.0")
  writeLines(c("Package: demo", "Version: 1.0", "Imports: dcRemote",
               paste0("Remotes: dcRemote=git::", remote$url, "@", remote$first)),
             file.path(sb$project, "DESCRIPTION"))
  renv3_populate(sb$project, sb$library, prefer_binaries = FALSE)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_identical(.recovery_run_fixture(sb$library, "dcRemote"), "A")
  expect_identical(.provision_installed("dcRemote", sb$library)$commit, remote$first)
  expect_identical(tools::md5sum(path), before)
})
