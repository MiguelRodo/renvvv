.update_github_fixture <- function(ref = "main") {
  list(Package = "dcABefore", Version = "1.0.0", Source = "GitHub",
       RemoteType = "github", RemoteUsername = "owner", RemoteRepo = "mono",
       RemoteHost = "api.github.com", RemoteSubdir = "R/pkg", RemoteRef = ref,
       RemoteSha = strrep("a", 40))
}

test_that("update preserves recorded refs and rejects ambiguous pak targets", {
  for (ref in c("main", "release/next", "v1.2", strrep("a", 40))) {
    gh <- .update_github_fixture(ref)
    expect_null(.update_pak_reason(gh, gh$Package, NULL))
    expect_identical(.recovery_update_reference(gh, gh$Package),
                     paste0("owner/mono/R/pkg@", ref))
  }
  gh$RemoteHost <- "ghe.example.org"
  expect_match(.update_pak_reason(gh, gh$Package, NULL), "unsupported")
  expect_match(.recovery_update_reference(gh, gh$Package), "^github@ghe.example.org::")
  gh <- .update_github_fixture()
  for (key in c("RemoteRepo", "RemoteRef", "RemoteSha", "RemoteHost", "RemoteUsername")) {
    expect_type(.update_pak_reason(gh[names(gh) != key], gh$Package, NULL), "character")
  }
  bio <- list(Package = "dcDep", Source = "Bioconductor")
  expect_match(.update_pak_reason(bio, "dcDep", NULL), "release")
  expect_false(.update_bioc_url("https://bioconductor.org/packages/3.22/bioc", "3.21"))
  expect_false(.update_bioc_url("https://example.org/packages/3.21/bioc", "3.21"))
})

test_that("pak update verifies Bioconductor release and same-version GitHub commit before publishing", {
  skip_on_cran()
  skip_if_not_installed("callr")
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(BioC_mirror = "https://bioconductor.org")
  on.exit(options(old), add = TRUE)
  lock <- fx$cases$consistent
  lock$Bioconductor <- list(Version = "3.21")
  gh <- .update_github_fixture()
  lock$Packages <- list(dcDep = list(Package = "dcDep", Version = "1.0.0",
                                     Source = "Bioconductor"), dcABefore = gh)
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  hash <- tools::md5sum(path)
  install <- function(lib, name, version, meta) {
    root <- file.path(fx$workspace, "repo", "src", "contrib")
    if (name == "dcDep" && version == "1.0.0") root <- file.path(root, "Archive", name)
    archive <- file.path(root, paste0(name, "_", version, ".tar.gz"))
    utils::install.packages(archive, lib = lib, repos = NULL, type = "source", quiet = TRUE)
    file <- file.path(lib, name, "DESCRIPTION")
    record <- cbind(read.dcf(file), t(meta))
    write.dcf(record, file)
  }
  b <- c(RemoteType = "bioc", RemoteRepos = "https://bioconductor.org/packages/3.21/bioc")
  g <- unlist(gh[startsWith(names(gh), "Remote")])
  install(sb$library, "dcDep", "1.0.0", b)
  install(sb$library, "dcABefore", "1.0.0", g)
  g["RemoteSha"] <- strrep("b", 40)
  # Only replace the network-facing step. Use real package installs, staging,
  # namespace checks, swap, and report generation.
  testthat::local_mocked_bindings(
    .update_branch_tip = function(record, sha) identical(record$RemoteRef, "main"),
    .backend_pak_problem = function(renv_only = FALSE) NULL,
    .backend_pak_libraries = function(library, pak, dir) library,
    .update_pak_bioc = function(args, bioc) {
      expect_identical(bioc, "3.21")
      expect_identical(unname(args$packages), c("bioc::dcDep", "owner/mono/R/pkg@main"))
      for (name in names(args$packages)) {
        stopifnot(.recovery_cleanup(file.path(args$library, name)))
      }
      dir.create(file.path(args$library, "_cache"))
      install(args$library, "dcDep", "2.0.0", b)
      install(args$library, "dcABefore", "1.0.0", g)
      list(package = c("dcDep", "dcABefore"), version = c("2.0.0", "1.0.0"),
           direct = c(TRUE, TRUE), metadata = list(b, g))
    }
  )
  args <- list(project = sb$project, library = sb$library)
  for (outcome in c("updated", "already_current")) {
    # The same release may also be recorded as a named repository.
    if (outcome == "already_current") {
      args$lockfile <- lock
      args$lockfile$R$Repositories$BioCsoft <- b[["RemoteRepos"]]
      args$lockfile$Packages$dcDep$Source <- "Repository"
      args$lockfile$Packages$dcDep$Repository <- "BioCsoft"
    }
    result <- renv3_update(backend = "pak", details = TRUE, prefer_binaries = FALSE,
                           args_update = args)
    expect_length(result$attempt_log, 1L)
    expect_false(dir.exists(file.path(sb$library, "_cache")))
    expect_identical(result$attempt_log[[1]]$backend, "pak")
    for (row in result$packages) expect_identical(row$outcome, outcome)
    expect_identical(.provision_installed("dcABefore", sb$library)$commit, strrep("b", 40))
    expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
    expect_identical(tools::md5sum(path), hash)
  }
  receipt <- list(package = "dcABefore", direct = TRUE, version = "1.0.0", metadata = list(g))
  receipt$metadata[[1]]["RemoteSha"] <- gh$RemoteSha
  expect_false(.update_pak_verified(receipt, gh$Package, gh, sb$library, NULL))
  expect_false(.update_source_matches(file.path(sb$library, "dcDep"), lock$Packages$dcDep, "3.22"))
})

test_that("missing project lockfile falls back to native updates only in the target", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  old <- options(repos = c(CRAN = fx$repo), renv.config.repos.override = fx$repo)
  on.exit(options(old), add = TRUE)
  utils::install.packages(file.path(fx$workspace, "repo/src/contrib/Archive/dcDep/dcDep_1.0.0.tar.gz"),
                          lib = sb$library, repos = NULL, type = "source", quiet = TRUE)
  result <- renv3_update(args_update = list(project = sb$project, library = sb$library),
                         details = TRUE, prefer_binaries = FALSE)
  expect_identical(result$selected_backend, "native")
  expect_match(result$backend_reason, "no project lockfile")
  expect_identical(result$status, "complete")
  expect_identical(result$lockfile_fidelity, "not_applicable")
  expect_null(result$packages[[1]]$lockfile)
  expect_null(result$packages[[1]]$lockfile_match)
  expect_identical(.recovery_run_fixture(sb$library, "dcDep"), "2.0.0")
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("fixed refs and release aliases cannot silently follow another SHA", {
  a <- strrep("a", 40)
  b <- strrep("b", 40)
  expect_false(.update_branch_tip(.update_github_fixture(a), b))
  expect_false(.update_branch_tip(.update_github_fixture("refs/tags/v1"), b))
  expect_true(.update_branch_tip(.update_github_fixture("refs/heads/dev"), b))
  expect_true(.update_branch_tip(.update_github_fixture("v1"), a))
  alias <- .update_github_fixture("HEAD")
  alias$RemotePkgRef <- "owner/mono/R/pkg@*release"
  expect_match(.update_pak_reason(alias, alias$Package, NULL), "alias")
  expect_false(.update_pak_verified(NULL, alias$Package, alias, tempdir(), NULL))
})

test_that("a branch advance requires unambiguous git evidence", {
  skip_on_cran()
  remote <- .recovery_git_fixture()
  gh <- .update_github_fixture()
  gh$RemoteRepo <- "dcRemote"
  gh$RemoteSha <- remote$first
  sha <- remote$advance()
  # Reuse the fixture's insteadOf mapping. Forbid network transports.
  old <- Sys.getenv(c("GIT_ALLOW_PROTOCOL", "GIT_TERMINAL_PROMPT"), unset = NA)
  on.exit({
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  Sys.setenv(GIT_ALLOW_PROTOCOL = "file", GIT_CONFIG_VALUE_0 = "https://github.com/owner/")
  stage <- tempfile()
  dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  matches <- function(record, commit) {
    installed <- record
    installed$RemoteSha <- commit
    write.dcf(as.data.frame(installed), file.path(stage, "DESCRIPTION"))
    .update_source_matches(stage, record, NULL)
  }
  Sys.unsetenv("GIT_TERMINAL_PROMPT")
  expect_true(matches(gh, sha))
  expect_identical(Sys.getenv("GIT_TERMINAL_PROMPT", unset = NA), NA_character_)
  expect_false(matches(utils::modifyList(gh, list(RemoteHost = "ghe.example.org")), sha))
  Sys.setenv(GIT_TERMINAL_PROMPT = "1")
  expect_false(.update_branch_tip(gh, strrep("f", 40)))
  expect_identical(Sys.getenv("GIT_TERMINAL_PROMPT"), "1")
  path <- sub("^url.file://", "", Sys.getenv("GIT_CONFIG_KEY_0"))
  path <- sub("^/([A-Za-z]:/)", "\\1", path)
  bare <- file.path(sub("/[.]insteadOf$", "", path), "dcRemote.git")
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", "main", remote$first)), 0L)
  expect_false(matches(gh, sha))
  gh$RemoteRef <- "v1.2"
  expect_identical(system2("git", c("-C", shQuote(bare), "tag", gh$RemoteRef, sha)), 0L)
  expect_false(matches(gh, sha))
  expect_true(matches(gh, remote$first))
})

test_that("ambiguous missing remotes are never guessed or fetched from CRAN", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  gh <- .update_github_fixture()
  gh$RemoteRepo <- NULL
  testthat::local_mocked_bindings(.backend_pak_problem = function(renv_only = FALSE) NULL)
  res <- renv3_update(backend = "pak", details = TRUE, prefer_binaries = FALSE,
    args_update = list(project = sb$project, library = sb$library,
                       lockfile = list(Packages = list(dcABefore = gh))))
  expect_match(res$native_reasons$dcABefore, "ambiguous")
  expect_identical(res$packages[[1]]$outcome, "held_back")
  expect_length(res$attempt_log, 0L)
  expect_false(file.exists(file.path(sb$library, "dcABefore")))
  expect_false(file.exists(file.path(sb$project, "renv.lock")))
})

test_that("Bioconductor resolution must agree with installed provenance", {
  sb <- .recovery_sandbox()
  old <- options(BioC_mirror = "https://example.invalid")
  on.exit(options(old), add = TRUE)
  pkg <- "dcDep"
  path <- file.path(sb$library, pkg)
  dir.create(path)
  record <- list(Package = pkg, Source = "Bioconductor")
  url <- "https://example.invalid/packages/3.21/bioc"
  meta <- c(RemoteType = "bioc", RemoteRepos = url)
  result <- list(package = pkg, direct = TRUE, version = "2.0", metadata = list(meta),
                 mirror = url, repotype = "bioc")
  verify <- function(r) .update_pak_verified(r, pkg, record, sb$library, "3.21")
  write <- function(...) write.dcf(t(c(Package = pkg, Version = "2.0", ...)),
                                   file.path(path, "DESCRIPTION"))
  write(meta)
  expect_true(verify(result))
  expect_false(verify(utils::modifyList(result, list(mirror = "https://other.invalid"))))
  expect_false(verify(utils::modifyList(result, list(repotype = "cran"))))
  expect_false(verify(utils::modifyList(result, list(version = "2.1"))))
  write(meta, git_branch = "RELEASE_3_22")
  expect_false(verify(result))
  expect_false(.update_source_matches(path, record, "3.21"))
  write(biocViews = "Software", Repository = "Bioconductor 3.21")
  expect_true(.update_source_matches(path, record, "3.21"))
  expect_false(.update_source_matches(path, record, "3.20"))
  write(Repository = "CRAN")
  expect_false(.update_source_matches(path, record, "3.21"))
})

test_that("legacy updates stage GitHub records that owner/package cannot express", {
  sb <- .recovery_sandbox()
  sha <- strrep("a", 40)
  gh <- .update_github_fixture(sha)
  args <- list(project = sb$project, library = sb$library,
               lockfile = list(Packages = list(dcABefore = gh)))
  requests <- includes <- character()
  testthat::local_mocked_bindings(
    install = function(packages, include = NULL, ...) {
      requests <<- c(requests, unname(packages))
      includes <<- c(includes, unname(include))
      invisible(NULL)
    },
    .package = "renv"
  )
  renv3_update(backend = NULL, args_update = args, prefer_binaries = FALSE)
  expect_identical(unique(requests), paste0("owner/mono/R/pkg@", sha))
  expect_identical(unique(includes), gh$Package)
  expect_error(renv3_update(backend = NULL, args_update = args, prompt = TRUE),
               "requires staged updates")
})

test_that("only plain public GitHub HEAD requests fit the legacy updater", {
  gh <- .update_github_fixture("HEAD")
  gh$RemoteRepo <- gh$Package
  gh$RemoteSubdir <- NULL
  expect_true(.update_supported(gh, staged = FALSE))
  for (change in list(list(RemoteRef = "main"), list(RemoteRepo = "mono"),
                      list(RemoteSubdir = "R/pkg"), list(RemoteHost = "ghe.example.org"),
                      list(RemoteType = "gitlab"), list(RemoteRepo = NULL),
                      list(RemotePkgRef = "owner/dcABefore@*release"))) {
    expect_false(.update_supported(utils::modifyList(gh, change), staged = FALSE))
  }
})

test_that("GitHub updates keep the locked host across legacy, pak and native retries", {
  sb <- .recovery_sandbox()
  old <- options(renv.config.github.host = "ghe.example.org")
  on.exit(options(old), add = TRUE)
  gh <- .update_github_fixture("HEAD")
  gh$RemoteRepo <- gh$Package
  gh$RemoteSubdir <- NULL
  expect_false(.update_supported(gh, staged = FALSE))
  installs <- updates <- character()
  testthat::local_mocked_bindings(
    .backend_pak_problem = function(renv_only = FALSE) NULL,
    .backend_pak_libraries = function(library, pak, dir) library
  )
  testthat::local_mocked_bindings(
    install = function(packages, include = NULL, ...) {
      installs <<- c(installs, unname(packages))
      invisible(NULL)
    },
    update = function(packages, ...) {
      updates <<- c(updates, unname(packages))
      invisible(NULL)
    },
    .package = "renv"
  )
  run <- function(backend) {
    renv3_update(backend = backend, prefer_binaries = FALSE, details = TRUE,
      args_update = list(project = sb$project, library = sb$library,
                         lockfile = list(Packages = list(dcABefore = gh))))
  }
  for (backend in list(NULL, "native", "pak")) {
    installs <- character()
    run(backend)
    expect_identical(unique(installs), "github@api.github.com::owner/dcABefore@HEAD")
  }
  expect_identical(unique(updates), "owner/dcABefore")
  updates <- installs <- character()
  gh$RemoteHost <- "private.example.org"
  resolved <- utils::modifyList(gh, list(RemoteRef = "main"))
  testthat::local_mocked_bindings(
    .update_git_tip = function(record, ...) gh$RemoteSha,
    .remote_record = function(project, spec, package) {
      expect_identical(spec, "github@private.example.org::owner/dcABefore")
      resolved
    }
  )
  run("pak")
  expect_length(updates, 0L)
  expect_identical(installs, list(resolved))
  installs <- character()
  resolved$RemoteHost <- "api.github.com"
  expect_identical(run("native")$packages[[1L]]$outcome, "held_back")
  expect_length(installs, 0L)

  # Native update uses the installed DESCRIPTION, even when the lock disagrees.
  path <- file.path(sb$library, gh$Package)
  dir.create(path)
  for (change in list(list(RemoteHost = "api.github.com"), list(RemoteType = "gitlab"),
                      list(RemoteUsername = "other"), list(RemoteRepo = "other"),
                      list(RemoteSubdir = "other"))) {
    installed <- utils::modifyList(gh, change)
    write.dcf(as.data.frame(installed), file.path(path, "DESCRIPTION"))
    updates <- character()
    result <- run("native")
    expect_length(updates, 0L)
    expect_identical(result$packages[[1]]$outcome, "held_back")
  }
})
