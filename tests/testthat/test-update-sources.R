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
      install(args$library, "dcDep", "2.0.0", b)
      install(args$library, "dcABefore", "1.0.0", g)
      list(package = c("dcDep", "dcABefore"), version = c("2.0.0", "1.0.0"),
           direct = c(TRUE, TRUE), metadata = list(b, g))
    }
  )
  for (outcome in c("updated", "already_current")) {
    result <- renv3_update(backend = "pak", details = TRUE, prefer_binaries = FALSE,
                           args_update = list(project = sb$project, library = sb$library))
    expect_length(result$attempt_log, 1L)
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
