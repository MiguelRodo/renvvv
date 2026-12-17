test_that("official Bioconductor transports require identical upstream evidence", {
  urls <- .policy_bioc_repos("3.20")
  source <- urls[["BioCsoft"]]
  container <- urls[["BioCcontainers"]]
  record <- list(Package = "BiocVersion", Source = "Bioconductor", Version = "3.20.0",
                 Repository = "Bioconductor 3.20", RemoteRepos = container, RemoteType = "bioc",
                 RemoteSha = "3.20.0", git_branch = "devel", git_last_commit = "43c716a",
                 git_url = "https://git.bioconductor.org/packages/BiocVersion")
  desc <- unlist(record)
  desc["Built"] <- paste(paste("R", getRversion()), R.version$platform, "today",
                         .Platform$OS.type, sep = "; ")
  desc["RemoteType"] <- "standard"
  desc["RemoteRepos"] <- source
  matches <- function(d = desc, r = record) .policy_origin(d, r, source, "3.20")
  expect_true(matches())
  expect_true(matches(c(desc[names(desc) != "RemoteRepos"], RemoteRepos = container),
                      utils::modifyList(record, list(RemoteRepos = source))))
  for (branch in c("devel", "RELEASE_3_20")) {
    desc["git_branch"] <- record$git_branch <- branch
    expect_true(matches())
    for (field in c("git_url", "git_branch", "git_last_commit", "Version", "RemoteSha",
                    "RemoteRepos", "Repository")) {
      bad <- desc
      bad[field] <- "Bioconductor 3.19"
      expect_false(matches(bad), info = field)
      expect_false(matches(desc, replace(record, field, "different")), info = field)
    }
    expect_false(matches(r = utils::modifyList(record, list(RemoteRepos = sub("3.20", "3.19", container)))))
    expect_false(matches(r = utils::modifyList(record, list(RemoteRepos = paste0(container, "-other")))))
  }
})

test_that("Bioconductor population keeps the lock by default and migrates all records together", {
  old <- .policy_bioc_repos("3.20")
  new <- .policy_bioc_repos("3.22")
  lock <- list(R = list(Repositories = as.list(c(old, CRAN = "https://cloud.r-project.org"))),
               Bioconductor = list(Version = "3.20"),
               Packages = list(
                 abc = list(Package = "abc", Version = "1.0", Source = "Bioconductor",
                            RemoteRepos = old[["BioCcontainers"]], Hash = "stale"),
                 def = list(Package = "def", Version = "2.0", Source = "Repository",
                            Repository = "BioCann"),
                 git = list(Package = "git", Version = "1.0", Source = "GitHub",
                            RemoteSha = strrep("a", 40)),
                 xyz = list(Package = "xyz", Version = "2.0", Source = "Repository",
                            Repository = "CRAN")
               ))
  original <- serialize(lock, NULL)
  index <- rbind(abc = c(Package = "abc", Version = "1.1", Depends = "R (>= 4.0), def",
                          Repository = paste0(new[["BioCsoft"]], "/src/contrib")),
                 def = c(Package = "def", Version = "2.0", Depends = NA_character_,
                          Repository = paste0(new[["BioCann"]], "/src/contrib")))
  testthat::local_mocked_bindings(
    .populate_bioc_validate = function(bioc) {
      if (bioc != "3.22") stop("incompatible")
    },
    .populate_bioc_index = function(repos) index
  )
  kept <- .populate_bioc(lock)
  expect_identical(kept$lock, lock)
  expect_false(kept$report$migrated)
  expect_error(.populate_bioc(lock, "3.21"), "incompatible")
  plan <- .populate_bioc(lock, "3.22")
  expect_identical(serialize(lock, NULL), original)
  expect_identical(plan$lock$Packages[c("git", "xyz")], lock$Packages[c("git", "xyz")])
  expect_identical(plan$lock$Bioconductor$Version, "3.22")
  expect_identical(plan$lock$R$Repositories[names(new)], as.list(new))
  expect_null(plan$lock$Packages$abc$Hash)
  expect_identical(plan$lock$Packages$abc$Requirements, "def")
  expect_identical(plan$report$substitutions$abc,
                   list(package = "abc", from = "1.0", to = "1.1", origin = new[["BioCsoft"]]))
  expect_identical(plan$report$substitutions$def$to, "2.0")
  expect_identical(.policy_bioc_source(plan$lock$Packages$def, "3.22"), new[["BioCann"]])
  index[2L, "Version"] <- "1.9"
  expect_error(.populate_bioc(lock, "3.22"), "downgrade def")
  index <- index[1L, , drop = FALSE]
  partial <- .populate_bioc(lock, "3.22")
  expect_match(partial$report$unavailable$def, "No verified source for def")
  expect_identical(partial$lock$Packages$def$Source, "Unavailable")
  lock$Packages$abc$RemoteRepos <- "https://example.invalid"
  expect_error(.populate_bioc(lock, "3.22"), "Unsupported Bioconductor origin")
})

test_that("release selection rejects malformed and unanchored requests", {
  expect_error(.populate_bioc(list(), "3.22"), "locked Bioconductor")
  for (release in list("devel", "3.2/../", NA_character_, c("3.21", "3.22"), 3.22)) {
    expect_error(.populate_bioc_validate(release), "numeric release")
  }
})

test_that("explicit migration verifies the target marker and reuses its installed build", {
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("BiocVersion/R", recursive = TRUE)
  writeLines(c("Package: BiocVersion", "Version: 3.22.0", "Repository: Bioconductor 3.22",
               "Title: Release Fixture", "Description: Local release marker.",
               "Author: Fixture Author", "Maintainer: Fixture Author <f@example.invalid>",
               "License: CC0", "git_url: https://git.bioconductor.org/packages/BiocVersion",
               "git_branch: devel", "git_last_commit: 1234567"), "BiocVersion/DESCRIPTION")
  writeLines("export(fixture)", "BiocVersion/NAMESPACE")
  writeLines('fixture <- function() "3.22.0"', "BiocVersion/R/fixture.R")
  file <- file.path(sb$root, "BiocVersion_3.22.0.tar.gz")
  utils::tar(file, "BiocVersion", compression = "gzip", tar = "internal")
  utils::install.packages(file, repos = NULL, type = "source", lib = sb$library, quiet = TRUE)
  index <- rbind(BiocVersion = c(Package = "BiocVersion", Version = "3.22.0",
                                  MD5sum = unname(tools::md5sum(file)),
                                  Repository = "https://bioconductor.org/packages/3.22/bioc/src/contrib"))
  testthat::local_mocked_bindings(
    .populate_bioc_validate = function(bioc) stopifnot(bioc == "3.22"),
    .populate_bioc_index = function(repos) index,
    .policy_archive_download = function(url, path) {
      stopifnot(file.copy(file, path))
      0L
    }
  )
  lock <- list(R = list(Version = as.character(getRversion()),
                        Repositories = list(CRAN = .recovery_file_url(sb$root))),
               Bioconductor = list(Version = "3.20"),
               Packages = list(BiocVersion = list(Package = "BiocVersion", Source = "Bioconductor",
                                                   Version = "3.20.0"),
                               COMPASS = list(Package = "COMPASS", Source = "Bioconductor",
                                              Version = "1.44.0")))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  before <- tools::md5sum(path)
  plan <- .populate_bioc(lock, "3.22")
  expect_identical(plan$lock$Packages$BiocVersion$git_last_commit, "1234567")
  selected <- .policy_plan(plan$lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
  expect_identical(selected$acquisition[["BiocVersion"]], "installed")
  result <- renv3_populate(sb$project, sb$library, scan = FALSE, prefer_binaries = FALSE, bioc = "3.22")
  expect_identical(result$status, "partial")
  rows <- stats::setNames(result$packages, vapply(result$packages, `[[`, "", "package"))
  expect_match(rows$COMPASS$reason, "No verified source for COMPASS in Bioconductor 3.22")
  expect_identical(rows$COMPASS$outcome, "missing")
  expect_false(dir.exists(file.path(sb$library, "COMPASS")))
  row <- rows$BiocVersion
  expect_identical(row$outcome, "substituted")
  expect_identical(row$lockfile$version, "3.20.0")
  expect_identical(row$lockfile_match, "different")
  expect_identical(row$requested$version, "3.22.0")
  expect_identical(row$request_match, "match")
  expect_true(result$bioconductor$migrated)
  expect_equal(result$fidelity$bioconductor$locked, "3.20")
  expect_equal(result$fidelity$bioconductor$status, "different")
  expect_identical(.recovery_run_fixture(sb$library, "BiocVersion"), "3.22.0")
  expect_identical(tools::md5sum(path), before)
  index[1L, "MD5sum"] <- strrep("0", 32)
  expect_error(.populate_bioc(lock, "3.22"), "Cannot verify BiocVersion source")
})

test_that("a forced release cannot bypass disabled compatibility checks", {
  skip_if_not_installed("BiocManager")
  old <- options(BIOCONDUCTOR_ONLINE_VERSION_DIAGNOSIS = FALSE)
  on.exit(options(old))
  forced <- Sys.getenv("R_BIOC_VERSION", unset = NA_character_)
  on.exit(if (is.na(forced)) Sys.unsetenv("R_BIOC_VERSION") else Sys.setenv(R_BIOC_VERSION = forced),
          add = TRUE)
  Sys.setenv(R_BIOC_VERSION = "3.20")
  expect_error(.populate_bioc_validate("3.20"), "diagnosis disabled")
  expect_identical(Sys.getenv("R_BIOC_VERSION"), "3.20")
})
