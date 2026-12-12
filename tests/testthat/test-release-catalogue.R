test_that("release selection requires an approved exact origin and target", {
  skip_if_not_installed("jsonlite")
  testthat::local_mocked_bindings(.provider_platform = function(...) {
    list(os = "Linux", distro = "noble", arch = "x86_64", bioc = "3.20")
  })
  old <- Sys.getenv("R_BIOC_VERSION", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("R_BIOC_VERSION") else Sys.setenv(R_BIOC_VERSION = old),
          add = TRUE)
  Sys.setenv(R_BIOC_VERSION = "3.20")
  asset <- list(package = "example", version = "1.0-0", source = "Bioconductor",
                revision = strrep("a", 40), source_url = "https://example.org/example.tar.gz",
                source_sha256 = strrep("b", 64), os = "linux", arch = "x86_64", distro = "noble",
                r_patch = as.character(getRversion()), bioc = "3.20", status = "published",
                redistribution_approved = TRUE, reviewer = "reviewer", sha256 = strrep("c", 64),
                url = paste0("https://github.com/example/builds/releases/download/",
                             "example-1.0-0/example_1.0-0-target.tar.gz"))
  pending <- asset
  pending$redistribution_approved <- FALSE
  testthat::local_mocked_bindings(.release_download = function(url, dest) {
    jsonlite::write_json(list(schema = 1L, assets = list(asset, pending)), dest, auto_unbox = TRUE)
  })
  catalogue <- .release_catalogue("https://example.org/releases.json")
  expect_length(catalogue, 2)
  expect_identical(.release_select(catalogue, "example", "1.0-0"), asset)
  expect_error(.release_catalogue("http://example.org/releases.json"), "HTTPS")
  expect_error(.release_select(catalogue, "example", "1.0.0"), "No approved")
  select <- function(a, record = NULL) .release_select(list(a), "example", "1.0-0", record, TRUE)
  expect_null(select(pending))
  for (key in c("os", "arch", "distro", "r_patch", "status")) {
    other <- asset
    other[[key]] <- "other"
    expect_null(select(other))
  }
  plain <- asset
  plain$source <- "CRAN"
  plain["bioc"] <- list(NULL)
  expect_null(select(plain))
  other <- asset
  other$bioc <- "3.21"
  expect_null(select(other))
  other <- asset
  other$url <- sub("github.com", "github.com.example.org", asset$url, fixed = TRUE)
  expect_error(select(other), "GitHub release")
  other$url <- sub("example-1.0-0/", "latest/", asset$url, fixed = TRUE)
  expect_error(select(other), "GitHub release")
  record <- list(Package = "example", Version = "1.0-0", Source = "Bioconductor",
                 git_last_commit = strrep("a", 8))
  expect_identical(select(asset, record), asset)
  record$git_last_commit <- strrep("d", 8)
  expect_null(select(asset, record))
  git <- asset
  git$source <- paste0("community/repo@", asset$revision)
  git$source_url <- paste0("https://codeload.github.com/community/repo/tar.gz/", asset$revision)
  candidates <- list(asset, git)
  expect_error(.release_select(candidates, "example", "1.0-0", optional = TRUE), "Ambiguous")
  pin <- list(Package = "example", Version = "1.0-0", Source = "GitHub",
              RemoteUsername = "community", RemoteRepo = "repo", RemoteSha = git$revision)
  expect_identical(.release_select(candidates, "example", "1.0-0", pin), git)
  pin$RemoteSha <- strrep("e", 40)
  expect_null(select(git, pin))
  git$revision <- pin$RemoteSha
  expect_error(select(git), "Git source")
})

test_that("verified acquisition checks actual installed bytes and never overwrites an archive", {
  sb <- .recovery_sandbox()
  fixture <- .release_fixture(sb$root)
  record <- list(Package = "catalogueDemo", Version = "1.0.0", Source = "Repository",
                 Repository = "https://cloud.r-project.org")
  assets <- .release_catalogue(fixture$catalogue)
  asset <- .release_select(assets, "catalogueDemo", "1.0.0", record)
  record$Repository <- "https://example.org"
  expect_null(.release_select(assets, "catalogueDemo", "1.0.0", record, optional = TRUE))
  testthat::local_mocked_bindings(.release_download = function(url, dest) {
    file.copy(fixture$archive, dest)
  })
  wrong <- asset
  wrong$sha256 <- strrep("0", 64)
  expect_error(.release_fetch(wrong, sb$library), "checksum")
  wrong <- asset
  wrong$source_sha256 <- strrep("0", 64)
  expect_error(.release_fetch(wrong, sb$library), "provenance")
  expect_length(list.files(sb$library), 0)
  file <- .release_fetch(asset, sb$library)
  expect_identical(basename(file), "catalogueDemo_1.0.0.tar.gz")
  expect_identical(.policy_sha256(file), asset$sha256)
  expect_error(.release_fetch(asset, sb$library), "Cannot stage")
})

test_that("both spellings expose the same release catalogue API", {
  expect_identical(renv3_github_release_binaries, renvvv_github_release_binaries)
  expect_identical(renv3_install_github_release_binary, renvvv_install_github_release_binary)
  expect_identical(renv3_prewarm_github_release_binaries, renvvv_prewarm_github_release_binaries)
})
