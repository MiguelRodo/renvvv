test_that("a project's explicit pak channel is isolated and binary-only", {
  skip_if_not(identical(R.version$os, "linux-gnu"))
  sb <- .recovery_sandbox()
  target <- paste0("linux-gnu/", R.version$arch)
  root <- "https://r-lib.github.io/p/pak/stable/"
  channel <- paste0(root, "source/", target)
  lock <- list(R = list(Repositories = list(CRAN = "https://cloud.r-project.org")),
               Packages = list(pak = list(Package = "pak", Version = "0.8.0",
                                          Source = "Repository", Repository = channel)))
  path <- paste0("../../../../../", target)
  digest <- strrep("a", 64)
  testthat::local_mocked_bindings(
    .provider_index = function(url, platform) {
      expect_identical(url, channel)
      file <- paste0("pak_0.11.2_R-", sub("[.]", "-", platform$r), "_",
                     R.version$arch, "-linux-gnu.tar.gz")
      rbind(pak = c(Package = "pak", Version = "0.11.2", File = file,
                    Platform = R.version$platform, Built = paste("R", getRversion()),
                    Repository = "https://elsewhere.invalid", Path = path,
                    SHA256 = NA_character_, Sha256 = digest))
    },
    .policy_archive = function(row, provider, agent, dir, git_record = NULL) {
      expect_null(git_record)
      expect_identical(unname(row["Repository"]), paste0(root, target))
      expect_true(is.na(row["Path"]))
      expect_identical(unname(row["SHA256"]), strrep("a", 64))
      list(desc = c(Package = "pak", Version = "0.11.2"), path = "selected.tar.gz")
    }
  )
  plan <- function(policy = "exact_or_newer") {
    .policy_plan(lock, sb$library, policy, TRUE, character(), sb$root)
  }
  expect_identical(plan("exact")$blocked, "pak")
  selected <- plan()
  expect_identical(selected$acquisition[["pak"]], "binary")
  expect_identical(selected$records$pak$Version, "0.11.2")
  expect_identical(selected$requested$pak$Version, "0.8.0")
  expect_identical(selected$repo_of[["pak"]], channel)
  expect_false(channel %in% selected$repositories)
  digest <- NA_character_
  expect_identical(plan()$blocked, "pak")
  digest <- strrep("a", 64)
  path <- "../../../../../other"
  expect_identical(plan()$blocked, "pak")
  lock$Packages$pak$Repository <- paste0(channel, "/other")
  expect_identical(plan()$blocked, "pak")
  lock$Packages$pak$Repository <- channel
  old <- options(renvvv.provision.allowed_repos = "https://cloud.r-project.org")
  on.exit(options(old), add = TRUE)
  expect_error(plan(), "exclude a locked package origin")
})
