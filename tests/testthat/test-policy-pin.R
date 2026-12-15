test_that("a package importing renv can use the installed project pin without replacing it", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  old <- setwd(sb$root)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  dir.create("pinUser/R", recursive = TRUE)
  writeLines(c("Package: pinUser", "Version: 1.0.0", "Title: Local Pin",
               "Description: Exercise the runtime dependency.", "Imports: renv (>= 0.17.0)",
               "Author: Test", "Maintainer: Test <test@example.invalid>", "License: MIT"),
             "pinUser/DESCRIPTION")
  writeLines(c("importFrom(renv, project)", "export(fixture)"), "pinUser/NAMESPACE")
  writeLines("fixture <- function() as.character(utils::packageVersion('renv'))", "pinUser/R/f.R")
  repo <- file.path(sb$root, "repo", "src", "contrib")
  dir.create(repo, recursive = TRUE)
  utils::tar(file.path(repo, "pinUser_1.0.0.tar.gz"), "pinUser", compression = "gzip", tar = "internal")
  tools::write_PACKAGES(repo, type = "source")

  version <- as.character(utils::packageVersion("renv"))
  pin <- list(Package = "renv", Version = version, Source = "Repository", Repository = "CRAN")
  repos <- c(CRAN = "https://cloud.r-project.org", fixture = .recovery_file_url(file.path(sb$root, "repo")))
  lock <- list(R = list(Version = as.character(getRversion()), Repositories = as.list(repos)),
               Packages = list(renv = pin, pinUser = list(
                 Package = "pinUser", Version = "1.0.0", Source = "Repository",
                 Repository = "fixture", Requirements = "renv"
               )))
  path <- file.path(sb$project, "renv.lock")
  renv::lockfile_write(lock, path)
  expect_true(file.copy(normalizePath(find.package("renv")), sb$library, recursive = TRUE))
  desc <- file.path(sb$library, "renv", "DESCRIPTION")
  # Model the CRAN bootstrap even if CI installed its own tool from elsewhere.
  fields <- read.dcf(desc)
  fields <- fields[, !startsWith(colnames(fields), "Remote"), drop = FALSE]
  if (!"Repository" %in% colnames(fields)) fields <- cbind(fields, Repository = "CRAN")
  fields[1L, "Repository"] <- "CRAN"
  write.dcf(fields, desc)
  before <- tools::md5sum(c(path, desc))
  wrong <- pin
  wrong$Version <- "0.0.0"
  expect_null(.policy_project_renv(wrong, sb$library, repos))
  expect_null(.policy_project_renv(pin, sb$project, repos))

  restore <- function(policy) {
    result <- renvvv_restore(binary_policy = policy, details = TRUE, prefer_binaries = FALSE,
                             args_restore = list(project = sb$project, library = sb$library))
    expect_length(result$packages, 1L)
    row <- result$packages[[1L]]
    expect_identical(row$package, "pinUser")
    expect_identical(row$usability$loadability, "loadable")
    expect_identical(tools::md5sum(c(path, desc)), before)
    row$acquisition
  }
  expect_identical(restore("exact"), "source")
  expect_identical(.recovery_run_fixture(sb$library, "pinUser"), version)
  expect_true(file.rename(repo, paste0(repo, "-offline")))
  expect_identical(restore("exact_or_newer"), "installed")
})

test_that("warm Git builds must match the pinned subdirectory and hosting provider", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  utils::install.packages("dcProbe", lib = sb$library, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$library, "dcProbe")
  pin <- list(Package = "dcProbe", Version = "1.0.0", Source = "GitHub",
              RemoteType = "github", RemoteUsername = "org", RemoteRepo = "mono",
              RemoteSha = strrep("a", 40))
  cat("RemoteType: github\nRemoteUsername: org\nRemoteRepo: mono\nRemoteSubdir: nested\nRemoteSha: ",
      pin$RemoteSha, "\n", sep = "", file = file.path(path, "DESCRIPTION"), append = TRUE)
  lock <- fx$cases$policy
  lock$Packages <- list(dcProbe = pin)
  plan <- function() .policy_plan(lock, sb$library, "exact", FALSE, character(), sb$root)
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "1.0.0")
  expect_identical(.status_source(path, pin, lock), "different")
  expect_length(plan()$reuse, 0L)
  lock$Packages$dcProbe$RemoteSubdir <- "nested"
  expect_identical(plan()$reuse[["dcProbe"]], path)
  expect_identical(.status_source(path, lock$Packages$dcProbe, lock), "match")
  desc <- file.path(path, "DESCRIPTION")
  writeLines(sub("^RemoteType: github$", "RemoteType: gitlab", readLines(desc)), desc)
  expect_identical(.status_source(path, lock$Packages$dcProbe, lock), "different")
  expect_length(plan()$reuse, 0L)
})

test_that("warm packages from named Bioconductor mirrors must match release and revision", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_fixture()
  utils::install.packages("dcProbe", lib = sb$library, repos = c(CRAN = fx$repo),
                          type = "source", quiet = TRUE)
  path <- file.path(sb$library, "dcProbe")
  expect_identical(.recovery_run_fixture(sb$library, "dcProbe"), "1.0.0")
  mirror <- "https://mirror.invalid/packages/3.20/bioc"
  pin <- list(Package = "dcProbe", Version = "1.0.0", Source = "Repository", Repository = "BioCsoft",
              git_branch = "RELEASE_3_20", git_last_commit = "43c716a")
  lock <- list(R = list(Repositories = list(BioCsoft = mirror)), Bioconductor = list(Version = "3.20"),
               Packages = list(dcProbe = pin))
  file <- file.path(path, "DESCRIPTION")
  fields <- readLines(file)
  check <- function(release, revision, expected) {
    writeLines(c(fields, "RemoteType: standard", paste("RemoteRepos:", mirror),
                 paste("Repository: Bioconductor", release), "git_branch: RELEASE_3_20",
                 if (!is.null(revision)) paste("git_last_commit:", revision)), file)
    expect_identical(.status_source(path, pin, lock), expected)
    plan <- .policy_plan(lock, sb$library, "exact", FALSE, character(), sb$root)
    if (expected == "match") expect_identical(plan$reuse[["dcProbe"]], path) else
      expect_length(plan$reuse, 0L)
  }
  check("3.20", paste0(pin$git_last_commit, strrep("b", 33)), "match")
  check("3.19", pin$git_last_commit, "different")
  check("3.20", "abcdef0", "different")
  check("3.20", NULL, "unverified")

  # Even when no release metadata was installed, the URL can disprove the pin.
  wrong <- sub("3.20", "3.19", mirror, fixed = TRUE)
  lock$R$Repositories$BioCsoft <- wrong
  pin$git_branch <- pin$git_last_commit <- NULL
  lock$Packages$dcProbe <- pin
  writeLines(c(fields, "RemoteType: standard", paste("RemoteRepos:", wrong)), file)
  expect_false(.status_source(path, pin, lock) == "match")
  plan <- .policy_plan(lock, sb$library, "exact", FALSE, character(), sb$root)
  expect_length(plan$reuse, 0L)
  expect_identical(plan$acquisition[["dcProbe"]], "unknown")
})
