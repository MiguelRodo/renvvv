test_that("published BiocVersion archives may keep their exact locked upstream marker", {
  for (release in c("3.16", "3.20")) {
    repo <- paste0("https://bioconductor.org/packages/", release, "/bioc")
    record <- list(Package = "BiocVersion", Source = "Bioconductor",
                   Version = paste0(release, ".0"),
                   git_url = "https://git.bioconductor.org/packages/BiocVersion",
                   git_branch = if (release == "3.16") "master" else "devel",
                   git_last_commit = if (release == "3.16") "c681e06" else "43c716a")
    if (release == "3.20") record$Repository <- "Bioconductor 3.20"
    desc <- c(unlist(record), RemoteType = "standard", RemoteRepos = repo)
    desc["Built"] <- paste(paste("R", getRversion()), R.version$platform, "today",
                           .Platform$OS.type, sep = "; ")
    expect_true(.policy_origin(desc, record, repo, release))
    for (field in c("git_last_commit", "git_branch", "git_url", "Version", "RemoteRepos")) {
      bad <- desc
      bad[field] <- "different"
      expect_false(.policy_origin(bad, record, repo, release), info = field)
    }
    expect_false(.policy_bioc_branch(desc, record, "https://example.org", release))
    expect_false(.policy_bioc_branch(desc, record, paste0(repo, "-other"), release))
    record$git_last_commit <- NULL
    expect_false(.policy_origin(desc, record, repo, release))
  }
})
