test_that("caps and required moves stay anchored across retries", {
  rec <- list(Package = "demo", Version = "1.2.3")
  policy <- list(limit = "minor", limits = character(), explicit_limit = FALSE)
  rules <- .policy_validate_pins(policy, list(Packages = list(demo = rec)), NULL)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  rec$Version <- "2.0.0"
  expect_true(.policy_allows(rec, "1.3.0"))
  expect_false(.policy_allows(rec, "2.0.0"))
  expect_true(.policy_allows(rec, "2.0.0", required = TRUE))
  rules$explicit_limit <- TRUE
  options(renvvv.package.policy = rules)
  expect_false(.policy_allows(rec, "2.0.0", required = TRUE))
  rules$limits <- c(demo = "patch")
  options(renvvv.package.policy = rules)
  expect_true(.policy_allows(rec, "1.2-9"))
  expect_false(.policy_allows(rec, "1.3.0", required = TRUE))
  rules$strict <- TRUE
  options(renvvv.package.policy = rules)
  expect_false(.policy_allows(rec, "1.2.4", required = TRUE))
})

test_that("preflight resolves combined pins and requires independent source evidence", {
  sha <- strrep("a", 40)
  source <- list(Source = "GitHub", RemoteRepo = "data", RemoteUsername = "owner",
                 RemoteHost = "api.github.com")
  rec <- c(list(Package = "data", Version = "1.0", RemoteSha = sha), source)
  lock <- list(Packages = list(data = rec))
  policy <- list(limit = "major", pins = list(data = list(exact = TRUE)))
  expect_error(.policy_validate_pins(policy, NULL, NULL), "locked version")
  policy$pins$data$commit <- strrep("b", 40)
  expect_error(.policy_validate_pins(policy, lock, NULL), "commit")
  policy$pins$data <- list(version = "2.0")
  expect_error(.policy_validate_pins(policy, lock, NULL), "version")
  desc <- c(unlist(rec), RemoteType = "github")
  old <- options(renvvv.package.policy = NULL)
  on.exit(options(old))
  for (exact in c(TRUE, FALSE)) {
    policy$pins$data <- if (exact) list(exact = TRUE) else
      list(version = "1.0", commit = sha, source = source)
    rules <- .policy_validate_pins(policy, if (exact) lock, NULL)
    options(renvvv.package.policy = rules)
    expect_true(.policy_pin_matches(rec, desc))
    expect_false(.policy_pin_matches(rec, desc[names(desc) != "RemoteSha"]))
    wrong <- desc
    wrong["RemoteUsername"] <- "other"
    expect_false(.policy_pin_matches(rec, wrong))
    expect_false(.policy_allows(rec, "2.0", required = TRUE))
  }
})

test_that("staged plans honor skips and prove source checksums before publication", {
  skip_on_cran()
  skip_if_not("strict" %in% names(formals(renv::restore)))
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  make <- function(pkg) list(Package = pkg, Version = "2.0.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = fx$new)),
               Packages = list(dcUp = make("dcUp"), dcSkipped = make("dcSkipped"), dcWant = make("dcWant")))
  lock$Packages$dcWant$Requirements <- "dcSkipped"
  archive <- file.path(dirname(fx$newer), "..", "..", "..", "new", "src", "contrib", "dcUp_2.0.0.tar.gz")
  sha <- .policy_sha256(archive)
  skip_if(!length(sha) || is.na(sha), "SHA256 unavailable")
  policy <- list(limit = "minor", skip = "dcSkipped",
                 pins = list(dcUp = list(exact = TRUE, sha256 = sha)))
  rules <- .policy_validate_pins(policy, lock, sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, rules$skip, sb$root)
  expect_true("dcSkipped" %in% plan$blocked)
  review <- .update_review(lock$Packages, list(library = sb$library, repos = c(CRAN = fx$new)),
                           character(), character())
  expect_match(review$policy_failures$dcWant, "dcSkipped")
  report <- .provision_begin("restore", names(lock$Packages), lock$Packages,
                            library = sb$library, use_pak = FALSE)
  run <- .policy_run(lock, sb$library, sb$project, "exact", FALSE, report, skip = rules$skip)
  expect_identical(run$states[["dcUp"]], "exact")
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
  expect_false(dir.exists(file.path(sb$library, "dcSkipped")))
  expect_false(dir.exists(file.path(sb$library, "dcWant")))
  desc <- read.dcf(file.path(sb$library, "dcUp", "DESCRIPTION"))[1L, ]
  expect_identical(unname(desc["RemoteArchiveSHA256"]), sha)
  expect_false(.policy_pin_matches(lock$Packages$dcUp, desc[names(desc) != "RemoteArchiveSHA256"]))

  # The same available major version is eligible only for a required
  # prerequisite under the implicit default, never under an explicit cap.
  lock$Packages$dcSkipped$Version <- "1.0.0"
  attr(lock, "renvvv.upgrades") <- list(dcSkipped = list(
    package = "dcSkipped", client = "dcWant", candidate = "2.0.0", operator = ">=", version = "2.0.0"))
  policy$skip <- character()
  for (explicit in c(FALSE, TRUE)) {
    policy$explicit_limit <- explicit
    options(renvvv.package.policy = .policy_validate_pins(policy, lock, sb$library))
    plan <- .policy_plan(lock, sb$library, "exact_or_newer", FALSE, character(), sb$root)
    expect_identical(plan$records$dcSkipped$Version, if (explicit) "1.0.0" else "2.0.0")
    if (explicit) expect_identical(plan$conflicts$dcWant, "dcSkipped")
  }
})

test_that("the update transaction verifies transitive changes outside the requested roots", {
  skip_on_cran()
  sb <- .recovery_sandbox()
  fx <- .recovery_update_fixture()
  repos <- c(CRAN = fx$new)
  stage <- file.path(sb$root, "candidate")
  dir.create(stage)
  utils::install.packages(c("dcSkipped", "dcWant", "dcUp"), repos = repos,
                          lib = stage, type = "source", quiet = TRUE)
  pkgs <- c("dcSkipped", "dcWant", "dcUp")
  records <- stats::setNames(lapply(pkgs, function(pkg) {
    list(Package = pkg, Source = "Repository", Repository = "CRAN", Version = "1.0.0")
  }), pkgs)
  policy <- list(limit = "major", limits = c(dcSkipped = "patch"))
  rules <- .policy_validate_pins(policy, list(Packages = records), sb$library)
  old <- options(renvvv.package.policy = rules)
  on.exit(options(old))
  # Simulate an upstream solution that moved an unrequested dependency.
  testthat::local_mocked_bindings(update = function(packages, library, ...) {
    stopifnot(all(file.copy(file.path(stage, pkgs), library[1L], recursive = TRUE)))
  }, .package = "renv")
  roots <- c("dcWant", "dcUp")
  report <- .provision_begin("update", pkgs, records, library = sb$library, use_pak = FALSE)
  suppressWarnings(.recovery_update(roots, list(selected = "native"), 0L, sb$library,
                                    list(project = sb$project, repos = repos), report, records))
  expect_match(report$notes$dcSkipped$policy_failure, "movement limit")
  expect_false(dir.exists(file.path(sb$library, "dcSkipped")))
  expect_false(dir.exists(file.path(sb$library, "dcWant")))
  expect_identical(.recovery_run_fixture(sb$library, "dcUp"), "2.0.0")
})
