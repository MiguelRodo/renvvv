test_that("implicit bounds, hard rules and empty selections stay distinct", {
  sb <- .recovery_sandbox()
  p <- sb$project
  defaults <- renv3_policy(p)
  expect_null(defaults$packages)
  expect_false(defaults$explicit_limit)
  expect_identical(defaults$limit, "minor")
  expect_identical(renvvv_policy(p, "update")$limit, "major")
  expect_identical(renv3_policy(p, limit = "minor")$explicit_limit, TRUE)
  policy <- list(packages = "client", exclude = "other", skip = "dataPkg",
                 limits = c(client = "exact"), pins = list(client = list(version = "1.2")))
  run <- renv3_policy(p, policy = policy, strict = TRUE, packages = character(),
                      exclude = character(), skip = "other",
                      pins = list(client = list(sha256 = strrep("A", 64))))
  expect_identical(run$packages, character())
  expect_identical(run$exclude, character())
  expect_identical(run$skip, c("dataPkg", "other"))
  expect_identical(run$limit, "exact")
  expect_identical(run$limits, c(client = "exact"))
  expect_identical(run$pins$client, list(version = "1.2", sha256 = strrep("a", 64)))
  expect_identical(run$sources$pins$client, list(version = "policy", sha256 = "argument"))
  expect_identical(run$sources$limit, "strict")
  expect_identical(list.files(p), character())
})

test_that("project and one-off policies resolve setup phases for two profiles", {
  skip_if_not_installed("jsonlite")
  p <- .recovery_sandbox()$project
  path <- file.path(p, "renvvv.json")
  dir.create(file.path(p, "renv"))
  writeLines("analysis", file.path(p, "renv/profile"))
  old <- Sys.getenv("RENV_PROFILE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("RENV_PROFILE") else Sys.setenv(RENV_PROFILE = old))
  Sys.unsetenv("RENV_PROFILE")
  writeLines('{
    "packages":["common"],
    "pins":{"dataPkg":{"commit":"1234567890123456789012345678901234567890",
      "source":{"Source":"GitHub","RemoteHost":"api.github.com","RemoteUsername":"team","RemoteRepo":"data"}}},
    "operations":{"setup":{"exclude":["helper"]},"update":{"skip":["dataPkg"]}},
    "profiles":{"analysis":{"packages":["client"],"operations":{"update":{"limits":{"client":"patch"}}}},
                "ci":{"operations":{"restore":{"packages":[]}}}}
  }', path)
  before <- tools::md5sum(path)
  restore <- renv3_policy(p, c("setup", "restore"))
  expect_identical(restore$packages, "client")
  expect_identical(restore$exclude, "helper")
  expect_length(restore$skip, 0)
  update <- renv3_policy(p, c("setup", "update"))
  expect_identical(update$skip, "dataPkg")
  expect_identical(update$limits, c(client = "patch"))
  expect_identical(update$sources$limits[["client"]], "renvvv.json.profiles.analysis.operations.update")
  expect_identical(update$pins, restore$pins)
  expect_identical(update$pins$dataPkg$source$RemoteRepo, "data")
  Sys.setenv(RENV_PROFILE = "ci")
  expect_identical(renv3_policy(p)$packages, character())
  expect_identical(renv3_policy(p, "populate")$packages, "common")
  override <- list(profiles = list(ci = list(operations = list(restore = list(packages = "tool")))))
  expect_identical(renv3_policy(p, policy = override)$packages, "tool")
  expect_identical(renv3_policy(p, policy = override, packages = "last")$packages, "last")
  expect_identical(renv3_policy(p, profile = "analysis")$packages, "client")
  expect_identical(tools::md5sum(path), before)
  expect_false(file.exists(file.path(p, "renv.lock")))
})

test_that("hard constraints cannot be silently loosened or contradicted", {
  p <- .recovery_sandbox()$project
  policy <- list(limit = "minor", limits = c(dataPkg = "patch"),
                 pins = list(dataPkg = list(exact = TRUE, version = "1.0")))
  expect_error(renv3_policy(p, policy = policy, limit = "major"), "relax")
  expect_error(renv3_policy(p, policy = policy, strict = TRUE), "strict exact")
  expect_error(renv3_policy(p, strict = TRUE, limits = c(dataPkg = "major")), "strict exact")
  expect_identical(renv3_policy(p, policy = policy, limit = "exact")$limits, c(dataPkg = "patch"))
  for (pin in list(list(exact = FALSE), list(version = "latest"), list(commit = "ab12"),
                   list(sha256 = strrep("g", 64)), list(source = list(Source = "GitHub")),
                   list(source = list(Source = "URL", RemoteUrl = "https://u:p@host/file")),
                   list(commit = strrep("b", 40), source = list(Source = "Repository", Repository = "CRAN")))) {
    expect_error(renv3_policy(p, pins = list(dataPkg = pin)), "pin")
  }
  expect_error(renv3_policy(p, operation = "updat"))
  expect_error(renv3_policy(p, packages = c("ok", NA_character_)))
  expect_error(renv3_policy(p, policy = list(profiles = list(unused = list(typo = "x")))))
  expect_error(renv3_policy(p, policy = list(operations = list(typo = list(skip = "pkg")))))
})

test_that("malformed JSON cannot lose or disclose policy rules", {
  skip_if_not_installed("jsonlite")
  p <- .recovery_sandbox()$project
  for (json in c('{"packages":null}', '{"skip":["a"],"skip":[]}', '[]',
                 '{"pins":{"pkg":{"source":{"Source":"URL","RemoteUrl":"https://example.org/?token=secret"}}}}',
                 '{"oops":"secret"')) {
    writeLines(json, file.path(p, "renvvv.json"))
    error <- tryCatch(renv3_policy(p), error = identity)
    expect_s3_class(error, "error")
    expect_false(grepl("secret", conditionMessage(error)))
  }
})

test_that("specific rules override defaults without discarding other identity fields", {
  skip_if_not_installed("jsonlite")
  p <- .recovery_sandbox()$project
  path <- file.path(p, "renvvv.json")
  writeLines('{
    "limit":"minor", "limits":{"model":"major"},
    "pins":{"dataPkg":{"commit":"locked","source":"locked"},
            "archive":{"sha256":"locked","version":"locked"}}
  }', path)
  saved <- renv3_policy(p, c("setup", "update"))
  expect_identical(saved$limits, c(model = "major"))
  expect_identical(saved$pins$dataPkg, list(commit = "locked", source = "locked"))
  expect_identical(saved$pins$archive, list(sha256 = "locked", version = "locked"))
  expect_identical(renv3_policy(p, strict = TRUE)$limits, c(model = "exact"))
  policy <- list(pins = list(dataPkg = list(commit = strrep("a", 40))), limits = c(model = "patch"))
  once <- renv3_policy(p, "update", policy = policy, limits = c(model = "major"),
                       pins = list(archive = list(version = "2.0")))
  expect_identical(once$sources$limits, list(model = "argument"))
  expect_identical(once$sources$pins$dataPkg, list(commit = "policy", source = "renvvv.json"))
  expect_identical(once$sources$pins$archive, list(sha256 = "renvvv.json", version = "argument"))
  expect_identical(once$pins$dataPkg$commit, strrep("a", 40))
  expect_identical(once$pins$archive$version, "2.0")
  expect_identical(renv3_policy(p, "update")$pins, saved$pins)
  reset <- renv3_policy(p, pins = list(archive = list(exact = TRUE)))
  expect_identical(reset$pins$archive, list(sha256 = "locked", version = "locked", exact = TRUE))
  expect_identical(reset$sources$pins$archive,
                   list(sha256 = "renvvv.json", version = "renvvv.json", exact = "argument"))
  writeLines('{"pins":{"x":{"version":"locked"}},
    "operations":{"update":{"pins":{"x":{"version":"2.0"}}}}}', path)
  expect_error(renv3_policy(p, "update"), "Conflicting")
})

test_that("an exact instruction preserves a saved standalone artifact digest", {
  p <- .recovery_sandbox()$project
  hash <- strrep("a", 64)
  rules <- renv3_policy(p, policy = list(pins = list(demo = list(sha256 = hash))),
                        pins = list(demo = list(exact = TRUE)))
  lock <- list(R = list(Repositories = list(CRAN = "https://repo.example")),
               Packages = list(demo = list(Package = "demo", Version = "1.0",
                                           Source = "Repository", Repository = "CRAN")))
  expect_identical(.policy_validate_pins(rules, lock, NULL)$identities$demo$sha256, hash)
  lock$Packages$demo$SHA256 <- strrep("b", 64)
  expect_error(.policy_validate_pins(rules, lock, NULL), "sha256")
})
