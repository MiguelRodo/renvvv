test_that("native discovery filters each index once without losing candidates or priority", {
  sb <- .recovery_sandbox()
  url <- .recovery_file_url(sb$root)
  package <- function(pkg) list(Package = pkg, Version = "1.0", Source = "Repository", Repository = "CRAN")
  lock <- list(R = list(Repositories = list(CRAN = url)),
               Packages = list(client = package("client"), helper = package("helper")))
  index <- cbind(Package = c("unused", "client", "client", "helper"), Version = c("1.0", "2.0", "1.0", "1.0"))
  providers <- data.frame(name = c("first", "second"), origin = url, selected = TRUE)
  fetches <- 0L
  attempts <- character()
  old <- options(renvvv.providers = function() {
    fetches <<- fetches + 1L
    list(providers = providers, indexes = list(first = index, second = index))
  }, renvvv.provider.type = NULL)
  on.exit(options(old))
  binary <- .policy_binary
  local_mocked_bindings(
    .policy_binary = function(record, origin, providers, ...) {
      for (rows in providers$indexes) expect_identical(rows, index[-1L, , drop = FALSE])
      binary(record, origin, providers, ...)
    },
    .policy_archive = function(row, provider, ...) {
      attempts <<- c(attempts, paste(provider$name, row["Package"], row["Version"]))
      NULL
    }
  )
  plan <- function() .policy_plan(lock, sb$library, "exact_or_newer", TRUE, character(), sb$root)
  expect_true(all(plan()$acquisition == "source"))
  expect_identical(fetches, 1L)
  expect_identical(attempts, c("first client 1.0", "second client 1.0",
                               "first client 2.0", "second client 2.0",
                               "first helper 1.0", "second helper 1.0"))
  options(renvvv.provider.type = "source")
  expect_true(all(plan()$acquisition == "source"))
  expect_identical(fetches, 1L)
})
