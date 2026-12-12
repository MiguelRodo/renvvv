test_that("empty platform requires an inspected package without native code", {
  desc <- c(Package = "fixture", Version = "1.0", NeedsCompilation = "yes",
            Built = paste0("R ", getRversion(), "; ; today; ", .Platform$OS.type))
  plain <- c("DESCRIPTION", "Meta/package.rds", "R/fixture.rdb")
  expect_false(.policy_built(desc))
  expect_true(.policy_built(desc, plain))
  for (unsafe in c("libs/fixture.so", "lib.dll", "other/code.dylib", "bin/tool", "../outside")) {
    expect_false(.policy_built(desc, c(plain, unsafe)))
  }
  desc["Built"] <- sub("; ;", "; other-platform;", desc["Built"])
  expect_false(.policy_built(desc, plain))
})
