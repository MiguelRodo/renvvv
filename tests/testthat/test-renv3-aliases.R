test_that("both public spellings export the same function and defaults", {
  operations <- c(
    "cache_list", "cache_purge", "init", "install", "policy", "prewarm", "providers",
    "provision", "provisioner", "restore", "restore_and_update", "setup", "snapshot", "status", "unify", "update",
    "upgrade"
  )
  for (operation in operations) {
    primary <- getExportedValue("renvvv", paste0("renv3_", operation))
    alias <- getExportedValue("renvvv", paste0("renvvv_", operation))
    expect_identical(primary, alias, info = operation)
  }
})
