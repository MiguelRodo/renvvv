# Expand from changed inputs to their unresolved dependents only. In particular,
# a failed source build alone is never a reason to rerun the same command.
.restore_alternatives <- function(plan, previous, unresolved) {
  changed <- Filter(function(pkg) {
    rec <- plan$records[[pkg]]
    !identical(rec$Version, plan$requested[[pkg]]$Version)
  }, unresolved)
  if (!length(changed)) return(NULL)
  retry <- Filter(function(pkg) {
    pkg %in% changed || length(intersect(previous$closures[[pkg]], changed)) > 0L
  }, unresolved)
  cli::cli_alert_info("Trying compatible newer versions for {.pkg {changed}}.")
  plan$blocked <- union(plan$blocked, setdiff(names(plan$records), c(retry, names(plan$reuse))))
  plan
}

.restore_keep_exact <- function(run, initial) {
  if (identical(run, initial)) return(initial)
  exact <- names(initial$states)[initial$states == "exact"]
  run$states[exact] <- initial$states[exact]
  run$rows[exact] <- initial$rows[exact]
  if (length(initial$acquisition)) {
    run$acquisition[exact] <- initial$acquisition[exact]
    run$origin[exact] <- initial$origin[exact]
  }
  run$source_failures <- union(run$source_failures,
    intersect(initial$source_failures, names(run$states)[run$states == "missing"]))
  run
}
