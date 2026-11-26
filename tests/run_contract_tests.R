args <- commandArgs(trailingOnly = TRUE)
test_dir <- if (file.exists("helper_reference_map_fixture.R")) "." else "tests"
source(file.path(test_dir, "helper_reference_map_fixture.R"),
  local = .GlobalEnv)
files <- sort(list.files(test_dir, pattern = "^test_.*[.]R$", full.names = TRUE))
for (file in files) source(file, local = .GlobalEnv)
tests <- sort(ls(.GlobalEnv, pattern = "^test_reference_map_"))
cases <- lapply(tests, function(name) {
  value <- tryCatch(get(name, .GlobalEnv)(), error = identity)
  if (!isTRUE(value)) {
    message <- if (inherits(value, "error")) conditionMessage(value) else
      "Contract did not return TRUE"
    cat("FAIL", name, message, "\n")
    return(list(name = name, status = "failed", message = message))
  }
  cat("PASS", name, "\n")
  list(name = name, status = "passed")
})
failed <- sum(vapply(cases, function(case) case$status == "failed", logical(1)))
counts <- list(discovered = length(tests), executed = length(cases),
  passed = length(cases) - failed, skipped = 0L, failed = failed)
cat(sprintf("RESULT discovered=%d executed=%d passed=%d skipped=%d failed=%d\n",
  counts$discovered, counts$executed, counts$passed, counts$skipped, counts$failed))
if (length(args) >= 2L)
  saveRDS(list(sdk_version = "1.0.0", counts = counts, cases = cases), args[[2L]])
if (failed) quit(status = 1L)
