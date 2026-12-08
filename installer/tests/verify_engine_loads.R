args <- commandArgs(trailingOnly = TRUE)
report_path <- if (length(args)) args[[1]] else "engine_load_audit.csv"

shared_python <- file.path(Sys.getenv("LOCALAPPDATA"), "JSDMStudio", "hmschpc-python310", "Scripts", "python.exe")
if (file.exists(shared_python)) {
  Sys.setenv(RETICULATE_PYTHON = normalizePath(shared_python, winslash = "/", mustWork = FALSE))
}

packages <- c("Hmsc", "jSDM", "gjam", "spOccupancy", "sjSDM", "boral", "rjags", "R2jags", "reticulate")
status <- vapply(packages, function(package) {
  tryCatch({
    suppressWarnings(suppressPackageStartupMessages(library(package, character.only = TRUE)))
    "OK"
  }, error = function(error) {
    paste0("FAIL: ", conditionMessage(error))
  })
}, character(1))

sjSDM_backend_status <- tryCatch({
  if (!file.exists(shared_python)) stop("JSDM Studio shared Python environment is missing")
  if (!isTRUE(sjSDM::is_torch_available())) stop("sjSDM cannot import PyTorch from RETICULATE_PYTHON")
  reticulate::py_run_string("import torch, torch_optimizer, pyro, madgrad")
  "OK"
}, error = function(error) {
  paste0("FAIL: ", conditionMessage(error))
})

result <- rbind(
  data.frame(package = names(status), status = unname(status), stringsAsFactors = FALSE),
  data.frame(package = "sjSDM reticulate/PyTorch CPU backend", status = sjSDM_backend_status, stringsAsFactors = FALSE)
)
write.csv(result, report_path, row.names = FALSE)

if (any(result$status != "OK")) {
  print(result)
  quit(status = 1)
}

cat("R_ENGINE_LOAD_AND_SJSDM_BACKEND_OK\n")
