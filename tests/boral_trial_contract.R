args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
baseline <- args[[1L]]
report <- args[[2L]]
if (.Platform$OS.type == "windows") {
  Sys.setenv(JAGS_HOME = file.path(getwd(), "runtimes", "JAGS-4.3.2"))
  .libPaths(R.home("library"), include.site = FALSE)
}
invisible(source("app.R", local = TRUE))

scratch <- tempfile("boral-trial-contract-")
dir.create(scratch)
prior <- file.path(scratch, "baseline")
replay <- file.path(scratch, "current")
dir.create(prior)
dir.create(replay)
old <- new.env()
sys.source(file.path(baseline, "R", "boral_adapter.R"), envir = old)
old_script <- old$write_boral_reproducible_script(prior)
new_script <- write_boral_reproducible_script(replay)
lhs <- function(expr) {
  if (is.call(expr) && identical(expr[[1L]], as.name("<-")) && is.name(expr[[2L]]))
    as.character(expr[[2L]]) else ""
}
old_exprs <- as.list(parse(old_script, keep.source = FALSE))
new_exprs <- as.list(parse(new_script, keep.source = FALSE))
changed_inputs <- c("safe_csv", "numeric_matrix", "parse_trial_size", "boral_read_csv", "boral_numeric_matrix",
                    "boral_parse_trial_size", "trials_raw", "trial_response_names")
omit_input_helpers <- function(exprs) Filter(function(x) !lhs(x) %in% changed_inputs, exprs)
stopifnot(identical(omit_input_helpers(old_exprs), omit_input_helpers(new_exprs)))
old_helpers <- c("safe_csv", "numeric_matrix", "parse_trial_size")
new_helpers <- c(old_helpers, "boral_read_csv", "boral_numeric_matrix", "boral_parse_trial_size")
invisible(lapply(Filter(function(x) lhs(x) %in% old_helpers, old_exprs), eval, envir = old))
embedded <- new.env()
invisible(lapply(Filter(function(x) lhs(x) %in% new_helpers, new_exprs), eval, envir = embedded))
stopifnot(identical(body(embedded$boral_parse_trial_size), body(boral_parse_trial_size)),
          identical(body(embedded$boral_read_csv), body(boral_read_csv)))
old_check <- Filter(function(x) lhs(x) == "validate_boral",
                    as.list(parse(file.path(baseline, "app.R"), keep.source = FALSE)))
stopifnot(length(old_check) == 1L)
invisible(eval(old_check[[1L]], envir = old))

inputs <- file.path(replay, "inputs")
dir.create(inputs)
trial_file <- file.path(inputs, "trial.size.csv")
y <- data.frame(X = rep(c(0L, 1L, 0L, 1L), 3), "Home field" = rep(c(1L, 5L, 0L, 4L), 3),
                check.names = FALSE)
writeLines(c("X,Home field", "1,5"), trial_file)
parse_trial <- function(path) boral_parse_trial_size(boral_read_csv(path, colnames(y)), 1, ncol(y))
stopifnot(!old$validate_boral(y, family = "binomial", trial.size = 1, n.thin = 20)$ok,
          identical(old$parse_trial_size(old$safe_csv(trial_file), 1, ncol(y)), 5),
          identical(parse_trial(trial_file), c(1, 5)),
          identical(embedded$parse_trial_size(embedded$safe_csv(trial_file, colnames(y)), 1, ncol(y)), c(1, 5)),
          validate_boral(y, family = "binomial", trial.size = 1, n.thin = 20, trial_size_file = trial_file)$ok)

other <- file.path(scratch, "other.csv")
for (lines in list(c("trials", "1", "5"), c(",X,Home field", "1,1,5"),
                   c("X,Home field", "1,5", "1,5"))) {
  writeLines(lines, other)
  stopifnot(identical(parse_trial(other), c(1, 5)))
}
writeLines(c("X,Home field", "0,5"), other)
mixed <- y
mixed$X[1L] <- 8
stopifnot(validate_boral(mixed, family_text = "poisson,binomial", trial.size = 1,
                         n.thin = 20, trial_size_file = other)$ok,
          !validate_boral(mixed, family = "binomial", trial.size = 1,
                          n.thin = 20, trial_size_file = other)$ok)
writeLines(c("X,Home field", "1,1000000"), other)
large <- y
large[1L, 2L] <- 1000001
stopifnot(!validate_boral(large, family = "binomial", trial_size_file = other)$ok)
cat("BASELINE_REPRODUCED reader discarded first denominator 1; prior precheck used scalar 1\n")

write.csv(y, file.path(inputs, "Y.csv"), row.names = FALSE)
write.csv(data.frame(vegetation = seq(-1, 1, length.out = nrow(y))), file.path(inputs, "XData.csv"), row.names = FALSE)
yaml::write_yaml(list(
  model = list(family = "binomial", trial.size = 1, formula.X = "~ vegetation",
               lv.control = list(num.lv = 0, type = "independent"), do.fit = TRUE),
  mcmc_prior = list(n.burnin = 60, n.iteration = 120, n.thin = 2, save_mcmc_samples = FALSE),
  diagnostics_outputs = list(summary = FALSE, tidyboral = FALSE, predict = FALSE),
  outputs = list(save_model = TRUE)
), file.path(replay, "used_config.yml"))
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
log <- system2(rscript, c("--vanilla", shQuote(new_script)), stdout = TRUE, stderr = TRUE)
status_path <- file.path(replay, "diagnostics", "engine_status.json")
status <- if (file.exists(status_path)) jsonlite::read_json(status_path, simplifyVector = TRUE)
if (!is.null(attr(log, "status")) || !identical(status$status, "fitted"))
  stop(paste(c(log, status$errors), collapse = "\n"), call. = FALSE)
table <- read.csv(file.path(replay, "tables", "family_trial_size.csv"), check.names = FALSE)
stopifnot(identical(table$response, colnames(y)),
          identical(as.numeric(table$trial_size), c(1, 5)),
          identical(table$family, rep("binomial", 2L)),
          file.exists(file.path(replay, "models", "boral_model.rds")))
jsonlite::write_json(list(
  baseline_scalar_mismatch_reproduced = TRUE, baseline_first_trial_discard_reproduced = TRUE,
  unchanged_script_expressions_excluding_input_helpers = length(omit_input_helpers(new_exprs)),
  formats = c("one row", "one column", "R row-name column", "constant value per column"),
  mixed_family_precheck = TRUE, fit_status = status$status, package_version = as.character(utils::packageVersion("boral")),
  response = table$response, trial_size = table$trial_size, saved_model = TRUE
), report, pretty = TRUE, auto_unbox = TRUE)
cat("BORAL_TRIAL_CONTRACT_OK: standalone script fitted with original columns and trial.size 1,5\n")
