args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
master <- args[1L]
engine_file <- function(engine, file) file.path(master, "03_engine_outputs", engine, file)

plot_error <- function(draw) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  tryCatch({ draw(); NULL }, error = conditionMessage)
}

model_fit <- list.files(engine_file("Hmsc", "models"), pattern = "^MF_.*[.]Rdata$", full.names = TRUE)
stopifnot(length(model_fit) == 1L)
metrics <- new.env(parent = emptyenv())
load(model_fit, envir = metrics)
shared <- setNames(lapply(seq_along(metrics$MF), function(i) {
  intersect(names(metrics$MF[[i]]), names(metrics$MFCV[[i]]))
}), names(metrics$MF))

loadNamespace("boral")
fit <- readRDS(engine_file("boral", "models/boral_model.rds"))
covariates <- colnames(fit$X)
stopifnot(length(covariates) > 0L)
boral <- list(
  coefficients = plot_error(function() boral::coefsplot(fit)),
  coefficientsDocumentedCall = lapply(covariates, function(name) plot_error(function() boral::coefsplot(name, fit))),
  covariates = covariates,
  residualDiagnostics = plot_error(function() plot(fit))
)
importance <- readRDS(engine_file("sjSDM", "importance/importance.rds"))
sjSDM <- list(importancePlot = plot_error(function() plot(importance)),
              components = lapply(importance, function(x) list(class = class(x), dimensions = dim(x), length = length(x))))
jsonlite::write_json(list(scope = "Read-only plot failure reproduction using previously fitted objects. No plot fix or localization acceptance.",
    Hmsc = list(inSampleMetrics = lapply(metrics$MF, names), crossValidatedMetrics = lapply(metrics$MFCV, names),
                comparableMetrics = shared),
    boral = boral, sjSDM = sjSDM),
  args[2L], auto_unbox = TRUE, pretty = TRUE)
cat("Recorded native plot failures and available result components.\n")
