args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 1:2, length(args) == 1L || identical(args[2L], "--numeric-looking-ids"))
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
studio <- new.env()
invisible(source("app.R", local = studio))
runner <- new.env()
invisible(source("workflow_scripts/universal_benchmark_runner.R", local = runner))

scratch <- tempfile("hmsc-upload-prediction-")
dir.create(scratch)
write_fixture <- function(name, data) {
  path <- file.path(scratch, name)
  write.csv(data, path, row.names = FALSE)
  path
}
set.seed(19L)
sites <- sprintf("training_%02d", 1:18)
y_table <- data.frame(site_id = sites, "Home sp" = rbinom(18L, 1L, .55),
                       stream_sp = rbinom(18L, 1L, .6), check.names = FALSE)
x_table <- data.frame(site_id = sites, elevation = seq(12, 45, length.out = length(sites)))
coord_table <- data.frame(site_id = sites, longitude = seq(23, 27, length.out = length(sites)),
                          latitude = seq(61, 64, length.out = length(sites)))
pred_ids <- if (length(args) == 2L) c("001", "1") else c("future_b", "future_a")
newcoord_table <- data.frame(site_id = rev(pred_ids), longitude = c(24.1, 25.2), latitude = c(62.1, 62.7))
y <- studio$read_csv_safe(write_fixture("Y.csv", y_table))
x <- studio$read_csv_safe(write_fixture("XData.csv", x_table))
coord <- studio$hmsc_read_design_csv(write_fixture("coordinates.csv", coord_table[rev(seq_along(sites)), ]))
newcoord <- studio$hmsc_read_design_csv(write_fixture("newcoords.csv", newcoord_table))
nd <- studio$hmsc_read_prediction_csv(write_fixture("newdata.csv", data.frame(site_id = pred_ids)))
check <- function(new, formula = "~ 1", coords = newcoord) {
  studio$validate_hmsc(y, x, coord = coord, newdata = new, newcoord = coords,
                       XFormula = formula, random_mode = "spatial_full")
}
ignored <- "newcoords.csv was uploaded but newdata.csv is missing; it will be ignored."
no_data <- check(NULL)
with_data <- check(nd)
stopifnot(ignored %in% no_data$messages, with_data$ok, !ignored %in% with_data$messages,
          !check(nd, "~ elevation")$ok, !check(nd, coords = NULL)$ok)
normalized <- studio$hmsc_prepare_prediction_xdata(nd, x, "~ 1")
stopifnot(identical(normalized$site_ids, pred_ids), ncol(normalized$XData) == 0L,
          identical(rownames(studio$hmsc_align_rows(newcoord, pred_ids, "newcoords.csv")), pred_ids))

cfg <- runner$hmsc_cfg(list(hmsc_samples = 8L, hmsc_transient = 12L, hmsc_nChains = 2L))
cfg$model$XFormula <- "~ 1"
cfg$model$use_traits <- cfg$model$use_phylogeny <- FALSE
cfg$model$random_mode <- "spatial_full"
cfg$model$longlat <- TRUE
cfg$model$lon_col <- "longitude"
cfg$model$lat_col <- "latitude"
plot_env <- new.env(parent = studio)
recorded_xy <- list()
plot_env$plot <- function(x, y, ...) {
  recorded_xy[[length(recorded_xy) + 1L]] <<- unname(cbind(x, y))
  graphics::plot(x, y, ...)
}
mean_plot <- studio$hmsc_plot_newdata_spatial_prediction
score_plot <- studio$hmsc_plot_newdata_spatial_score
environment(mean_plot) <- environment(score_plot) <- plot_env
grDevices::pdf(file.path(scratch, "spatial-plot-check.pdf"))
stopifnot(mean_plot(matrix(c(.2, .5, .4, .7), nrow = 2L), newcoord, cfg, pred_ids),
          score_plot(c(.2, .5), newcoord, cfg, pred_ids))
invisible(grDevices::dev.off())
expected_xy <- unname(as.matrix(newcoord_table[match(pred_ids, newcoord_table$site_id), c("longitude", "latitude")]))
stopifnot(length(recorded_xy) == 2L, all(vapply(recorded_xy, identical, logical(1L), expected_xy)))

out <- file.path(scratch, "fitted")
dir.create(out)
fit <- studio$run_hmsc_s1s7_pipeline(out, cfg, y, x, coord = coord, newdata = nd, newcoord = newcoord)
if (fit$status != "fitted") stop(paste(c(fit$errors, fit$warnings), collapse = "\n"))
file <- file.path(out, "predictions", "newdata_predicted_mean_main.csv")
if (!file.exists(file)) stop(paste(c("Missing prediction CSV.", fit$warnings), collapse = "\n"))
before <- read.csv(file, row.names = 1, check.names = FALSE, colClasses = c("character", "numeric", "numeric"))
stopifnot(identical(rownames(before), pred_ids), identical(names(before), names(y)),
          all(is.finite(as.matrix(before))), all(as.matrix(before) >= 0 & as.matrix(before) <= 1))
stopifnot(file.rename(file, file.path(scratch, "original_predictions.csv")))

replay <- file.path(out, "reproducible_script", "run_this_HMSC_analysis.R")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
log <- system2(rscript, c("--vanilla", shQuote(replay)), stdout = TRUE, stderr = TRUE)
if (!is.null(attr(log, "status")) || !file.exists(file)) stop(paste(c(log, "Replay prediction CSV not verified."), collapse = "\n"))
after <- read.csv(file, row.names = 1, check.names = FALSE, colClasses = c("character", "numeric", "numeric"))
comparison <- all.equal(before, after, tolerance = 1e-10)
if (!isTRUE(comparison)) {
  print(list(expected = before, replay = after, difference = comparison))
  stop("Replay prediction output differs.")
}
s7 <- as.list(parse(file.path(out, "workflow_scripts", "S7_make_predictions.R"), keep.source = FALSE))
helper <- Filter(function(expr) is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
  identical(expr[[2L]], as.name("prepare_spatial_xy")), s7)
stopifnot(length(helper) == 1L)
replay_env <- new.env(parent = studio)
invisible(eval(helper[[1L]], envir = replay_env))
stopifnot(identical(unname(replay_env$prepare_spatial_xy(newcoord, pred_ids, "longitude", "latitude")), expected_xy))
jsonlite::write_json(list(
  scope = "Short-chain functional fit and standalone replay, not inference or convergence",
  packageVersion = as.character(utils::packageVersion("Hmsc")),
  formula = cfg$model$XFormula, mode = cfg$model$random_mode,
  coordinatesOnlyIgnored = TRUE, missingRequiredPredictorRejected = TRUE,
  missingNewCoordinatesRejected = TRUE, interceptOnlyWithSiteIdsAccepted = TRUE,
  predictorColumns = ncol(normalized$XData), coordinatesInputOrder = rownames(newcoord),
  outputSiteOrder = rownames(after), originalResponseColumns = names(after),
  predictionValues = as.matrix(after), fitStatus = fit$status, standaloneReplayEqual = TRUE,
  coordinateOrderVerifiedInApplicationPlots = TRUE, coordinateOrderVerifiedInGeneratedPlotHelper = TRUE
), args[[1L]], pretty = TRUE, auto_unbox = TRUE)
cat("HMSC_UPLOAD_PREDICTION_OK: Spatial Full intercept-only CSV and standalone replay\n")
