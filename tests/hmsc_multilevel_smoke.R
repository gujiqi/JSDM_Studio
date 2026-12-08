args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 1L)
env <- new.env()
source("app.R", local = env)
suppressPackageStartupMessages(library(Hmsc))
runner <- new.env()
source("workflow_scripts/universal_benchmark_runner.R", local = runner)

set.seed(18L)
ids <- sprintf("site_%02d", 1:24)
y <- as.data.frame(matrix(rbinom(24 * 4, 1L, 0.55), 24L, 4L,
                         dimnames = list(ids, paste0("species_", 1:4))))
x <- data.frame(moisture = rnorm(24), row.names = ids)
study <- data.frame(plot = rep(paste0("p", 1:6), each = 4L),
                    year = rep(c("2016", "2017", "2018"), 8L), row.names = ids)
coord <- data.frame(longitude = seq(23, 27, length.out = 24), latitude = seq(61, 64, length.out = 24),
                    row.names = ids)
new_ids <- c("new_a", "new_b", "new_c")
new_x <- data.frame(moisture = c(-.4, 0, .4), row.names = new_ids)
new_study <- data.frame(plot = c("p2", "p1", "p_new"), year = c("2016", "2018", "2019"),
                        row.names = rev(new_ids))
new_coord <- data.frame(longitude = c(23.5, 25, 28), latitude = c(62, 63, 64.1), row.names = new_ids)

cfg <- runner$hmsc_cfg(list(hmsc_samples = 20L, hmsc_transient = 25L, hmsc_nChains = 2L))
cfg$model$XFormula <- "~ moisture"
cfg$model$use_traits <- cfg$model$use_phylogeny <- FALSE
cfg$model$random_mode <- "spatial_full"
cfg$model$longlat <- TRUE
cfg$model$lon_col <- "longitude"
cfg$model$lat_col <- "latitude"
cfg$model$additional_random_levels <- c("plot", "year")

made <- env$hmsc_build_random_level(as.matrix(y), study[rev(ids), ], coord, cfg)
stopifnot(identical(names(made$ranLevels), c("spatial_unit", "plot", "year")),
          identical(as.character(made$studyDesign$plot), study$plot),
          inherits(made$ranLevels$spatial_unit$s, "SpatialPoints"))
bad <- cfg
bad$model$additional_random_levels <- c("plot", "plot")
stopifnot(grepl("distinct", tryCatch(env$hmsc_build_random_level(as.matrix(y), study, coord, bad),
                                     error = conditionMessage)))
stopifnot(!env$validate_hmsc(y, x, study = study, additional_random_levels = c("plot", "bogus"))$ok)
stopifnot(!env$validate_hmsc(y, x, study = study, newdata = new_x,
                            additional_random_levels = "plot")$ok)
out <- tempfile("hmsc_multilevel_")
dir.create(out)
fit <- env$run_hmsc_s1s7_pipeline(out, cfg, y, x, studyDesign = study, coord = coord,
                                  newdata = new_x, newStudyDesign = new_study, newcoord = new_coord)
stopifnot(fit$status == "fitted")
csv <- file.path(out, "predictions", "newdata_predicted_mean_main.csv")
before <- read.csv(csv, row.names = 1)
stopifnot(identical(rownames(before), new_ids), all(is.finite(as.matrix(before))))
stopifnot(file.rename(csv, file.path(out, "original_predictions.csv")))
replay <- file.path(out, "reproducible_script", "run_this_HMSC_analysis.R")
exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
status <- system2(exe, shQuote(replay), stdout = file.path(out, "roundtrip.log"),
                  stderr = file.path(out, "roundtrip.err"))
cat("HMSC_TEST_OUT=", out, "\n", sep = "")
if (status != 0L || !file.exists(csv)) stop(paste(c("Replay prediction CSV not verified.",
  readLines(file.path(out, "roundtrip.err"))), collapse = "\n"))
after <- read.csv(csv, row.names = 1)
stopifnot(isTRUE(all.equal(before, after, tolerance = 1e-10)),
          identical(read.csv(file.path(out, "tables", "S1_random_level_summary.csv"))$random_level,
                    c("spatial_unit", "plot", "year")))
if (length(args)) {
  jsonlite::write_json(list(
    scope = "Short-chain regression fit and standalone replay, not inference or convergence",
    packageVersion = as.character(utils::packageVersion("Hmsc")),
    formula = cfg$model$XFormula, spatialMethod = cfg$model$random_mode,
    randomLevels = names(made$ranLevels), predictionSites = rownames(after),
    responseColumns = names(after), predictionsFinite = all(is.finite(as.matrix(after))),
    fitStatus = fit$status, replayEqual = TRUE
  ), args[[1L]], pretty = TRUE, auto_unbox = TRUE)
}
cat("HMSC_MULTILEVEL_REPLAY_OK\n")
