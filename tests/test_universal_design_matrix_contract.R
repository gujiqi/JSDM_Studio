args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Pass a completed universal_design_matrix directory")
dir <- args[[1]]
status <- read.csv(file.path(dir, "design_matrix_status.csv"), check.names = FALSE)
recovery <- read.csv(file.path(dir, "design_matrix_recovery.csv"), check.names = FALSE)
engines <- c("Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "sjSDM", "boral")
structures <- c("probit_latent", "logit_occupancy_detection")
stopifnot(nrow(status) == length(engines) * length(structures))
stopifnot(nrow(recovery) == nrow(status))
stopifnot(setequal(status$engine, engines), setequal(status$generating_structure, structures))
stopifnot(all(status$status == "fitted"))
stopifnot(all(file.exists(status$zip)), all(file.info(status$zip)$size > 0))
stopifnot(all(file.exists(status$master_zip)), all(file.info(status$master_zip)$size > 0))

probability_scales <- c("occurrence_probability", "occupancy_probability", "PA_observation_probability")
for (i in seq_len(nrow(status))) {
  d <- status$output_folder[[i]]
  p <- file.path(d, "standard", "predictions_site_species.csv")
  stopifnot(file.exists(p))
  pred <- read.csv(p, check.names = FALSE)
  valid <- pred$prediction_scale %in% probability_scales & is.finite(pred$predicted)
  stopifnot(any(valid))
  stopifnot(all(pred$predicted[valid] >= 0 & pred$predicted[valid] <= 1))
  stopifnot(all(pred$species[valid] %in% sprintf("sp_%02d", seq_len(10))))
  stopifnot(is.finite(recovery$in_sample_probability_rmse[[i]]))
  stopifnot(recovery$in_sample_probability_rmse[[i]] >= 0 &&
            recovery$in_sample_probability_rmse[[i]] <= 1)
  stopifnot(recovery$n_training_site_predictions[[i]] > 0)
  if (status$engine[[i]] == "spOccupancy") {
    effects <- read.csv(file.path(d, "standard", "effects_species_environment.csv"),
                        check.names = FALSE)
    detection <- read.csv(file.path(d, "standard", "detection_effects.csv"),
                          check.names = FALSE)
    stopifnot(all(effects$species %in% sprintf("sp_%02d", seq_len(10))))
    stopifnot(all(effects$predictor %in% c("pH", "moisture", "substrate_sand",
                                             "substrate_loam", "substrate_rock")))
    stopifnot(all(detection$effect_type == "detection"))
    stopifnot(all(detection$species %in% sprintf("sp_%02d", seq_len(10))))
    stopifnot(is.finite(recovery$effect_direction_agreement[[i]]))
    master <- file.path(dirname(status$master_zip[[i]]), "master")
    detection_all <- read.csv(file.path(master, "04_unified_standard_results",
                                        "detection_effects_all_models.csv"), check.names = FALSE)
    stopifnot(nrow(detection_all) > 0L, all(detection_all$effect_type == "detection"))
  }
}
cat("DESIGN_MATRIX_CONTRACT_OK", nrow(status), "fitted engine-structure runs\n")
