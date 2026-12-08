invisible(source("app.R", local = TRUE))
run <- tempfile("single occupancy test ")
dir.create(file.path(run, "data"), recursive = TRUE)
set.seed(914)
site <- sprintf("site_%02d", 1:32)
Y <- matrix(rbinom(length(site) * 3L, 1L, 0.45), ncol = 3L,
            dimnames = list(site, paste0("visit_", 1:3)))
X <- data.frame(elevation = rnorm(length(site)), row.names = site)
write.csv(Y, file.path(run, "data", "y.csv"))
write.csv(X, file.path(run, "data", "occ.covs.csv"))
yaml::write_yaml(list(model = list(model_type = "PGOcc", occ.formula = "~ elevation", det.formula = "~ 1"),
                      mcmc = list(n.batch = 8L, batch.length = 10L, n.burn = 40L, n.thin = 1L, n.chains = 1L),
                      validation_prediction_outputs = list(ppcOcc = FALSE, waicOcc = FALSE, predict = FALSE)),
                 file.path(run, "used_config.yml"))
write_spoccupancy_reproducible_script(run)
script <- file.path(run, "reproducible_script", "run_this_spOccupancy_analysis.R")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
stopifnot(system2(rscript, c("--vanilla", shQuote(script))) == 0L)
pred <- read.csv(file.path(run, "standard", "predictions_long.csv"))
stopifnot(nrow(pred) == length(site), identical(pred$site_id, site),
          identical(unique(pred$response_id), "occupancy"),
          identical(unique(pred$observed_type), "any_visit_detected"),
          identical(unique(pred$prediction_scale), "occupancy_probability"),
          all(pred$observed == apply(Y, 1, max)),
          all(is.finite(pred$predicted_mean)),
          all(pred$predicted_mean >= 0 & pred$predicted_mean <= 1))
cat("SINGLE_OCCUPANCY_OK:", nrow(pred), "site rows, not visit columns\n")
