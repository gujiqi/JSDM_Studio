# The runner, ZIP importer and visible input inventory share the same contract.
benchmark_input_contract <- function() {
  data.frame(
    File = c("Y_occurrence.csv", "Y_count.csv", "Y_normal.csv", "XData.csv", "traits.csv",
      "studyDesign.csv", "coordinates.csv", "phylogeny.nwk", "taxonomy.csv",
      "newdata.csv", "newcoords.csv", "folds.csv", "trial.size.csv", "offset.csv",
      "row.ids.csv", "ranef.ids.csv", "distmat.csv", "spOccupancy_y_detection.csv",
      "occ.covs.csv", "det.covs.csv", paste0("truth/", c("latent_occurrence.csv",
        "occurrence_probability.csv", "true_environment_effects.csv",
        "true_species_associations.csv", "true_predictions.csv",
        "derived_phylogeny_correlation_reference.csv", "data_generation_config.yml",
        "data_generation_script.R"))),
    Role = c("Presence/absence response matrix", "Count response matrix", "Continuous response matrix",
      "Environmental predictors", "Species traits", "Training design for random effects",
      "Spatial coordinates", "Newick phylogenetic tree", "Taxonomic rank table",
      "Prediction covariates", "Coordinates for prediction", "Cross-validation fold assignments",
      "Number of binomial trials", "Offset matrix", "Row-effect grouping identifiers",
      "Grouping identifiers for response-specific random intercepts",
      "Distance matrix", "Repeated detection and non-detection records", "Occupancy covariates",
      "Detection covariates", "Simulated latent occurrence states", "Simulated occurrence probabilities",
      "True environmental effects", "True residual associations between species",
      "True occurrence probabilities at prediction sites",
      "Derived phylogenetic correlation reference", "Simulation generation metadata",
      "Simulation data generation script"),
    stringsAsFactors = FALSE
  )
}

benchmark_required_files <- function() benchmark_input_contract()$File
