args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
master <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
engine_dir <- file.path(master, "03_engine_outputs")
expected <- list(
  Hmsc = list(mcmc = c(samples = 12, transient = 20, thin = 1, nChains = 2)),
  "Hmsc-HPC" = list(sampler = c(samples = 12, transient = 20, thin = 1, chains = 1)),
  jSDM = list(mcmc = c(burnin = 40, mcmc = 100, thin = 5)),
  GJAM = list(model = c(ng = 150, burnin = 50)),
  spOccupancy = list(mcmc = c(n.batch = 20, batch.length = 10, n.burn = 40, n.thin = 5, n.chains = 1)),
  sjSDM = list(model = c(iter = 40, sampling = 200, step_size = 25),
              dnn_optimizer = c(learning_rate = 0.01, weight_decay = 0.003),
              regularization_biotic = c(biotic_lambda = 0.005)),
  boral = list(mcmc_prior = c(n.burnin = 100, n.iteration = 300, n.thin = 5))
)
values <- lapply(names(expected), function(engine) {
  config <- yaml::read_yaml(file.path(engine_dir, engine, "used_config.yml"))
  namespaced <- expected[[engine]]
  for (section in names(namespaced)) {
    wanted <- namespaced[[section]]
    actual <- unlist(config[[section]][names(wanted)])
    if (!isTRUE(all.equal(actual, wanted))) {
      stop(engine, " ", section, ": expected ", paste(wanted, collapse = ", "),
           "; got ", paste(actual, collapse = ", "), call. = FALSE)
    }
  }
  namespaced
})
names(values) <- names(expected)
status <- utils::read.csv(file.path(master, "04_unified_standard_results/model_status_matrix.csv"))
stopifnot(setequal(status$engine, names(expected)), all(status$status == "fitted"))
spocc <- utils::read.csv(file.path(engine_dir, "spOccupancy", "tables/model_settings_used.csv"))
stopifnot(spocc$n.samples == values$spOccupancy$mcmc["n.batch"] * values$spOccupancy$mcmc["batch.length"])
jsdm <- utils::read.csv(file.path(engine_dir, "jSDM", "standard/run_summary.csv"))
stopifnot(jsdm$burnin == 40, jsdm$mcmc == 100, jsdm$thin == 5)
jsonlite::write_json(list(
  scope = "Seven actual benchmark fits with short settings. The arguments, persisted settings and selected runtime counts are checked; no statistical adequacy or convergence claim.",
  master = master, fitted = status$engine, settings = values,
  runtimeCounts = list(spOccupancy = list(n.samples = spocc$n.samples), jSDM = jsdm[c("burnin", "mcmc", "thin")])
), args[2L], auto_unbox = TRUE, pretty = TRUE)
