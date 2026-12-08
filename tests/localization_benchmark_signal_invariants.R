args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, !dir.exists(args[1L]))
root <- args[1L]
dir.create(root)
exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
defaults <- list(n_sites = 30, n_species = 5, n_visits = 3, seed = 20260601, effect_scale = 1.6,
                 association_strength = 1.65, residual_sd = 1.05, observation_noise_sd = 0.15,
                 allow_large = "true")
run <- function(label, overrides = list()) {
  dir <- file.path(root, label)
  config <- utils::modifyList(defaults, overrides)
  flags <- paste0("--", names(config), "=", unlist(config, use.names = FALSE))
  code <- system2(exe, args = c("--vanilla", "workflow_scripts/universal_benchmark_runner.R",
                               "--action=generate", shQuote(paste0("--target_dir=", dir)), flags))
  stopifnot(code == 0L)
  dir
}
baseline <- run("baseline")
half <- run("half-residual-sd", list(residual_sd = 0.525))
independent <- run("zero-association", list(association_strength = 0))
noisy <- run("more-continuous-noise", list(observation_noise_sd = 0.8))
small <- run("size-cap", list(n_sites = 120, n_species = 12, allow_large = "false"))

covariance <- function(dir) as.matrix(utils::read.csv(file.path(dir, "truth/residual_association_covariance.csv"),
                                                       row.names = 1L, check.names = FALSE))
same <- function(a, b, rel) identical(unname(tools::md5sum(file.path(a, rel))),
                                     unname(tools::md5sum(file.path(b, rel))))
scale_error <- max(abs(covariance(half) - covariance(baseline) / 4))
stopifnot(scale_error < 1e-6, same(baseline, half, "truth/true_species_associations.csv"))
off_diagonal <- function(x) x[row(x) != col(x)]
stopifnot(max(abs(off_diagonal(covariance(independent)))) < 1e-6)
stopifnot(same(baseline, noisy, "Y_occurrence.csv"), same(baseline, noisy, "Y_count.csv"),
          !same(baseline, noisy, "Y_normal.csv"))
capped <- utils::read.csv(file.path(small, "Y_occurrence.csv"), row.names = 1L)
stopifnot(nrow(capped) == 40L, ncol(capped) == 8L)
jsonlite::write_json(list(
  scope = "Source-behavior inventory for later copy review; actual generator runs in isolated QA, not fitted results or UI acceptance.",
  root = root, seed = defaults$seed,
  residualSD = list(reference = 1.05, half = 0.525, covarianceScale = 0.25,
                    maxCsvRoundingError = scale_error, correlationUnchanged = TRUE),
  associationAtZero = "Zero off-diagonal residual covariances",
  observationNoise = list(occurrenceUnchanged = TRUE, countsUnchanged = TRUE, continuousChanged = TRUE),
  sizeCap = list(requestedSites = 120, requestedSpecies = 12, generatedSites = 40, generatedSpecies = 8)
), args[2L], auto_unbox = TRUE, pretty = TRUE)
