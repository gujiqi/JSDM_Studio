args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)

if (identical(args[1L], "inspect")) {
  dir <- args[2L]
  link <- args[3L]
  read_matrix <- function(rel) as.matrix(read.csv(file.path(dir, rel), row.names = 1L, check.names = FALSE))
  cfg <- yaml::read_yaml(file.path(dir, "truth", "data_generation_config.yml"))
  stopifnot(identical(cfg$generating_structure, args[4L]), identical(cfg$occurrence_link, link))
  eta <- read_matrix("truth/latent_occurrence.csv")
  probability <- read_matrix("truth/occurrence_probability.csv")
  link_fn <- if (identical(link, "probit")) pnorm else plogis
  expected <- pmin(pmax(link_fn(eta), 0.02), 0.98)
  stopifnot(identical(dimnames(eta), dimnames(probability)))
  probability_error <- max(abs(probability - expected))
  stopifnot(probability_error < 2.1e-5)
  states <- read_matrix("Y_occurrence.csv")
  det <- read_matrix("spOccupancy_y_detection.csv")
  stopifnot(identical(rownames(states), rownames(det)), ncol(det) == ncol(states) * cfg$n_visits,
            all(det %in% c(0, 1)), any(det == 1L))
  for (j in seq_len(ncol(states))) {
    visits <- (j - 1L) * cfg$n_visits + seq_len(cfg$n_visits)
    stopifnot(all(det[states[, j] == 0L, visits, drop = FALSE] == 0L))
  }
  cat(jsonlite::toJSON(list(link = link, maxProbabilityRoundingError = probability_error,
                            detectionColumns = ncol(det), noDetectionsWhenAbsent = TRUE), auto_unbox = TRUE))
} else {
  stopifnot(identical(args[1L], "fixtures"))
  stage <- args[2L]
  target <- file.path(stage, "qa-structure-zips")
  if (!dir.exists(target)) dir.create(target)
  stopifnot(dir.exists(target))
  demo <- file.path(stage, "examples", "universal_benchmark")
  source(file.path(stage, "R", "benchmark_input_contract.R"))
  required <- benchmark_required_files()
  copy <- tempfile("benchmark-summary-fixture-")
  dir.create(copy)
  dir.create(file.path(copy, "truth"))
  stopifnot(all(file.copy(file.path(demo, required), file.path(copy, required))))
  meta <- file.path(copy, "truth", "data_generation_config.yml")
  cfg <- yaml::read_yaml(meta)
  cfg$generating_structure <- "study_structure_v3"
  cfg$native_package_simulation <- NULL
  yaml::write_yaml(cfg, meta)
  make_zip <- function(name) {
    out <- file.path(target, name)
    zip::zipr(out, required, root = copy, include_directories = FALSE, mode = "mirror")
    stopifnot(setequal(zip::zip_list(out)$filename, required))
  }
  make_zip("unknown-structure.zip")
  cfg$generating_structure <- NULL
  yaml::write_yaml(cfg, meta)
  make_zip("missing-structure.zip")
  writeLines("legacy_metadata", meta)
  make_zip("nonmapping-metadata.zip")
  cat("Prepared three complete ZIPs with different metadata branches.")
}
