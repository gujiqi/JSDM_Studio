args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L, !dir.exists(args[3L]))
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
root <- args[3L]
dir.create(root, recursive = TRUE)
runner <- new.env()
sys.source("workflow_scripts/universal_benchmark_runner.R", envir = runner)

hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
snapshot <- function(master) {
  dirs <- c("01_benchmark_inputs", "03_engine_outputs", "08_reproducible_scripts", "09_configs")
  files <- unlist(lapply(file.path(master, dirs), list.files, recursive = TRUE, full.names = TRUE))
  setNames(vapply(files, hash, ""), substring(files, nchar(master) + 2L))
}

checked <- Map(function(source, code) {
  stopifnot(dir.exists(source))
  destination <- file.path(root, code)
  dir.create(destination)
  stopifnot(file.copy(source, destination, recursive = TRUE))
  dest <- file.path(destination, basename(source))
  before <- snapshot(dest)
  stopifnot(length(before) > 100L, identical(before, snapshot(source)))
  config <- yaml::read_yaml(file.path(dest, "01_benchmark_inputs/truth/data_generation_config.yml"))
  stopifnot(identical(config$generating_structure, code))
  runner$compare_existing_master(dest)
  report <- file.path(dest, "07_reports/benchmark_methods_summary.md")
  offline <- file.path(dest, "07_reports/benchmark_methods_summary.html")
  text <- readLines(report, encoding = "UTF-8", warn = FALSE)
  terms <- c(
    paste0("Generating structure: ", code),
    "Both structures simulate detections on repeat visits using a logit link conditional on occupancy.",
    "The truth_profile label does not change predictor generation.",
    "effect_scale, association_strength, residual_sd and observation_noise_sd",
    "truth/data_generation_config.yml",
    "pairwise residual correlations",
    "MCMC convergence and effective sample size or examine optimization diagnostics"
  )
  stopifnot(all(vapply(terms, function(term) any(grepl(term, text, fixed = TRUE)), logical(1))),
            !any(grepl("lower-collinearity environmental predictors", text, fixed = TRUE)),
            identical(snapshot(dest), before))
  stopifnot(file.exists(offline))
  archive <- runner$make_zip_file(dest, file.path(destination, "methods-regression.zip"))
  entries <- zip::zip_list(archive)$filename
  stopifnot(all(c("07_reports/benchmark_methods_summary.html", "07_reports/benchmark_methods_summary.md") %in% entries))
  extracted <- file.path(destination, "downloaded")
  zip::unzip(archive, files = "07_reports/benchmark_methods_summary.html", exdir = extracted)
  downloaded <- file.path(extracted, "07_reports/benchmark_methods_summary.html")
  stopifnot(identical(hash(offline), hash(downloaded)))
  list(structure = code, report = report, sha256 = hash(report), offline = offline,
       offlineSha256 = hash(offline), archive = archive, downloaded = downloaded, regeneratedFromActualFit = TRUE,
       untouchedEvidenceFiles = length(before))
}, args[1:2], c("probit_latent", "logit_occupancy_detection"))
jsonlite::write_json(list(scope = "Canonical English methods report verified after recomputing comparisons from two prior actual fits. Localized report presentation is pending.", checked = checked),
                     args[4L], auto_unbox = TRUE, pretty = TRUE)
cat("Both methods reports regenerated without modifying the copied inputs, configuration, engine outputs or replay scripts.\n")
