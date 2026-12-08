args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(4L, 5L), length(args) == 4L || args[[5L]] == "--rerender")
rerender <- length(args) == 5L
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
out <- args[[3L]]
app_dir <- getwd()
stopifnot(!dir.exists(out), dir.create(out, recursive = TRUE))
`%||%` <- function(x, y) if (is.null(x)) y else x
source("R/studio_preferences.R", encoding = "UTF-8")
source("R/studio_localization.R", encoding = "UTF-8")
source("R/studio_benchmark_methods.R")
source("R/studio_benchmark_reports.R")
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
html_files <- c(comparison = "06_compare_models/compare_models_report.html", master = "07_reports/master_report.html")
table_files <- c(status = "04_unified_standard_results/model_status_matrix.csv",
  prediction = "05_truth_comparison/prediction_metric_by_model.csv",
  direction = "05_truth_comparison/effect_direction_agreement.csv",
  rules = "06_compare_models/comparable_results_matrix.csv")
files <- function(root) lapply(html_files, function(f) {
  path <- file.path(root, f)
  list(file = path, sha256 = hash(path))
})
checks <- Map(function(master, mode) {
  archive <- file.path(dirname(master), "JSDMStudio_universal_benchmark_ALL_MODELS.zip")
  archive_hash <- hash(archive)
  dest <- file.path(out, mode)
  included <- c(unname(html_files), unname(table_files))
  zip::unzip(archive, files = if (rerender) NULL else included, exdir = dest)
  stopifnot(identical(vapply(file.path(master, included), hash, "", USE.NAMES = FALSE),
    vapply(file.path(dest, included), hash, "", USE.NAMES = FALSE)))
  tables <- lapply(table_files, function(f) utils::read.csv(file.path(dest, f),
    check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8"))
  stopifnot(all(tables$status$generating_structure == mode),
    setequal(tables$status$engine[tables$status$status == "fitted"], c("Hmsc", "GJAM", "spOccupancy")),
    any(is.finite(tables$prediction$rmse_to_truth_probability)),
    identical(archive_hash, hash(archive)))
  output_root <- dest
  if (rerender) {
    archived_files <- setdiff(list.files(dest, recursive = TRUE, all.files = TRUE, no.. = TRUE), unname(html_files))
    preserved <- vapply(file.path(dest, archived_files), hash, "", USE.NAMES = FALSE)
    studio_write_simulation_reports(file.path(dest, "06_compare_models"), file.path(dest, "07_reports"),
      app_dir, mode, tables$status, tables$prediction, tables$direction, tables$rules)
    stopifnot(identical(preserved, vapply(file.path(dest, archived_files), hash, "", USE.NAMES = FALSE)))
    rebuilt <- file.path(out, paste0(mode, "-reports.zip"))
    zip::zipr(rebuilt, list.files(dest, all.files = TRUE, no.. = TRUE), root = dest, include_directories = FALSE)
    output_root <- file.path(out, paste0(mode, "-extracted"))
    zip::unzip(rebuilt, exdir = output_root)
    stopifnot(identical(preserved, vapply(file.path(output_root, archived_files), hash, "", USE.NAMES = FALSE)),
      identical(hash(archive), archive_hash))
  }
  list(mode = mode, archive = if (rerender) rebuilt else archive,
       archiveSha256 = if (rerender) hash(rebuilt) else archive_hash,
       sourceArchiveSha256 = archive_hash, untouchedFiles = if (rerender) length(archived_files) else NULL,
       files = files(output_root), tables = tables)
}, args[1:2], c("probit_latent", "logit_occupancy_detection"))

# Missing metrics, no effect rows and device paths are presentation fixtures, not new fits.
fixture <- file.path(out, "failure-fixture")
dir.create(file.path(fixture, "06_compare_models"), recursive = TRUE)
dir.create(file.path(fixture, "07_reports"), recursive = TRUE)
tables <- checks[[1L]]$tables
tables$status <- tables$status[1:2, , drop = FALSE]
tables$status$status <- c("fit_failed", "missing_status")
tables$status$runtime_seconds <- c(0, NA_real_)
tables$status$output_folder <- c("D:/QA/<run> & archive", NA_character_)
tables$prediction <- tables$prediction[1L, , drop = FALSE]
tables$prediction$rmse_to_truth_probability <- NA_real_
tables$prediction$n_predictions <- 0L
tables$direction <- tables$direction[FALSE, , drop = FALSE]
studio_write_simulation_reports(file.path(fixture, "06_compare_models"), file.path(fixture, "07_reports"),
  app_dir, "probit_latent", tables$status, tables$prediction, tables$direction, tables$rules)
checks[[3L]] <- list(mode = "failure-fixture", files = files(fixture), tables = tables)
jsonlite::write_json(unname(checks), args[[4L]], auto_unbox = TRUE, na = "null", digits = NA, pretty = TRUE)
