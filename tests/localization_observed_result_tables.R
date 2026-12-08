# Legacy fixture generator for the historical multilingual report writer.
# Current English output is tested by english_export_policy.R.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(5L, 6L), length(args) == 5L || args[[6L]] == "--rerender")
rerender <- length(args) == 6L
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
`%||%` <- function(x, y) if (is.null(x)) y else x
source("R/studio_preferences.R", encoding = "UTF-8")
source("R/studio_localization.R", encoding = "UTF-8")
source("R/studio_benchmark_methods.R")
source("R/studio_benchmark_reports.R")
target <- args[[4L]]
stopifnot(!dir.exists(target), dir.create(target, recursive = TRUE))
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
html <- "07_reports/observed_benchmark_report.html"
readme <- "07_reports/README.txt"
tables <- c(status = "04_unified_standard_results/engine_status_matrix.csv",
  prediction = "06_compare_models/universal_benchmark_comparison.csv",
  rules = "06_compare_models/comparability_rules.csv")
outputs <- c(html, readme, unname(tables), "08_reproducible_scripts/replay_empirical_benchmark.R")
cases <- lapply(seq_len(3L), function(i) {
  master <- args[[i]]
  mode <- c("projection", "held-out", "no-visits")[[i]]
  locale <- c("ar", "zh-CN", "fr")[[i]]
  archive <- file.path(dirname(master), "JSDMStudio_Empirical_Benchmark.zip")
  digest <- hash(archive)
  input_paths <- list.files(file.path(master, "01_benchmark_inputs"))
  archived <- c(outputs, file.path("01_benchmark_inputs", input_paths))
  dest <- file.path(target, mode)
  zip::unzip(archive, files = if (rerender) NULL else archived, exdir = dest)
  stopifnot(identical(vapply(file.path(dest, archived), hash, "", USE.NAMES = FALSE),
    vapply(file.path(master, archived), hash, "", USE.NAMES = FALSE)), identical(hash(archive), digest))
  replay <- readLines(file.path(dest, outputs[[6L]]), warn = FALSE)
  stopifnot(any(grepl(paste0("--plot_locale=", locale), replay, fixed = TRUE)))
  data <- lapply(tables, function(file) utils::read.csv(file.path(dest, file), check.names = FALSE,
    stringsAsFactors = FALSE, fileEncoding = "UTF-8", colClasses = "character"))
  fitted <- data$status$engine[data$status$status == "fitted"]
  metrics <- data$prediction
  hmsc <- metrics[metrics$engine == "Hmsc", , drop = FALSE]
  stopifnot("Hmsc" %in% fitted, identical(!is.na(hmsc$held_out_Brier), i == 2L))
  if (i == 3L) {
    stopifnot(identical(data$status$status[data$status$engine == "spOccupancy"], "not_applicable"),
      all(data$status$prediction_note == "newdata.csv not supplied"))
  } else stopifnot(length(fitted) == 7L, "spOccupancy" %in% fitted)
  result <- dest
  if (rerender) {
    keep <- setdiff(list.files(dest, recursive = TRUE, all.files = TRUE, no.. = TRUE), html)
    before <- vapply(file.path(dest, keep), hash, "", USE.NAMES = FALSE)
    numeric_columns <- c("effects", "association_entries", "training_predictions", "new_site_predictions",
      "runtime_seconds", "held_out_Brier", "mean_species_AUC", "species_with_AUC", "evaluated_site_species")
    values <- lapply(data, function(tab) {
      for (key in intersect(numeric_columns, names(tab))) tab[[key]] <- as.numeric(tab[[key]])
      tab
    })
    studio_write_observed_results(file.path(dest, "07_reports"), getwd(), values, locale)
    stopifnot(identical(before, vapply(file.path(dest, keep), hash, "", USE.NAMES = FALSE)))
    rebuilt <- file.path(target, paste0(mode, "-reports.zip"))
    zip::zipr(rebuilt, list.files(dest, all.files = TRUE, no.. = TRUE), root = dest, include_directories = FALSE)
    result <- file.path(target, paste0(mode, "-extracted"))
    zip::unzip(rebuilt, exdir = result)
    stopifnot(identical(before, vapply(file.path(result, keep), hash, "", USE.NAMES = FALSE)), identical(hash(archive), digest))
  }
  list(mode = mode, locale = locale, fitted = as.list(unname(fitted)),
    archive = if (rerender) rebuilt else archive, archiveSha256 = if (rerender) hash(rebuilt) else digest,
    sourceArchiveSha256 = digest, untouchedFiles = if (rerender) length(keep) else NULL,
    file = file.path(result, html), sha256 = hash(file.path(result, html)), readme = file.path(result, readme), tables = data)
})

psv <- read.delim("i18n/reviewed-benchmark-observed-results-01.psv", sep = "|", header = FALSE,
  quote = "", comment.char = "#", colClasses = "character", encoding = "UTF-8")
errors <- psv[[1L]][!startsWith(psv[[1L]], "Open ") & !startsWith(psv[[1L]], "Number of ")]
detail <- "D:/QA/<site> & native diagnostic"
errors[grepl("\\{detail\\}", errors)] <- paste0("GJAM did not export new-site predictions: ", detail)
fixture <- file.path(target, "diagnostic-fixture")
dir.create(fixture)
data <- list(
  status = data.frame(engine = sprintf("case_%d", seq_along(errors)), status = "fit_failed",
    prediction_note = errors, stringsAsFactors = FALSE),
  prediction = data.frame(engine = sprintf("case_%d", seq_along(errors)), held_out_Brier = NA_real_,
    note = errors, stringsAsFactors = FALSE),
  rules = data.frame(output = character(), comparison_rule = character(), stringsAsFactors = FALSE)
)
studio_write_observed_results(fixture, getwd(), data, "en")
fixture_file <- file.path(fixture, basename(html))
cases[[4L]] <- list(mode = "diagnostic-fixture", locale = "en", file = fixture_file, sha256 = hash(fixture_file),
  readme = file.path(fixture, basename(readme)), tables = data, rawDetail = detail)
readmes <- setNames(lapply(names(studio_languages), function(locale) {
  dir <- file.path(target, "readme-locale", locale)
  dir.create(dir, recursive = TRUE)
  studio_write_observed_readme(dir, getwd(), locale)
  file.path(dir, basename(readme))
}), names(studio_languages))
jsonlite::write_json(list(cases = cases, readmes = readmes), args[[5L]], auto_unbox = TRUE, na = "null", digits = NA, pretty = TRUE)
