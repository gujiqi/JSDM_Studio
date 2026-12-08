args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 6L)
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
matrix <- args[[1L]]
observed <- args[[2L]]
out <- args[[3L]]
pdftotext <- args[[4L]]
old_report <- jsonlite::read_json(args[[5L]])
stopifnot(!dir.exists(out), dir.create(out, recursive = TRUE))
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
stopifnot(identical(hash(file.path(old_report$root, "design_matrix_report.html")), old_report$sha256))

text <- function(file) paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
contains <- function(value, expected) all(vapply(expected, function(x) grepl(x, value, fixed = TRUE), logical(1)))
html <- function(file, title, phrases) {
  value <- text(file)
  stopifnot(contains(value, c('<html lang="en" dir="ltr" translate="no">', paste0("<title>", title, "</title>"), phrases)),
    !grepl("<(?:select|script)\\b|methods-language|<article[^>]*lang=", value, perl = TRUE),
    length(regmatches(value, gregexpr("<article>", value, fixed = TRUE))[[1L]]) == 1L)
  list(path = file, title = title, sha256 = hash(file))
}
read_markdown <- function(file, phrases) {
  value <- text(file)
  stopifnot(contains(value, phrases), !grepl("change the language|switch languages|--plot_locale", value))
}
matrix_status <- read.csv(file.path(matrix, "design_matrix_status.csv"), stringsAsFactors = FALSE)
matrix_recovery <- read.csv(file.path(matrix, "design_matrix_recovery.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(matrix_status) == 4L, nrow(matrix_recovery) == 4L, all(matrix_status$status == "fitted"),
  length(unique(matrix_status$generating_structure)) == 2L)
matrix_html <- html(file.path(matrix, "design_matrix_report.html"), "Simulation design matrix",
  c("Truth-recovery summary", "Single-seed in-sample check; not an engine ranking.", "link_aligned_template", "SHA-256 checksum"))
read_markdown(file.path(matrix, "DESIGN_AND_LIMITATIONS.md"),
  c("# Simulation design matrix", "Open design_matrix_report.html to view the tables."))

archive_checks <- lapply(seq_along(unique(matrix_status$master_zip)), function(i) {
  archive <- unique(matrix_status$master_zip)[[i]]
  recorded <- unique(matrix_status$sha256[matrix_status$master_zip == archive])
  stopifnot(identical(recorded, hash(archive)))
  dest <- file.path(out, paste0("simulation-", i))
  include <- c("07_reports/master_report.html", "07_reports/benchmark_methods_summary.html",
    "06_compare_models/compare_models_report.html", "07_reports/master_report.md", "07_reports/benchmark_methods_summary.md",
    "08_reproducible_scripts/compare_benchmark_results.R", "04_unified_standard_results/model_status_matrix.csv")
  zip::unzip(archive, files = include, exdir = dest)
  stopifnot(identical(vapply(file.path(dest, include), hash, "", USE.NAMES = FALSE),
    vapply(file.path(dirname(archive), "master", include), hash, "", USE.NAMES = FALSE)))
  read_markdown(file.path(dest, include[[4L]]), c("# Simulation benchmark report", "## Engine run status", "## Comparison rules",
    "diagnostics/engine_status.json", "diagnostics/data_check_messages.csv", "diagnostics/session_info.txt"))
  read_markdown(file.path(dest, include[[5L]]), c("# Universal Benchmark Methods", "Generating structure:"))
  stopifnot(!grepl("--plot_locale", text(file.path(dest, include[[6L]])), fixed = TRUE))
  list(archive = archive, sha256 = recorded, reports = list(
    html(file.path(dest, include[[1L]]), "Simulation benchmark report", c("Comparison rules", "Prediction metrics")),
    html(file.path(dest, include[[2L]]), "Universal Benchmark Methods", c("Generating structure", "Report results separately by structure.")),
    html(file.path(dest, include[[3L]]), "Simulation model comparison", c("Agreement in effect direction", "Engine run status"))))
})

obs_archive <- file.path(dirname(observed), "JSDMStudio_Empirical_Benchmark.zip")
obs_dest <- file.path(out, "observed")
obs_include <- c("07_reports/observed_benchmark_report.html", "07_reports/README.txt",
  "08_reproducible_scripts/replay_empirical_benchmark.R", "06_compare_models/universal_benchmark_comparison.csv",
  "03_engine_outputs/boral/plots/residual_diagnostics.pdf", "03_engine_outputs/sjSDM/importance/importance_plot.pdf",
  "03_engine_outputs/Hmsc/results/model_fit_nfolds_2.pdf")
zip::unzip(obs_archive, files = obs_include, exdir = obs_dest)
stopifnot(identical(vapply(file.path(obs_dest, obs_include), hash, "", USE.NAMES = FALSE),
  vapply(file.path(observed, obs_include), hash, "", USE.NAMES = FALSE)))
read_markdown(file.path(obs_dest, obs_include[[2L]]),
  c("Observed-data benchmark report", "Open 07_reports/observed_benchmark_report.html to view the tables."))
stopifnot(!grepl("--plot_locale", text(file.path(obs_dest, obs_include[[3L]])), fixed = TRUE))
obs_html <- html(file.path(obs_dest, obs_include[[1L]]), "Observed-data benchmark report",
  c("Engine run status", "Prediction metrics", "Number of effect estimates"))
pdfs <- Map(function(file, phrase) {
  content <- system2(pdftotext, c("-layout", shQuote(file), "-"), stdout = TRUE, stderr = TRUE)
  content <- gsub("[[:space:]]+", " ", paste(content, collapse = " "))
  stopifnot(contains(content, phrase))
  list(file = file, sha256 = hash(file), englishCaption = phrase)
}, file.path(obs_dest, obs_include[5:7]), c("Values on the linear predictor scale",
  "Environmental predictor importance", "Hmsc model fit and cross"))

jsonlite::write_json(list(policy = "en", matrix = matrix_html, simulations = archive_checks,
  observed = list(archive = obs_archive, sha256 = hash(obs_archive), report = obs_html, pdf = pdfs),
  previousArchiveUnchanged = TRUE), args[[6L]], auto_unbox = TRUE, pretty = TRUE)
cat("Verified current English-only HTML, Markdown, README and PDF outputs and an unchanged prior report.\n")
