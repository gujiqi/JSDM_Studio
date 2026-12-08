args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 5L, args[1L] %in% c("direct", "pipeline"))
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
mode <- args[1L]
master <- normalizePath(args[2L], winslash = "/", mustWork = TRUE)
target <- args[3L]
pdfinfo <- args[4L]
pdftotext <- args[5L]
stopifnot(!dir.exists(target), dir.create(target, recursive = TRUE))
source("R/studio_plot_exports.R")

paths <- c(
  hmsc = "03_engine_outputs/Hmsc/results/model_fit_nfolds_2.pdf",
  hmscCopy = "03_engine_outputs/Hmsc/plots/model_fit.pdf",
  boralCoefficients = "03_engine_outputs/boral/plots/coefsplot.pdf",
  boralResiduals = "03_engine_outputs/boral/plots/residual_diagnostics.pdf",
  sjsdmImportance = "03_engine_outputs/sjSDM/importance/importance_plot.pdf"
)
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
device_before <- grDevices::dev.cur()
if (mode == "direct") {
  input <- as.character(c(
    list.files(file.path(master, "03_engine_outputs/Hmsc/models"), "^MF_.*[.]Rdata$", full.names = TRUE),
    file.path(master, "03_engine_outputs/boral/models/boral_model.rds"),
    file.path(master, "03_engine_outputs/sjSDM/importance/importance.rds")
  ))
  stopifnot(length(input) == 3L, all(file.exists(input)))
  before <- vapply(input, hash, "")
  e <- new.env()
  load(input[1], envir = e)
  stopifnot(!studio_hmsc_fit_pdf(file.path(target, "hmsc.pdf"), e$MF, e$MFCV))
  paired <- list(main = list(AUC = c(sp2 = 0.45, sp1 = 0.65), TjurR2 = c(sp2 = NA, sp1 = 0.09)))
  training <- list(main = list(AUC = c(sp1 = 0.75, sp2 = 0.80), TjurR2 = c(sp1 = 0.19, sp2 = 0.23)))
  stopifnot(studio_hmsc_fit_pdf(file.path(target, "hmscPaired.pdf"), training, paired))
  invisible(loadNamespace("boral"))
  fit <- readRDS(input[2])
  fit_before <- serialize(fit, NULL)
  set.seed(42L)
  studio_boral_residual_pdf(file.path(target, "boralResiduals.pdf"), fit)
  studio_boral_coefficient_pdf(file.path(target, "boralCoefficients.pdf"), fit)
  stopifnot(identical(fit_before, serialize(fit, NULL)))
  imp <- readRDS(input[3])
  predictors <- read.csv(file.path(master, "03_engine_outputs/sjSDM/tables/coef_environment.csv"),
                         check.names = FALSE)
  studio_sjsdm_importance_pdf(file.path(target, "sjsdmImportance.pdf"), imp, names(predictors)[-1])
  studio_sjsdm_importance_pdf(file.path(target, "sjsdmSingle.pdf"),
    list(env = matrix(0, nrow = 1, dimnames = list("sp_single", "pH")), biotic = c(sp_single = 0.2)))
  stopifnot(identical(before, vapply(input, hash, "")))
  actual <- setNames(list.files(target, "\\.pdf$", full.names = TRUE), tools::file_path_sans_ext(list.files(target, "\\.pdf$")))
  expected_counts <- c(hmsc = 1L, hmscPaired = 2L, boralCoefficients = ncol(fit$X),
                       boralResiduals = 4L, sjsdmImportance = length(imp), sjsdmSingle = 2L)
} else {
  archive <- file.path(dirname(master), "JSDMStudio_universal_benchmark_ALL_MODELS.zip")
  stopifnot(file.exists(archive))
  status <- read.csv(file.path(master, "04_unified_standard_results/model_status_matrix.csv"))
  stopifnot(all(c("Hmsc", "boral", "sjSDM") %in% status$engine[status$status == "fitted"]))
  stopifnot(all(unname(paths) %in% zip::zip_list(archive)$filename))
  zip::unzip(archive, files = unname(paths), exdir = target)
  actual <- setNames(file.path(target, unname(paths)), names(paths))
  stopifnot(identical(unname(vapply(actual, hash, "")), vapply(file.path(master, unname(paths)), hash, "", USE.NAMES = FALSE)))
  stopifnot(identical(hash(actual[["hmsc"]]), hash(actual[["hmscCopy"]])))
  replay <- file.path(target, "hmsc-replay")
  dir.create(replay)
  dir.create(file.path(replay, "models"))
  dir.create(file.path(replay, "results"))
  hmsc <- file.path(master, "03_engine_outputs/Hmsc")
  metrics <- list.files(file.path(hmsc, "models"), "^MF_.*[.]Rdata$", full.names = TRUE)
  stopifnot(length(metrics) == 1L, file.copy(metrics, file.path(replay, "models")))
  previous <- setwd(replay)
  tryCatch(sys.source(file.path(hmsc, "workflow_scripts/S5_show_model_fit.R"), envir = new.env()), finally = setwd(previous))
  actual[["hmscReplay"]] <- file.path(replay, "results/model_fit_nfolds_2.pdf")
  expected_counts <- c(hmsc = 1L, hmscCopy = 1L, boralCoefficients = 7L, boralResiduals = 4L,
                       sjsdmImportance = 2L, hmscReplay = 1L)
}
stopifnot(identical(device_before, grDevices::dev.cur()), setequal(names(expected_counts), names(actual)))
metrics <- lapply(names(actual), function(key) {
  file <- actual[[key]]
  info <- system2(pdfinfo, shQuote(file), stdout = TRUE)
  count <- as.integer(sub("^Pages:[[:space:]]*", "", grep("^Pages:", info, value = TRUE, useBytes = TRUE)))
  stopifnot(identical(count, expected_counts[[key]]))
  text <- system2(pdftotext, c("-layout", shQuote(file), "-"), stdout = TRUE)
  trimmed <- paste(trimws(text), collapse = " ")
  if (key %in% c("hmsc", "hmscCopy", "hmscReplay")) stopifnot(grepl("No paired", trimmed, fixed = TRUE),
    grepl("metrics were available.", trimmed, fixed = TRUE))
  if (key == "hmscPaired") stopifnot(grepl("Tjur R2", trimmed, fixed = TRUE), grepl("AUC", trimmed, fixed = TRUE))
  if (key == "boralResiduals") stopifnot(grepl("Dunn", trimmed, fixed = TRUE), grepl("Smyth", trimmed, fixed = TRUE))
  if (key == "boralCoefficients") stopifnot(grepl("pH", trimmed, fixed = TRUE))
  if (key == "sjsdmImportance") stopifnot(grepl("sp_01", trimmed, fixed = TRUE), grepl("pH", trimmed, fixed = TRUE))
  if (key == "sjsdmSingle") stopifnot(grepl("sp_single", trimmed, fixed = TRUE))
  list(plot = key, path = file, pages = count, sha256 = hash(file))
})
jsonlite::write_json(list(scope = mode, checked = metrics, deviceRestored = TRUE),
  file.path(target, "plot-integrity.json"), auto_unbox = TRUE, pretty = TRUE)
cat("Checked", length(metrics), "PDFs and their text.\n")
