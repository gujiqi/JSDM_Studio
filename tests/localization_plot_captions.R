args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 5L)
master <- normalizePath(args[[1L]], winslash = "/", mustWork = TRUE)
target <- args[[2L]]
pdfinfo <- args[[3L]]
pdftoppm <- args[[4L]]
catalog_path <- args[[5L]]
stopifnot(!dir.exists(target), dir.create(target, recursive = TRUE))
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
source("R/studio_plot_exports.R")
source("R/studio_preferences.R", encoding = "UTF-8")
source("R/studio_localization.R", encoding = "UTF-8")
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
catalog <- read.delim(catalog_path, sep = "|", header = FALSE, comment.char = "#",
                       quote = "", encoding = "UTF-8", colClasses = "character")
locales <- names(studio_languages)
colnames(catalog) <- locales
paths <- c(
  Hmsc = "03_engine_outputs/Hmsc/results/model_fit_nfolds_2.pdf",
  boral = "03_engine_outputs/boral/plots/residual_diagnostics.pdf",
  sjSDM = "03_engine_outputs/sjSDM/importance/importance_plot.pdf"
)
source_files <- c(
  list.files(file.path(master, "03_engine_outputs/Hmsc/models"), "^MF_.*[.]Rdata$", full.names = TRUE),
  file.path(master, c("03_engine_outputs/boral/models/boral_model.rds",
    "03_engine_outputs/sjSDM/importance/importance.rds",
    "03_engine_outputs/sjSDM/tables/coef_environment.csv")),
  list.files(file.path(master, "04_unified_standard_results"), full.names = TRUE)
)
before <- vapply(source_files, hash, "")
stats <- new.env()
load(source_files[[1L]], stats)
fit <- readRDS(source_files[[2L]])
fit_ordinal <- local({
  x <- data.frame(x = rep(seq(-1, 1, length.out = 15), 2))
  y <- cbind(ordinal1 = rep(1:3, 10L), ordinal2 = rep(c(3, 2, 1, 1, 2, 3), 5L))
  fit <- boral::boral(y, X = x, family = rep("ordinal", ncol(y)), row.eff = "none",
    lv.control = list(num.lv = 1, type = "independent"),
    mcmc.control = list(n.burnin = 100, n.iteration = 300, n.thin = 5, seed = 42),
    model.name = tempfile(fileext = ".txt"))
  display_fit <- fit
  display_fit$row.ids <- NULL
  eta <- boral::fitted.boral(display_fit, linear.predictor = TRUE)
  classes <- boral::fitted.boral(display_fit, linear.predictor = FALSE)$out
  stopifnot(is.matrix(eta), identical(dim(eta), dim(classes)), any(eta != classes))
  fit
})
# boral can retain a live sampler environment; compare the fitted data and estimates.
fit_values <- function(x) x[intersect(names(x), c("y", "X", "family", "trial.size", "offset", "row.ids",
  "row.coefs", "ranef.ids", "ranef.coefs.median", "lv.median", "lv.coefs.median",
  "X.coefs.median", "cutoffs.median", "hpdintervals"))]
models_before <- lapply(list(fit, fit_ordinal), fit_values)
importance <- readRDS(source_files[[3L]])
predictors <- names(read.csv(source_files[[4L]], check.names = FALSE))[-1L]
device <- grDevices::dev.cur()
archive <- file.path(dirname(master), "JSDMStudio_universal_benchmark_ALL_MODELS.zip")
archive_hash <- hash(archive)
status <- read.csv(file.path(master, "04_unified_standard_results/model_status_matrix.csv"))
stopifnot(all(names(paths) %in% status$engine[status$status == "fitted"]))
extracted <- file.path(target, "from-arabic-run")
zip::unzip(archive, files = unname(paths), exdir = extracted)
stopifnot(identical(unname(vapply(file.path(extracted, paths), hash, "")),
                    unname(vapply(file.path(master, paths), hash, ""))))

preview <- function(pdf, pages = 1L, render_page = 1L) {
  info <- system2(pdfinfo, shQuote(pdf, type = if (.Platform$OS.type == "windows") "cmd" else "sh"), stdout = TRUE)
  count <- as.integer(sub("^Pages:[[:space:]]*", "", grep("^Pages:", info, value = TRUE, useBytes = TRUE)))
  stopifnot(count == pages, file.info(pdf)$size > 4000L)
  path <- tools::file_path_sans_ext(pdf)
  result <- system2(pdftoppm, c("-png", "-r", 84, shQuote(pdf), shQuote(path)), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(result, "status"))) stop(paste(result, collapse = "\n"), call. = FALSE)
  images <- paste0(path, "-", sprintf("%0*d", nchar(count), seq_len(count)), ".png")
  bounds <- lapply(seq_along(images), function(page) {
    pixels <- png::readPNG(images[[page]])
    ink <- pmin(pixels[, , 1L], pixels[, , 2L], pixels[, , 3L]) < 0.6
    stopifnot(sum(ink) > 200L)
    extent <- c(range(which(rowSums(ink) > 0)), range(which(colSums(ink) > 0)))
    if (extent[1] <= 1L || extent[3] <= 1L || extent[2] >= nrow(ink) || extent[4] >= ncol(ink))
      stop("Clipped plot: ", pdf, ", page ", page, " (", paste(extent, collapse = ", "), ")")
    extent
  })
  list(pages = count, bounds = bounds, sha256 = hash(pdf), preview = images[[render_page]])
}

checks <- vector("list", length(locales))
for (i in seq_along(locales)) {
  locale <- locales[[i]]
  dir <- file.path(target, locale)
  stopifnot(dir.create(dir))
  getter <- studio_locale_catalog(list(studio_ui_locale = locale), getwd())
  pack <- getter()
  labels <- studio_plot_labels(pack)
  keys <- catalog$en
  texts <- vapply(keys, function(key) studio_plot_label(labels, key), "")
  stopifnot(identical(unname(texts), catalog[[locale]]))
  shape <- textshaping::shape_text(unname(texts), res = 300)
  stopifnot(setequal(shape$shape$string_id, seq_along(keys)), all(shape$shape$index > 0L))
  replay <- new.env()
  eval(parse(text = studio_plot_source(list(studio_hmsc_fit_pdf = studio_hmsc_fit_pdf), labels)), replay)
  stopifnot(identical(replay$studio_replay_plot_labels, labels))
  outputs <- file.path(dir, c("fit-unavailable.pdf", "fit-paired.pdf", "boral-residual.pdf", "sjsdm-importance.pdf",
                              "sjsdm-spatial-fixture.pdf", "boral-ordinal-residual.pdf"))
  replay$studio_hmsc_fit_pdf(outputs[1L], stats$MF, stats$MFCV, replay$studio_replay_plot_labels)
  training <- list(main = list(AUC = c(sp1 = 0.75, sp2 = 0.80), TjurR2 = c(sp1 = 0.19, sp2 = 0.23)))
  validation <- list(main = list(AUC = c(sp2 = 0.45, sp1 = 0.65), TjurR2 = c(sp2 = NA, sp1 = 0.09)))
  stopifnot(studio_hmsc_fit_pdf(outputs[2L], training, validation, labels))
  set.seed(42L)
  studio_boral_residual_pdf(outputs[3L], fit, labels)
  studio_sjsdm_importance_pdf(outputs[4L], importance, predictors, labels = labels)
  studio_sjsdm_importance_pdf(outputs[5L],
    list(spatial = matrix(c(0.2, 0.4), nrow = 2, dimnames = list(c("sp_01", "sp_02"), "x"))), labels = labels)
  set.seed(42L)
  studio_boral_residual_pdf(outputs[6L], fit_ordinal, labels)
  metrics <- Map(preview, outputs, c(1L, 2L, 4L, 2L, 1L, 4L), c(1L, 1L, 4L, 1L, 1L, 1L))
  checks[[i]] <- list(locale = locale, displayed = length(texts), errors = list(), rendered = metrics)
  cat("Checked", locale, "\n")
}
stopifnot(identical(grDevices::dev.cur(), device), identical(before, vapply(source_files, hash, "")),
          identical(archive_hash, hash(archive)), identical(lapply(list(fit, fit_ordinal), fit_values), models_before))
archive_check <- Map(preview, file.path(extracted, paths), c(1L, 4L, 2L), c(1L, 1L, 2L))
jsonlite::write_json(list(sha256 = hash(catalog_path), sourceMessages = catalog$en, errors = list(), checked = checks,
  archive = list(path = archive, sha256 = archive_hash, charts = archive_check), preservedInputs = before,
  limits = paste("Hmsc paired metrics and sjSDM spatial importance use display fixtures.",
    "The browser archive includes a real binary boral fit; a separate real ordinal fit was replayed in all locales.",
    "This does not cover mixed-family fits, other plot families or other OS fonts.")),
  file.path(target, "captions-report.json"), auto_unbox = TRUE, pretty = TRUE)
