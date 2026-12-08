args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 6L)
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
target <- args[[5L]]
stopifnot(!dir.exists(target), dir.create(target, recursive = TRUE))
hash <- function(file) digest::digest(file, algo = "sha256", file = TRUE)
relative <- "07_reports/observed_benchmark_report.html"
fixtures <- lapply(seq_len(2L), function(i) {
  master <- args[[i]]
  source <- args[[i + 2L]]
  mode <- c("projection", "held-out-validation")[[i]]
  arc <- file.path(dirname(master), "JSDMStudio_Empirical_Benchmark.zip")
  arc_hash <- hash(arc)
  tab <- read.csv(file.path(master, "06_compare_models/universal_benchmark_comparison.csv"))
  stopifnot(all(c("Hmsc", "spOccupancy") %in% tab$engine))
  stopifnot(identical(is.finite(tab$held_out_Brier[tab$engine == "Hmsc"]), i == 2L),
            all(is.na(tab$held_out_Brier[tab$engine == "spOccupancy"])))
  engine <- read.csv(file.path(master, "04_unified_standard_results/engine_status_matrix.csv"))
  stopifnot(all(c("Hmsc", "spOccupancy") %in% engine$engine[engine$status == "fitted"]))
  paths <- c(relative, "07_reports/README.txt", file.path("01_benchmark_inputs", list.files(source)))
  dest <- file.path(target, mode)
  zip::unzip(arc, files = paths, exdir = dest)
  stopifnot(identical(vapply(file.path(dest, paths), hash, "", USE.NAMES = FALSE),
                      vapply(file.path(master, paths), hash, "", USE.NAMES = FALSE)))
  raw <- list.files(source, full.names = TRUE)
  stopifnot(identical(vapply(raw, hash, "", USE.NAMES = FALSE),
                       vapply(file.path(dest, "01_benchmark_inputs", basename(raw)), hash, "", USE.NAMES = FALSE)))
  stopifnot(identical(hash(arc), arc_hash))
  list(mode = mode, file = file.path(dest, relative), sha256 = hash(file.path(dest, relative)),
       archive = arc, archiveSha256 = arc_hash, originalInputs = length(raw), fitted = engine$engine)
})
jsonlite::write_json(fixtures, args[[6L]], auto_unbox = TRUE, pretty = TRUE)
