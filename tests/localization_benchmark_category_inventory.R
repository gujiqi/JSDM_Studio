args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 3L)
registry <- jsonlite::read_json(file.path("www", "studio-benchmark-results.json"))
fields <- unique(c(names(registry$values), "generating_structure", "alignment", "scale",
                   "association_type", "note", "prediction_note"))
tables <- c("04_unified_standard_results/model_status_matrix.csv",
            "04_unified_standard_results/engine_status_matrix.csv",
            "04_unified_standard_results/effects_all_models_long.csv",
            "04_unified_standard_results/associations_all_models_long.csv",
            "04_unified_standard_results/predictions_all_models_long.csv",
            "04_unified_standard_results/detection_effects.csv",
            "06_compare_models/comparable_results_matrix.csv",
            "06_compare_models/comparability_rules.csv",
            "06_compare_models/universal_benchmark_comparison.csv")
inspect <- function(dir) {
  stopifnot(dir.exists(dir))
  out <- list()
  for (rel in tables) {
    file <- file.path(dir, rel)
    if (!file.exists(file)) next
    data <- utils::read.csv(file, check.names = FALSE)
    for (field in intersect(fields, names(data))) {
      values <- as.character(data[[field]])
      values <- values[!is.na(values) & nzchar(values)]
      if (!length(values)) next
      counts <- table(values)
      labels <- registry$values[[field]]
      explicit <- names(counts) %in% names(labels)
      raw <- field == "association_type" & names(counts) %in% c("Omega", "corMu")
      out[[length(out) + 1L]] <- data.frame(
        file = rel, column = field, raw = names(counts), count = unname(as.integer(counts)),
        mapped = explicit, protected = raw, stringsAsFactors = FALSE
      )
    }
  }
  list(directory = normalizePath(dir, winslash = "/", mustWork = TRUE), values = do.call(rbind, out))
}
jsonlite::write_json(list(
  scope = "Inventory from generated benchmark artifacts. Exact mappings and preserved identifiers only; not a rendered or semantic acceptance test. Exact prose may already have a catalog entry.",
  runs = lapply(args[-1L], inspect)
), args[1L], auto_unbox = TRUE, pretty = TRUE)
