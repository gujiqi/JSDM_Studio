# Read the presentation registry without starting Shiny or loading an engine.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
source("R/studio_localization.R")
registry <- "www/studio-file-preview-roles.json"
specs <- studio_read_preview_specs(registry)
inputs <- data.frame(id = specs$Id, filename = specs$SuggestedName, english = specs$Label)
stopifnot(nrow(inputs) && !anyDuplicated(inputs$id))
packs <- Sys.glob("www/studio-locale-*.json")
codes <- sub("^studio-locale-(.*)\\.json$", "\\1", basename(packs))
packs <- setNames(lapply(packs, jsonlite::read_json), codes)
roles <- unique(inputs$english)
missing <- lapply(packs, function(pack) roles[!vapply(roles, function(key) {
  translated <- pack[[key]]
  is.character(translated) && nzchar(translated) && translated != key
}, logical(1))])
jsonlite::write_json(list(source = registry, inputs = inputs, distinctRoles = roles,
                         missingByLocale = missing), args[[1L]], auto_unbox = TRUE, pretty = TRUE)
cat(nrow(inputs), "inputs;", length(roles), "distinct roles\n")
print(lengths(missing))
