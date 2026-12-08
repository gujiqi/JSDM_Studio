source("R/project_recommendations.R")

profile <- list(response_structure = "single response type", response_family = "binary", n_responses = 20)
assess <- function(question, ...) {
  template <- names(studio_project_questions)[match(question, studio_project_questions)]
  studio_project_recommend(utils::modifyList(profile, list(...)), template)
}
engine <- function(result, name) result$rows[result$rows$Engine == name, , drop = FALSE]

result <- assess("community", response_family = "unknown")
stopifnot(nrow(result$top) == 0L, any(result$rows$Status == "provisional"), is.na(engine(result, "spOccupancy")$Score))

result <- assess("traits", has_traits = TRUE)
stopifnot(identical(result$top$Engine, "Hmsc"), result$top$Score == 8L)
stopifnot(nrow(assess("traits")$top) == 0L, nrow(assess("phylogeny", has_phylogeny = TRUE, n_responses = 1)$top) == 0L)
result <- assess("phylogeny", has_phylogeny = TRUE, has_traits = TRUE, has_spatial = TRUE)
stopifnot(identical(result$top$Engine, "Hmsc"), engine(result, "Hmsc-HPC")$Status == "alternative")

mixed <- assess("mixed", response_structure = "mixed response types", has_traits = TRUE, has_phylogeny = TRUE, has_spatial = TRUE)
stopifnot(identical(mixed$top$Engine, "GJAM"), is.na(engine(mixed, "Hmsc")$Score),
          engine(mixed, "boral")$Status == "needs_input")
composition <- assess("composition", response_structure = "composition data")
stopifnot(identical(composition$top$Engine, "GJAM"), grepl("FC", composition$top$Route, fixed = TRUE))
stopifnot(identical(assess("composition", response_family = "proportion")$top$Engine, "boral"))
stopifnot(identical(assess("community", response_family = "ordinal")$top$Engine, c("GJAM", "boral")))

replicated <- "detection-nondetection occupancy surveys"
result <- assess("spatial_occ", response_structure = replicated, has_spatial = TRUE)
stopifnot(identical(result$top$Engine, "spOccupancy"), identical(result$top$Route, "Choose spMsPGOcc"),
          sum(!is.na(result$rows$Score)) == 1L)
stopifnot(identical(assess("spatial_occ", response_structure = replicated, has_spatial = TRUE, n_responses = 1)$top$Route, "Choose spPGOcc"))
stopifnot(!nrow(assess("spatial_occ", response_structure = replicated)$top),
          !nrow(assess("occupancy")$top),
          !nrow(assess("traits", response_structure = replicated, has_traits = TRUE)$top))
stopifnot(!nrow(assess("multi_season", response_structure = replicated, has_spatial = TRUE)$top))
stopifnot(!nrow(assess("integrated", response_structure = replicated, has_integrated_sources = TRUE)$top),
          !nrow(assess("integrated", response_structure = replicated, n_responses = 1)$top),
          identical(assess("integrated", response_structure = replicated, n_responses = 1, has_integrated_sources = TRUE)$top$Route,
                    "Choose intPGOcc"),
          identical(assess("svc", response_structure = replicated, n_responses = 1, has_spatial = TRUE)$top$Route,
                    "Choose svcPGOcc"))
stopifnot(!nrow(assess("association", n_responses = 1)$top),
          !nrow(assess("association", response_structure = replicated)$top),
          identical(assess("association", response_structure = replicated, has_spatial = TRUE)$top$Route, "Choose lfMsPGOcc"))
stopifnot(identical(assess("ordination")$top$Engine, "boral"),
          identical(assess("fourth_corner", has_traits = TRUE)$top$Engine, "boral"),
          identical(assess("large")$top$Engine, "sjSDM"),
          grepl("PREDICTX", assess("inverse")$top$Route, fixed = TRUE),
          nrow(assess("prediction", n_responses = NA_real_)$top) == 0L)
stopifnot(identical(assess("community", response_family = "count", many_zeros = TRUE)$rows$Score,
                    assess("community", response_family = "count")$rows$Score))

for (template in names(studio_project_questions)) {
  for (structure in c("single response type", "mixed response types", "composition data", replicated, "unknown")) {
    result <- studio_project_recommend(utils::modifyList(profile, list(response_structure = structure)), template)
    rows <- result$rows
    stopifnot(nrow(rows) == 7L, !anyDuplicated(rows$Engine),
      all(is.na(rows$Score) == (rows$Status %in% c("unavailable", "needs_input", "not_applicable"))),
      all(result$top$Status == "direct"))
    for (i in which(!is.na(rows$Score))) {
      parts <- regmatches(rows$Points[i], gregexpr("[+][0-9]+", rows$Points[i]))[[1L]]
      stopifnot(sum(as.integer(parts)) == rows$Score[i])
    }
  }
}
cat("PROJECT_RECOMMENDATIONS_OK: 150 template/structure combinations and targeted cases\n")
