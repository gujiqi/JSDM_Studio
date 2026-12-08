# Cross-check the meanings used in Hmsc support and gradient UI help.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: Rscript localization_hmsc_support_contract.R BASELINE_APP APP REPORT")
baseline <- parse(args[[1L]], keep.source = FALSE, encoding = "UTF-8")
current <- parse(args[[2L]], keep.source = FALSE, encoding = "UTF-8")
assignment <- function(expr, names) {
  is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% names
}
outside_ui <- function(expr) Filter(function(x) !assignment(x, "ui"), as.list(expr))
stopifnot(identical(outside_ui(baseline), outside_ui(current)))

data("TD", package = "Hmsc", envir = environment())
m <- TD$m
draws <- unlist(m$postList, recursive = FALSE)
positive_fraction <- function(values) Reduce("+", lapply(values, function(x) 1L * (x > 0))) / length(values)
same_table <- function(actual, expected) {
  stopifnot(isTRUE(all.equal(unname(actual), unname(expected))))
}
for (parameter in c("Beta", "Gamma")) {
  actual <- Hmsc::getPostEstimate(m, parName = parameter)
  same_table(actual$support, positive_fraction(lapply(draws, "[[", parameter)))
}
associations <- Hmsc::computeAssociations(m)
stopifnot(length(associations) == m$nr)
for (r in seq_len(m$nr)) {
  correlations <- lapply(draws, function(draw) stats::cov2cor(crossprod(draw$Lambda[[r]])))
  same_table(associations[[r]]$support, positive_fraction(correlations))
}

helpers <- c("%||%", "hmsc_gradient_axis", "hmsc_gradient_trait_matrix",
             "hmsc_summarise_prediction_object", "hmsc_gradient_response_table")
env <- new.env()
for (expr in Filter(function(x) assignment(x, helpers), as.list(current))) eval(expr, env)
species <- c("sp_a", "sp_b")
pred <- matrix(c(1, 2, 3, 2), nrow = 2)
gradient <- list(XDataNew = data.frame(pH = c(5, 6)))
trait <- data.frame(height_mm = c(10, 50), row.names = species)
result <- env$hmsc_gradient_response_table(list(spNames = species), gradient, pred, "pH",
                                          TrData = trait, species_list = "sp_b")
curve <- function(type) result$mean[result$curve_type == type]
same_table(curve("summed_response"), c(4, 4))
same_table(curve("focal_species"), c(3, 2))
same_table(curve("community_weighted_trait"), c(40, 30))
stopifnot(all(is.na(result$lower[result$curve_type == "community_weighted_trait"])),
          all(is.na(result$upper[result$curve_type == "community_weighted_trait"])))

jsonlite::write_json(list(
  hmscVersion = as.character(utils::packageVersion("Hmsc")),
  nonUiSourceUnchanged = TRUE,
  posteriorDrawsChecked = length(draws),
  coefficientTables = c("Beta", "Gamma"),
  randomLevelsChecked = length(associations),
  posteriorSupportUsesStrictlyPositiveDraws = TRUE,
  gradientCurves = unique(result$curve_type),
  weightedTraitMeanHasNoReportedInterval = TRUE
), args[[3L]], auto_unbox = TRUE, pretty = TRUE)
cat("HMSC_SUPPORT_CONTRACT_OK\n")
