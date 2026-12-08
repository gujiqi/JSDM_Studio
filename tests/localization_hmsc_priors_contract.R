# Verify the computational contract behind the localized Hmsc configuration UI.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: Rscript localization_hmsc_priors_contract.R BASELINE_APP APP REPORT")
baseline <- parse(args[[1L]], keep.source = FALSE, encoding = "UTF-8")
current <- parse(args[[2L]], keep.source = FALSE, encoding = "UTF-8")
assignment <- function(expr, names) {
  is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
    is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% names
}
outside_ui <- function(expr) Filter(function(x) !assignment(x, "ui"), as.list(expr))
stopifnot(identical(outside_ui(baseline), outside_ui(current)))

suppressPackageStartupMessages(library(Hmsc))
env <- new.env()
helpers <- c("%||%", "hmsc_normalize_initPar", "hmsc_normalize_spatial_method",
             "hmsc_normalize_random_mode", "hmsc_build_mcmc_updater",
             "hmsc_optional_number", "hmsc_parse_alphapw", "hmsc_apply_random_level_priors")
for (expr in Filter(function(x) assignment(x, helpers), as.list(current))) eval(expr, env)
stopifnot(all(vapply(helpers, exists, logical(1), envir = env, inherits = FALSE)))
stopifnot(identical(env$hmsc_normalize_initPar("fixed effects"), "fixed effects"))
aliases <- c("random", "current", "default")
stopifnot(all(vapply(aliases, function(x) is.null(env$hmsc_normalize_initPar(x)), logical(1))))

updater <- function(mode, advanced = "none", compatibility = TRUE) {
  env$hmsc_build_mcmc_updater(list(
    model = list(random_mode = mode, random_level_type = advanced),
    mcmc = list(updater = list(GammaEta = TRUE, Beta = compatibility,
                               Gamma = compatibility, Omega = compatibility))
  ))
}
stopifnot(identical(updater("spatial_full"), list(GammaEta = TRUE, Gamma2 = FALSE)),
          identical(updater("spatial_full"), updater("spatial_full", compatibility = FALSE)),
          !updater("spatial_nngp")$GammaEta, !updater("spatial_gpp")$GammaEta,
          !updater("none", "covariate-dependent xData")$GammaEta)

example <- "0.1,0.5,1,0.5"
expected <- matrix(c(0.1, 0.5, 1, 0.5), ncol = 2, byrow = TRUE)
stopifnot(identical(env$hmsc_parse_alphapw(example), expected),
          inherits(tryCatch(env$hmsc_parse_alphapw("0.1,0.5,1"), error = identity), "error"))
spatial <- HmscRandomLevel(sData = cbind(x = 1:4, y = c(0, 1, 0, 1)))
modified <- env$hmsc_apply_random_level_priors(spatial,
  list(model = list(priors = list(setDefault = TRUE, a1 = 3, alphapw = example))))
stopifnot(identical(modified$a1, 3), identical(modified$alphapw, expected))

jsonlite::write_json(list(
  hmscVersion = as.character(packageVersion("Hmsc")),
  nonUiSourceUnchanged = TRUE, legacyInitAliases = aliases,
  updaterCases = c("spatial_full", "spatial_nngp", "spatial_gpp", "covariate-dependent xData"),
  legacyUpdaterFlagsDoNotChangeSampler = TRUE,
  explicitPriorOverridesDefault = TRUE, alphapwExample = example, invalidOddPairRejected = TRUE
), args[[3L]], auto_unbox = TRUE, pretty = TRUE)
cat("HMSC_PRIOR_CONTRACT_OK\n")
