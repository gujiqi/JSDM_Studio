studio_benchmark_methods <- function() list(
  title = "Universal Benchmark Methods",
  body = c(
    "Studio generates these data itself; neither structure reproduces the full model of any fitted package. Report results separately by structure.",
    "Both structures use the same form of linear predictor, including a correlated Gaussian residual. probit_latent uses the inverse probit link, and logit_occupancy_detection uses the inverse logit link, to obtain the probability of the binary site state. Both structures simulate detections on repeat visits using a logit link conditional on occupancy.",
    "The truth_vs_predictions.csv table evaluates probability recovery at training sites. The separate newdata predictions do not use an independently simulated test set.",
    "The generating_structure_alignment.csv table records partial alignment by link or observation process; it does not establish equivalence to the full fitted model.",
    "Engine-specific inputs share site, species, and predictor identifiers. For method comparisons, vary generating structures and seeds, inspect fitting diagnostics, and report results separately by structure and degree of alignment.",
    "The truth_profile label does not change predictor generation. When effect_scale, association_strength, residual_sd and observation_noise_sd are specified, those settings, not the profile label, determine the signals. See truth/data_generation_config.yml for the effective settings and truth/true_species_associations.csv for the pairwise residual correlations used as truth.",
    "The taxonomy-derived relatedness reference is separate from the simulated residual associations.",
    "Hmsc, Hmsc-HPC, jSDM, GJAM, sjSDM and boral receive binary occurrence responses. spOccupancy receives repeated detections and nondetections generated from the same latent occupancy state.",
    "The benchmark checks software execution and reproducibility. The settings are recorded in 09_configs/universal_benchmark_config.yml. Before interpreting fitted estimates, assess MCMC convergence and effective sample size or examine optimization diagnostics, as appropriate."
  )
)

studio_methods_markup <- function(text, extra_technical = "") {
  escaped <- htmltools::htmlEscape(text)
  tokens <- paste0("(?<![A-Za-z0-9_])(?:",
    extra_technical,
    "09_configs/universal_benchmark_config\\.yml|truth/(?:data_generation_config\\.yml|true_species_associations\\.csv)|",
    "01_benchmark_inputs|03_engine_outputs|09_configs|AUC|",
    "truth_vs_predictions\\.csv|generating_structure_alignment\\.csv|",
    "logit_occupancy_detection|probit_latent|truth_profile|effect_scale|association_strength|residual_sd|",
    "observation_noise_sd|newdata|MCMC|Hmsc-HPC|Hmsc|jSDM|GJAM|sjSDM|spOccupancy|boral|probit|logit",
    ")(?![A-Za-z0-9_])")
  hits <- gregexpr(tokens, escaped, perl = TRUE)
  matches <- regmatches(escaped, hits)[[1L]]
  if (length(matches)) regmatches(escaped, hits) <- list(paste0('<bdi dir="ltr">', matches, "</bdi>"))
  htmltools::HTML(escaped)
}

studio_write_benchmark_methods <- function(dir, generating_structure, app_dir) {
  content <- studio_benchmark_methods()
  tags <- htmltools::tags
  registry <- jsonlite::read_json(file.path(app_dir, "www", "studio-benchmark-results.json"))
  captions <- registry$values$generating_structure
  markdown <- c(paste("#", content$title), "", paste("Generating structure:", generating_structure),
                as.vector(rbind("", content$body)))
  writeLines(enc2utf8(markdown), file.path(dir, "benchmark_methods_summary.md"), useBytes = TRUE)
  studio_write_offline_benchmark_report(file.path(dir, "benchmark_methods_summary.html"),
    content$title, function(pack, t) {
      htmltools::tagList(tags$p(tags$strong(paste0(t("Generating structure"), ": ")),
        studio_methods_markup(studio_benchmark_structure_summary(pack, captions, generating_structure))),
        lapply(content$body, function(key) tags$p(studio_methods_markup(t(key)))))
    })
}

studio_write_offline_benchmark_report <- function(file, title, render_body, extra_style = NULL) {
  tags <- htmltools::tags
  head <- htmltools::tagList(tags$meta(charset = "UTF-8"), tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$title(title),
      tags$style(htmltools::HTML(paste(
        "body{margin:0;color:#17242b;background:#fff;font:16px/1.65 system-ui,sans-serif}",
        "main{max-width:76ch;margin:auto;padding:24px}",
        "h1{font-size:26px;line-height:1.25;margin:24px 0 16px}",
        "p,h1{overflow-wrap:anywhere}",
        "@media print{main{padding:0}}"
      ))),
      if (length(extra_style)) tags$style(htmltools::HTML(extra_style))
  )
  body <- tags$main(tags$article(tags$h1(title), render_body(list(), identity)))
  writeLines(enc2utf8(c("<!doctype html>", '<html lang="en" dir="ltr" translate="no">',
                       "<head>", as.character(head), "</head>", "<body>", as.character(body), "</body></html>")),
             file, useBytes = TRUE)
}

studio_observed_benchmark_prose <- function() {
  c(
    "Original observations are in 01_benchmark_inputs. Identifier maps and fit settings are in 09_configs.",
    "Per-engine results, diagnostics and runnable scripts are in 03_engine_outputs.",
    "These runs use observed data, not simulated truth. Review the diagnostics for each engine before drawing ecological conclusions.",
    "Without repeated observed visits, spOccupancy does not run. Its latent occupancy probability is not the probability of observing the species.",
    "This baseline uses common site predictors without trait, phylogenetic or spatial terms. Use the individual workflows to include them.",
    "Brier scores and AUC require observed test sites separate from training. With no observed test responses, predictions at new sites are projections, not validation."
  )
}
