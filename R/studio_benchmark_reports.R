studio_result_report_markup <- function(text) {
  studio_methods_markup(text, paste0(
    "Hmsc Omega|Hmsc-HPC Eta/Lambda|GJAM corMu/sigMu|RMSE|ZIPs?|Brier|newdata\\.csv|",
    "link_aligned_template|observation_process_aligned_template|design_matrix_report\\.html|",
    "diagnostics/(?:engine_status\\.json|data_check_messages\\.csv|session_info\\.txt)|"))
}

studio_report_view <- function(data, registry, pack) {
  view <- studio_benchmark_display(data, registry, pack)
  mapped <- union(names(registry$values), names(registry$prefixLabels))
  for (field in intersect(names(data), setdiff(studio_benchmark_text_columns, mapped))) {
    view[[field]] <- studio_catalog_lookup(pack, view[[field]])
  }
  view
}

studio_report_header <- function(field, registry, pack) {
  label <- registry$headers[[field]]
  if (!is.null(label)) return(studio_catalog_lookup(pack, label))
  pack[[paste0("table:", field)]] %||% field
}

studio_report_table <- function(data, registry, pack, id, title,
                                identifiers = character(), logical_fields = character()) {
  tags <- htmltools::tags
  t <- function(key) studio_catalog_lookup(pack, key)
  fields <- names(data)
  view <- studio_report_view(data, registry, pack)
  header <- function(field) studio_report_header(field, registry, pack)
  cell <- function(i, field) {
    original <- data[[field]][i]
    raw <- as.character(original)
    if (!is.na(raw) && !nzchar(raw) && field %in% c("note", "reason", "prediction_note")) return(tags$td())
    if (is.na(original) || (is.numeric(original) && !is.finite(original)) || !nzchar(raw)) {
      return(tags$td(class = "report-unavailable", t("Unavailable")))
    }
    if (field == "status") {
      state <- if (!identical(raw, view[[field]][i])) view[[field]][i] else
        pack[[paste0("status:", raw)]] %||% raw
      return(tags$td(`data-value` = raw, if (state != raw) tags$span(state),
        tags$bdi(class = "report-identifier", dir = "ltr", raw)))
    }
    if (field %in% logical_fields && raw %in% c("TRUE", "FALSE"))
      return(tags$td(`data-value` = raw, t(if (raw == "TRUE") "Yes" else "No")))
    if (field %in% identifiers || is.numeric(original))
      return(tags$td(`data-value` = raw, tags$bdi(dir = "ltr", raw)))
    shown <- as.character(view[[field]][i])
    tags$td(`data-value` = if (field %in% c("alignment", "comparison", "generating_structure")) raw,
      studio_result_report_markup(shown))
  }
  tags$section(`data-report-section` = id,
    tags$h2(t(title)),
    if (nrow(data)) tags$div(class = "report-table-wrap", role = "region", tabindex = "0", `aria-label` = t(title),
      tags$table(`data-report-table` = id,
        tags$thead(tags$tr(lapply(fields, function(field) tags$th(scope = "col", `data-field` = field, header(field))))),
        tags$tbody(lapply(seq_len(nrow(data)), function(i) tags$tr(lapply(fields, function(field) cell(i, field)))))))
    else tags$p(class = "report-unavailable", t("No data available in table")))
}

studio_report_markdown_table <- function(data, registry, pack) {
  t <- function(key) studio_catalog_lookup(pack, key)
  if (!nrow(data)) return(t("No data available in table"))
  view <- studio_report_view(data, registry, pack)
  row <- function(values) {
    visible <- htmltools::htmlEscape(as.character(values))
    visible <- gsub("|", "&#124;", visible, fixed = TRUE)
    visible <- gsub("[\r\n]+", " ", visible)
    paste0("| ", paste(visible, collapse = " | "), " |")
  }
  body <- vapply(seq_len(nrow(data)), function(i) row(vapply(names(data), function(field) {
    raw <- data[[field]][i]
    if (is.na(raw) || (is.numeric(raw) && !is.finite(raw)) || !nzchar(as.character(raw))) return(t("Unavailable"))
    if (field == "status") {
      state <- pack[[paste0("status:", raw)]] %||% as.character(view[[field]][i])
      if (state != raw) return(paste0(state, " (", raw, ")"))
    }
    if (is.logical(raw)) return(t(if (raw) "Yes" else "No"))
    as.character(view[[field]][i])
  }, "")), "")
  c(row(vapply(names(data), studio_report_header, "", registry = registry, pack = pack)),
    row(rep("---", ncol(data))), body)
}

studio_write_simulation_markdown <- function(file, app_dir, structure, statuses, rules) {
  pack <- list()
  t <- identity
  registry <- jsonlite::read_json(file.path(app_dir, "www", "studio-benchmark-results.json"))
  fields <- c("engine", "status", "runtime_seconds", "zip_size_kb", "file_count")
  content <- c(paste("#", t("Simulation benchmark report")), "",
    paste0(t("Report generated at"), ": ", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    paste0(t("Generating structure"), ": ", studio_benchmark_structure_summary(pack, registry$values$generating_structure, structure)), "",
    t(studio_benchmark_methods()$body[[1L]]), "",
    paste("##", t("Engine run status")), "", studio_report_markdown_table(statuses[, fields, drop = FALSE], registry, pack), "",
    paste("##", t("Comparison rules")), "", studio_report_markdown_table(rules, registry, pack), "",
    paste("##", t("Diagnostics")), "",
    t("Check diagnostics/engine_status.json, diagnostics/data_check_messages.csv and diagnostics/session_info.txt in each engine's output folder when available."))
  writeLines(enc2utf8(content), file, useBytes = TRUE)
}

studio_matrix_report_prose <- function() c(
  "The same random seed, site and species counts, signal settings and engine settings were used for both generating structures.",
  "The codes link_aligned_template and observation_process_aligned_template indicate a partial match by link function or observation process. Neither means the data were generated by the engine's native simulator.",
  "Comparisons across generating structures are sensitivity checks. Do not rank engines using one seed, short chains or association estimates that target different quantities.",
  "For a publication study, repeat the simulations with different seeds, check convergence, and use each package's native simulator where available."
)

studio_write_design_matrix_reports <- function(dir, app_dir, statuses, recovery) {
  tags <- htmltools::tags
  registry <- jsonlite::read_json(file.path(app_dir, "www", "studio-benchmark-results.json"))
  title <- "Simulation design matrix"
  prose <- studio_matrix_report_prose()
  summary <- unique(recovery$evaluation_scope)
  status_fields <- c("engine", "generating_structure", "status", "alignment", "runtime_seconds",
    "native_package_simulation", "zip_size_kb", "file_count")
  result_fields <- c("engine", "generating_structure", "effect_direction_agreement",
    "in_sample_probability_rmse", "n_training_site_predictions")
  files <- c("engine", "generating_structure", "master_zip", "sha256")
  studio_write_offline_benchmark_report(file.path(dir, "design_matrix_report.html"), title,
    function(pack, t) {
      htmltools::tagList(
        lapply(prose, function(key) tags$p(studio_result_report_markup(t(key)))),
        studio_report_table(statuses[, status_fields, drop = FALSE], registry, pack, "status", "Engine run status",
          identifiers = "engine", logical_fields = "native_package_simulation"),
        studio_report_table(recovery[, result_fields, drop = FALSE], registry, pack, "prediction", "Truth-recovery summary",
          identifiers = "engine"),
        lapply(summary, function(key) tags$p(t(registry$values$evaluation_scope[[key]] %||% key))),
        tags$details(tags$summary(t("Output locations")),
          studio_report_table(statuses[, files, drop = FALSE], registry, pack, "files", "Output locations",
            identifiers = c("engine", "master_zip", "sha256")))
      )
    }, studio_simulation_report_style)
  content <- c(paste("#", title), "", "Open design_matrix_report.html to view the tables.",
    "", as.vector(rbind(prose, "")))
  writeLines(enc2utf8(content), file.path(dir, "DESIGN_AND_LIMITATIONS.md"), useBytes = TRUE)
}

studio_simulation_report_style <- paste(
  "main{max-width:1120px}section,details{margin-block:24px}",
  "h2{font-size:19px;line-height:1.35;margin:0 0 8px;overflow-wrap:anywhere}",
  "summary{cursor:pointer;font-weight:600;margin-block-end:8px}",
  ".report-table-wrap{max-width:100%;overflow:auto;border:1px solid #d9e3e6}",
  "table{border-collapse:collapse;width:100%;font-size:14px;line-height:1.45}",
  "th,td{text-align:start;padding:8px 10px;vertical-align:top;border-block-end:1px solid #e4eaed}",
  "th{background:#eef5f4;min-width:7rem}td{overflow-wrap:break-word}tbody tr:last-child td{border-block-end:0}",
  "td bdi{font-variant-numeric:tabular-nums;white-space:nowrap}",
  "table:not([data-report-table=rules]) :is(th,td):first-child{position:sticky;inset-inline-start:0}",
  "table:not([data-report-table=rules]) td:first-child{background:#fff}",
  ".report-identifier{display:block;font:12px/1.6 ui-monospace,monospace;color:#405561}",
  ".report-unavailable{color:#455b65}td[data-value] bdi{unicode-bidi:isolate}",
  "[data-report-table=files] td:not(:first-child){min-width:15rem}",
  "[data-report-table=files] bdi{white-space:normal;overflow-wrap:anywhere}",
  "[data-report-table=prediction] th{min-width:8em}",
  "[data-report-table=rules] td:last-child{min-width:13em}"
)

studio_write_observed_results <- function(dir, app_dir, results) {
  tags <- htmltools::tags
  registry <- jsonlite::read_json(file.path(app_dir, "www", "studio-benchmark-results.json"))
  title <- "Observed-data benchmark report"
  prose <- studio_observed_benchmark_prose()
  studio_write_offline_benchmark_report(file.path(dir, "observed_benchmark_report.html"), title,
    function(pack, t) {
      htmltools::tagList(
        lapply(prose, function(key) tags$p(class = "report-overview", studio_result_report_markup(t(key)))),
        studio_report_table(results$status, registry, pack, "status", "Engine run status", identifiers = "engine"),
        studio_report_table(results$prediction, registry, pack, "prediction", "Prediction metrics", identifiers = "engine"),
        studio_report_table(results$rules, registry, pack, "rules", "Comparison rules")
      )
    }, studio_simulation_report_style)
  studio_write_observed_readme(dir)
}

studio_write_observed_readme <- function(dir) {
  index <- "Open 07_reports/observed_benchmark_report.html to view the tables."
  text <- c("Observed-data benchmark report", "", index, "", as.vector(rbind(studio_observed_benchmark_prose(), "")))
  writeLines(enc2utf8(text), file.path(dir, "README.txt"), useBytes = TRUE)
}

studio_write_simulation_reports <- function(out6, out7, app_dir, structure, statuses, metrics, direction, rules) {
  tags <- htmltools::tags
  registry <- jsonlite::read_json(file.path(app_dir, "www", "studio-benchmark-results.json"))
  location_fields <- c("engine", "output_folder", "zip", "diagnostics")
  file_data <- statuses[, intersect(location_fields, names(statuses)), drop = FALSE]
  status_data <- statuses[, setdiff(names(statuses), location_fields[-1L]), drop = FALSE]
  generated <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  render <- function(include_rules) function(pack, t) {
    make_table <- function(data, id, title, ...) studio_report_table(data, registry, pack, id, title, ...)
    htmltools::tagList(
      if (include_rules) tags$p(tags$strong(paste0(t("Report generated at"), ": ")), tags$bdi(dir = "ltr", generated)),
      tags$p(tags$strong(paste0(t("Generating structure"), ": ")),
        studio_methods_markup(studio_benchmark_structure_summary(pack, registry$values$generating_structure, structure))),
      tags$p(studio_methods_markup(t(studio_benchmark_methods()$body[[1L]]))),
      make_table(status_data, "status", "Engine run status", identifiers = "engine", logical_fields = "native_package_simulation"),
      if (include_rules) make_table(rules, "rules", "Comparison rules", logical_fields = "comparable"),
      make_table(metrics, "prediction", "Prediction metrics", identifiers = "engine"),
      tags$p(t("Unavailable values are not zeros. These results must not be used to rank engines.")),
      tags$p(studio_methods_markup(t("Probability-scale prediction errors currently use the same in-sample simulated truth and matched IDs; they are not an independent hold-out validation or an engine ranking."))),
      make_table(direction, "direction", "Agreement in effect direction", identifiers = "engine"),
      tags$p(studio_methods_markup(t("Comparable as sign agreement only; effect scales differ by engine."))),
      if (!include_rules) tags$p(studio_result_report_markup(t(
        "Hmsc Omega, Hmsc-HPC Eta/Lambda, jSDM residual correlations, GJAM corMu/sigMu, spOccupancy latent factors, sjSDM covariance and boral residual correlations are not the same parameter."))),
      tags$details(tags$summary(t("Output locations")),
        make_table(file_data, "files", "Output locations", identifiers = location_fields))
    )
  }
  studio_write_offline_benchmark_report(file.path(out6, "compare_models_report.html"),
    "Simulation model comparison", render(FALSE), studio_simulation_report_style)
  studio_write_offline_benchmark_report(file.path(out7, "master_report.html"),
    "Simulation benchmark report", render(TRUE), studio_simulation_report_style)
}
