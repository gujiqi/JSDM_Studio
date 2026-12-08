# Translate a presentation copy before DT builds its search/filter index.
# Never pass translated data to model functions, config writers or downloads.
studio_identifier <- function(text) {
  shiny::tags$span(translate = "no", class = "notranslate", `data-studio-no-i18n` = NA, text)
}

studio_upload_caption <- function(role, files, code, qualifier) {
  tags <- shiny::tags
  tags$span(class = "studio-upload-caption", `data-role` = role, `data-files` = files,
    `data-code` = code, `data-qualifier` = qualifier,
    if (nzchar(files)) htmltools::tagList(studio_identifier(files), " / "),
    tags$span(role),
    if (nzchar(code)) htmltools::tagList(" · ", studio_identifier(code)),
    if (nzchar(qualifier)) htmltools::tagList(" · ", tags$span(qualifier)))
}

studio_upload_caption_text <- function(caption, lookup = identity) {
  paste0(if (nzchar(caption[["data-files"]])) paste0(caption[["data-files"]], " / "),
         lookup(caption[["data-role"]]),
         if (nzchar(caption[["data-code"]])) paste0(" · ", caption[["data-code"]]),
         if (nzchar(caption[["data-qualifier"]])) paste0(" · ", lookup(caption[["data-qualifier"]])))
}

studio_locale_catalog <- function(input, app_dir) {
  packs <- new.env(parent = emptyenv())
  function() {
    lang <- input$studio_ui_locale
    if (!is.character(lang) || length(lang) != 1L || !lang %in% names(studio_languages)) lang <- "en"
    if (!exists(lang, envir = packs, inherits = FALSE)) {
      packs[[lang]] <- structure(if (lang == "en") list() else jsonlite::read_json(
        file.path(app_dir, "www", sprintf("studio-locale-%s.json", lang))), locale = lang)
    }
    packs[[lang]]
  }
}

studio_catalog_lookup <- function(pack, value) {
  if (!length(pack)) return(value)
  src <- as.character(value)
  found <- match(src, names(pack))
  src[!is.na(found)] <- unlist(pack[found[!is.na(found)]], use.names = FALSE)
  src
}

studio_catalog_template <- function(pack, key, fields = list()) {
  message <- studio_catalog_lookup(pack, key)
  matches <- gregexpr("\\{[A-Za-z][A-Za-z0-9_]*\\}", message, perl = TRUE)
  tokens <- regmatches(message, matches)[[1L]]
  regmatches(message, matches) <- list(vapply(tokens, function(token) {
    name <- substr(token, 2L, nchar(token) - 1L)
    as.character(fields[[name]] %||% token)
  }, character(1)))
  message
}

studio_message_tag <- function(key, fields = list()) {
  shiny::tags$span(`data-studio-message` = key,
    `data-studio-fields` = jsonlite::toJSON(fields, auto_unbox = TRUE),
    studio_catalog_template(list(), key, fields))
}

studio_message_error <- function(key, fields = list(), diagnostic = studio_catalog_template(list(), key, fields)) {
  stop(errorCondition(diagnostic, class = "studio_message_error", key = key, fields = fields))
}

studio_activity <- function(key, fields = list(), label_fields = list()) {
  list(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), key = key, fields = fields, label_fields = label_fields)
}

studio_activity_lines <- function(pack, entries) {
  vapply(entries, function(entry) {
    labels <- lapply(entry$label_fields, function(key) studio_catalog_lookup(pack, key))
    paste0(entry$time, "  ", studio_catalog_template(pack, entry$key, c(entry$fields, labels)))
  }, character(1), USE.NAMES = FALSE)
}

studio_table_renderer <- function(catalog) {
  function(data, text = character(), status = character(), logical = character(),
           headers = TRUE, project = FALSE, options = list(), header_labels = character(), ...) {
    pack <- catalog()
    lookup <- function(value) studio_catalog_lookup(pack, value)
    states <- function(value) {
      display <- lookup(paste0("status:", value))
      ifelse(is.na(value) | display == paste0("status:", value), value, display)
    }
    if (length(pack)) {
      for (key in intersect(text, names(data))) data[[key]] <- lookup(data[[key]])
      for (key in intersect(status, names(data))) data[[key]] <- states(data[[key]])
      if (project) {
        is_project <- data$Field == "Project"
        data$Field <- lookup(data$Field)
        data$Value[!is_project] <- vapply(data$Value[!is_project], function(v) {
          if (v %in% c("TRUE", "FALSE")) lookup(if (v == "TRUE") "Yes" else "No") else lookup(v)
        }, "")
      }
    }
    for (key in intersect(logical, names(data))) {
      value <- as.character(data[[key]])
      yes_no <- value %in% c("TRUE", "FALSE")
      value[yes_no] <- lookup(ifelse(value[yes_no] == "TRUE", "Yes", "No"))
      data[[key]] <- value
    }

    replace_tokens <- function(message, tokens) {
      for (key in names(tokens)) message <- gsub(key, tokens[[key]], message, fixed = TRUE)
      message
    }
    page_info <- lookup("Showing {first} to {last} of {total} entries")
    options$language <- utils::modifyList(list(
      emptyTable = lookup("No data available in table"), zeroRecords = lookup("No matching records found"),
      search = lookup("Search:"), processing = lookup("Processing..."),
      lengthMenu = replace_tokens(lookup("Show {count} entries"), c("{count}" = "_MENU_")),
      info = replace_tokens(page_info, c("{first}" = "_START_", "{last}" = "_END_", "{total}" = "_TOTAL_")),
      infoEmpty = replace_tokens(page_info, c("{first}" = "0", "{last}" = "0", "{total}" = "0")),
      infoFiltered = replace_tokens(lookup("(filtered from {total} total entries)"), c("{total}" = "_MAX_")),
      paginate = list(first = lookup("First page"), last = lookup("Last page"),
                      previous = lookup("Previous"), "next" = lookup("Next")),
      aria = list(sortAscending = paste0(": ", lookup("Activate to sort ascending")),
                  sortDescending = paste0(": ", lookup("Activate to sort descending")))
    ), options$language %||% list())
    header_keys <- paste0("table:", names(data))
    source_labels <- names(data)
    source_labels[source_labels %in% c("Size_KB", "zip_size_kb")] <- "File size (KiB)"
    labels <- if (headers) ifelse(header_keys %in% names(pack), lookup(header_keys), lookup(source_labels)) else names(data)
    overridden <- intersect(names(data), names(header_labels))
    labels[match(overridden, names(data))] <- lookup(header_labels[overridden])
    # DT otherwise defers redraws inside hidden tabs without replaying them
    # when some Shiny accordion/tab combinations are reopened.
    DT::datatable(data, options = options, colnames = labels, lazyRender = FALSE,
                  class = paste("display studio-localized-table", paste0("studio-table-lang-", attr(pack, "locale"))), ...)
  }
}

studio_read_preview_specs <- function(path) {
  groups <- jsonlite::read_json(path, simplifyVector = TRUE)
  rows <- lapply(names(groups), function(engine) {
    inputs <- groups[[engine]]
    data.frame(Engine = engine, Id = names(inputs),
               SuggestedName = vapply(inputs, `[[`, "", 1L), Label = vapply(inputs, `[[`, "", 2L),
               row.names = NULL, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

studio_file_preview <- function(file) {
  message <- function(text, diagnostic = NULL) {
    list(kind = "message", data = data.frame(Message = text), diagnostic = diagnostic)
  }
  if (is.null(file) || !nrow(file)) return(message("No uploaded file available for preview."))
  path <- file$Datapath
  ext <- tolower(tools::file_ext(file$Name))
  if (!file.exists(path)) return(message("The uploaded temporary file is no longer available."))

  kind <- "data"
  dat <- tryCatch({
    if (ext == "csv") {
      read.csv(path, nrows = 100, check.names = FALSE, stringsAsFactors = FALSE)
    } else if (ext %in% c("tsv", "tab")) {
      read.delim(path, nrows = 100, check.names = FALSE, stringsAsFactors = FALSE)
    } else if (ext %in% c("txt", "tre", "tree", "nwk", "log", "yml", "yaml", "json")) {
      kind <- "lines"
      lines <- readLines(path, n = 100, warn = FALSE, encoding = "UTF-8")
      data.frame(Line = seq_along(lines), Text = lines, stringsAsFactors = FALSE)
    } else {
      return(message("This file format has no preview. The file remains uploaded."))
    }
  }, error = identity)
  if (inherits(dat, "error")) {
    return(message("The preview could not read this file.", conditionMessage(dat)))
  }
  if (!nrow(dat)) return(message("The file was readable but has no rows to preview."))
  list(kind = kind, data = dat, diagnostic = NULL)
}

# The columns below contain application-authored descriptors. All other
# benchmark cells (species, predictor names, file paths, etc.) stay raw.
studio_benchmark_text_columns <- c("alignment", "comparison", "comparison_rule", "comparable", "note", "rule", "reason",
                                  "effect_type", "association_type", "prediction_scale", "scale")

studio_benchmark_structure_summary <- function(pack, labels, code) {
  if (!is.character(code) || length(code) != 1L || is.na(code) || !nzchar(trimws(code)) || identical(code, "unknown"))
    return(studio_catalog_lookup(pack, "Not recorded"))
  label <- labels[[code]]
  if (is.null(label)) return(studio_catalog_template(pack, "Unrecognized structure ({code})", list(code = code)))
  paste0(studio_catalog_lookup(pack, label), " (", code, ")")
}

studio_benchmark_display <- function(data, registry, pack) {
  filters <- unlist(registry$categoricalFilters, use.names = FALSE)
  fallback <- unlist(registry$lookupUnmapped, use.names = FALSE)
  fields <- union(names(registry$values), names(registry$prefixLabels))
  for (field in intersect(names(data), fields)) {
    values <- as.character(data[[field]])
    labels <- registry$values[[field]]
    known <- match(values, names(labels))
    resolved <- !is.na(known)
    values[resolved] <- studio_catalog_lookup(pack, unlist(labels[known[resolved]], use.names = FALSE))
    prefixes <- registry$prefixLabels[[field]]
    for (prefix in names(prefixes)) {
      hits <- which(!resolved & !is.na(values) & startsWith(values, prefix) & nchar(values) > nchar(prefix))
      spec <- prefixes[[prefix]]
      values[hits] <- vapply(substring(values[hits], nchar(prefix) + 1L), function(tail) {
        if (identical(spec$argument, "status")) {
          label <- registry$values$status[[tail]]
          tail <- if (!is.null(label)) studio_catalog_lookup(pack, label) else
            pack[[paste0("status:", tail)]] %||% tail
        }
        studio_catalog_template(pack, spec$label, stats::setNames(list(tail), spec$argument))
      }, "")
      resolved[hits] <- TRUE
    }
    if (field %in% fallback) values[!resolved] <- studio_catalog_lookup(pack, values[!resolved])
    data[[field]] <- if (field %in% filters && any(!is.na(values))) factor(values) else values
  }
  data
}

studio_benchmark_filter_binding <- function(widget, raw, display, fields, run) {
  fields <- intersect(fields, names(raw))
  fields <- fields[vapply(display[fields], is.factor, logical(1))]
  if (!length(fields) || is.null(run)) return(widget)
  columns <- lapply(fields, function(field) {
    codes <- as.character(raw[[field]])
    rows <- which(!is.na(codes) & !duplicated(codes))
    choices <- Map(function(code, label) list(code = code, label = label),
                   codes[rows], as.character(display[[field]][rows]))
    list(field = field, index = match(field, names(raw)) - 1L, choices = unname(choices))
  })
  htmlwidgets::onRender(widget, "function(el, x, state) { window.studioBindBenchmarkFilters(el, state); }",
                        data = list(run = run, columns = columns))
}
