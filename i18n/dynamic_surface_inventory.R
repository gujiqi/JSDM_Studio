# Inventory statically discoverable Shiny branches and server-rendered surfaces.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
paths <- c("app.R", list.files("R", "\\.[Rr]$", recursive = TRUE, full.names = TRUE))
empty_arg <- unname(alist(x = ))
out <- list()
renderers <- c("renderUI", "renderText", "renderPrint", "renderDT", "renderTable",
               "renderPlot", "renderImage", "downloadHandler")

name_of <- function(call) {
  if (!is.call(call)) return("")
  name <- paste(deparse(call[[1L]]), collapse = "")
  sub("^.*::", "", name)
}
describe <- function(value) paste(deparse(value), collapse = " ")
record <- function(file, kind, name, literal) {
  out[[length(out) + 1L]] <<- list(file = file, kind = kind, name = name, literal = literal)
}
walk <- function(expr, file) {
  if (!is.call(expr) && !is.expression(expr)) return(invisible(NULL))
  call_name <- name_of(expr)
  if (identical(call_name, "conditionalPanel")) {
    parameters <- as.list(expr)[-1L]
    i <- match("condition", names(parameters), nomatch = 1L)
    value <- if (length(parameters) && !identical(unname(parameters[i]), empty_arg))
      parameters[[i]] else NULL
    record(file, "conditionalPanel", if (is.character(value)) value else describe(value),
           is.character(value))
  } else if (call_name %in% c("<-", "=") && length(expr) == 3L) {
    lhs <- expr[[2L]]
    rhs <- expr[[3L]]
    surface <- name_of(rhs)
    if (surface %in% renderers && identical(name_of(lhs), "$") &&
        length(lhs) == 3L && identical(lhs[[2L]], as.name("output"))) {
      record(file, surface, as.character(lhs[[3L]]), TRUE)
    }
  }
  children <- as.list(expr)
  if (is.call(expr)) children <- children[-1L]
  for (i in seq_along(children)) if (!identical(unname(children[i]), empty_arg))
    walk(children[[i]], file)
  invisible(NULL)
}
for (file in paths) walk(parse(file, encoding = "UTF-8"), file)
jsonlite::write_json(list(scope = paths, candidates = out), args[[1L]],
                     auto_unbox = TRUE, pretty = TRUE)
if (length(out)) print(table(vapply(out, function(x) x$kind, "")))
