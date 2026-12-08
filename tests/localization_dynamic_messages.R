args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1)
collect <- function(expr) {
  if (is.character(expr)) return(expr)
  if (is.expression(expr) || is.call(expr)) {
    return(unlist(lapply(as.list(expr), function(node) tryCatch(collect(node), error = function(e) NULL)),
                  use.names = FALSE))
  }
  character()
}

project <- collect(parse("R/project_recommendations.R", encoding = "UTF-8"))
app <- parse("app.R", encoding = "UTF-8")
server <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) &&
                   identical(x[[2]], as.name("server")), as.list(app))[[1L]]
dynamic <- c(project, collect(server))
dynamic <- unique(trimws(dynamic[grepl("^[A-Z][A-Za-z][^\r\n]{4,}[.!?]$", dynamic)]))
jsonlite::write_json(sort(dynamic), args[[1]], pretty = TRUE)
cat(length(dynamic), "static message literals to supplement the browser inventory.\n")
