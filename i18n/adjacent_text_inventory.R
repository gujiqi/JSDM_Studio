# List UI siblings that can become a single text node before localization.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
paths <- c("app.R", list.files("R", "\\.[Rr]$", recursive = TRUE, full.names = TRUE))
empty_arg <- unname(alist(x = ))
results <- list()

walk <- function(expr, file) {
  if (!is.call(expr) && !is.expression(expr)) return(invisible(NULL))
  children <- as.list(expr)
  if (is.call(expr)) {
    name <- paste(deparse(expr[[1L]]), collapse = "")
    children <- children[-1L]
    if (grepl("^(tags[$])?(div|p|li|span|small|strong|b|em|tagList|td|th)$", name)) {
      labels <- names(children)
      content <- unname(children[if (is.null(labels)) rep(TRUE, length(children)) else !nzchar(labels)])
      prose <- vapply(seq_along(content), function(i) {
        if (identical(content[i], empty_arg)) return(FALSE)
        value <- content[[i]]
        is.character(value) && length(value) == 1L && grepl("[A-Za-z]{2}", value)
      }, logical(1))
      if (length(prose) > 1L) {
        # Runs of direct sibling strings; HTML attributes are not DOM children.
        runs <- split(seq_along(content), cumsum(c(TRUE, diff(prose) != 0)))
        for (indices in runs) if (length(indices) > 1L && prose[indices[1L]]) {
          results[[length(results) + 1L]] <<- list(
            file = file, tag = name, fragments = unlist(content[indices], use.names = FALSE)
          )
        }
      }
    }
  }
  for (i in seq_along(children))
    if (!identical(unname(children[i]), empty_arg)) walk(children[[i]], file)
  invisible(NULL)
}
for (file in paths) walk(parse(file, encoding = "UTF-8"), file)
jsonlite::write_json(results, args[[1L]], auto_unbox = TRUE, pretty = TRUE)
cat(length(paths), "R sources parsed;", length(results), "adjacent prose candidates.\n")
