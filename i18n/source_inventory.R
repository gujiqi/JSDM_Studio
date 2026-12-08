# Run from the application root. This is a candidate inventory, not a translator.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
files <- unique(c("app.R", "run_shiny_backend.R", unlist(lapply(c("R", "workflow_scripts"), function(dir)
  list.files(dir, pattern = "[.][Rr]$", recursive = TRUE, full.names = TRUE)))))
parsed <- lapply(files, function(file) {
  tokens <- getParseData(parse(file = file, encoding = "UTF-8", keep.source = TRUE))
  strings <- tokens[tokens$token == "STR_CONST", c("line1", "text")]
  if (!nrow(strings)) return(NULL)
  decode <- function(src) tryCatch({
    value <- parse(text = src, keep.source = FALSE)[[1L]]
    if (is.character(value)) value else ""
  }, error = function(e) "")
  s <- vapply(strings$text, decode, "", USE.NAMES = FALSE)
  # Exclude single identifiers but retain multiple-word messages and fragments
  # embedded in checks, summaries, adapter output and dynamically composed UI.
  keep <- grepl("[A-Za-z]{2,}[[:space:]]+[A-Za-z]{2,}", s)
  if (!any(keep)) return(NULL)
  data.frame(file=file, line=strings$line1[keep], english=trimws(gsub("[[:space:]]+"," ",s[keep])))
})
literal <- unique(do.call(rbind, parsed))
packs <- list.files("www", "^studio-locale-.*[.]json$", full.names=TRUE)
for (path in packs) {
  lang <- sub("^studio-locale-(.*)[.]json$", "\\1", basename(path))
  pack <- jsonlite::fromJSON(path)
  literal[[lang]] <- literal$english %in% names(pack)
}
write.csv(literal, args[[1L]], row.names=FALSE, fileEncoding="UTF-8")
cat(nrow(literal), "candidate occurrences across", length(files), "parsed R sources;",
    length(unique(literal$english)), "different literals. Exact key presence only.\n")
