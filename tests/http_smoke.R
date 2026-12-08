args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args) >= 1) as.integer(args[[1]]) else httpuv::randomPort()
if (!is.finite(port)) port <- httpuv::randomPort()
shiny::runApp(".", port = port, host = "127.0.0.1", launch.browser = FALSE)
