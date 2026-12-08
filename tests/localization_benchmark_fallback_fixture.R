args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, file.exists(args[1L]), !file.exists(args[2L]))
data <- utils::read.csv(args[1L], check.names = FALSE)
stopifnot(nrow(data) > 0L, "prediction_scale" %in% names(data))
codes <- c("count_mean", "normal_mean", "response", "unverified_engine_scale")
fixture <- data[rep(1L, length(codes)), , drop = FALSE]
fixture$prediction_scale <- codes
utils::write.csv(fixture, args[2L], row.names = FALSE)
