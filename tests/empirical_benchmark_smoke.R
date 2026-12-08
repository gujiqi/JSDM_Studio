source("R/empirical_benchmark.R")
write_upload <- function(dat, path) {
  write.csv(data.frame(site_id = rownames(dat), dat, check.names = FALSE), path, row.names = FALSE)
}
fixture <- function(path, real = FALSE) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (real) {
    d <- "examples/00_ACTUAL_UPLOAD_DATA/01_vascular_plants__ch06_whittaker_full_52x75/01_common_inputs"
    y <- read.csv(file.path(d, "Y_occurrence.csv"), row.names = 1, check.names = FALSE)
    x <- read.csv(file.path(d, "XData.csv"), row.names = 1, check.names = FALSE)["TMG"]
    h <- seq(1L, nrow(y), by = 5L)
    rank <- order(abs(colMeans(y[-h, , drop = FALSE]) - .4))
    y <- y[, head(rank, 6L), drop = FALSE]
  } else {
    set.seed(482)
    ids <- sprintf("%04d", 1:48)
    x <- data.frame(moisture = rnorm(48), "habitat type" = rep(c("Open", "Woodland"), 24),
                    row.names = ids, check.names = FALSE)
    h <- seq(1L, nrow(x), by = 4L)
    p <- plogis(outer(x$moisture, c(1, -.8, .4), "*"))
    occupied <- matrix(rbinom(length(p), 1L, p), 48, 3)
    species <- c("Species A", "Species-B", "Species C")
    cols <- lapply(1:3, function(i) {
      visits <- matrix(rbinom(length(p), 1L, .5), 48, 3) * occupied
      data.frame(visit_id = paste0("r", i), visits, check.names = FALSE)
    })
    y <- as.data.frame(Reduce(pmax, lapply(cols, function(z) as.matrix(z[-1]))))
    rownames(y) <- ids
    names(y) <- species
    raw <- do.call(rbind, lapply(cols, function(z) {
      names(z) <- c("visit_id", species)
      data.frame(site_id = ids[-h], z[-h, , drop = FALSE], check.names = FALSE)
    }))
    raw <- raw[-which(raw$site_id == ids[2] & raw$visit_id == "r3"), , drop = FALSE]
    y[ids[2], species] <- as.integer(colSums(raw[raw$site_id == ids[2], species, drop = FALSE]) > 0L)
    write.csv(raw, file.path(path, "visits.csv"), row.names = FALSE)
  }
  write_upload(y[-h, , drop = FALSE], file.path(path, "Y.csv"))
  write_upload(x[rev(setdiff(seq_len(nrow(x)), h)), , drop = FALSE], file.path(path, "XData.csv"))
  write_upload(x[h, , drop = FALSE], file.path(path, "newdata.csv"))
  write_upload(y[rev(h), rev(seq_len(ncol(y))), drop = FALSE], file.path(path, "test_y.csv"))
}
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  fixture(args[1], real = length(args) > 1L && args[2] == "real")
} else {
  d <- tempfile()
  fixture(d)
  x <- load_empirical_benchmark(d)
  stopifnot(nrow(x$Y) == 36L, ncol(x$Y) == 3L, nrow(x$newdata) == 12L, NROW(x$det) == 36L,
            all(x$site_map$site_id == sprintf("%04d", as.integer(x$site_map$site_id))),
            identical(names(x$X), c("x001", "x002")),
            identical(x$predictor_map$reference[2], "Open"), any(x$visit_count == 2L),
            identical(dim(x$test_y), c(12L, 3L)))
  f <- file.path(d, "XData.csv")
  dat <- read.csv(f, colClasses = "character", check.names = FALSE)
  dat[1, "site_id"] <- dat[2, "site_id"]
  write.csv(dat, f, row.names = FALSE)
  stopifnot(grepl("duplicate", tryCatch(load_empirical_benchmark(d), error = conditionMessage)))
  cat("EMPIRICAL_INPUT_CHECKS_OK\n")
}
