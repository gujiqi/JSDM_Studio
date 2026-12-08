args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Pass probit and logit benchmark data directories")

check_case <- function(dir, expected_structure, inverse_link) {
  cfg <- yaml::read_yaml(file.path(dir, "truth", "data_generation_config.yml"))
  stopifnot(identical(cfg$generating_structure, expected_structure))
  stopifnot(grepl("not a native package", cfg$generator_implementation, fixed = TRUE))
  read_matrix <- function(name) as.matrix(read.csv(file.path(dir, name), row.names = 1,
                                                     check.names = FALSE))
  eta <- read_matrix("truth/latent_occurrence.csv")
  prob <- read_matrix("truth/occurrence_probability.csv")
  y <- read_matrix("Y_occurrence.csv")
  det <- read_matrix("spOccupancy_y_detection.csv")
  stopifnot(identical(dim(eta), dim(prob)), identical(dim(prob), dim(y)))
  stopifnot(identical(rownames(y), rownames(prob)), identical(colnames(y), colnames(prob)))
  stopifnot(all(y %in% 0:1), all(prob >= 0.02 & prob <= 0.98))
  expected <- pmin(pmax(inverse_link(eta), 0.02), 0.98)
  stopifnot(max(abs(expected - prob)) < 0.00012)
  stopifnot(nrow(det) == nrow(y), ncol(det) == ncol(y) * cfg$n_visits)
  for (species in colnames(y)) {
    cols <- grep(paste0("^", species, "_rep[0-9]+$"), colnames(det))
    stopifnot(length(cols) == cfg$n_visits)
    stopifnot(all(det[, cols, drop = FALSE] <= y[, species]))
  }
  script <- paste(readLines(file.path(dir, "truth", "data_generation_script.R")), collapse = "\n")
  stopifnot(grepl(paste0("--generating_structure=", expected_structure), script, fixed = TRUE))
  cat(expected_structure, "PASS", nrow(y), "sites", ncol(y), "species\n")
}

check_case(args[[1]], "probit_latent", stats::pnorm)
check_case(args[[2]], "logit_occupancy_detection", stats::plogis)
