# Run from the application root with its bundled R runtime.
source("R/jsdm_adapter.R")
stopifnot(as.character(utils::packageVersion("jSDM")) == "0.2.7")

x <- seq(-1, 1, length.out = 24)
Y <- cbind(
  sp1 = as.integer(x > -0.5),
  sp2 = as.integer(x < 0.5),
  sp3 = as.integer(seq_along(x) %% 3 == 0)
)
rownames(Y) <- paste0("site", seq_along(x))
X <- data.frame(x = x, row.names = rownames(Y))
fit <- studio_jsdm_constrained_function()
model <- fit(burnin = 50, mcmc = 50, thin = 1, presence_data = Y,
             site_data = X, site_formula = ~ ., n_latent = 1,
             site_effect = "random", nchains = 2, ncores = 1,
             seed = c(1234, 1235), verbose = 0)
stopifnot(length(model) == 2L, all(vapply(model, inherits, logical(1), "jSDM")))

out <- tempfile("jsdm-single-axis-")
dir.create(out)
write_jsdm_reproducible_script(out)
script <- file.path(out, "reproducible_script", "run_this_jSDM_analysis.R")
invisible(parse(file = script))
lines <- readLines(script, warn = FALSE)
stopifnot(any(grepl("studio_jsdm_constrained_function <- function", lines, fixed = TRUE)),
          any(grepl("do.call(studio_jsdm_constrained_function(), common)", lines, fixed = TRUE)))
unlink(out, recursive = TRUE)
cat("jSDM single-axis constrained fit and replay script passed.\n")
