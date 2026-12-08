args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, dir.exists(args[1L]))
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
target <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
env <- new.env()
sys.source("workflow_scripts/universal_benchmark_runner.R", envir = env)
demo <- file.path(getwd(), "examples", "universal_benchmark")
required <- env$benchmark_required_files()
phylo_ref <- "truth/derived_phylogeny_correlation_reference.csv"
stopifnot(length(required) == 28L, phylo_ref %in% required, !anyDuplicated(required),
          all(file.exists(file.path(demo, required))))
invisible(env$load_benchmark_data(demo, allow_generate = FALSE))

full <- file.path(target, "benchmark-summary-complete.zip")
partial <- file.path(target, "benchmark-summary-missing-reference.zip")
metadata <- "truth/data_generation_config.yml"
complete <- tempfile("benchmark-complete-fixture-")
dir.create(complete)
dir.create(file.path(complete, "truth"))
stopifnot(all(file.copy(file.path(demo, required), file.path(complete, required))))
cfg <- yaml::read_yaml(file.path(complete, metadata))
cfg$generating_structure <- NULL
yaml::write_yaml(cfg, file.path(complete, metadata))
zip::zipr(full, required, root = complete, include_directories = FALSE, mode = "mirror")
zip::zipr(partial, setdiff(required, phylo_ref), root = demo, include_directories = FALSE, mode = "mirror")
stopifnot(setequal(zip::zip_list(full)$filename, required),
          setequal(zip::zip_list(partial)$filename, setdiff(required, phylo_ref)))
cat("BENCHMARK_CONTRACT_FIXTURES_OK: packaged example and two ZIP contracts verified\n")
