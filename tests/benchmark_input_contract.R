args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
if (.Platform$OS.type == "windows") .libPaths(R.home("library"), include.site = FALSE)
previous <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
runner <- "workflow_scripts/universal_benchmark_runner.R"
before <- as.list(parse(file.path(previous, runner), keep.source = FALSE))
after <- as.list(parse(runner, keep.source = FALSE))
contract_declarations <- function(expr) {
  if (!is.call(expr)) return(FALSE)
  if (identical(expr[[1L]], as.name("<-")) && identical(expr[[2L]], as.name("benchmark_required_files"))) return(TRUE)
  identical(expr[[1L]], as.name("source")) &&
    identical(expr[[2L]], quote(file.path(app_dir, "R", "benchmark_input_contract.R")))
}
unchanged <- function(exprs) Filter(function(expr) !contract_declarations(expr), exprs)
stopifnot(identical(unchanged(before), unchanged(after)))
old <- new.env()
current <- new.env()
sys.source(file.path(previous, runner), envir = old)
sys.source(runner, envir = current)
stopifnot(identical(old$benchmark_required_files(), current$benchmark_required_files()))
spec <- current$benchmark_input_contract()
relative <- c("examples/universal_benchmark", "examples/universal_benchmark_cases")
unchanged_files <- 0L
for (dir in relative) {
  files <- list.files(dir, recursive = TRUE)
  stopifnot(identical(files, list.files(file.path(previous, dir), recursive = TRUE)),
            identical(unname(tools::md5sum(file.path(dir, files))),
                      unname(tools::md5sum(file.path(previous, dir, files)))))
  unchanged_files <- unchanged_files + length(files)
}
demo <- file.path(getwd(), "examples", "universal_benchmark")
invisible(current$load_benchmark_data(demo, allow_generate = FALSE))
legacy <- list.dirs("examples/universal_benchmark_cases", recursive = FALSE, full.names = TRUE)
missing_legacy <- lapply(legacy, function(dir) spec$File[!file.exists(file.path(dir, spec$File))])
names(missing_legacy) <- basename(legacy)
stopifnot(length(legacy) == 7L, all(lengths(missing_legacy) >= 1L))
jsonlite::write_json(list(run = basename(getwd()), requiredFiles = spec$File,
  unchangedRunnerExpressions = length(unchanged(after)), unchangedPackagedInputFiles = unchanged_files,
  packagedExampleLoads = TRUE, preservedLegacyCasesAndMissingAssets = missing_legacy),
  args[2L], pretty = TRUE, auto_unbox = TRUE)
cat("BENCHMARK_INPUT_CONTRACT_OK:", nrow(spec), "inputs and", unchanged_files, "unchanged packaged files\n")
