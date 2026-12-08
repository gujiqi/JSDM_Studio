invisible(source("app.R", local = TRUE))

scratch <- tempfile("workbench-contracts-")
dir.create(scratch)
write_input <- function(name, lines) {
  file <- file.path(scratch, name)
  writeLines(lines, file)
  file
}

xfile <- write_input("X.csv", c("rank,habitat", "1,wet", "2,dry", "3,open"))
stopifnot(identical(names(read_studio_csv(xfile)), c("rank", "habitat")))
xfile <- write_input("X.csv", c("habitat,rank", "wet,1", "dry,2", "open,3"))
stopifnot(identical(names(read_studio_csv(xfile)), c("habitat", "rank")))
y <- read_studio_csv(write_input("Y.csv", c("site_id,sp1,sp2", "001,1,0", "1,0,1", "003,1,1")))
x <- read_studio_csv(write_input("X.csv", c("site_id,rank", "001,1", "1,2", "003,3")))
stopifnot(identical(rownames(y), c("001", "1", "003")), !length(studio_row_order_issue(y, x, "X")))
bad_x <- x[c(2, 1, 3), , drop = FALSE]
stopifnot(!validate_hmsc(y, bad_x)$ok,
          !validate_hmschpc_full(y, bad_x, distribution = "probit")$ok,
          !validate_jsdm_full(y, bad_x)$ok,
          !validate_gjam_full(y, bad_x, single_type = "PA")$ok,
          !validate_spoccupancy_full(y, bad_x)$ok,
          !validate_sjsdm(y, bad_x)$ok,
          !validate_boral(y, bad_x)$ok)
duplicate <- write_input("duplicates.csv", c("site_id,sp1", "001,1", "001,0"))
stopifnot(is.null(read_csv_safe(duplicate)))
long <- read_studio_csv(write_input("long.csv", c("site,species,presence", "001,sp1,1", "001,sp2,0")),
                        id_columns = "", text_columns = c("site", "species"))
stopifnot(identical(long$site, rep("001", 2L)), nrow(long) == 2L)
types <- data.frame(response = c("sp2", "sp1"), typeName = c("DA", "PA"))
stopifnot(identical(parse_gjam_type_vector(y, types), c("PA", "DA")))
types$response[1L] <- "not_a_species"
stopifnot(!validate_gjam_full(y, x, type_table = types)$ok)
stopifnot(!validate_spoccupancy_full(y[, 1L, drop = FALSE], x)$ok,
          !validate_spoccupancy_full(y, x, model_type = "stPGOcc")$ok)

ref <- parameter_dictionary_data()
stopifnot(nrow(ref) >= 300L, !anyDuplicated(ref$input_id),
          all(c("hmsc_XFormula", "spocc_do_predict", "compare_hmsc_dir") %in% ref$input_id),
          !any(ref$input_id %in% c("parameter_dictionary_download", "spocc_k_fold")),
          grepl("latent occupancy", ref$explanation[ref$input_id == "spocc_do_predict"]))

cat("WORKBENCH_CONTRACTS_OK:", nrow(ref), "contextual parameter entries\n")
