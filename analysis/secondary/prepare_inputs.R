# Inputs for the secondary analyses (written to secondary/inputs/).
# RECETOX names receive the same unique suffix as in the primary analysis
# (__REC_<row>), so that records with identical names are all retained.
# The RECETOX-to-NIST/Wiley mapping is converted to these unique names.
source("R/setup.R")
path <- file.path(required_path("PW_INPUTS"), "RECETOX_merged.msp")
lines <- pkg$repair_embedded_msp_record_starts(readLines(path, warn = FALSE))$lines
idx <- grep("^NAME: ", lines)
stopifnot(length(idx) == 651)
name <- trimws(sub("^NAME: ", "", lines[idx]))
id <- paste0(name, " __REC_", seq_along(idx))
lines[idx] <- paste0("NAME: ", id)
dir.create("secondary/inputs", recursive = TRUE, showWarnings = FALSE)
writeLines(lines, "secondary/inputs/RECETOX_merged.msp", useBytes = TRUE)
file.copy(file.path(required_path("PW_INPUTS"), "HREI-MSDB.msp"),
          "secondary/inputs/HREI-MSDB.msp", overwrite = TRUE)
# Keep the original mapped records. The package adds a newly available record
# only when its connectivity block is already among the mapped blocks.
if (Sys.getenv("PW_INCLUDE_LICENSED") == "yes") {
  mapping <- read.csv(file.path(required_path("PW_LICENSED"), "provenance", "recetox_mapping_v3.csv"))
  row <- match(mapping$id, name)
  stopifnot(!anyNA(row[!is.na(mapping$match_ik14)]))
  mapping$id <- id[row]
  write.csv(mapping, "secondary/inputs/mapping.csv", row.names = FALSE)
}
write.csv(data.frame(row = seq_along(idx), name, id), "secondary/inputs/record_ids.csv",
          row.names = FALSE)
