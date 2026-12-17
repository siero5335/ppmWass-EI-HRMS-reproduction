# Read the two GC-EI-HRMS libraries and build normalized fragment spectra.
# Output: output/processed.rds (643 RECETOX and 329 HREI-MSDB records).
source("R/setup.R")
inputs <- required_path("PW_INPUTS")

# Preprocessing (manuscript Methods): m/z 35-650, 1% intensity threshold,
# up to 200 centroids. Centroiding within 10 ppm is the package default.
params <- pkg$eihrms_default_params()
params$min_mz <- 35
params$max_mz <- 650
params$noise_thr <- 0.01
params$topK <- 200L
params$class_detection_ppm <- params$tol_ppm <- 15
params$use_parallel <- FALSE

# Keep records with at least two peaks, a retention index and an InChIKey
# of at least 14 characters. The retention index does not enter any score.
prepare <- function(path) {
  s <- pkg$build_spectra_from_msp(path, params, require_ri = FALSE, progress = FALSE)
  records <- s$df_spec
  valid <- vapply(s$frag_list, function(f) is.matrix(f) && nrow(f) >= 2 && any(f[,2] != 0), TRUE)
  keep <- which(valid & !is.na(records$RI) & !is.na(records$inchikey) & nchar(records$inchikey) >= 14)
  s$df_spec <- records[keep,]
  s$frag_list <- setNames(s$frag_list[keep], s$df_spec$id)
  s$loss_list <- setNames(s$loss_list[keep], s$df_spec$id)
  list(spectra = s[c("df_spec","frag_list","loss_list")])
}

# The parser identifies records by name. Make every name unique so that
# records with identical names but different peak lists are all retained.
# RECETOX: append the source row number (__REC_<row>).
unique_recetox_names <- function(input) {
  stopifnot(unname(tools::md5sum(input)) == "bb59c94c789f7f8202b758ae3fd0bf2f")
  lines <- pkg$repair_embedded_msp_record_starts(readLines(input, warn = FALSE))$lines
  idx <- grep("^NAME: ", lines)
  stopifnot(length(idx) == 651)
  lines[idx] <- paste0(trimws(lines[idx]), " __REC_", seq_along(idx))
  output <- tempfile(fileext = ".msp")
  writeLines(lines, output, useBytes = TRUE)
  output
}

# HREI-MSDB: append the database accession (__HREI_DB<DB#>).
unique_hrei_names <- function(input) {
  lines <- readLines(input, warn = FALSE)
  starts <- grep("^Name:", lines)
  ends <- c(starts[-1] - 1L, length(lines))
  for (i in seq_along(starts)) {
    block <- lines[starts[i]:ends[i]]
    db_line <- grep("^DB#:", block, value = TRUE)
    db_id <- if (length(db_line)) {
      trimws(sub("^DB#:[[:space:]]*", "", db_line[[1]]))
    } else {
      as.character(i)
    }
    name <- trimws(sub("^Name:[[:space:]]*", "", lines[starts[i]]))
    lines[starts[i]] <- paste0("Name: ", name, " __HREI_DB", db_id)
  }
  output <- tempfile(fileext = ".msp")
  writeLines(lines, output, useBytes = TRUE)
  output
}

rec <- unique_recetox_names(file.path(inputs, "RECETOX_merged.msp"))
hrei <- unique_hrei_names(file.path(inputs, "HREI-MSDB.msp"))
data <- list(RECETOX = prepare(rec),
             "HREI-MSDB" = prepare(hrei))
unlink(c(rec, hrei))
sizes <- vapply(data, function(x) length(x$spectra$frag_list), 1L)
print(sizes)
stopifnot(all(sizes == c(643, 329)))
saveRDS(data, "output/processed.rds")
