# =============================================================================
# 06_recetox_mapping_v3.R
# =============================================================================

library(eihrmsSimilarity)

params <- eihrms_default_params()
params$min_mz <- 35; params$max_mz <- 650; params$noise_thr <- 0.01
params$topK <- 200; params$class_detection_ppm <- 15

spectra_all <- build_spectra_from_msp("RECETOX_merged.msp", params,
                                       require_ri = FALSE, progress = TRUE)
df <- spectra_all$df_spec
cat("Total loaded:", nrow(df), "\n")

log_v3 <- read.csv("output/matching_log_v3.csv", stringsAsFactors = FALSE)
nist_matched_ik14 <- log_v3$inchikey_14[log_v3$matched == "yes"]
cat("NIST+Wiley matched IK14:", length(nist_matched_ik14), "\n")

stripped <- read.csv("output/recetox_derivatives_stripped.csv", stringsAsFactors = FALSE)
deriv_to_parent <- setNames(stripped$parent_inchikey14[stripped$status == "ok"],
                            substr(stripped$orig_inchikey[stripped$status == "ok"], 1, 14))

deriv_pattern <- "TMS|TBDMS|MEOX|_derivative"
is_deriv <- grepl(deriv_pattern, df$id, ignore.case = TRUE)

df$match_ik14 <- NA_character_
df$match_source <- NA_character_

for (i in seq_len(nrow(df))) {
  ik <- df$inchikey[i]
  if (is.na(ik) || nchar(ik) < 14 || ik == "") next
  ik14 <- substr(ik, 1, 14)

  if (!is_deriv[i]) {
    if (ik14 %in% nist_matched_ik14) {
      df$match_ik14[i] <- ik14
      df$match_source[i] <- "non_derivative"
    }
  } else {
    parent_ik14 <- deriv_to_parent[ik14]
    if (!is.na(parent_ik14) && parent_ik14 %in% nist_matched_ik14) {
      df$match_ik14[i] <- parent_ik14
      df$match_source[i] <- "tms_stripped"
    } else if (ik14 %in% nist_matched_ik14) {
      df$match_ik14[i] <- ik14
      df$match_source[i] <- "derivative_direct"
    }
  }
}

cat("\n=== Mapping Summary ===\n")
cat("Total entries:", nrow(df), "\n")
cat("Matched:", sum(!is.na(df$match_ik14)), "\n")
cat("Unmatched:", sum(is.na(df$match_ik14)), "\n")
print(table(df$match_source, useNA = "ifany"))

out <- data.frame(
  idx = seq_len(nrow(df)),
  id = df$id,
  orig_inchikey = df$inchikey,
  match_ik14 = df$match_ik14,
  match_source = df$match_source,
  stringsAsFactors = FALSE
)
write.csv(out, "output/recetox_mapping_v3.csv", row.names = FALSE)
cat("\nWrote output/recetox_mapping_v3.csv\n")

matched_ik14 <- unique(df$match_ik14[!is.na(df$match_ik14)])
cat("Unique match_ik14 (RECETOX side):", length(matched_ik14), "\n")
