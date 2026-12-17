# =============================================================================
# 01_extract_recetox_inchikeys.R
# =============================================================================

library(eihrmsSimilarity)

msp_file   <- "RECETOX_merged.msp"
output_csv <- "output/recetox_inchikeys.csv"

params <- eihrms_default_params()
params$min_mz  <- 35
params$max_mz  <- 650
params$noise_thr <- 0.01
params$topK    <- 200
params$class_detection_ppm <- 15

spectra_all <- build_spectra_from_msp(msp_file, params, require_ri = FALSE, progress = TRUE)
df <- spectra_all$df_spec
cat("Total loaded:", nrow(df), "\n")

deriv_pattern <- "TMS|TBDMS|MEOX|_derivative"
is_derivative <- grepl(deriv_pattern, df$id, ignore.case = TRUE)
cat("\nDerivative entries:", sum(is_derivative), "/", nrow(df), "\n")
cat("Non-derivative entries:", sum(!is_derivative), "/", nrow(df), "\n")

df_nonderiv <- df[!is_derivative, ]

has_inchikey <- !is.na(df_nonderiv$inchikey) &
                nchar(df_nonderiv$inchikey) >= 14 &
                df_nonderiv$inchikey != ""
cat("Non-derivative with valid InChIKey:", sum(has_inchikey), "/", nrow(df_nonderiv), "\n")
df_nonderiv <- df_nonderiv[has_inchikey, ]

df_nonderiv$inchikey_14 <- substr(df_nonderiv$inchikey, 1, 14)

output_df <- data.frame(
  inchikey_14  = df_nonderiv$inchikey_14,
  recetox_name = df_nonderiv$id,
  inchikey     = df_nonderiv$inchikey,
  smiles       = df_nonderiv$smiles,
  formula      = df_nonderiv$formula,
  stringsAsFactors = FALSE
)

write.csv(output_df, output_csv, row.names = FALSE)
cat("\nWrote", nrow(output_df), "entries to", output_csv, "\n")

unique_ik14 <- unique(output_df$inchikey_14)
cat("\nUnique InChIKey14:", length(unique_ik14), "\n")

ik_counts <- table(output_df$inchikey_14)
cat("InChIKey14 with >= 2 entries:", sum(ik_counts >= 2),
    "(", sum(ik_counts[ik_counts >= 2]), "entries )\n")
cat("InChIKey14 with >= 3 entries:", sum(ik_counts >= 3),
    "(", sum(ik_counts[ik_counts >= 3]), "entries )\n")

if ("compound_class" %in% names(df_nonderiv)) {
  cat("\nCompound class distribution (top 15):\n")
  cc <- sort(table(df_nonderiv$compound_class), decreasing = TRUE)
  print(head(cc, 15))
}

cat("\nSample derivative names (excluded):\n")
deriv_names <- df$id[is_derivative]
print(head(unique(deriv_names), 20))

cat("\nDone.\n")
