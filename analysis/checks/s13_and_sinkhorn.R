# Recheck the query sets and estimates of Table S13 (608-spectrum subset)
# and the nonfinite Sinkhorn results reported in SI Section S2.7.
base <- "secondary/controlled"
records <- readRDS(file.path(base, "CONTROLLED_RECETOX_HRMS/spectra_filtered_tol15.rds"))$df_spec
q <- read.csv(file.path(base, "combined_retrieval_per_query_tol15.csv"))
t <- read.csv(file.path(base, "combined_retrieval_cluster_bootstrap_ci_tol15.csv"))
stopifnot(nrow(records) == 608, !anyDuplicated(records$id), length(unique(q$method)) == 7)
for (metric in c("top1", "mrr", "p_at_1")) {
  key <- if (metric == "p_at_1") substr(records$inchikey, 1, 14) else records$inchikey
  eligible <- duplicated(key) | duplicated(key, fromLast = TRUE)
  column <- switch(metric, top1 = "top1_fractional", mrr = "rr_fractional",
                   p_at_1 = "p_at_1_fractional")
  print(c(metric, sum(eligible), length(unique(key[eligible]))))
  metric_id <- metric  # inside subset(), "metric" would refer to the column
  for (m in unique(q$method)) {
    a <- subset(q, method == m)
    if (metric != "p_at_1") a <- subset(a, n_full_relevant > 0)
    b <- subset(t, method == m & metric == metric_id)
    stopifnot(!anyDuplicated(a$query_id), setequal(a$query_id, records$id[eligible]),
      nrow(b) == 1, b$n_queries == sum(eligible), b$n_clusters == length(unique(key[eligible])),
      abs(mean(a[[column]]) - b$estimate) < 1e-12)
  }
}
cat("All 21 estimates and query sets matched.\n")
sink <- read.csv("secondary/ot_audit_final/ot_sinkhorn100_nonfinite.csv")
stopifnot(nrow(sink) == 108, all(sink$constant_cost), all(sink$constant_cost_value == 1),
          all(xor(sink$ab_validation_error %in% "nonfinite_plan_mass",
                  sink$ba_validation_error %in% "nonfinite_plan_mass")))
cat("Sinkhorn 108/108: constant unit costs and nonfinite plan mass in one direction.\n")
