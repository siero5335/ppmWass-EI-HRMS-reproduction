# Copy the summary tables of the secondary and nominal-mass analyses into
# figure_inputs/, the input folder of supplementary_figures.R.
tables <- "figure_inputs"
dir.create(tables, showWarnings = FALSE)
read_result <- function(path) read.csv(file.path("secondary", path))
save_table <- function(x, name) write.csv(x, file.path(tables, name), row.names = FALSE)

if (Sys.getenv("PW_INCLUDE_LICENSED") == "yes") {
  save_table(read.csv("nominal/nominal_sensitivity_summary.csv"), "nominal_sensitivity_summary.csv")
}
save_table(read_result("ablation/secondary_ablation_summary.csv"), "supp_s5_secondary_ablation_data.csv")
mix <- read_result("mixture/mixture_summary.csv")
save_table(subset(mix, primary & tie_policy == "fractional_expected"),
           "supp_s1_explicit_tic_mixture_data.csv")

rerank <- read_result("reranking/reranking_condition_summary.csv")
labels <- c(composite = "Composite", cosine = "Cosine", entropy_weighted = "Entropy (weighted)",
            hellinger = "Hellinger")
rerank$method_label <- labels[rerank$first_pass_method]
stopifnot(!anyNA(rerank$method_label))
rerank$delta_final_minus_first_pass_top1_fractional <-
  with(rerank, final_top1_fractional - first_pass_top1_fractional)
rerank$delta_final_minus_first_pass_mrr_fractional <-
  with(rerank, final_mrr_fractional - first_pass_mrr_fractional)
save_table(rerank, "supp_s3_end_to_end_reranking_data.csv")
save_table(read_result("runtime/runtime_microbenchmark_summary.csv"), "supp_s2_runtime_summary.csv")
save_table(read_result("runtime/runtime_microbenchmark_parallel_speedup.csv"),
           "supp_s2_parallel_speedup.csv")

paths <- list.files("secondary", pattern = "^perturb_[a-z_]+$", full.names = TRUE)
paths <- paths[basename(paths) != "perturb_extra"]
stopifnot(length(paths) == 7)
perturbation <- do.call(rbind, lapply(paths, function(path) {
  read.csv(file.path(path, "regenerated_representation/summary_across_replicates_tie_aware.csv"))
}))
stopifnot(nrow(perturbation) == 56, all(perturbation$n_unique_queries == 643))
save_table(perturbation, "perturbation_regenerated_summary_all_methods.csv")
