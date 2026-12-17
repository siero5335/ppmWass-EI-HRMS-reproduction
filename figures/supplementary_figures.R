#!/usr/bin/env Rscript

# Figures S1-S5 from the summary tables of the secondary analyses.
# Writes Figure_S1-S5 (PNG, PDF) and their plotted data to output/.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})

# Folder with the summary tables listed in results/figure_inputs/figure_inputs.
repo_root <- normalizePath(Sys.getenv("PW_FIGURE_INPUTS", "figure_inputs"), mustWork = TRUE)
output_dir <- "output"
bundle_figures <- bundle_tables <- repo_root

method_keys <- c(
  "ppm_wasserstein", "composite", "entropy_weighted", "entropy_unweighted",
  "cosine", "weighted_cosine", "hellinger"
)
method_labels <- c(
  ppm_wasserstein = "ppmWass",
  composite = "Composite",
  entropy_weighted = "Entropy (weighted)",
  entropy_unweighted = "Entropy (unweighted)",
  cosine = "Cosine",
  weighted_cosine = "Weighted cosine",
  hellinger = "Hellinger"
)
method_colors <- c(
  "ppmWass" = "#D62728",
  "Composite" = "#8A56B4",
  "Entropy (weighted)" = "#1F77B4",
  "Entropy (unweighted)" = "#20B7C9",
  "Cosine" = "#777777",
  "Weighted cosine" = "#8C564B",
  "Hellinger" = "#2CA02C"
)

theme_publication <- function(base_size = 10) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title = element_text(size = base_size + 5, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = base_size + 1, hjust = 0, margin = margin(b = 8)),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E4E4E4", linewidth = 0.35),
      strip.text = element_text(face = "bold", size = base_size),
      strip.background = element_rect(fill = "#F3F3F3", color = NA),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "#333333"),
      plot.margin = margin(8, 16, 8, 8)
    )
}

save_figure <- function(plot, stem, width, height) {
  ggsave(
    file.path(output_dir, paste0(stem, ".png")), plot,
    width = width, height = height, units = "in", dpi = 300, bg = "white"
  )
  ggsave(
    file.path(output_dir, paste0(stem, ".pdf")), plot,
    width = width, height = height, units = "in", device = "pdf", bg = "white"
  )
}

# Figure S1: four-setting nominal sensitivity. Its input is derived from the
# licensed NIST/Wiley libraries and is not distributed; the figure is drawn only
# when the nominal-mass analysis has been run.
if (file.exists(file.path(repo_root, "nominal_sensitivity_summary.csv"))) {
  nominal <- read.csv(
    file.path(repo_root, "nominal_sensitivity_summary.csv"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  nominal_long <- rbind(
    transform(nominal, metric_label = "Top-1", estimate = top1_fractional),
    transform(nominal, metric_label = "MRR", estimate = mrr),
    transform(nominal, metric_label = "P@1", estimate = connectivity_block_p_at_1)
  )
  nominal_long <- nominal_long[, c("setting_ppm", "method", "metric_label", "estimate")]
  nominal_long$setting_label <- factor(
    format(nominal_long$setting_ppm, big.mark = ",", scientific = FALSE, trim = TRUE),
    levels = c("1", "2,500", "5,000", "7,000")
  )
  nominal_long$method_label <- factor(
    unname(method_labels[nominal_long$method]),
    levels = unname(method_labels[method_keys])
  )
  nominal_long$metric_label <- factor(nominal_long$metric_label, levels = c("Top-1", "MRR", "P@1"))
  write.csv(nominal_long, file.path(output_dir, "Figure_S1_data.csv"), row.names = FALSE)

  p_s1 <- ggplot(
    nominal_long,
    aes(x = setting_label, y = estimate, color = method_label, group = method_label)
  ) +
    geom_line(linewidth = 0.85) +
    geom_point(size = 2.5) +
    facet_wrap(~metric_label, nrow = 1, scales = "free_y") +
    scale_color_manual(values = method_colors, drop = FALSE) +
    scale_y_continuous(labels = function(x) sprintf("%.3f", x)) +
    labs(
      x = "Common setting for centroiding, matching for comparison methods, and ppmWass base scale (ppm)",
      y = "Fractional retrieval metric",
      color = "Method"
    ) +
    theme_publication(10) +
    theme(legend.key.width = grid::unit(1.1, "cm"))
  save_figure(p_s1, "Figure_S1_nominal_setting_sensitivity", 10.5, 5.1)
}

# Figure S2: point-estimate change after adding the pooled derived representation.
ablation <- read.csv(
  file.path(bundle_figures, "supp_s5_secondary_ablation_data.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)
ablation <- ablation[
  ablation$configuration %in% c("fragment_only", "fragment_plus_pooled") &
    ablation$metric %in% c("top1", "mrr", "p_at_1"),
]
fragment <- ablation[ablation$configuration == "fragment_only", c("dataset", "method", "metric", "estimate")]
names(fragment)[4] <- "fragment_only"
combined <- ablation[ablation$configuration == "fragment_plus_pooled", c("dataset", "method", "metric", "estimate")]
names(combined)[4] <- "fragment_plus_pooled"
representation_change <- merge(fragment, combined, by = c("dataset", "method", "metric"), all = FALSE)
representation_change$change <- representation_change$fragment_plus_pooled - representation_change$fragment_only
representation_change$method_label <- factor(
  unname(method_labels[representation_change$method]),
  levels = rev(unname(method_labels[method_keys]))
)
representation_change$metric_label <- factor(
  c(top1 = "Top-1", mrr = "MRR", p_at_1 = "P@1")[representation_change$metric],
  levels = c("Top-1", "MRR", "P@1")
)
representation_change$dataset <- factor(representation_change$dataset, levels = c("RECETOX", "HREI-MSDB"))
write.csv(representation_change, file.path(output_dir, "Figure_S2_data.csv"), row.names = FALSE)
change_limit <- max(abs(representation_change$change), na.rm = TRUE) * 1.12

p_s2 <- ggplot(
  representation_change,
  aes(x = change, y = method_label, color = method_label)
) +
  geom_vline(xintercept = 0, color = "#555555", linewidth = 0.45) +
  geom_segment(
    aes(x = 0, xend = change, yend = method_label),
    linewidth = 0.65,
    alpha = 0.8
  ) +
  geom_point(size = 2.7) +
  facet_grid(dataset ~ metric_label, switch = "y") +
  coord_cartesian(xlim = c(-change_limit, change_limit)) +
  scale_color_manual(values = method_colors, drop = FALSE) +
  scale_x_continuous(labels = function(x) sprintf("%+.02f", x)) +
  labs(
    x = "Change in fractional metric (fragment + pooled minus fragments only)",
    y = NULL,
    color = "Method"
  ) +
  theme_publication(9.5) +
  theme(
    legend.position = "none",
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, face = "bold")
  )
save_figure(p_s2, "Figure_S2_pooled_derived_contribution", 10.5, 7.2)

# Figure S3: mixture boundary.
mixture <- read.csv(
  file.path(bundle_figures, "supp_s1_explicit_tic_mixture_data.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)
mixture <- mixture[mixture$metric %in% c("top1", "top10"),]
mixture$method_label <- factor(
  unname(method_labels[mixture$method]),
  levels = unname(method_labels[method_keys])
)
mixture$metric_label <- factor(c(top1 = "Top-1", top10 = "Top-10")[mixture$metric], levels = c("Top-1", "Top-10"))
mixture$mode_label <- ifelse(
  mixture$mode == "fragment_only",
  "Fragments only",
  "Fragments + pooled differences"
)
mixture$panel_label <- factor(
  paste(mixture$dataset, mixture$mode_label, sep = "\n"),
  levels = c(
    "RECETOX\nFragments only", "RECETOX\nFragments + pooled differences",
    "HREI-MSDB\nFragments only", "HREI-MSDB\nFragments + pooled differences"
  )
)
mixture$signal_weight_label <- factor(
  sprintf("%.2f", mixture$signal_weight),
  levels = c("0.05", "0.10", "0.20", "0.50", "1.00")
)
write.csv(mixture, file.path(output_dir, "Figure_S3_data.csv"), row.names = FALSE)

p_s3 <- ggplot(
  mixture,
  aes(x = signal_weight_label, y = estimate, color = method_label, group = method_label)
) +
  geom_line(linewidth = 0.72) +
  geom_point(size = 1.9) +
  facet_grid(panel_label ~ metric_label) +
  scale_color_manual(values = method_colors, drop = FALSE) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.25, 0.50, 0.75, 1)) +
  labs(
    x = "Pre-merge target intensity weight",
    y = "Fraction of queries retaining the source entry",
    color = "Method"
  ) +
  theme_publication(9) +
  theme(
    strip.text.y.right = element_text(angle = 0, hjust = 0),
    legend.key.width = grid::unit(0.9, "cm")
  )
save_figure(p_s3, "Figure_S3_synthetic_mixture_retrieval", 10.5, 8.1)

# Figure S4: candidate-set size and reranking behavior.
reranking <- read.csv(
  file.path(bundle_figures, "supp_s3_end_to_end_reranking_data.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)
reranking <- reranking[reranking$execution_mode == "serial",]
reranking$method_label <- factor(
  reranking$method_label,
  levels = c("Composite", "Entropy (weighted)", "Cosine", "Hellinger")
)
reranking$dataset <- factor(reranking$dataset, levels = c("RECETOX", "HREI-MSDB"))
write.csv(reranking, file.path(output_dir, "Figure_S4_data.csv"), row.names = FALSE)
rerank_colors <- method_colors[c("Composite", "Entropy (weighted)", "Cosine", "Hellinger")]

rerank_panel <- function(data, y, title, y_label, limits = NULL) {
  p <- ggplot(
    data,
    aes(x = requested_k, y = .data[[y]], color = method_label, group = method_label)
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.2) +
    facet_wrap(~dataset, nrow = 1) +
    scale_color_manual(values = rerank_colors, drop = FALSE) +
    scale_x_continuous(breaks = c(5, 10, 20, 50)) +
    labs(title = title, x = "First-pass candidate count (K)", y = y_label, color = "First-pass method") +
    theme_publication(9) +
    theme(plot.title = element_text(size = 11.5, face = "bold"))
  if (!is.null(limits)) p <- p + coord_cartesian(ylim = limits)
  p
}

p_s4a <- rerank_panel(reranking, "candidate_recall", "A. Correct-identity candidate retention", "Fraction of queries", c(0, 1))
p_s4b <- rerank_panel(reranking, "delta_final_minus_first_pass_top1_fractional", "B. Top-1 change after reranking", "Final minus first-pass Top-1")
p_s4c <- rerank_panel(reranking, "delta_final_minus_first_pass_mrr_fractional", "C. MRR change after reranking", "Final minus first-pass MRR")
p_s4d <- rerank_panel(reranking, "cold_pipeline_total_seconds", "D. Setup-plus-search elapsed time", "Summed seconds")
p_s4 <- (p_s4a / p_s4b / p_s4c / p_s4d) +
  plot_layout(guides = "collect") +
  plot_annotation(
    theme = theme(
      plot.title = element_text(family = "sans", face = "bold", size = 15),
      plot.subtitle = element_text(family = "sans", size = 10.5)
    )
  ) &
  theme(legend.position = "bottom")
save_figure(p_s4, "Figure_S4_topk_reranking", 10.5, 10.2)

# Figure S5: compact N = 80 runtime comparison.
runtime <- read.csv(
  file.path(bundle_tables, "supp_s2_runtime_summary.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)
speedup <- read.csv(
  file.path(bundle_tables, "supp_s2_parallel_speedup.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)
runtime <- runtime[runtime$size == 80,]
speedup <- speedup[speedup$size == 80,]
serial <- runtime[runtime$mode == "serial", c("method", "mean_sec")]
names(serial)[2] <- "serial_mean_sec"
parallel <- runtime[runtime$mode == "parallel", c("method", "mean_sec")]
names(parallel)[2] <- "parallel_mean_sec"
runtime_wide <- Reduce(function(x, y) merge(x, y, by = "method", all = FALSE), list(serial, parallel, speedup[, c("method", "speedup")]))
runtime_wide$method_label <- factor(
  unname(method_labels[runtime_wide$method]),
  levels = rev(unname(method_labels[method_keys]))
)
runtime_wide$label_x <- pmax(runtime_wide$serial_mean_sec, runtime_wide$parallel_mean_sec) * 1.18
runtime_wide$speedup_label <- paste0(sprintf("%.1f", runtime_wide$speedup), "x")
serial_points <- runtime_wide[, c("method", "method_label", "serial_mean_sec")]
names(serial_points)[3] <- "mean_sec"
serial_points$mode <- "Serial"
parallel_points <- runtime_wide[, c("method", "method_label", "parallel_mean_sec")]
names(parallel_points)[3] <- "mean_sec"
parallel_points$mode <- "Eight cores"
runtime_points <- rbind(serial_points, parallel_points)
write.csv(runtime_wide, file.path(output_dir, "Figure_S5_data.csv"), row.names = FALSE)

p_s5 <- ggplot(runtime_wide, aes(y = method_label)) +
  geom_segment(
    aes(x = parallel_mean_sec, xend = serial_mean_sec, yend = method_label),
    color = "#A5A5A5",
    linewidth = 1.0
  ) +
  geom_point(
    data = runtime_points,
    aes(x = mean_sec, y = method_label, color = mode),
    size = 3.2
  ) +
  geom_text(
    aes(x = label_x, label = speedup_label),
    hjust = 0,
    size = 3.2,
    family = "sans"
  ) +
  scale_color_manual(values = c("Serial" = "#333333", "Eight cores" = "#2C7FB8")) +
  scale_x_log10(
    breaks = c(0.1, 0.3, 1, 3, 10, 30),
    labels = c("0.1", "0.3", "1", "3", "10", "30"),
    expand = expansion(mult = c(0.04, 0.22))
  ) +
  labs(
    x = "Mean elapsed time (seconds; log scale)",
    y = NULL,
    color = "Execution"
  ) +
  theme_publication(10.5)
save_figure(p_s5, "Figure_S5_runtime_parallelization", 9.8, 5.8)

cat("Rendered supporting figures to", output_dir, "\n")
