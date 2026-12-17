# Figure S6. Recovery of the source record after perturbation (nine methods).
# Input: the regenerated-representation summary written by
# analysis/secondary/compare.R. Writes Figure_S6_* to output/.
input <- Sys.getenv("PW_S6_INPUT", "extra_checks/comparison/regenerated_representation.csv")
dir.create("output", showWarnings = FALSE)
expected_methods <- c(
  "ppm_wasserstein", "composite", "entropy_weighted",
  "entropy_unweighted", "cosine", "weighted_cosine", "hellinger", "comp05", "identity_shared"
)
method_labels <- c(
  ppm_wasserstein = "ppmWass",
  composite = "Composite (3, 0.5)", comp05 = "Composite (0.5, 0.5)", identity_shared = "Adapted Identity",
  entropy_weighted = "Entropy (weighted)",
  entropy_unweighted = "Entropy (unweighted)",
  cosine = "Cosine",
  weighted_cosine = "Weighted cosine",
  hellinger = "Hellinger"
)
method_colors <- c(
  ppm_wasserstein = "#D62728", composite = "#9467BD",
  entropy_weighted = "#1F77B4", entropy_unweighted = "#17BECF",
  cosine = "#7F7F7F", weighted_cosine = "#8C564B",
  hellinger = "#2CA02C", comp05 = "#005B55", identity_shared = "#AA3377"
)
method_plot_colors <- stats::setNames(
  unname(method_colors[expected_methods]), unname(method_labels[expected_methods])
)
theme_publication <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    legend.position = "bottom",
    plot.title.position = "plot",
    strip.text = ggplot2::element_text(face = "bold"),
    axis.title = ggplot2::element_text(face = "bold")
  )
}
draw_plot_list <- function(plots, path, width, height, ncol = 1L, pdf = FALSE) {
  nrow <- ceiling(length(plots) / ncol)
  if (pdf) {
  grDevices::pdf(path, width = width, height = height, useDingbats = FALSE)
  } else {
  grDevices::png(path, width = width, height = height, units = "in", res = 300)
  }
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow, ncol)))
  for (i in seq_along(plots)) {
  row <- ((i - 1L) %/% ncol) + 1L
  col <- ((i - 1L) %% ncol) + 1L
  print(plots[[i]], vp = grid::viewport(layout.pos.row = row, layout.pos.col = col))
  }
  invisible(path)
}
method_factor <- function(x) {
  factor(method_labels[as.character(x)], levels = unname(method_labels[expected_methods]))
}
wide <- read.csv(input)
stopifnot(nrow(wide)==8, setequal(names(wide)[-(1:2)],expected_methods))
perturb <- do.call(rbind,lapply(expected_methods, function(m) {
  data.frame(wide[1:2],method=m,top1_fractional=wide[[m]])
}))
write.csv(perturb,"output/Figure_S6_data.csv",row.names=FALSE)
fig3 <- perturb[perturb$perturbation_kind %in%
                  c("random_jitter", "systematic_drift", "uniform_shift"), ]
fig3$method_label <- method_factor(fig3$method)
fig3$kind_label <- factor(
  fig3$perturbation_kind,
  levels = c("random_jitter", "systematic_drift", "uniform_shift"),
  labels = c("Random per-peak jitter", "Systematic drift", "Uniform mass-axis shift")
)
fig3$value <- fig3$top1_fractional
fig3$metric_source_column <- "top1_fractional"
fig3 <- fig3[order(fig3$kind_label, fig3$magnitude_ppm, fig3$method_label), ]
p3 <- ggplot2::ggplot(fig3, ggplot2::aes(
  x = magnitude_ppm, y = value, color = method_label, group = method_label
)) +
  ggplot2::geom_line(linewidth = 0.75) + ggplot2::geom_point(size = 1.8) +
  ggplot2::facet_wrap(~kind_label, nrow = 1, scales = "free_x") +
  ggplot2::scale_color_manual(values = method_plot_colors) +
  ggplot2::guides(color=ggplot2::guide_legend(nrow=2,byrow=TRUE)) + ggplot2::coord_cartesian(ylim = c(0, 1)) + theme_publication(9) +
  ggplot2::labs(
    title = "Recovery of the source record",
    x = "Perturbation magnitude (ppm)", y = "Top-1",
    color = "Method"
  )
draw_plot_list(list(p3), "output/Figure_S6_perturbation.png", 12, 5.5)
draw_plot_list(list(p3), "output/Figure_S6_perturbation.pdf", 12, 5.5, pdf=TRUE)
