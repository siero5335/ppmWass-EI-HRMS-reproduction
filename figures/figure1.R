# Figure 1. Reads output/reference.csv and output/sweep.csv written by
# analysis/primary/08_figure1_data.R and writes Figure1.* to output/.
setwd("output")
library(ggplot2)
library(patchwork)
a <- read.csv("reference.csv")
s <- read.csv("sweep.csv")
m <- which.max(a$intensity)
u <- a$mz[m]
v <- subset(s, shift == 15.1)$mass
stopifnot(nrow(a) == 62, abs(sum(a$intensity) - 1) < 1e-09, abs(u - 183.08037) < 1e-07)
navy <- "#162E43"
green <- "#00776E"
red <- "#BC481D"
grey <- "#546472"
pale <- "#E1E8EA"
base <- theme_classic(base_size = 9, base_family = "Helvetica") + theme(text = element_text(colour = navy),
  axis.text = element_text(colour = navy, size = 8), axis.line = element_line(linewidth = 0.3,
    colour = navy), axis.ticks = element_line(linewidth = 0.26, colour = navy), axis.title = element_text(size = 9),
  plot.title = element_text(size = 10.2, face = "bold", margin = margin(b = 7)), plot.margin = margin(6,
    8, 5, 6), plot.title.position = "plot")
a$y <- 100 * a$intensity
b <- a
b$mz[m] <- v
b$y <- -b$y
z <- rbind(a, b)
z$color <- ifelse(z$y > 0, green, red)
mirror <- function(d) ggplot(d) + base + geom_hline(yintercept = 0, linewidth = 0.32, colour = navy) +
  geom_segment(aes(x = mz, xend = mz, y = 0, yend = y, colour = I(color)), linewidth = 0.43) +
  scale_y_continuous(breaks = seq(-16, 16, 8), labels = abs, limits = c(-19, 19), expand = c(0,
    0)) + labs(x = expression(italic(m/z)), y = "Relative intensity (%)")
lab <- function(x, y, l, c = navy, h = 0, size = 2.85) annotate("text", x = x, y = y, label = l,
  colour = c, hjust = h, size = size, family = "Helvetica")
A <- mirror(z) + labs(title = "A   Single-peak perturbation") + lab(351, 14, "Measured reference",
  green, 1) + lab(351, -14, "Shifted copy", red, 1) + scale_x_continuous(limits = c(65, max(360,
  max(a$mz) + 5)), breaks = seq(100, 350, 50), expand = c(0, 0))
B <- mirror(z[abs(z$mz - u) < 0.01, ]) + labs(title = "B   Base peak at +15.1 ppm") + scale_x_continuous(limits = u +
  c(-0.00105, 0.0045), breaks = c(183.08, 183.082, 183.084), labels = function(x) sprintf("%.3f",
  x), expand = c(0, 0)) + lab(u + 0.00015, 13.3, sprintf("%.5f", u), green) + lab(v - 0.00015,
  -13.3, sprintf("%.5f", v), red, 1)
green <- "#15568A"
red <- "#9F4E15"
linebase <- ggplot(s, aes(shift)) + base + scale_x_continuous(breaks = c(0, 15, 30, 45, 55), limits = c(0,
  55), expand = expansion(mult = c(0.012, 0.02))) + labs(x = "Base-peak displacement (ppm)") +
  geom_vline(xintercept = c(15, 45), linewidth = 0.28, colour = "#BFCACD", linetype = 3)
C <- linebase + labs(title = "C   Cosine similarity", y = "Cosine similarity\n(higher = more similar)") +
  geom_line(aes(y = cos45), colour = red, linetype = "22", linewidth = 0.65) + geom_line(aes(y = cos15),
  colour = green, linewidth = 0.67) + scale_y_continuous(limits = c(0.55, 1.04), breaks = seq(0.6,
  1, 0.1), expand = c(0, 0)) + lab(29, 0.935, "45 ppm window", red, 0.5) + lab(29, 0.689, "15 ppm window",
  green, 0.5) + geom_point(data = subset(s, shift == 15.1), aes(y = cos15), size = 1.9, colour = green) +
  lab(6.5, 0.945, "1.000", green, 0.5) + lab(51, 0.583, "0.628", green, 0.5)
D <- linebase + labs(title = "D   Transport cost", y = "OT distance\n(higher = less similar)") +
  geom_line(aes(y = binary45), colour = red, linetype = "22", linewidth = 0.65) + geom_line(aes(y = linear45),
  colour = green, linewidth = 0.7) + scale_y_continuous(limits = c(-0.007, 0.19), breaks = seq(0,
  0.16, 0.04), expand = c(0, 0)) + lab(3, 0.134, "ppmWass distance", green) + lab(3, 0.115, "45 ppm saturation",
  green) + lab(42, 0.023, "Binary OT, 45 ppm", red, 1) + geom_point(data = subset(s, shift ==
  15.1), aes(y = linear45), size = 1.9, colour = green) + lab(17, 0.048, "0.0546", green) + lab(54,
  0.18, "0.163", green, 1)
fig <- (A + B)/(C + D)
for (ext in c("png", "tiff", "pdf", "preview.png")) {
  dev <- switch(ext, png = ragg::agg_png, tiff = ragg::agg_tiff, pdf = grDevices::pdf, ragg::agg_png)
  if (ext == "tiff") {
    ragg::agg_tiff("Figure1.tiff", width = 7, height = 4.8, units = "in", res = 600, compression = "lzw",
      background = "white")
    print(fig)
    dev.off()
    next
  }
  ggsave(paste0("Figure1.", ext), fig, device = dev, width = 7, height = 4.8, units = "in", dpi = if (ext ==
    "preview.png")
    140 else 600, bg = "white")
}
