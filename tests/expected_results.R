# Compare the primary outputs with the values reported in the manuscript
# (Table 1, Tables S10-S12 and the reranking results).
table1 <- read.csv("output/table1.csv")
stopifnot(identical(table1$hits, c("106/117", "99/117", "100/117", "77/84", "79/84", "77/84")))
x <- read.csv("output/statistics.csv")
top <- subset(x, metric == "Top1")
s <- subset(top, scenario == "exclude")
stopifnot(all(s$N == 109), all(s$hits == c(98, 94)))
stopifnot(all(subset(top, method == "hard45")$hits == c(104, 78)))
r <- read.csv("output/rerank.csv")
stopifnot(all(r$hits == c(105, 77)), all(r$recall == c(113, 83)))
stopifnot(nrow(read.csv("output/tolerance_grid.csv")) == 24,
          nrow(read.csv("output/S11_tolerance.csv")) == 32)
stopifnot(max(read.csv("output/window_summary.csv")$maximum) < 0.025)
# Compare all rows and columns, allowing for floating-point rounding.
for (filename in c("table1.csv", "statistics.csv", "S11_tolerance.csv",
                   "S12_sugars.csv", "rerank.csv", "tolerance_grid.csv",
                   "window_summary.csv")) {
  expected <- read.csv(file.path("results", "tables", "primary", filename))
  actual <- read.csv(file.path("output", filename))
  difference <- all.equal(expected, actual, tolerance = 1e-10)
  if (!isTRUE(difference)) {
    stop(filename, " differs from the reference table: ", paste(difference, collapse = "; "))
  }
}
message("Primary results match the manuscript.")
