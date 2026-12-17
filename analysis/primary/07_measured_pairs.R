# Measured spectrum pairs that share a connectivity block (SI Section S2.1):
# separation of mutually nearest peaks and the change in cosine similarity
# when the window is widened from 15 to 45 ppm. Each unordered pair once.
# Outputs: output/offset_peaks.csv, pairs.csv, window_summary.csv.
source("R/setup.R")
source("R/labels.R")
source("R/scoring.R")
X <- load_spectra()
cosine <- function(a, b, tolerance) 1 - pkg$cosine_distance(a, b, tolerance)
windows <- c(15, 45)
pairs <- peaks <- list()
for (lib in names(X)) {
  s <- X[[lib]]$spectra
  ids <- primary_queries(s$df_spec)
  key <- connectivity(s$df_spec$inchikey)
  for (h in ids) for (l in ids[ids > h & key[ids] == key[h]]) {
    a <- s$frag_list[[h]]
    b <- s$frag_list[[l]]
    distance <- abs(ppm(a, b))
    nearest <- which(distance <= 45 & distance == apply(distance, 1, min) &
                     t(t(distance) == apply(distance, 2, min)), arr.ind = TRUE)
    if (nrow(nearest)) {
      peaks[[length(peaks) + 1]] <- data.frame(lib, h, l, ppm = distance[nearest],
        w = pmin(a[nearest[,1], 2], b[nearest[,2], 2]))
    }
    scores <- vapply(windows, function(t) cosine(a, b, t), 0)
    pairs[[length(pairs) + 1]] <- data.frame(lib, h, l,
      as.list(setNames(scores, paste0("cos", windows))))
  }
}
p <- do.call(rbind, pairs)
mass <- do.call(rbind, peaks)
write.csv(mass, "output/offset_peaks.csv", row.names = FALSE)
write.csv(p, "output/pairs.csv", row.names = FALSE)
stopifnot(nrow(p) == 160)
for (group in split(mass, mass$lib)) {
  print(c(median = median(group$ppm), q95 = quantile(group$ppm, 0.95),
          above15 = mean(group$ppm > 15), weighted = weighted.mean(group$ppm > 15, group$w)))
}
summary <- do.call(rbind, lapply(c("All", unique(p$lib)), function(g) {
  d <- if (g == "All") p else p[p$lib == g, ]
  diff <- d$cos45 - d$cos15
  data.frame(library = g, n = nrow(d), from = 15, to = 45, increase_over_005 = sum(diff > 0.05),
             median = median(diff), maximum = max(diff), max_abs = max(abs(diff)))
}))
print(summary)
write.csv(summary, "output/window_summary.csv", row.names = FALSE)
