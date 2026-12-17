# Retrieval metrics and paired cluster bootstrap.

# Per-query fractional Top-1 ("top") and expected reciprocal rank ("rr").
# The query record is removed from its own candidate list.
evaluate <- function(scores, indices, labels, methods) {
  do.call(rbind, lapply(indices, function(i) {
    candidates <- scores[[as.character(i)]][-i,methods,drop = FALSE]
    relevant <- labels[-i] == labels[i]
    stopifnot(any(relevant))
    result <- vapply(methods, function(method) {
      z <- first_relevant_tie_metrics(candidates[,method], relevant, ks = 1L)
      c(top = z$top1_fractional, rr = z$expected_rr)
    }, numeric(2))
    data.frame(h = i, group = labels[i], m = methods, t(result), row.names = NULL)
  }))
}

# Percentile interval from a matrix of group counts (groups x replicates).
# All queries of a sampled group are included, and each replicate mean is
# the sum over sampled queries divided by the number of sampled queries.
bootstrap <- function(group, draws) {
  totals <- function(x) as.vector(rowsum(x, group, reorder = FALSE)[,1] %*% draws)
  sizes <- totals(rep(1, length(group)))
  function(x) unname(quantile(totals(x)/sizes, c(.025,.975)))
}

# Estimates and paired differences (ppmWass minus each method).
summarize_methods <- function(results, draws) {
  ref <- subset(results, m == "ppmWass")
  interval <- bootstrap(ref$group, draws)
  do.call(rbind, lapply(unique(results$m), function(method) {
    x <- results[results$m == method,]
    stopifnot(identical(x$h, ref$h))
    do.call(rbind, lapply(c("top","rr"), function(metric) {
      values <- x[[metric]]
      delta <- ref[[metric]] - values
      bounds <- interval(values)
      paired <- interval(delta)
      data.frame(method, N = nrow(x), groups = length(unique(x$group)),
        metric = if (metric == "top") "Top1" else "MRR",
        hits = if (metric == "top") sum(values) else NA,
        estimate = mean(values), lo = bounds[1], hi = bounds[2],
        delta = mean(delta), dlo = paired[1], dhi = paired[2])
    }))
  }))
}
