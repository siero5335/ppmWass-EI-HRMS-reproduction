# Rerank the ten highest cosine hits with ppmWass (fragment-only,
# connectivity-level relevance; Results and SI Section S2.6).
# Output: output/rerank.csv
source("R/setup.R")
source("R/labels.R")
source("R/statistics.R")
source("R/resampling.R")
X <- load_spectra()
k <- 10L
rows <- list()
for (dataset in names(X)) {
  records <- X[[dataset]]$spectra$df_spec
  labels <- connectivity(records$inchikey)
  ids <- primary_queries(records)
  scores <- readRDS(paste0("output/", dataset, "_15.rds"))
  groups <- labels[ids]
  interval <- bootstrap(groups, rerank_draws(dataset, length(unique(groups))))
  per_query <- vapply(ids, function(i) {
    row <- as.character(i)
    first <- scores[[row]][,"cosine"]
    candidates <- setdiff(seq_along(labels), i)
    # Library order breaks a tie at the shortlist boundary.
    shortlist <- candidates[order(first[candidates], candidates)[seq_len(k)]]
    correct <- labels == labels[i]
    # Zero credit when the shortlist contains no relevant record.
    credit <- function(d, indices) {
      if (!any(correct[indices])) return(0)
      first_relevant_tie_metrics(d[indices], correct[indices], ks = 1L)$top1_fractional
    }
    c(first = credit(first, candidates), reranked = credit(scores[[row]][,"ppmWass"], shortlist),
      recall = any(correct[shortlist]))
  }, numeric(3))
  delta <- 100*(per_query["reranked",] - per_query["first",])
  ci <- interval(delta)
  rows[[length(rows)+1]] <- data.frame(dataset, k, n = length(ids), hits = sum(per_query["reranked",]),
    recall = sum(per_query["recall",]), diff = mean(delta), lo = ci[1], hi = ci[2])
}
write.csv(do.call(rbind, rows), "output/rerank.csv", row.names = FALSE)
