# Bootstrap draws (20,000 replicates) for connectivity groups.
#
# The reported intervals were computed with random-number streams that also
# generated draws for earlier definitions of relevance. Those draws are
# generated here and discarded so that the retained draws, and therefore the
# reported intervals, are reproduced exactly. Do not reorder these calls.

cluster_draws <- function(n, replicates = 20000) rmultinom(replicates, n, rep(1/n, n))

# Draws for Table 1 and Tables S10-S12 (analysis/primary/03 and 04).
#   noniso : all 117 RECETOX queries, 51 groups
#   exclude: RECETOX without the two sugar groups, 49 groups
#   block  : all 84 HREI-MSDB queries, 33 groups
primary_draws <- function() {
  set.seed(20261212)
  recetox <- lapply(c(50, 36, 35, 30, 51, 50, 49), cluster_draws)
  set.seed(20261212)
  hrei <- lapply(c(50, 36, 35, 30, 48, 33), cluster_draws)
  list(noniso = recetox[[5]], exclude = recetox[[7]], block = hrei[[6]])
}

# Draws for the fragment-only reranking interval (analysis/primary/06).
rerank_draws <- function(dataset, n) {
  set.seed(20261213)
  if (dataset == "HREI-MSDB") invisible(cluster_draws(48))
  cluster_draws(n)
}
