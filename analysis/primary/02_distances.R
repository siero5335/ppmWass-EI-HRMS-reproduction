# Score every eligible query against every record of its own library at
# matching tolerances of 15, 1, 5 and 30 ppm (ppmWass base scales; the cost
# saturates at three times each value).
# Output: output/<library>_<tolerance>.rds, one matrix per query
# (candidates x methods). Three methods at 1, 5 and 30 ppm; ten at 15 ppm.
source("R/setup.R")
source("R/scoring.R")
source("R/labels.R")
stopifnot(requireNamespace("msentropy"), requireNamespace("transport"))
X <- load_spectra()
for (tol in c(15, 1, 5, 30)) for (dataset in names(X)) {
  s <- X[[dataset]]$spectra
  f <- s$frag_list
  ids <- primary_queries(s$df_spec)
  message(Sys.time(), " ", dataset, " ", tol, " ppm")
  scores <- parallel::mclapply(ids, function(i) {
    t(vapply(seq_along(f), function(j) score_pair(f, i, j, tol),
             numeric(if (tol == 15) 10 else 3)))
  }, mc.cores = workers)
  stopifnot(all(vapply(scores, is.matrix, TRUE)), all(is.finite(unlist(scores))))
  names(scores) <- ids
  saveRDS(scores, sprintf("output/%s_%d.rds", dataset, tol))
}
