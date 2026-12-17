# Fragment-only retrieval at the connectivity level (Table 1, Table S10,
# the 15 ppm rows of Table S11 and the sugar sensitivity in Table S12).
# Outputs: output/statistics.csv, queries.csv, tolerance_grid.csv.
source("R/setup.R")
source("R/statistics.R")
source("R/labels.R")
source("R/resampling.R")
X <- load_spectra()
draws <- primary_draws()
summary_rows <- queries <- grid <- list()
for (dataset in names(X)) {
  records <- X[[dataset]]$spectra$df_spec
  block <- connectivity(records$inchikey)
  ids <- primary_queries(records)
  stopifnot(length(ids) == if (dataset == "RECETOX") 117 else 84)
  for (tol in c(1, 5, 15, 30)) {
    scores <- readRDS(sprintf("output/%s_%d.rds", dataset, tol))
    stopifnot(identical(names(scores), as.character(ids)))
    result <- evaluate(scores, ids, block, c("cosine", "identity_shared", "ppmWass"))
    grid[[length(grid)+1]] <- data.frame(lib = dataset, t = tol,
      aggregate(cbind(top, rr) ~ m, result, mean))
    if (tol != 15) next
    # Query sets: all eligible queries; for RECETOX also without the sugars.
    sets <- if (dataset == "RECETOX")
      list(noniso = ids, exclude = setdiff(ids, sugars(block))) else list(block = ids)
    for (scenario in names(sets)) {
      methods <- if (scenario == "exclude") c("ppmWass", "cosine") else colnames(scores[[1]])
      q <- evaluate(scores, sets[[scenario]], block, methods)
      id <- paste(dataset, scenario)
      stopifnot(length(unique(q$group)) == nrow(draws[[scenario]]))
      queries[[id]] <- data.frame(dataset, scenario, q)
      summary_rows[[id]] <- data.frame(dataset, scenario, summarize_methods(q, draws[[scenario]]))
    }
  }
}
write.csv(do.call(rbind, summary_rows), "output/statistics.csv", row.names = FALSE)
write.csv(do.call(rbind, queries), "output/queries.csv", row.names = FALSE)
write.csv(do.call(rbind, grid), "output/tolerance_grid.csv", row.names = FALSE)
