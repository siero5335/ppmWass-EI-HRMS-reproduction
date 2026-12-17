# Tables S11 and S12: add Composite (0.5, 0.5) at every tolerance and compare
# the sugar-excluded query set with three comparators. Run after 03.
# Outputs: output/S11_tolerance.csv, output/S12_sugars.csv.
source("R/setup.R")
source("R/labels.R")
source("R/statistics.R")
source("R/resampling.R")
X <- load_spectra()
grid <- read.csv("output/tolerance_grid.csv")
primary <- read.csv("output/queries.csv")
extra <- list()
for (dataset in names(X)) {
  s <- X[[dataset]]$spectra
  fragments <- s$frag_list
  ids <- primary_queries(s$df_spec)
  block <- connectivity(s$df_spec$inchikey)
  for (tol in c(15, 1, 5, 30)) {
    message(Sys.time(), " ", dataset, " ", tol, " ppm")
    # Composite is directional. Keep the query as the first argument.
    scores <- parallel::mclapply(ids, function(i) {
      d <- vapply(fragments, function(candidate) {
        pkg$composite_distance(fragments[[i]], candidate, ppm = tol,
                               mass_power = 0.5, intensity_power = 0.5)
      }, numeric(1))
      cbind(comp05 = d)
    }, mc.cores = workers)
    names(scores) <- ids
    stopifnot(all(vapply(scores, is.matrix, logical(1))), all(is.finite(unlist(scores))))
    q <- evaluate(scores, ids, block, "comp05")
    if (tol == 15) {
      # Consistency check against the scores computed in 02.
      old <- readRDS(sprintf("output/%s_15.rds", dataset))
      stopifnot(identical(names(old), names(scores)))
      for (i in names(scores)) stopifnot(all(scores[[i]][,1] == old[[i]][,"comp05"]))
      message("All 15 ppm distances match.")
    }
    extra[[length(extra)+1]] <- data.frame(lib = dataset, t = tol, m = "comp05",
                                           top = mean(q$top), rr = mean(q$rr))
  }
}
grid <- rbind(grid, do.call(rbind, extra))
grid <- grid[order(grid$lib, grid$t, grid$m),]
grid$N <- ifelse(grid$lib == "RECETOX", 117L, 84L)
grid$hits <- round(grid$top * grid$N, 9)
stopifnot(all(table(grid$lib, grid$t, grid$m) == 1), nrow(grid) == 32)

# Table S12 reuses the per-query results of 03; only the query set changes.
methods <- c("ppmWass", "cosine", "comp05", "identity_shared")
all_q <- subset(primary, dataset == "RECETOX" & scenario == "noniso" & m %in% methods)
reduced <- all_q[setdiff(seq_len(nrow(all_q)), sugars(all_q$group)),]
stopifnot(all(table(reduced$m) == 109), length(unique(reduced$group)) == 49)
draws <- primary_draws()
sugar <- rbind(data.frame(scenario = "noniso", summarize_methods(all_q, draws$noniso)),
               data.frame(scenario = "exclude", summarize_methods(reduced, draws$exclude)))
# The overlapping rows must reproduce statistics.csv.
old <- subset(read.csv("output/statistics.csv"), dataset == "RECETOX" & method %in% methods)
for (i in seq_len(nrow(old))) {
  x <- sugar[sugar$scenario == old$scenario[i] & sugar$method == old$method[i] &
             sugar$metric == old$metric[i],]
  stopifnot(nrow(x) == 1, isTRUE(all.equal(x, old[i,names(x)], check.attributes = FALSE,
                                          tolerance = 1e-12)))
}
write.csv(grid, "output/S11_tolerance.csv", row.names = FALSE)
write.csv(sugar, "output/S12_sugars.csv", row.names = FALSE)
message("Existing sensitivity estimates and paired intervals reproduced.")
