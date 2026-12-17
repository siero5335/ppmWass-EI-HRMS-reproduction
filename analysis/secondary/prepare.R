# Generate analysis/secondary/perturb.R from the seven-method perturbation
# driver of ppmWass 0.0.3. Only two hooks are replaced so that Composite
# (0.5, 0.5) and adapted Identity (additional_scores.R) can be scored with
# the same queries, perturbation plans and seeds. Everything else is the
# unchanged package driver.
src <- file.path(Sys.getenv("PW_PACKAGE"), "inst", "scripts", "run_perturbation_publication.R")
x <- readLines(src)
replace_block <- function(x, start, stop_before, replacement) {
  a <- which(startsWith(x, start))
  b <- which(startsWith(x, stop_before))
  stopifnot(length(a) == 1, length(b) == 1, b > a)
  c(x[seq_len(a-1)], replacement, x[b:length(x)])
}
x <- replace_block(x, "for (method in methods) {", "subset_spectra_local <-",
                   'source("analysis/secondary/additional_scores.R")')
x <- replace_block(x, "  distance_matrix <- compute_distance_matrix_search(",
                   "  check_finite_distances(distance_matrix",
                   "  distance_matrix <- additional_matrix(query,condition,pipeline,method,p)")
x <- x[x != "  p <- validate_params(p)"]
x <- gsub('file.path(repo_dir, "inst", "scripts", "run_perturbation_publication.R")',
          '"analysis/secondary/perturb.R"', x, fixed = TRUE)
writeLines(x, "analysis/secondary/perturb.R")
