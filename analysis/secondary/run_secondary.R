# Secondary analyses with the combined score (fragments and pooled mass
# differences) and the original relevance criteria. Each stage calls a
# publication driver in inst/scripts of the configured ppmWass checkout
# and writes to secondary/<stage>/. Completed stages (DONE) are skipped.
# The OT audit of SI Section S2.7 is run separately (analysis/checks/ot_audit.sh).
#
#   main_clean   Tables S2-S3        controlled  Table S13 (608 spectra)
#   ablation     Tables S7-S8, Fig. S2           mixture     Figure S3
#   perturb_*    Figure S6 (seven methods)
#   reranking    Table S9, Fig. S4   runtime     Figure S5
root <- getwd()
pkg <- Sys.getenv("PW_PACKAGE")
inputs <- file.path(root, "secondary", "inputs")
rec <- file.path(inputs, "RECETOX_merged.msp")
hrei <- file.path(inputs, "HREI-MSDB.msp")
out <- function(name) file.path(root, "secondary", name)
methods <- c("ppm_wasserstein", "composite", "entropy_weighted",
             "entropy_unweighted", "cosine", "weighted_cosine", "hellinger")
all_methods <- paste(methods, collapse = ",")
libraries <- list(recetox_msp = rec, hrei_msp = hrei, datasets = "RECETOX,HREI-MSDB")
both <- c(libraries, list(input_dir = inputs, methods = all_methods))
failures <- character()
dir.create(file.path(root, "logs"), showWarnings = FALSE)

run <- function(stage, script, options) {
  dest <- out(stage)
  marker <- file.path(dest, "DONE")
  if (file.exists(marker)) return(invisible(TRUE))
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  log <- file.path(root, "logs", paste0(stage, ".log"))
  args <- c(list(repo = pkg, output_dir = dest), options)
  stopifnot(!anyDuplicated(names(args)))
  flags <- paste0("--", gsub("_", "-", names(args)), "=", unlist(args, use.names = FALSE))
  path <- file.path(pkg, "inst/scripts", paste0(script, ".R"))
  message(Sys.time(), " start ", stage)
  status <- system2(file.path(R.home("bin"), "Rscript"),
                    c("--vanilla", shQuote(path), shQuote(flags)), stdout = log, stderr = log)
  if (status == 0) writeLines(as.character(Sys.time()), marker) else {
    failures <<- c(failures, stage)
    message("Failed: ", stage, ". See ", log)
  }
  status == 0
}

# 1. Combined score in both libraries. Top-1 and MRR use full InChIKeys;
#    P@1 uses the connectivity block. The reported main_clean run used
#    n_cores = 5 (Table S1); the core count does not change the results.
retrieval <- list(methods = all_methods, tol_ppm = 15, ot_method = "exact", file_tag = "tol15",
                  boot = 1000, cluster_boot = 20000, seed = 20260430, parallel = "true", n_cores = 3)
run("main_clean", "run_main_retrieval_publication", c(libraries, retrieval))

# 2. RECETOX subset mapped to the nominal-mass library (Table S13).
if (Sys.getenv("PW_INCLUDE_LICENSED") == "yes") {
  run("controlled", "run_main_retrieval_publication",
      c(list(spectra_rds = out("prepared/controlled_recetox_spectra.rds"),
             dataset_label = "CONTROLLED_RECETOX_HRMS"), retrieval))
}

# 3. Measured fragments, anchored and pairwise differences and combinations.
configs <- c("fragment_only", "anchored_only", "pairwise_only", "pooled_only",
             "fragment_plus_anchored", "fragment_plus_pairwise", "fragment_plus_pooled")
run("ablation", "run_secondary_ablation_publication",
    c(both, list(bundle_root = root, configurations = paste(configs, collapse = ","),
                 query_boot = 1000, cluster_boot = 20000, seed = 20260718, tol_ppm = 15,
                 parallel = "true", n_cores = 3, write_distance_csv = "false", smoke = "false")))

# 4. Synthetic mixtures. The clean source record stays in the library.
run("mixture", "run_mixture_publication",
    c(both, list(bundle_dir = root, modes = "fragment_only,combined_default",
                 signal_weights = "1,0.5,0.2,0.1,0.05", replicates = 3, query_n = 60,
                 noise_components = 3, seed = 20260718, interferent_ri_window = 50,
                 tol_ppm = 15, mixture_merge_ppm = 10, transition_mult = 3, ot_method = "exact",
                 n_cores = 3, parallel = "true", progress = "false", save_distances = "false",
                 tie_tolerance = 0)))

# 5. Perturbation of raw peaks, one method per stage. Composite (0.5, 0.5)
#    and adapted Identity are added by analysis/secondary/run_perturbation_extra.sh.
for (m in methods) {
  run(paste0("perturb_", m), "run_perturbation_publication",
      list(bundle_root = root, recetox_msp = rec, manifest_dir = file.path(root, "manifest", m),
           methods = m, jitter_levels = "30,100", drift_levels = "30,100",
           uniform_shift_levels = "15,30,45,100", reference_anchor_error_ppm = "0,5,10,20,50,100",
           replicates = 3, seed = 20260718, n_cores = 3, max_spectra = 0, smoke = "false",
           save_distances = "false", tol_ppm = 15, transition_mult = 3, ot_method = "exact",
           parallel = "true"))
}

# 6. Run timing benchmarks after other calculations finish.
run("reranking", "run_end_to_end_reranking_publication",
    c(libraries, list(bundle_dir = root, input_dir = inputs,
       first_pass_methods = "entropy_weighted,composite,hellinger,cosine",
       k_values = "5,10,20,50", execution_modes = "serial,parallel_8core", parallel_cores = 8,
       query_limit = 0, seed = 20260718, tol_ppm = 15, ot_method = "exact", transition_mult = 3,
       tie_tolerance = 0, progress = "false")))
run("runtime", "run_runtime_microbenchmark",
    list(input = rec, methods = all_methods, sizes = "20,40,80", replicates = 3,
         parallel = "both", n_cores = 8, seed = 20260429, tol_ppm = 15, ot_method = "exact",
         transition_mult = 3))
if (length(failures)) stop("Check logs: ", paste(failures, collapse = ", "))
message("DONE")
