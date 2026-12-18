#!/usr/bin/env Rscript

# Keep locks and log sinks scoped to this invocation, including errors.
main <- function() {
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(name, default = NULL) {
  prefix <- paste0("--", name, "=")
  hit <- grep(paste0("^", prefix), args, value = TRUE)
  if (!length(hit)) return(default)
  sub(prefix, "", hit[[1L]])
}

EXPECTED_COMMIT <- "c17d44d10ef37f233fde847a2a0ddfad5afabe28"
# The public tag v0.0.3 (commit 5ff9bb0) has the same file tree as the
# archived commit above, so the package is checked by its tree.
EXPECTED_TREE <- "4972883c9fd8e3bf952d22fa0825a38c03eb8ca2"
ALLOWED_TOLERANCES <- c(1, 2500, 5000, 7000)
METHODS <- c(
  "ppm_wasserstein", "composite", "entropy_weighted",
  "entropy_unweighted", "cosine", "weighted_cosine", "hellinger"
)
SYMMETRIC_METHODS <- setdiff(METHODS, "composite")
DATASET <- "NIST2020_WILEY_NOMINAL"
SEED <- 20260430L

bundle_root <- normalizePath(get_arg("bundle-root"), mustWork = TRUE)
output_root <- normalizePath(get_arg("output-root"), mustWork = TRUE)
preparation_root <- normalizePath(
  file.path(output_root, "scoped_preparation"), mustWork = TRUE
)
repo_dir <- normalizePath(file.path(bundle_root, "code", "ppmWass"), mustWork = TRUE)
tol <- as.numeric(get_arg("tol-ppm"))
n_cores <- as.integer(get_arg("n-cores", "4"))
if (length(tol) != 1L || !is.finite(tol) || !tol %in% ALLOWED_TOLERANCES) {
  stop("--tol-ppm must be one of 1, 2500, 5000, 7000", call. = FALSE)
}
if (length(n_cores) != 1L || is.na(n_cores) || n_cores < 1L) {
  stop("--n-cores must be a positive integer", call. = FALSE)
}
tol_tag <- sprintf("ppm_%04d", as.integer(tol))
setting_dir <- file.path(output_root, "settings", tol_tag)
matrix_dir <- file.path(setting_dir, "distance_matrices")
per_method_dir <- file.path(setting_dir, "per_method")
dir.create(matrix_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(per_method_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_root, "logs"), recursive = TRUE, showWarnings = FALSE)

completion_marker <- file.path(setting_dir, "COMPLETED.txt")
compute_lock <- file.path(setting_dir, "COMPUTE_LOCK")
if (file.exists(completion_marker)) {
  stop("This setting is already complete; refusing to overwrite it.", call. = FALSE)
}
if (!dir.create(compute_lock, showWarnings = FALSE)) {
  stop("This setting is already running or has a stale lock.", call. = FALSE)
}
on.exit(unlink(compute_lock, recursive = TRUE, force = TRUE), add = TRUE)

log_file <- file.path(output_root, "logs", paste0("compute_", tol_tag, ".log"))
log_connection <- file(log_file, open = "wt")
sink(log_connection, split = TRUE)
sink(log_connection, type = "message")
on.exit({
  sink(type = "message")
  sink()
  close(log_connection)
}, add = TRUE)

fail <- function(...) stop(..., call. = FALSE)
sha256_file <- function(path) digest::digest(file = path, algo = "sha256")
sha256_text <- function(x) {
  digest::digest(paste(x, collapse = "\n"), algo = "sha256", serialize = FALSE)
}
atomic_save_rds <- function(object, path) {
  temporary <- tempfile(pattern = ".partial_", tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  saveRDS(object, temporary)
  if (!file.rename(temporary, path)) fail("Could not atomically save ", path)
  invisible(path)
}

if (!requireNamespace("digest", quietly = TRUE)) fail("digest is required")
if (!requireNamespace("pkgload", quietly = TRUE)) fail("pkgload is required")
if (!requireNamespace("transport", quietly = TRUE)) {
  fail("transport is required for exact unregularized OT")
}
if (!requireNamespace("msentropy", quietly = TRUE)) {
  fail("msentropy is required for the two entropy comparator methods")
}
transport_version <- as.character(utils::packageVersion("transport"))
msentropy_version <- as.character(utils::packageVersion("msentropy"))
RNGkind("L'Ecuyer-CMRG")
if (!file.exists(file.path(
  preparation_root, "validation", "PREPARATION_COMPLETE.txt"
))) {
  fail("Preparation/integrity stage is not complete")
}

git_commit <- trimws(system2(
  "git", c("-C", repo_dir, "rev-parse", "HEAD"), stdout = TRUE
))
git_tree <- trimws(system2(
  "git", c("-C", repo_dir, "rev-parse", "HEAD^{tree}"), stdout = TRUE
))
git_status <- system2(
  "git", c("-C", repo_dir, "status", "--porcelain"), stdout = TRUE
)
if (!identical(git_tree, EXPECTED_TREE)) fail("Package tree mismatch")
if (length(git_status)) fail("Package tree must be clean")

exact_command <- paste(
  c(file.path(R.home("bin"), "Rscript"), commandArgs()), collapse = " "
)
writeLines(exact_command, file.path(setting_dir, "command.txt"), useBytes = TRUE)
writeLines(git_commit, file.path(setting_dir, "git_commit.txt"), useBytes = TRUE)
writeLines("<clean>", file.path(setting_dir, "git_status_before.txt"), useBytes = TRUE)

representation_path <- normalizePath(
  file.path(
    preparation_root, "representations",
    paste0("nominal_spectra_", tol_tag, ".rds")
  ),
  mustWork = TRUE
)
representation_manifest <- utils::read.csv(
  file.path(preparation_root, "provenance", "representation_manifest.csv"),
  stringsAsFactors = FALSE
)
manifest_row <- representation_manifest[
  representation_manifest$setting_ppm == tol, , drop = FALSE
]
if (nrow(manifest_row) != 1L ||
    !identical(sha256_file(representation_path), manifest_row$sha256[[1L]])) {
  fail("Representation checksum does not match the preparation manifest")
}

pkgload::load_all(repo_dir, quiet = TRUE)
stats_helper <- normalizePath(
  file.path(
    repo_dir, "inst", "scripts", "lib",
    "publication_retrieval_statistics.R"
  ),
  mustWork = TRUE
)
source(stats_helper, local = TRUE)

spectra <- readRDS(representation_path)
ledger <- utils::read.csv(
  file.path(preparation_root, "provenance", "fixed_record_population.csv"),
  stringsAsFactors = FALSE, check.names = FALSE
)
ids <- as.character(ledger$record_id)
inchikeys <- as.character(ledger$inchikey)
names(inchikeys) <- ids
if (length(ids) != 2004L ||
    !identical(as.character(spectra$df_spec$id), ids) ||
    !identical(as.character(spectra$df_spec$inchikey), unname(inchikeys))) {
  fail("Representation record IDs/order/InChIKeys differ from the fixed ledger")
}
if (!identical(names(spectra$frag_list), ids) ||
    !identical(names(spectra$loss_list), ids)) {
  fail("Representation fragment/derived names differ from the fixed ledger")
}

representation_settings <- spectra$nominal_sensitivity_setting
representation_settings_pass <-
  is.list(representation_settings) &&
  identical(as.numeric(representation_settings$setting_ppm), tol) &&
  identical(as.numeric(representation_settings$centroid_ppm), tol) &&
  identical(as.numeric(representation_settings$Mref_estimation_ppm), 7000) &&
  identical(as.numeric(representation_settings$class_detection_ppm), 7000) &&
  identical(
    as.numeric(representation_settings$comparator_hard_match_ppm), tol
  ) &&
  identical(
    as.numeric(representation_settings$ppmWass_ground_cost_base_ppm), tol
  ) &&
  identical(
    as.character(representation_settings$selected_record_ids_sha256),
    sha256_text(ids)
  ) &&
  identical(
    as.character(representation_settings$package_commit), EXPECTED_COMMIT
  )
if (!representation_settings_pass) {
  fail("Embedded representation settings/provenance do not match this setting")
}

ledger_full_mask <- ledger$is_full_inchikey_query
ledger_prefix_mask <- ledger$is_connectivity_block_query
if (!is.logical(ledger_full_mask) || !is.logical(ledger_prefix_mask) ||
    anyNA(ledger_full_mask) || anyNA(ledger_prefix_mask)) {
  fail("Fixed-ledger query masks must be complete logical vectors")
}
full_counts_fixed <- table(inchikeys)
prefixes_fixed <- substr(inchikeys, 1L, 14L)
prefix_counts_fixed <- table(prefixes_fixed)
derived_full_mask <- inchikeys %in%
  names(full_counts_fixed[full_counts_fixed > 1L])
derived_prefix_mask <- prefixes_fixed %in%
  names(prefix_counts_fixed[prefix_counts_fixed > 1L])
if (!identical(ledger_full_mask, derived_full_mask) ||
    !identical(ledger_prefix_mask, derived_prefix_mask)) {
  fail("Fixed-ledger query masks disagree with the fixed InChIKey population")
}
fixed_full_query_ids <- ids[ledger_full_mask]
fixed_prefix_query_ids <- ids[ledger_prefix_mask]
fixed_union_query_ids <- ids[ledger_full_mask | ledger_prefix_mask]
if (length(fixed_full_query_ids) != 1535L ||
    length(fixed_prefix_query_ids) != 1689L ||
    length(fixed_union_query_ids) != 1689L) {
  fail("Fixed-ledger query counts differ from 1,535 full / 1,689 prefix")
}

configuration <- data.frame(
  parameter = c(
    "package_commit", "setting_ppm", "centroid_ppm",
    "comparator_hard_match_ppm", "ppmWass_ground_cost_base_ppm",
    "representation_Mref_estimation_ppm",
    "representation_class_detection_ppm", "scoring_class_detection_ppm",
    "wasserstein_transition_mult", "ot_method", "w_frag", "w_loss",
    "mass_power", "intensity_power", "n_cores", "methods",
    "rng_kind", "msentropy_version", "transport_version",
    "representation_sha256", "fixed_record_ids_sha256",
    "compute_script_sha256", "statistics_helper_sha256"
  ),
  value = c(
    EXPECTED_COMMIT, tol, tol, tol, tol, 7000, 7000, 7000,
    3, "exact", 0.70, 0.30, 3, 0.5,
    n_cores, paste(METHODS, collapse = ","), RNGkind()[[1L]],
    msentropy_version, transport_version, sha256_file(representation_path),
    sha256_text(ids),
    sha256_file(file.path(output_root, "commands", "compute_nominal_setting.R")),
    sha256_file(stats_helper)
  ),
  stringsAsFactors = FALSE
)
configuration$value <- as.character(configuration$value)
configuration_path <- file.path(setting_dir, "configuration.csv")
if (file.exists(configuration_path)) {
  stored_configuration <- utils::read.csv(
    configuration_path, stringsAsFactors = FALSE, check.names = FALSE,
    colClasses = "character"
  )
  if (!identical(stored_configuration, configuration)) {
    fail("Stored setting configuration does not match this invocation")
  }
} else {
  utils::write.csv(configuration, configuration_path, row.names = FALSE)
}
configuration_sha256 <- sha256_file(configuration_path)

make_params <- function(method) {
  p <- eihrms_default_params()
  p$min_mz <- 35
  p$max_mz <- 650
  p$noise_thr <- 0.01
  p$topK <- 200L
  p$centroid_ppm <- tol
  p$class_detection_ppm <- 7000
  p$tol_ppm <- tol
  p$ot_method <- "exact"
  p$wasserstein_transition_mult <- 3
  p$w_frag <- 0.70
  p$w_loss <- 0.30
  p$mass_power <- 3
  p$intensity_power <- 0.5
  p$distance_method <- method
  p$use_parallel <- TRUE
  p$n_cores <- n_cores
  validate_params(p)
}

rank1_annotation <- function(dm, per_query) {
  full_rows <- which(is.finite(per_query$top1_fractional))
  tie_size <- rep(NA_integer_, nrow(per_query))
  tie_hash <- rep(NA_character_, nrow(per_query))
  first_id <- rep(NA_character_, nrow(per_query))
  for (row in full_rows) {
    qi <- match(per_query$query_id[[row]], ids)
    d <- dm[qi, ]
    d[qi] <- Inf
    best <- min(d)
    winners <- ids[which(d == best)]
    winners <- sort(winners)
    tie_size[[row]] <- length(winners)
    tie_hash[[row]] <- sha256_text(winners)
    first_id[[row]] <- winners[[1L]]
  }
  per_query$rank1_candidate_tie_size <- tie_size
  per_query$rank1_any_candidate_tie <- ifelse(
    is.na(tie_size), NA, tie_size > 1L
  )
  per_query$rank1_candidate_set_sha256 <- tie_hash
  per_query$rank1_first_candidate_id <- first_id
  per_query
}

deterministic_audit_pairs <- function(n_pairs = 25L) {
  first_half_end <- floor(length(ids) / 2L)
  pair_i <- unique(as.integer(round(seq(
    1L, first_half_end, length.out = n_pairs
  ))))
  if (length(pair_i) != n_pairs) {
    fail("Could not construct the requested number of deterministic audit pairs")
  }
  pair_j <- length(ids) - pair_i + 1L
  if (any(pair_i >= pair_j) ||
      anyDuplicated(paste(pair_i, pair_j, sep = "|")) > 0L) {
    fail("Deterministic audit pairs must be distinct pairs with i < j")
  }
  data.frame(pair_index = seq_along(pair_i), i = pair_i, j = pair_j)
}

direct_composite_audit <- function(dm, p, n_pairs = 25L) {
  pairs <- deterministic_audit_pairs(n_pairs)
  combined <- getFromNamespace("combined_distance", "ppmWass")
  rows <- lapply(seq_len(nrow(pairs)), function(k) {
    i <- pairs$i[[k]]
    j <- pairs$j[[k]]
    direct_ij <- combined(
      spectra$frag_list[[i]], spectra$frag_list[[j]],
      spectra$loss_list[[i]], spectra$loss_list[[j]], p
    )
    direct_ji <- combined(
      spectra$frag_list[[j]], spectra$frag_list[[i]],
      spectra$loss_list[[j]], spectra$loss_list[[i]], p
    )
    data.frame(
      setting_ppm = tol,
      method = "composite",
      pair_index = pairs$pair_index[[k]],
      query_id = ids[[i]],
      library_id = ids[[j]],
      matrix_query_to_library = dm[i, j],
      direct_query_to_library = direct_ij,
      absolute_error_query_to_library = abs(dm[i, j] - direct_ij),
      matrix_reverse = dm[j, i],
      direct_reverse = direct_ji,
      absolute_error_reverse = abs(dm[j, i] - direct_ji),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

direct_symmetric_audit <- function(dm, p, method, n_pairs = 25L) {
  if (!method %in% SYMMETRIC_METHODS) {
    fail("Direct symmetric audit called for a non-symmetric method")
  }
  pairs <- deterministic_audit_pairs(n_pairs)
  combined <- getFromNamespace("combined_distance", "ppmWass")
  rows <- lapply(seq_len(nrow(pairs)), function(k) {
    i <- pairs$i[[k]]
    j <- pairs$j[[k]]
    direct_ab <- combined(
      spectra$frag_list[[i]], spectra$frag_list[[j]],
      spectra$loss_list[[i]], spectra$loss_list[[j]], p
    )
    direct_ba <- combined(
      spectra$frag_list[[j]], spectra$frag_list[[i]],
      spectra$loss_list[[j]], spectra$loss_list[[i]], p
    )
    data.frame(
      setting_ppm = tol,
      method = method,
      pair_index = pairs$pair_index[[k]],
      record_a_index = i,
      record_b_index = j,
      record_a_id = ids[[i]],
      record_b_id = ids[[j]],
      matrix_ab = dm[i, j],
      direct_ab = direct_ab,
      absolute_error_matrix_ab_vs_direct_ab = abs(dm[i, j] - direct_ab),
      matrix_ba = dm[j, i],
      direct_ba = direct_ba,
      absolute_error_matrix_ba_vs_direct_ba = abs(dm[j, i] - direct_ba),
      absolute_direct_ab_ba_difference = abs(direct_ab - direct_ba),
      absolute_matrix_ab_ba_difference = abs(dm[i, j] - dm[j, i]),
      direct_comparison_tolerance = 1e-12,
      raw_direct_values_finite = is.finite(direct_ab) && is.finite(direct_ba),
      raw_direct_ab_ba_within_tolerance =
        is.finite(direct_ab) && is.finite(direct_ba) &&
        abs(direct_ab - direct_ba) <= 1e-12,
      matrix_ab_matches_direct_ab =
        is.finite(direct_ab) && abs(dm[i, j] - direct_ab) <= 1e-12,
      matrix_ba_matches_direct_ba =
        is.finite(direct_ba) && abs(dm[j, i] - direct_ba) <= 1e-12,
      matrix_ab_ba_exact_mirror = identical(dm[i, j], dm[j, i]),
      canonical_upper_triangle_reproduction =
        is.finite(direct_ab) && abs(dm[i, j] - direct_ab) <= 1e-12 &&
        identical(dm[i, j], dm[j, i]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

summarize_method <- function(per_query, method) {
  finite_mean <- function(x) mean(x[is.finite(x)])
  rank1_relevant_tie <- with(
    per_query,
    !is.na(full_n_better) & full_n_better == 0L & full_tie_size > 1L
  )
  data.frame(
    dataset = DATASET,
    setting_ppm = tol,
    method = method,
    top1_fractional = finite_mean(per_query$top1_fractional),
    mrr = finite_mean(per_query$rr_fractional),
    connectivity_block_p_at_1 = finite_mean(per_query$p_at_1_fractional),
    top5_fractional = finite_mean(per_query$top5_fractional),
    top10_fractional = finite_mean(per_query$top10_fractional),
    rank1_tie_queries = sum(rank1_relevant_tie, na.rm = TRUE),
    rank1_any_candidate_tie_queries = sum(
      per_query$rank1_any_candidate_tie, na.rm = TRUE
    ),
    full_inchikey_queries = sum(is.finite(per_query$top1_fractional)),
    connectivity_block_queries = sum(is.finite(per_query$p_at_1_fractional)),
    tie_policy = "full_precision_exact_equality_fractional_expected",
    stringsAsFactors = FALSE
  )
}

matrix_rows <- list()
summary_rows <- list()
per_query_rows <- list()
tie_rows <- list()
direction_rows <- list()
symmetric_direction_rows <- list()
runtime_rows <- list()

for (mi in seq_along(METHODS)) {
  method <- METHODS[[mi]]
  message("[", tol, " ppm] ", method)
  params <- make_params(method)
  matrix_path <- file.path(matrix_dir, paste0("dist_", method, ".rds"))
  matrix_provenance_path <- file.path(
    matrix_dir, paste0("dist_", method, "_provenance.csv")
  )
  per_method_path <- file.path(
    per_method_dir, paste0("per_query_", method, ".csv")
  )
  per_method_provenance_path <- file.path(
    per_method_dir, paste0("per_query_", method, "_provenance.csv")
  )
  started <- Sys.time()
  resumed <- file.exists(matrix_path)
  if (resumed) {
    if (!file.exists(matrix_provenance_path)) {
      fail("Existing matrix lacks a provenance sidecar: ", matrix_path)
    }
    matrix_provenance <- utils::read.csv(
      matrix_provenance_path, stringsAsFactors = FALSE, check.names = FALSE
    )
    provenance_pass <- nrow(matrix_provenance) == 1L &&
      identical(as.numeric(matrix_provenance$setting_ppm), tol) &&
      identical(as.character(matrix_provenance$method), method) &&
      identical(
        as.character(matrix_provenance$configuration_sha256),
        configuration_sha256
      ) &&
      identical(
        as.character(matrix_provenance$representation_sha256),
        sha256_file(representation_path)
      ) &&
      identical(
        as.character(matrix_provenance$matrix_sha256),
        sha256_file(matrix_path)
      )
    if (!provenance_pass) fail("Existing matrix provenance mismatch: ", method)
    dm <- readRDS(matrix_path)
  } else {
    if (file.exists(matrix_provenance_path)) {
      fail("Matrix provenance exists without its matrix: ", method)
    }
    dm <- compute_distance_matrix(
      spectra$frag_list,
      spectra$loss_list,
      params,
      progress = FALSE,
      loss_typ_list = spectra$loss_typ_list,
      mref_conf = spectra$mref_confidence,
      loss_anchor_list = spectra$loss_anchor_list,
      loss_pair_list = spectra$loss_pair_list,
      loss_anchor_typ_list = spectra$loss_anchor_typ_list,
      loss_pair_typ_list = spectra$loss_pair_typ_list
    )
    atomic_save_rds(dm, matrix_path)
  }
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))

  dimension_pass <- is.matrix(dm) && is.numeric(dm) &&
    identical(dim(dm), c(length(ids), length(ids)))
  id_pass <- dimension_pass && identical(rownames(dm), ids) &&
    identical(colnames(dm), ids)
  all_finite <- dimension_pass && all(is.finite(dm))
  diagonal_zero <- dimension_pass && all(diag(dm) == 0)
  if (!dimension_pass || !id_pass || !all_finite || !diagonal_zero) {
    fail("Matrix validation failed for ", tol, " ppm / ", method)
  }
  max_asymmetry <- max(abs(dm - t(dm)))
  classifier <- getFromNamespace("distance_method_is_symmetric", "ppmWass")
  classified_symmetric <- classifier(method, params$ot_method)
  effective_symmetric_matrix_pass <- NA
  if (method %in% SYMMETRIC_METHODS) {
    effective_symmetric_matrix_pass <-
      isTRUE(classified_symmetric) && max_asymmetry == 0
  }
  symmetry_pass <- if (method %in% SYMMETRIC_METHODS) {
    effective_symmetric_matrix_pass
  } else {
    !isTRUE(classified_symmetric)
  }
  if (!symmetry_pass) fail("Symmetry/orientation classification failed: ", method)

  matrix_sha256 <- sha256_file(matrix_path)
  if (!resumed) {
    matrix_provenance <- data.frame(
      setting_ppm = tol,
      method = method,
      package_commit = EXPECTED_COMMIT,
      configuration_sha256 = configuration_sha256,
      representation_sha256 = sha256_file(representation_path),
      matrix_sha256 = matrix_sha256,
      matrix_bytes = as.numeric(file.info(matrix_path)$size),
      all_finite = all_finite,
      diagonal_zero = diagonal_zero,
      row_column_ids_exact = id_pass,
      stringsAsFactors = FALSE
    )
    utils::write.csv(
      matrix_provenance, matrix_provenance_path, row.names = FALSE
    )
  }

  if (file.exists(per_method_path)) {
    if (!file.exists(per_method_provenance_path)) {
      fail("Existing per-query file lacks a provenance sidecar: ", method)
    }
    per_method_provenance <- utils::read.csv(
      per_method_provenance_path,
      stringsAsFactors = FALSE, check.names = FALSE
    )
    per_query_provenance_pass <- nrow(per_method_provenance) == 1L &&
      identical(as.numeric(per_method_provenance$setting_ppm), tol) &&
      identical(as.character(per_method_provenance$method), method) &&
      identical(
        as.character(per_method_provenance$configuration_sha256),
        configuration_sha256
      ) &&
      identical(
        as.character(per_method_provenance$source_matrix_sha256),
        matrix_sha256
      ) &&
      identical(
        as.character(per_method_provenance$per_query_sha256),
        sha256_file(per_method_path)
      )
    if (!per_query_provenance_pass) {
      fail("Existing per-query provenance mismatch: ", method)
    }
    pq <- utils::read.csv(
      per_method_path, stringsAsFactors = FALSE, check.names = FALSE
    )
  } else {
    if (file.exists(per_method_provenance_path)) {
      fail("Per-query provenance exists without its CSV: ", method)
    }
    pq <- per_query_metrics_tie_aware(
      dm,
      inchikeys,
      tie_tolerance = 0,
      random_seed = SEED + mi * 1000L
    )
    pq <- rank1_annotation(dm, pq)
    pq <- cbind(
      dataset = DATASET, setting_ppm = tol, method = method,
      pq, stringsAsFactors = FALSE
    )
    utils::write.csv(pq, per_method_path, row.names = FALSE, na = "")
    per_method_provenance <- data.frame(
      setting_ppm = tol,
      method = method,
      package_commit = EXPECTED_COMMIT,
      configuration_sha256 = configuration_sha256,
      source_matrix_sha256 = matrix_sha256,
      per_query_sha256 = sha256_file(per_method_path),
      per_query_rows = nrow(pq),
      stringsAsFactors = FALSE
    )
    utils::write.csv(
      per_method_provenance,
      per_method_provenance_path,
      row.names = FALSE
    )
  }

  required_per_query_columns <- c(
    "dataset", "setting_ppm", "method", "query_id", "inchikey",
    "inchikey_prefix", "top1_fractional", "top5_fractional",
    "top10_fractional", "rr_fractional", "p_at_1_fractional",
    "full_n_better", "full_tie_size", "n_full_relevant",
    "n_prefix_relevant", "rank1_candidate_tie_size",
    "rank1_any_candidate_tie", "rank1_candidate_set_sha256"
  )
  expected_query_ids <- fixed_union_query_ids
  pq_query_ids <- as.character(pq$query_id)
  pq_record_index <- match(pq_query_ids, ids)
  per_query_contract_pass <-
    all(required_per_query_columns %in% names(pq)) &&
    nrow(pq) == length(expected_query_ids) &&
    anyDuplicated(pq$query_id) == 0L &&
    !anyNA(pq_record_index) &&
    setequal(pq_query_ids, expected_query_ids) &&
    all(as.character(pq$inchikey) == unname(inchikeys[pq_record_index])) &&
    all(
      as.character(pq$inchikey_prefix) == prefixes_fixed[pq_record_index]
    ) &&
    all(as.character(pq$dataset) == DATASET) &&
    all(as.numeric(pq$setting_ppm) == tol) &&
    all(as.character(pq$method) == method)
  if (!per_query_contract_pass) fail("Per-query contract failed: ", method)

  full_expected <- as.integer(table(inchikeys)[as.character(pq$inchikey)] - 1L)
  prefix <- substr(inchikeys, 1L, 14L)
  prefix_expected <- as.integer(
    table(prefix)[as.character(pq$inchikey_prefix)] - 1L
  )
  full_mask <- is.finite(pq$top1_fractional)
  prefix_mask <- is.finite(pq$p_at_1_fractional)
  full_query_mask_pass <-
    identical(full_mask, ledger_full_mask[pq_record_index]) &&
    sum(full_mask) == length(fixed_full_query_ids) &&
    setequal(pq_query_ids[full_mask], fixed_full_query_ids)
  prefix_query_mask_pass <-
    identical(prefix_mask, ledger_prefix_mask[pq_record_index]) &&
    sum(prefix_mask) == length(fixed_prefix_query_ids) &&
    setequal(pq_query_ids[prefix_mask], fixed_prefix_query_ids)
  if (!full_query_mask_pass || !prefix_query_mask_pass) {
    fail("Per-query full-InChIKey/connectivity masks differ from the ledger: ", method)
  }
  self_exclusion_pass <-
    all(pq$n_full_relevant[full_mask] == full_expected[full_mask]) &&
    all(pq$n_prefix_relevant[prefix_mask] == prefix_expected[prefix_mask])
  if (!self_exclusion_pass) fail("Self-exclusion validation failed: ", method)

  orientation_pass <- NA
  symmetric_direct_audit_finite <- NA
  canonical_upper_triangle_reproduction_pass <- NA
  symmetric_direct_pass <- NA
  max_raw_direct_ab_ba_difference <- NA_real_
  if (identical(method, "composite")) {
    direction <- direct_composite_audit(dm, params)
    direction_rows[[method]] <- direction
    orientation_pass <-
      nrow(direction) == 25L &&
      all(is.finite(c(
        direction$matrix_query_to_library,
        direction$direct_query_to_library,
        direction$matrix_reverse,
        direction$direct_reverse
      ))) &&
      max(direction$absolute_error_query_to_library) <= 1e-12 &&
      max(direction$absolute_error_reverse) <= 1e-12 &&
      !classified_symmetric
    if (!orientation_pass) fail("Composite direction audit failed")
  } else {
    symmetric_direction <- direct_symmetric_audit(dm, params, method)
    symmetric_direction_rows[[method]] <- symmetric_direction
    symmetric_direct_audit_finite <-
      nrow(symmetric_direction) == 25L &&
      all(symmetric_direction$raw_direct_values_finite) &&
      all(is.finite(c(
        symmetric_direction$matrix_ab,
        symmetric_direction$matrix_ba
      )))
    if (!symmetric_direct_audit_finite) {
      fail("Non-finite value in direct symmetry audit: ", method)
    }
    max_raw_direct_ab_ba_difference <- max(
      symmetric_direction$absolute_direct_ab_ba_difference
    )
    canonical_upper_triangle_reproduction_pass <-
      all(symmetric_direction$canonical_upper_triangle_reproduction)
    symmetric_direct_pass <-
      all(symmetric_direction$raw_direct_ab_ba_within_tolerance) &&
      all(symmetric_direction$matrix_ab_matches_direct_ab) &&
      all(symmetric_direction$matrix_ba_matches_direct_ba)
    if (!symmetric_direct_pass) {
      message(
        "Raw direct A/B versus B/A audit did not pass for ", method,
        "; max difference=",
        format(max_raw_direct_ab_ba_difference, scientific = TRUE),
        ". The fixed package's exact symmetric matrix and canonical ",
        "upper-triangle reproduction remain separately gated."
      )
    }
    if (!canonical_upper_triangle_reproduction_pass) {
      fail("Canonical upper-triangle reproduction audit failed: ", method)
    }
  }

  validation <- data.frame(
    dataset = DATASET,
    setting_ppm = tol,
    method = method,
    n_rows = nrow(dm),
    n_columns = ncol(dm),
    row_ids_exact = identical(rownames(dm), ids),
    column_ids_exact = identical(colnames(dm), ids),
    all_finite = all_finite,
    diagonal_zero = diagonal_zero,
    classified_symmetric = classified_symmetric,
    max_absolute_asymmetry = max_asymmetry,
    symmetry_or_direction_class_pass = symmetry_pass,
    symmetric_direct_audit_finite = symmetric_direct_audit_finite,
    effective_symmetric_matrix_pass = effective_symmetric_matrix_pass,
    canonical_upper_triangle_reproduction_pass =
      canonical_upper_triangle_reproduction_pass,
    symmetric_method_direct_audit_pass = symmetric_direct_pass,
    max_raw_direct_ab_ba_difference = max_raw_direct_ab_ba_difference,
    composite_query_to_library_audit_pass = orientation_pass,
    full_inchikey_query_mask_fixed_ledger_pass = full_query_mask_pass,
    connectivity_query_mask_fixed_ledger_pass = prefix_query_mask_pass,
    full_inchikey_queries = sum(full_mask),
    connectivity_block_queries = sum(prefix_mask),
    self_exclusion_pass = self_exclusion_pass,
    candidate_library_records_after_self_exclusion = length(ids) - 1L,
    exact_ot_requested = identical(method, "ppm_wasserstein"),
    exact_ot_backend = if (identical(method, "ppm_wasserstein")) {
      "transport exact unregularized OT; fail closed on invalid plan"
    } else NA_character_,
    matrix_file = matrix_path,
    matrix_bytes = as.numeric(file.info(matrix_path)$size),
    matrix_md5 = unname(tools::md5sum(matrix_path)),
    matrix_sha256 = sha256_file(matrix_path),
    stringsAsFactors = FALSE
  )
  matrix_rows[[method]] <- validation
  summary_rows[[method]] <- summarize_method(pq, method)
  per_query_rows[[method]] <- pq

  tie <- tie_diagnostics(pq, DATASET, method)
  rank_fields <- pq[, c(
    "query_id", "rank1_candidate_tie_size", "rank1_any_candidate_tie",
    "rank1_candidate_set_sha256", "rank1_first_candidate_id"
  )]
  tie <- merge(tie, rank_fields, by = "query_id", all.x = TRUE, sort = FALSE)
  tie <- cbind(setting_ppm = tol, tie, stringsAsFactors = FALSE)
  tie_rows[[method]] <- tie
  runtime_rows[[method]] <- data.frame(
    setting_ppm = tol,
    method = method,
    elapsed_seconds_this_invocation = elapsed,
    resumed_matrix = resumed,
    n_cores = n_cores,
    timestamp_utc = format(Sys.time(), tz = "UTC"),
    stringsAsFactors = FALSE
  )
  rm(dm)
  invisible(gc())
}

setting_summary <- do.call(rbind, summary_rows)
setting_per_query <- do.call(rbind, per_query_rows)
setting_ties <- do.call(rbind, tie_rows)
setting_validation <- do.call(rbind, matrix_rows)
setting_runtime <- do.call(rbind, runtime_rows)
rownames(setting_summary) <- NULL
rownames(setting_per_query) <- NULL
rownames(setting_ties) <- NULL
rownames(setting_validation) <- NULL
rownames(setting_runtime) <- NULL

utils::write.csv(
  setting_summary, file.path(setting_dir, "setting_summary.csv"),
  row.names = FALSE, na = ""
)
utils::write.csv(
  setting_per_query, file.path(setting_dir, "setting_per_query.csv"),
  row.names = FALSE, na = ""
)
utils::write.csv(
  setting_ties, file.path(setting_dir, "setting_tie_diagnostics.csv"),
  row.names = FALSE, na = ""
)
utils::write.csv(
  setting_validation, file.path(setting_dir, "setting_matrix_validation.csv"),
  row.names = FALSE, na = ""
)
if (length(direction_rows)) {
  if (!identical(names(direction_rows), "composite") ||
      nrow(direction_rows[["composite"]]) != 25L) {
    fail("Composite direction-audit output contract failed")
  }
  utils::write.csv(
    do.call(rbind, direction_rows),
    file.path(setting_dir, "composite_direction_audit.csv"),
    row.names = FALSE, na = ""
  )
}
if (length(symmetric_direction_rows)) {
  if (!setequal(names(symmetric_direction_rows), SYMMETRIC_METHODS)) {
    fail("Not all six symmetric methods completed the direct audit")
  }
  symmetric_direction_output <- do.call(rbind, symmetric_direction_rows)
  if (nrow(symmetric_direction_output) !=
      length(SYMMETRIC_METHODS) * 25L ||
      anyDuplicated(paste(
        symmetric_direction_output$method,
        symmetric_direction_output$pair_index,
        sep = "|"
      )) > 0L) {
    fail("Symmetric direct-audit output contract failed")
  }
  utils::write.csv(
    symmetric_direction_output,
    file.path(setting_dir, "symmetric_method_direction_audit.csv"),
    row.names = FALSE, na = ""
  )
}
utils::write.csv(
  setting_runtime, file.path(setting_dir, "setting_runtime.csv"),
  row.names = FALSE, na = ""
)
writeLines(
  capture.output(sessionInfo()),
  file.path(setting_dir, "sessionInfo.txt"),
  useBytes = TRUE
)

git_status_after <- system2(
  "git", c("-C", repo_dir, "status", "--porcelain"), stdout = TRUE
)
writeLines(
  if (length(git_status_after)) git_status_after else "<clean>",
  file.path(setting_dir, "git_status_after.txt"),
  useBytes = TRUE
)
if (length(git_status_after)) fail("Package tree became dirty during computation")

setting_files <- list.files(
  setting_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE,
  no.. = TRUE
)
setting_files <- setting_files[
  !file.info(setting_files)$isdir &
    basename(setting_files) != "setting_output_checksums.csv"
]
setting_checksums <- data.frame(
  relative_path = substring(setting_files, nchar(setting_dir) + 2L),
  bytes = as.numeric(file.info(setting_files)$size),
  sha256 = vapply(setting_files, sha256_file, character(1)),
  stringsAsFactors = FALSE
)
setting_checksums <- setting_checksums[order(setting_checksums$relative_path), ]
utils::write.csv(
  setting_checksums,
  file.path(setting_dir, "setting_output_checksums.csv"),
  row.names = FALSE
)
writeLines(
  c(
    "SETTING_COMPLETE",
    paste0("setting_ppm=", tol),
    paste0("records=", length(ids)),
    paste0("methods=", paste(METHODS, collapse = ",")),
    "bootstrap_replicates=0"
  ),
  file.path(setting_dir, "COMPLETED.txt")
)
message("Completed setting ", tol, " ppm: ", setting_dir)
}

main()
