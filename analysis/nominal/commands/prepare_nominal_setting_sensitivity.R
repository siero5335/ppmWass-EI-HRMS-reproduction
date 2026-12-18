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
EXPECTED_SOURCE_MSP_SHA256 <-
  "a3609e55d5655168d4ddec82cd4c2a764ec6c505eeaedf503c34b0f4e158a03f"
EXPECTED_BASELINE_RDS_SHA256 <-
  "07c1a1d7e8bcf910442b3bca021a78eafeb80163103a97981670f0efbfb405bc"
EXPECTED_BASELINE_PER_QUERY_SHA256 <-
  "1249e6805473acf0f9a2be51e4a6209cc88f5d10d87cb961b04746fcea303448"
TOLERANCES <- c(1, 2500, 5000, 7000)
METHODS <- c(
  "ppm_wasserstein", "composite", "entropy_weighted",
  "entropy_unweighted", "cosine", "weighted_cosine", "hellinger"
)

bundle_root <- normalizePath(get_arg("bundle-root"), mustWork = TRUE)
output_root <- normalizePath(get_arg("output-root"), mustWork = FALSE)
repo_dir <- normalizePath(file.path(bundle_root, "code", "ppmWass"), mustWork = TRUE)
source_msp <- normalizePath(
  file.path(bundle_root, "inputs", "combine_ei_matched_v3.msp"),
  mustWork = TRUE
)
baseline_rds <- normalizePath(
  file.path(
    bundle_root, "benchmark_output_revised", "controlled_prepared",
    "controlled_nominal_spectra.rds"
  ),
  mustWork = TRUE
)
baseline_per_query <- normalizePath(
  file.path(
    bundle_root, "benchmark_output_revised", "controlled_nominal_tol7000",
    "combined_retrieval_per_query_tol7000.csv"
  ),
  mustWork = TRUE
)
stats_helper <- normalizePath(
  file.path(
    repo_dir, "inst", "scripts", "lib",
    "publication_retrieval_statistics.R"
  ),
  mustWork = TRUE
)

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
for (path in c(
  "logs", "representations", "settings", "provenance", "validation"
)) {
  dir.create(file.path(output_root, path), recursive = TRUE, showWarnings = FALSE)
}

preparation_complete <- file.path(
  output_root, "validation", "PREPARATION_COMPLETE.txt"
)
preparation_lock <- file.path(
  output_root, "validation", "PREPARATION_LOCK"
)
if (file.exists(preparation_complete)) {
  stop(
    "Preparation is already complete; refusing to overwrite fixed inputs.",
    call. = FALSE
  )
}
if (!dir.create(preparation_lock, showWarnings = FALSE)) {
  stop("Preparation is already running or has a stale lock.", call. = FALSE)
}
on.exit(unlink(preparation_lock, recursive = TRUE, force = TRUE), add = TRUE)

log_file <- file.path(output_root, "logs", "prepare.log")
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
tol_tag <- function(tol) sprintf("ppm_%04d", as.integer(tol))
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
  fail("transport is required for the exact unregularized OT estimand")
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
if (!identical(git_tree, EXPECTED_TREE)) {
  fail("Package tree mismatch: ", git_tree)
}
if (length(git_status)) fail("Package tree must be clean before preparation")

recorded_commit <- trimws(readLines(
  file.path(bundle_root, "git_commit.txt"), warn = FALSE
))
if (!identical(recorded_commit, EXPECTED_COMMIT)) {
  fail("Bundle git_commit.txt does not record the expected commit")
}

exact_command <- paste(
  c(file.path(R.home("bin"), "Rscript"), commandArgs()), collapse = " "
)
writeLines(
  exact_command,
  file.path(output_root, "provenance", "prepare_command.txt"),
  useBytes = TRUE
)
writeLines(
  git_commit,
  file.path(output_root, "provenance", "package_git_commit.txt"),
  useBytes = TRUE
)
writeLines(
  "<clean>",
  file.path(output_root, "provenance", "package_git_status_before.txt"),
  useBytes = TRUE
)

input_files <- c(source_msp, baseline_rds, baseline_per_query, stats_helper)
input_checksums <- data.frame(
  role = c(
    "source_msp", "authoritative_selected_population",
    "authoritative_current_per_query", "tie_statistics_helper"
  ),
  file = input_files,
  bytes = as.numeric(file.info(input_files)$size),
  md5 = unname(tools::md5sum(input_files)),
  sha256 = vapply(input_files, sha256_file, character(1)),
  stringsAsFactors = FALSE
)
utils::write.csv(
  input_checksums,
  file.path(output_root, "nominal_sensitivity_input_checksums.csv"),
  row.names = FALSE
)
expected_input_sha256 <- c(
  source_msp = EXPECTED_SOURCE_MSP_SHA256,
  authoritative_selected_population = EXPECTED_BASELINE_RDS_SHA256,
  authoritative_current_per_query = EXPECTED_BASELINE_PER_QUERY_SHA256
)
for (role in names(expected_input_sha256)) {
  observed <- input_checksums$sha256[input_checksums$role == role]
  if (length(observed) != 1L ||
      !identical(observed, unname(expected_input_sha256[[role]]))) {
    fail("SHA-256 mismatch for fixed input role: ", role)
  }
}

pkgload::load_all(repo_dir, quiet = TRUE)

baseline <- readRDS(baseline_rds)
baseline_ids <- as.character(baseline$df_spec$id)
baseline_ik <- as.character(baseline$df_spec$inchikey)
baseline_prefix <- substr(baseline_ik, 1L, 14L)
if (length(baseline_ids) != 2004L || anyDuplicated(baseline_ids)) {
  fail("Authoritative selected population is not 2,004 unique record IDs")
}
if (anyNA(baseline_ik) || any(!nzchar(baseline_ik))) {
  fail("Authoritative selected population contains a missing InChIKey")
}
if (length(baseline$controlled_selection$max_per_connectivity_prefix) != 1L ||
    !isTRUE(as.numeric(
      baseline$controlled_selection$max_per_connectivity_prefix
    ) == 10)) {
  fail("Authoritative maximum-per-prefix setting is not 10")
}
if (!identical(baseline$controlled_selection$subsampling_seed, 42L) &&
    !identical(baseline$controlled_selection$subsampling_seed, 42)) {
  fail("Authoritative nominal selection seed is not 42")
}

full_counts <- table(baseline_ik)
prefix_counts <- table(baseline_prefix)
baseline_full_query_ids <- baseline_ids[
  baseline_ik %in% names(full_counts[full_counts > 1L])
]
baseline_prefix_query_ids <- baseline_ids[
  baseline_prefix %in% names(prefix_counts[prefix_counts > 1L])
]
if (length(baseline_full_query_ids) != 1535L ||
    length(baseline_prefix_query_ids) != 1689L) {
  fail("Authoritative query counts are not 1,535 full / 1,689 prefix")
}

raw_meta <- baseline$raw_msp_metadata
source_index <- match(baseline_ids, as.character(raw_meta$name))
if (anyNA(source_index)) fail("A selected record ID is absent from raw MSP metadata")
source_spectrum <- as.character(raw_meta$spectrum[source_index])
if (!identical(source_spectrum, as.character(baseline$df_spec$ei))) {
  fail("Selected raw spectrum strings do not match their first source records")
}
source_ik <- as.character(raw_meta$inchikey[source_index])
if (!identical(source_ik, baseline_ik)) {
  fail("Selected InChIKeys do not match their first source records")
}

parser_diag <- attr(raw_meta, "msp_parser_diagnostics")
issue_indices <- if (!is.null(parser_diag$record_issues)) {
  as.integer(parser_diag$record_issues$record_index)
} else integer()
fixed_ledger <- data.frame(
  fixed_order = seq_along(baseline_ids),
  source_record_index = source_index,
  record_id = baseline_ids,
  inchikey = baseline_ik,
  connectivity_prefix = baseline_prefix,
  raw_spectrum_sha256 = vapply(
    source_spectrum,
    function(x) digest::digest(x, algo = "sha256", serialize = FALSE),
    character(1)
  ),
  source_declared_peak_count_issue = source_index %in% issue_indices,
  is_full_inchikey_query = baseline_ids %in% baseline_full_query_ids,
  is_connectivity_block_query = baseline_ids %in% baseline_prefix_query_ids,
  stringsAsFactors = FALSE
)
utils::write.csv(
  fixed_ledger,
  file.path(output_root, "provenance", "fixed_record_population.csv"),
  row.names = FALSE
)
fixed_query_ledger <- fixed_ledger[
  fixed_ledger$is_full_inchikey_query |
    fixed_ledger$is_connectivity_block_query,
  c(
    "fixed_order", "record_id", "inchikey", "connectivity_prefix",
    "is_full_inchikey_query", "is_connectivity_block_query"
  )
]
utils::write.csv(
  fixed_query_ledger,
  file.path(output_root, "provenance", "fixed_query_population.csv"),
  row.names = FALSE
)
fingerprints <- data.frame(
  population = c(
    "ordered_record_ids", "ordered_record_ledger",
    "ordered_full_inchikey_query_ids", "ordered_connectivity_query_ids"
  ),
  n = c(
    length(baseline_ids), nrow(fixed_ledger),
    length(baseline_full_query_ids), length(baseline_prefix_query_ids)
  ),
  sha256_newline_joined = c(
    sha256_text(baseline_ids),
    sha256_text(apply(
      fixed_ledger[, c(
        "source_record_index", "record_id", "inchikey",
        "raw_spectrum_sha256"
      )],
      1L, paste, collapse = "|"
    )),
    sha256_text(baseline_full_query_ids),
    sha256_text(baseline_prefix_query_ids)
  ),
  hash_contract = "UTF-8 values joined by newline; ledger columns joined by |",
  stringsAsFactors = FALSE
)
utils::write.csv(
  fingerprints,
  file.path(output_root, "provenance", "fixed_population_fingerprints.csv"),
  row.names = FALSE
)

make_params <- function(tol, use_parallel = FALSE, n_cores = 1L) {
  p <- eihrms_default_params()
  p$min_mz <- 35
  p$max_mz <- 650
  p$noise_thr <- 0.01
  p$topK <- 200L
  p$centroid_ppm <- tol
  # Isolate the requested closure to the three named uses. During source-MSP
  # representation construction, tol_ppm also controls Mref estimation, so it
  # remains at the authoritative nominal value (7,000 ppm). Scoring later uses
  # the row-specific tol_ppm for comparator matching and ppmWass base cost.
  p$class_detection_ppm <- 7000
  p$tol_ppm <- 7000
  p$ot_method <- "exact"
  p$wasserstein_transition_mult <- 3
  p$w_frag <- 0.70
  p$w_loss <- 0.30
  p$mass_power <- 3
  p$intensity_power <- 0.5
  p$use_parallel <- use_parallel
  p$n_cores <- as.integer(n_cores)
  validate_params(p)
}

subset_spectra <- function(x, idx) {
  out <- list(
    df_spec = x$df_spec[idx, , drop = FALSE],
    frag_list = x$frag_list[idx],
    loss_list = x$loss_list[idx],
    derived_list = x$loss_list[idx],
    ri = x$ri[idx]
  )
  for (nm in c(
    "loss_typ_list", "mref_confidence", "loss_anchor_list",
    "loss_pair_list", "derived_anchor_list", "derived_pair_list",
    "loss_anchor_typ_list", "loss_pair_typ_list"
  )) {
    if (!is.null(x[[nm]])) out[[nm]] <- x[[nm]][idx]
  }
  out
}

valid_fragment <- function(f) {
  is.matrix(f) && nrow(f) >= 2L && ncol(f) >= 2L &&
    all(is.finite(f)) && any(f[, 2L] > 0)
}

effective_rows <- lapply(TOLERANCES, function(tol) {
  data.frame(
    setting_ppm = tol,
    centroid_ppm = tol,
    comparator_hard_match_ppm = tol,
    ppmWass_ground_cost_base_ppm = tol,
    class_detection_ppm = 7000,
    Mref_estimation_ppm = 7000,
    wasserstein_transition_mult = 3,
    saturation_width_ppm = tol * 3,
    ot_method = "exact",
    ot_estimand = "unregularized_exact_transport_cost",
    w_frag = 0.70,
    w_derived = 0.30,
    package_parameter_for_w_derived = "w_loss",
    mass_power = 3,
    intensity_power = 0.5,
    min_mz = 35,
    max_mz = 650,
    noise_threshold_fraction = 0.01,
    topK = 200,
    selected_records = 2004,
    max_spectra_per_connectivity_block = 10,
    selection_seed = 42,
    retrieval_seed = 20260430,
    methods = paste(METHODS, collapse = ","),
    tie_policy = "full_precision_exact_equality_fractional_expected",
    self_exclusion = TRUE,
    method_specific_optimization = FALSE,
    post_result_setting_selection = FALSE,
    package_commit = EXPECTED_COMMIT,
    stringsAsFactors = FALSE
  )
})
utils::write.csv(
  do.call(rbind, effective_rows),
  file.path(output_root, "nominal_sensitivity_effective_parameters.csv"),
  row.names = FALSE
)

integrity_rows <- list()
invalid_rows <- list()
representations <- list()
warning_rows <- list()

for (tol in TOLERANCES) {
  message("Preparing original MSP at common setting ", tol, " ppm")
  params <- make_params(tol)
  setting_warnings <- character()
  full <- withCallingHandlers(
    build_spectra_from_msp(
      source_msp, params, require_ri = FALSE, progress = TRUE
    ),
    warning = function(w) {
      setting_warnings <<- c(setting_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (length(setting_warnings)) {
    warning_counts <- sort(table(setting_warnings), decreasing = TRUE)
    warning_rows[[as.character(tol)]] <- data.frame(
      setting_ppm = tol,
      warning_message = names(warning_counts),
      count = as.integer(warning_counts),
      stringsAsFactors = FALSE
    )
  }
  full_ids <- as.character(full$df_spec$id)
  id_occurrences <- table(full_ids)
  missing_ids <- setdiff(baseline_ids, full_ids)
  duplicate_ids <- baseline_ids[
    baseline_ids %in% names(id_occurrences[id_occurrences != 1L])
  ]
  idx <- match(baseline_ids, full_ids)
  reasons <- list()
  if (length(missing_ids)) {
    reasons[["missing_after_rebuild"]] <- missing_ids
  }
  if (length(duplicate_ids)) {
    reasons[["duplicate_after_rebuild"]] <- duplicate_ids
  }

  selected <- NULL
  valid <- rep(FALSE, length(baseline_ids))
  ik_identical <- FALSE
  raw_identical <- FALSE
  order_identical <- FALSE
  record_set_identical <- FALSE
  full_query_identical <- FALSE
  prefix_query_identical <- FALSE
  if (!length(missing_ids) && !length(duplicate_ids) && !anyNA(idx)) {
    selected <- subset_spectra(full, idx)
    selected_ids <- as.character(selected$df_spec$id)
    selected_ik <- as.character(selected$df_spec$inchikey)
    selected_prefix <- substr(selected_ik, 1L, 14L)
    order_identical <- identical(selected_ids, baseline_ids)
    record_set_identical <- setequal(selected_ids, baseline_ids)
    ik_identical <- identical(selected_ik, baseline_ik)
    raw_identical <- identical(
      as.character(selected$df_spec$ei), as.character(baseline$df_spec$ei)
    )
    valid <- vapply(selected$frag_list, valid_fragment, logical(1))
    if (any(!valid)) reasons[["invalid_fragment_representation"]] <- baseline_ids[!valid]
    if (!ik_identical) {
      reasons[["inchikey_changed"]] <- baseline_ids[selected_ik != baseline_ik]
    }
    if (!raw_identical) {
      reasons[["raw_spectrum_changed"]] <- baseline_ids[
        as.character(selected$df_spec$ei) != as.character(baseline$df_spec$ei)
      ]
    }
    full_counts_setting <- table(selected_ik)
    prefix_counts_setting <- table(selected_prefix)
    full_query_ids <- selected_ids[
      selected_ik %in% names(full_counts_setting[full_counts_setting > 1L])
    ]
    prefix_query_ids <- selected_ids[
      selected_prefix %in% names(prefix_counts_setting[prefix_counts_setting > 1L])
    ]
    full_query_identical <- identical(full_query_ids, baseline_full_query_ids)
    prefix_query_identical <- identical(
      prefix_query_ids, baseline_prefix_query_ids
    )
    if (!full_query_identical) reasons[["full_query_set_changed"]] <- "<population>"
    if (!prefix_query_identical) {
      reasons[["connectivity_query_set_changed"]] <- "<population>"
    }
  }

  if (length(reasons)) {
    for (reason in names(reasons)) {
      invalid_rows[[length(invalid_rows) + 1L]] <- data.frame(
        setting_ppm = tol,
        record_id = as.character(reasons[[reason]]),
        reason = reason,
        replacement_added = FALSE,
        stringsAsFactors = FALSE
      )
    }
  }
  invalid_ids <- unique(unlist(reasons, use.names = FALSE))
  integrity_rows[[as.character(tol)]] <- data.frame(
    setting_ppm = tol,
    requested_records = length(baseline_ids),
    rebuilt_unique_name_records = nrow(full$df_spec),
    matched_requested_records = sum(!is.na(idx)),
    valid_records = sum(valid),
    unique_full_inchikey = if (is.null(selected)) NA_integer_ else
      length(unique(selected$df_spec$inchikey)),
    unique_connectivity_block = if (is.null(selected)) NA_integer_ else
      length(unique(substr(selected$df_spec$inchikey, 1L, 14L))),
    full_inchikey_queries = if (is.null(selected)) NA_integer_ else
      sum(selected$df_spec$id %in% baseline_full_query_ids),
    connectivity_block_queries = if (is.null(selected)) NA_integer_ else
      sum(selected$df_spec$id %in% baseline_prefix_query_ids),
    record_set_identical = record_set_identical,
    record_order_identical = order_identical,
    inchikey_vector_identical = ik_identical,
    raw_spectrum_vector_identical = raw_identical,
    full_query_set_identical = full_query_identical,
    connectivity_query_set_identical = prefix_query_identical,
    all_fragments_valid = length(valid) == length(baseline_ids) && all(valid),
    invalid_record_count = length(setdiff(invalid_ids, "<population>")),
    invalid_record_ids = paste(invalid_ids, collapse = ";"),
    replacement_records_added = 0L,
    stringsAsFactors = FALSE
  )

  if (!length(reasons)) {
    names(selected$frag_list) <- baseline_ids
    names(selected$loss_list) <- baseline_ids
    names(selected$derived_list) <- baseline_ids
    selected$raw_msp_metadata <- full$msp_metadata
    selected$msp_parser_diagnostics <- attr(
      full$msp_metadata, "msp_parser_diagnostics"
    )
    selected$controlled_selection <- baseline$controlled_selection
    selected$nominal_sensitivity_setting <- list(
      setting_ppm = tol,
      centroid_ppm = tol,
      Mref_estimation_ppm = 7000,
      class_detection_ppm = 7000,
      comparator_hard_match_ppm = tol,
      ppmWass_ground_cost_base_ppm = tol,
      selected_record_ids_sha256 = sha256_text(baseline_ids),
      package_commit = EXPECTED_COMMIT
    )
    representation_path <- file.path(
      output_root, "representations",
      paste0("nominal_spectra_", tol_tag(tol), ".rds")
    )
    atomic_save_rds(selected, representation_path)
    representations[[as.character(tol)]] <- representation_path
  }
}

integrity <- do.call(rbind, integrity_rows)
rownames(integrity) <- NULL
utils::write.csv(
  integrity,
  file.path(output_root, "nominal_sensitivity_record_integrity.csv"),
  row.names = FALSE, na = ""
)
invalid <- if (length(invalid_rows)) {
  do.call(rbind, invalid_rows)
} else {
  data.frame(
    setting_ppm = numeric(), record_id = character(), reason = character(),
    replacement_added = logical(), stringsAsFactors = FALSE
  )
}
utils::write.csv(
  invalid,
  file.path(output_root, "nominal_sensitivity_invalid_records.csv"),
  row.names = FALSE
)
preparation_warnings <- if (length(warning_rows)) {
  do.call(rbind, warning_rows)
} else {
  data.frame(
    setting_ppm = numeric(), warning_message = character(),
    count = integer(), stringsAsFactors = FALSE
  )
}
rownames(preparation_warnings) <- NULL
utils::write.csv(
  preparation_warnings,
  file.path(output_root, "validation", "preparation_warnings.csv"),
  row.names = FALSE
)

writeLines(
  capture.output(sessionInfo()),
  file.path(output_root, "nominal_sensitivity_sessionInfo.txt"),
  useBytes = TRUE
)

all_integrity_pass <- nrow(integrity) == length(TOLERANCES) &&
  all(integrity$requested_records == 2004L) &&
  all(integrity$valid_records == 2004L) &&
  all(integrity$record_set_identical) &&
  all(integrity$record_order_identical) &&
  all(integrity$inchikey_vector_identical) &&
  all(integrity$raw_spectrum_vector_identical) &&
  all(integrity$full_query_set_identical) &&
  all(integrity$connectivity_query_set_identical) &&
  all(integrity$all_fragments_valid) &&
  nrow(invalid) == 0L

if (!all_integrity_pass) {
  writeLines(
    c(
      "STOPPED_BEFORE_DISTANCE_CALCULATION",
      "At least one fixed selected record or query population failed integrity.",
      "No replacement record was added and no distance matrix was computed."
    ),
    file.path(output_root, "validation", "PREPARATION_STOPPED.txt")
  )
  fail(
    "Record/query integrity failed. Comparison stopped before distance calculation."
  )
}

representation_files <- unname(unlist(representations, use.names = FALSE))
representation_manifest <- data.frame(
  setting_ppm = TOLERANCES,
  file = representation_files,
  bytes = as.numeric(file.info(representation_files)$size),
  md5 = unname(tools::md5sum(representation_files)),
  sha256 = vapply(representation_files, sha256_file, character(1)),
  stringsAsFactors = FALSE
)
utils::write.csv(
  representation_manifest,
  file.path(output_root, "provenance", "representation_manifest.csv"),
  row.names = FALSE
)
writeLines(
  c(
    "PREPARATION_COMPLETE",
    "All four settings use the same 2,004 ordered record IDs.",
    "All full-InChIKey and connectivity-block query populations are identical.",
    "No invalid or replacement record was observed."
  ),
  preparation_complete
)
message("Preparation and fixed-population validation complete: ", output_root)
}

main()
