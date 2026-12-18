#!/usr/bin/env Rscript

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
EXPECTED_CURRENT_PER_QUERY_SHA256 <-
  "1249e6805473acf0f9a2be51e4a6209cc88f5d10d87cb961b04746fcea303448"
EXPECTED_MANUSCRIPT_SHA256 <-
  "b8193515ccdeec4f796c268906a65f315419a2f86d5ad044dcfe43404dc76a4d"
EXPECTED_UPSTREAM_PARSER_SHA256 <- c(
  msp_precision_qc.csv =
    "a1cf03e54e05569fc1dd781fc7edfff6febd98ca8780ca41a695d6a99946405c",
  msp_record_qc.csv =
    "424647e1c240e70099f65ee4c5a03b37a48d1d3859759ef3e1c6c90aac6a1076",
  msp_problem_records.txt =
    "1dedb28a6fdf40401ca0424eec2f5661ad869029ae60f69db4b90466350034cc"
)
TOLERANCES <- c(1, 2500, 5000, 7000)
METHODS <- c(
  "ppm_wasserstein", "composite", "entropy_weighted",
  "entropy_unweighted", "cosine", "weighted_cosine", "hellinger"
)
SYMMETRIC_METHODS <- setdiff(METHODS, "composite")
PRIMARY_METRICS <- c(
  top1 = "top1_fractional",
  mrr = "mrr",
  p_at_1 = "connectivity_block_p_at_1"
)
DATASET <- "NIST2020_WILEY_NOMINAL"
THRESHOLD <- 0.005
EXPECTED_RECORDS <- 2004L
EXPECTED_FULL_QUERIES <- 1535L
EXPECTED_PREFIX_QUERIES <- 1689L
EXPECTED_PER_QUERY_ROWS <-
  length(TOLERANCES) * length(METHODS) * EXPECTED_PREFIX_QUERIES

fail <- function(...) stop(..., call. = FALSE)
main <- function() {
if (!requireNamespace("digest", quietly = TRUE)) fail("digest is required")
sha256_file <- function(path) digest::digest(file = path, algo = "sha256")
sha256_text <- function(x) {
  digest::digest(paste(x, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

bundle_arg <- get_arg("bundle-root")
output_arg <- get_arg("output-root")
if (is.null(bundle_arg) || is.null(output_arg)) {
  fail("Both --bundle-root and --output-root are required")
}
bundle_root <- normalizePath(bundle_arg, mustWork = TRUE)
output_root <- normalizePath(output_arg, mustWork = TRUE)
preparation_root <- normalizePath(
  file.path(output_root, "scoped_preparation"), mustWork = TRUE
)
repo_dir <- normalizePath(file.path(bundle_root, "code", "ppmWass"), mustWork = TRUE)
tol_tag <- function(tol) sprintf("ppm_%04d", as.integer(tol))

for (path in c("provenance", "validation")) {
  dir.create(file.path(output_root, path), recursive = TRUE, showWarnings = FALSE)
}

finalize_lock <- file.path(output_root, "validation", "FINALIZE_LOCK")
if (!dir.create(finalize_lock, showWarnings = FALSE)) {
  fail("Finalization is already running or has a stale lock")
}
on.exit(unlink(finalize_lock, recursive = TRUE, force = TRUE), add = TRUE)

branch_decision_markers <- file.path(
  output_root, "validation",
  c(
    "BOOTSTRAP_REQUIRED.txt", "BOOTSTRAP_NOT_RUN_STABLE.txt",
    "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP.txt",
    "FINALIZATION_COMPLETE_STABLE.txt"
  )
)
point_decision_complete <- file.path(
  output_root, "validation", "POINT_ESTIMATE_DECISION_COMPLETE.txt"
)
if (file.exists(point_decision_complete)) {
  fail(
    "The authoritative point-estimate decision marker already exists; ",
    "refusing to overwrite the completed decision stage"
  )
}
if (any(file.exists(branch_decision_markers))) {
  fail(
    "Branch marker(s) exist without the authoritative point-estimate ",
    "completion marker. Treat this as a partial prior finalization and ",
    "review it manually; no marker is overwritten automatically."
  )
}

atomic_write_csv <- function(x, path, na = "") {
  temporary <- tempfile(pattern = ".partial_", tmpdir = dirname(path))
  on.exit(unlink(temporary, force = TRUE), add = TRUE)
  utils::write.csv(x, temporary, row.names = FALSE, na = na)
  if (!file.rename(temporary, path)) fail("Could not atomically write ", path)
  invisible(path)
}
atomic_write_lines <- function(x, path) {
  temporary <- tempfile(pattern = ".partial_", tmpdir = dirname(path))
  on.exit(unlink(temporary, force = TRUE), add = TRUE)
  writeLines(x, temporary, useBytes = TRUE)
  if (!file.rename(temporary, path)) fail("Could not atomically write ", path)
  invisible(path)
}
read_csv <- function(path, ...) {
  if (!file.exists(path)) fail("Missing required file: ", path)
  utils::read.csv(
    path, stringsAsFactors = FALSE, check.names = FALSE, ...
  )
}
require_columns <- function(x, columns, label) {
  missing <- setdiff(columns, names(x))
  if (length(missing)) {
    fail(label, " is missing columns: ", paste(missing, collapse = ", "))
  }
}
numeric_strict <- function(x, label) {
  value <- suppressWarnings(as.numeric(x))
  if (length(value) != length(x) || anyNA(value)) {
    fail(label, " contains a missing or nonnumeric value")
  }
  value
}
logical_strict <- function(x, label) {
  value <- suppressWarnings(as.logical(x))
  if (length(value) != length(x) || anyNA(value)) {
    fail(label, " contains a missing or nonlogical value")
  }
  value
}
assert_all_true <- function(x, label) {
  if (!length(x) || !all(logical_strict(x, label))) {
    fail(label, " is not uniformly TRUE")
  }
}
assert_numeric_equal <- function(x, expected, label, tolerance = 0) {
  value <- numeric_strict(x, label)
  expected <- rep(expected, length.out = length(value))
  if (length(value) != length(expected) ||
      any(abs(value - expected) > tolerance)) {
    fail(label, " does not equal its fixed expected value")
  }
  invisible(value)
}
assert_cartesian <- function(x, label) {
  require_columns(x, c("setting_ppm", "method"), label)
  settings <- numeric_strict(x$setting_ppm, paste(label, "setting_ppm"))
  methods <- as.character(x$method)
  observed <- data.frame(
    setting_ppm = settings, method = methods, stringsAsFactors = FALSE
  )
  expected <- expand.grid(
    setting_ppm = TOLERANCES, method = METHODS,
    KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  key <- function(d) paste(d$setting_ppm, d$method, sep = "\034")
  if (nrow(observed) != nrow(expected) || anyDuplicated(observed) ||
      !identical(sort(key(observed)), sort(key(expected)))) {
    fail(label, " is not exactly the unique 4-setting x 7-method Cartesian set")
  }
  x$setting_ppm <- settings
  x$method <- methods
  x
}
same_number <- function(observed, expected, tolerance = 1e-12) {
  length(observed) == 1L && is.finite(observed) && is.finite(expected) &&
    abs(observed - expected) <= tolerance
}
safe_relative_path <- function(path) {
  nzchar(path) && !grepl("^(/|~|[A-Za-z]:)", path) &&
    !grepl("(^|[/\\\\])\\.\\.($|[/\\\\])", path)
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

manuscript_path <- normalizePath(
  file.path(
    bundle_root, "manuscripts",
    "ppmWass_manuscript_v19_TechnicalNote_revised.md"
  ),
  mustWork = TRUE
)
if (!identical(sha256_file(manuscript_path), EXPECTED_MANUSCRIPT_SHA256)) {
  fail("The author-review manuscript SHA-256 does not match the audited source")
}
manuscript_text <- paste(readLines(
  manuscript_path, warn = FALSE, encoding = "UTF-8"
), collapse = "\n")
current_manuscript_snippets <- c(
  abstract = paste(
    "In a controlled nominal-mass NIST 2020/Wiley subset, Hellinger distance",
    "instead had the highest point estimate for all three metrics."
  ),
  methods = paste(
    "MSP peak-pair m/z values were parsed at their recorded decimal precision.",
    "Fragment preprocessing retained m/z 35-650, centroided peaks within 10",
    "ppm, removed peaks below 1% of the within-spectrum base-peak intensity,",
    "kept at most 200 peaks, and normalized retained intensities. Special",
    "derivatization-loss handling and typical-loss projection were disabled.",
    "We compared `ppm_wasserstein` with cosine distance, weighted cosine,",
    "composite distance, Hellinger distance, entropy-weighted similarity, and",
    "entropy-unweighted similarity. For cosine, weighted cosine, composite,",
    "and Hellinger scores, the 15 ppm GC-HRMS setting was a hard peak-matching",
    "tolerance. Weighted cosine and composite used Stein-style m/z and",
    "intensity powers (`mass_power = 3`, `intensity_power = 0.5`) [Stein and",
    "Scott, 1994; Kim et al., 2012]. Entropy scores used `msentropy` with its",
    "internal cleanup disabled to keep preprocessing common. Composite is",
    "directional; its complete query-to-library matrix was calculated with",
    "rows as queries and columns as library candidates rather than by",
    "mirroring one triangle."
  ),
  results_3_3 = paste(
    "Within the 2,004-spectrum NIST 2020/Wiley nominal subset,",
    "`ppm_wasserstein` had Top-1 = 0.653 (0.617-0.688), MRR = 0.733",
    "(0.705-0.760), and P@1 = 0.834 (0.812-0.855). Hellinger distance had the",
    "highest point estimate for all three metrics: 0.664, 0.741, and 0.853,",
    "respectively. The HRMS and nominal analyses used different libraries,",
    "sample sizes, replicate densities, and mass scales (15 versus 7,000 ppm",
    "for both hard comparator matching and the ppm-Wasserstein base-cost",
    "setting). They therefore define within-regime operating behavior and",
    "must not be interpreted as a paired causal test of mass resolution."
  ),
  limitations = paste(
    "The controlled nominal comparison used a different licensed library and",
    "mass scale and was not a paired resolution experiment."
  )
)
count_fixed <- function(text, pattern) {
  matches <- gregexpr(pattern, text, fixed = TRUE)[[1L]]
  if (length(matches) == 1L && matches[[1L]] == -1L) 0L else length(matches)
}
manuscript_snippet_counts <- vapply(
  current_manuscript_snippets,
  function(snippet) count_fixed(manuscript_text, snippet),
  integer(1)
)
if (any(manuscript_snippet_counts != 1L)) {
  fail(
    "The current Abstract/Methods/Results/Limitations replacement anchors ",
    "are not each present exactly once"
  )
}

upstream_parser_paths <- file.path(
  bundle_root, "audit", names(EXPECTED_UPSTREAM_PARSER_SHA256)
)
if (!all(file.exists(upstream_parser_paths))) {
  fail("One or more pinned upstream parser-evidence files are missing")
}
upstream_parser_paths <- vapply(
  upstream_parser_paths, normalizePath, character(1), mustWork = TRUE
)
upstream_parser_observed_sha256 <- vapply(
  upstream_parser_paths, sha256_file, character(1)
)
if (!identical(
  unname(upstream_parser_observed_sha256),
  unname(EXPECTED_UPSTREAM_PARSER_SHA256)
)) {
  fail("Pinned upstream parser-evidence SHA-256 mismatch")
}
upstream_parser_evidence <- data.frame(
  evidence_file = names(EXPECTED_UPSTREAM_PARSER_SHA256),
  path = unname(upstream_parser_paths),
  bytes = as.numeric(file.info(upstream_parser_paths)$size),
  expected_sha256 = unname(EXPECTED_UPSTREAM_PARSER_SHA256),
  observed_sha256 = unname(upstream_parser_observed_sha256),
  checksum_pass = TRUE,
  parser_analysis_rerun = FALSE,
  stringsAsFactors = FALSE
)

preparation_marker <- file.path(
  preparation_root, "validation", "PREPARATION_COMPLETE.txt"
)
if (!file.exists(preparation_marker)) {
  fail("The scoped preparation did not complete")
}

# Validate the canonical preparation population and copy only validated tables
# to the publication-facing output root.
ledger <- read_csv(file.path(
  preparation_root, "provenance", "fixed_record_population.csv"
))
require_columns(
  ledger,
  c(
    "fixed_order", "record_id", "inchikey", "connectivity_prefix",
    "is_full_inchikey_query", "is_connectivity_block_query"
  ),
  "fixed record ledger"
)
if (nrow(ledger) != EXPECTED_RECORDS || anyDuplicated(ledger$record_id) ||
    !identical(
      numeric_strict(ledger$fixed_order, "fixed_order"),
      as.numeric(seq_len(EXPECTED_RECORDS))
    )) {
  fail("The fixed record ledger is not the unique ordered 2,004-record set")
}
full_flag <- logical_strict(
  ledger$is_full_inchikey_query, "full-InChIKey query flag"
)
prefix_flag <- logical_strict(
  ledger$is_connectivity_block_query, "connectivity query flag"
)
record_ids <- as.character(ledger$record_id)
full_query_ids <- record_ids[full_flag]
prefix_query_ids <- record_ids[prefix_flag]
query_ids <- record_ids[full_flag | prefix_flag]
if (length(full_query_ids) != EXPECTED_FULL_QUERIES ||
    length(prefix_query_ids) != EXPECTED_PREFIX_QUERIES ||
    length(query_ids) != EXPECTED_PREFIX_QUERIES ||
    anyDuplicated(query_ids)) {
  fail("The fixed ledger does not contain the expected 1,535 / 1,689 queries")
}
source_declared_peak_count_issue_records <- if (
  "source_declared_peak_count_issue" %in% names(ledger)
) {
  sum(logical_strict(
    ledger$source_declared_peak_count_issue,
    "source-declared peak-count issue flag"
  ))
} else {
  NA_integer_
}

preparation_warnings <- read_csv(file.path(
  preparation_root, "validation", "preparation_warnings.csv"
))
require_columns(
  preparation_warnings, c("setting_ppm", "warning_message", "count"),
  "preparation warnings"
)
if (nrow(preparation_warnings)) {
  preparation_warnings$setting_ppm <- numeric_strict(
    preparation_warnings$setting_ppm, "preparation-warning setting"
  )
  preparation_warnings$count <- numeric_strict(
    preparation_warnings$count, "preparation-warning count"
  )
  preparation_warnings$warning_message <- as.character(
    preparation_warnings$warning_message
  )
  if (any(!preparation_warnings$setting_ppm %in% TOLERANCES) ||
      any(preparation_warnings$count <= 0 |
        preparation_warnings$count %% 1 != 0) ||
      any(!nzchar(preparation_warnings$warning_message)) ||
      anyDuplicated(preparation_warnings[, c(
        "setting_ppm", "warning_message"
      )])) {
    fail("Preparation warnings contain an invalid setting/message/count key")
  }
}
warning_profiles <- lapply(TOLERANCES, function(tol) {
  x <- preparation_warnings[
    preparation_warnings$setting_ppm == tol,
    c("warning_message", "count"), drop = FALSE
  ]
  x <- x[order(x$warning_message), , drop = FALSE]
  rownames(x) <- NULL
  x
})
warning_profiles_identical <- all(vapply(
  warning_profiles[-1L], identical, logical(1), warning_profiles[[1L]]
))
if (!warning_profiles_identical) {
  fail("Preparation warning message/count profiles differ across settings")
}
warning_profile_hashes <- vapply(warning_profiles, function(x) {
  payload <- if (nrow(x)) {
    paste(x$warning_message, x$count, sep = "\034")
  } else {
    "<no preparation warnings>"
  }
  sha256_text(payload)
}, character(1))
warning_summary <- do.call(rbind, lapply(seq_along(TOLERANCES), function(i) {
  x <- warning_profiles[[i]]
  warning_categories <- if (nrow(x)) {
    trimws(sub(":.*$", "", x$warning_message))
  } else {
    character()
  }
  data.frame(
    setting_ppm = TOLERANCES[[i]],
    exact_warning_message_types = nrow(x),
    warning_category_types = length(unique(warning_categories)),
    warning_occurrences_total = if (nrow(x)) sum(x$count) else 0,
    warning_profile_sha256 = warning_profile_hashes[[i]],
    warning_profile_identical_across_settings = warning_profiles_identical,
    source_declared_peak_count_issue_selected_records =
      source_declared_peak_count_issue_records,
    selected_records = EXPECTED_RECORDS,
    stringsAsFactors = FALSE
  )
}))

integrity <- read_csv(file.path(
  preparation_root, "nominal_sensitivity_record_integrity.csv"
))
require_columns(
  integrity,
  c(
    "setting_ppm", "requested_records", "matched_requested_records",
    "valid_records", "full_inchikey_queries",
    "connectivity_block_queries", "record_set_identical",
    "record_order_identical", "inchikey_vector_identical",
    "raw_spectrum_vector_identical", "full_query_set_identical",
    "connectivity_query_set_identical", "all_fragments_valid",
    "invalid_record_count", "invalid_record_ids",
    "replacement_records_added"
  ),
  "record integrity"
)
integrity$setting_ppm <- numeric_strict(
  integrity$setting_ppm, "record integrity setting_ppm"
)
if (nrow(integrity) != length(TOLERANCES) ||
    anyDuplicated(integrity$setting_ppm) ||
    !identical(sort(integrity$setting_ppm), sort(TOLERANCES))) {
  fail("Record integrity is not exactly one row for each of the four settings")
}
for (column in c(
  "requested_records", "matched_requested_records", "valid_records"
)) {
  assert_numeric_equal(integrity[[column]], EXPECTED_RECORDS, paste(
    "record integrity", column
  ))
}
assert_numeric_equal(
  integrity$full_inchikey_queries, EXPECTED_FULL_QUERIES,
  "record integrity full-InChIKey query count"
)
assert_numeric_equal(
  integrity$connectivity_block_queries, EXPECTED_PREFIX_QUERIES,
  "record integrity connectivity query count"
)
for (column in c(
  "record_set_identical", "record_order_identical",
  "inchikey_vector_identical", "raw_spectrum_vector_identical",
  "full_query_set_identical", "connectivity_query_set_identical",
  "all_fragments_valid"
)) {
  assert_all_true(integrity[[column]], paste("record integrity", column))
}
assert_numeric_equal(
  integrity$invalid_record_count, 0, "record integrity invalid record count"
)
invalid_id_text <- trimws(ifelse(
  is.na(integrity$invalid_record_ids), "", integrity$invalid_record_ids
))
if (any(nzchar(invalid_id_text))) {
  fail("Record integrity contains a nonempty invalid record ID")
}
assert_numeric_equal(
  integrity$replacement_records_added, 0,
  "record integrity replacement record count"
)
warning_integrity_order <- match(
  warning_summary$setting_ppm, integrity$setting_ppm
)
warning_summary$valid_selected_records <-
  integrity$valid_records[warning_integrity_order]
warning_summary$invalid_record_count <-
  integrity$invalid_record_count[warning_integrity_order]
warning_summary$replacement_records_added <-
  integrity$replacement_records_added[warning_integrity_order]

invalid_records <- read_csv(file.path(
  preparation_root, "nominal_sensitivity_invalid_records.csv"
))
require_columns(
  invalid_records,
  c("setting_ppm", "record_id", "reason", "replacement_added"),
  "invalid-record table"
)
if (nrow(invalid_records) != 0L) {
  fail("The scoped preparation contains an invalid or replacement record")
}

effective_parameters <- read_csv(file.path(
  preparation_root, "nominal_sensitivity_effective_parameters.csv"
))
require_columns(
  effective_parameters,
  c(
    "setting_ppm", "centroid_ppm", "comparator_hard_match_ppm",
    "ppmWass_ground_cost_base_ppm", "class_detection_ppm",
    "Mref_estimation_ppm", "wasserstein_transition_mult", "ot_method",
    "w_frag", "w_derived", "mass_power", "intensity_power",
    "selected_records", "max_spectra_per_connectivity_block",
    "selection_seed", "methods", "method_specific_optimization",
    "post_result_setting_selection", "package_commit"
  ),
  "effective parameters"
)
effective_parameters$setting_ppm <- numeric_strict(
  effective_parameters$setting_ppm, "effective parameter setting_ppm"
)
if (nrow(effective_parameters) != length(TOLERANCES) ||
    anyDuplicated(effective_parameters$setting_ppm) ||
    !identical(sort(effective_parameters$setting_ppm), sort(TOLERANCES))) {
  fail("Effective parameters are not exactly one row per fixed setting")
}
parameter_order <- match(TOLERANCES, effective_parameters$setting_ppm)
effective_parameters <- effective_parameters[parameter_order, , drop = FALSE]
assert_numeric_equal(
  effective_parameters$centroid_ppm, TOLERANCES,
  "effective centroid settings"
)
assert_numeric_equal(
  effective_parameters$comparator_hard_match_ppm, TOLERANCES,
  "effective comparator hard-match settings"
)
assert_numeric_equal(
  effective_parameters$ppmWass_ground_cost_base_ppm, TOLERANCES,
  "effective ppmWass base-cost settings"
)
assert_numeric_equal(
  effective_parameters$class_detection_ppm, 7000,
  "fixed class-detection setting"
)
assert_numeric_equal(
  effective_parameters$Mref_estimation_ppm, 7000,
  "fixed Mref-estimation setting"
)
assert_numeric_equal(
  effective_parameters$wasserstein_transition_mult, 3,
  "fixed Wasserstein transition multiplier"
)
assert_numeric_equal(effective_parameters$w_frag, 0.70, "fixed w_frag")
assert_numeric_equal(effective_parameters$w_derived, 0.30, "fixed w_derived")
assert_numeric_equal(effective_parameters$mass_power, 3, "fixed mass power")
assert_numeric_equal(
  effective_parameters$intensity_power, 0.5, "fixed intensity power"
)
assert_numeric_equal(
  effective_parameters$selected_records, EXPECTED_RECORDS,
  "fixed selected-record count"
)
assert_numeric_equal(
  effective_parameters$max_spectra_per_connectivity_block, 10,
  "fixed connectivity-block cap"
)
assert_numeric_equal(
  effective_parameters$selection_seed, 42, "fixed selection seed"
)
if (!all(as.character(effective_parameters$ot_method) == "exact") ||
    !all(as.character(effective_parameters$package_commit) == EXPECTED_COMMIT) ||
    !all(as.character(effective_parameters$methods) == paste(METHODS, collapse = ","))) {
  fail("An effective categorical parameter differs from the fixed design")
}
if (any(logical_strict(
  effective_parameters$method_specific_optimization,
  "method-specific optimization flag"
)) || any(logical_strict(
  effective_parameters$post_result_setting_selection,
  "post-result setting-selection flag"
))) {
  fail("Forbidden optimization or post-result setting selection was recorded")
}

input_checksums <- read_csv(file.path(
  preparation_root, "nominal_sensitivity_input_checksums.csv"
))
require_columns(
  input_checksums, c("role", "file", "bytes", "sha256"),
  "input checksums"
)
current_checksum_row <- input_checksums[
  input_checksums$role == "authoritative_current_per_query", , drop = FALSE
]
if (nrow(current_checksum_row) != 1L ||
    !identical(
      as.character(current_checksum_row$sha256),
      EXPECTED_CURRENT_PER_QUERY_SHA256
    )) {
  fail("The historical authoritative per-query input checksum is not fixed")
}

representation_manifest <- read_csv(file.path(
  preparation_root, "provenance", "representation_manifest.csv"
))
require_columns(
  representation_manifest, c("setting_ppm", "file", "bytes", "sha256"),
  "representation manifest"
)
representation_manifest$setting_ppm <- numeric_strict(
  representation_manifest$setting_ppm, "representation setting"
)
if (nrow(representation_manifest) != length(TOLERANCES) ||
    anyDuplicated(representation_manifest$setting_ppm) ||
    !identical(sort(representation_manifest$setting_ppm), sort(TOLERANCES))) {
  fail("Representation manifest is not exactly the four fixed settings")
}
for (i in seq_len(nrow(representation_manifest))) {
  path <- normalizePath(representation_manifest$file[[i]], mustWork = TRUE)
  allowed_prefix <- paste0(
    normalizePath(file.path(preparation_root, "representations"), mustWork = TRUE),
    .Platform$file.sep
  )
  if (!startsWith(path, allowed_prefix) ||
      file.info(path)$size != numeric_strict(
        representation_manifest$bytes[[i]], "representation bytes"
      ) ||
      !identical(
        sha256_file(path), as.character(representation_manifest$sha256[[i]])
      )) {
    fail("A scoped representation failed its path, size, or SHA-256 check")
  }
}

# Publish every canonical scoped-preparation artifact over stale root copies.
# This includes all four RDS representations and the full preparation audit
# trail, not only the four publication-facing CSVs.
canonical_required_relative <- c(
  "nominal_sensitivity_effective_parameters.csv",
  "nominal_sensitivity_input_checksums.csv",
  "nominal_sensitivity_invalid_records.csv",
  "nominal_sensitivity_record_integrity.csv",
  "nominal_sensitivity_sessionInfo.txt",
  "logs/prepare.log",
  "provenance/fixed_population_fingerprints.csv",
  "provenance/fixed_query_population.csv",
  "provenance/fixed_record_population.csv",
  "provenance/package_git_commit.txt",
  "provenance/package_git_status_before.txt",
  "provenance/prepare_command.txt",
  "provenance/representation_manifest.csv",
  "representations/nominal_spectra_ppm_0001.rds",
  "representations/nominal_spectra_ppm_2500.rds",
  "representations/nominal_spectra_ppm_5000.rds",
  "representations/nominal_spectra_ppm_7000.rds",
  "validation/PREPARATION_COMPLETE.txt",
  "validation/preparation_warnings.csv"
)
canonical_sources <- list.files(
  preparation_root, recursive = TRUE, full.names = TRUE, all.files = TRUE,
  no.. = TRUE
)
canonical_sources <- canonical_sources[!file.info(canonical_sources)$isdir]
canonical_relative <- substring(
  canonical_sources, nchar(preparation_root) + 2L
)
if (anyDuplicated(canonical_relative) ||
    !all(vapply(canonical_relative, safe_relative_path, logical(1))) ||
    !all(canonical_required_relative %in% canonical_relative)) {
  fail("The scoped preparation audit trail is incomplete or has unsafe paths")
}
canonical_source_hashes <- vapply(
  canonical_sources, sha256_file, character(1)
)
canonical_source_bytes <- as.numeric(file.info(canonical_sources)$size)
for (i in seq_along(canonical_sources)) {
  target <- file.path(output_root, canonical_relative[[i]])
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(
    canonical_sources[[i]], target, overwrite = TRUE, copy.mode = TRUE
  )) {
    fail(
      "Could not publish canonical scoped-preparation artifact: ",
      canonical_relative[[i]]
    )
  }
  if (file.info(target)$size != canonical_source_bytes[[i]] ||
      !identical(sha256_file(target), canonical_source_hashes[[i]])) {
    fail(
      "Published scoped-preparation artifact is not byte-identical: ",
      canonical_relative[[i]]
    )
  }
}
canonical_publication_manifest <- data.frame(
  relative_path = canonical_relative,
  bytes = canonical_source_bytes,
  sha256 = unname(canonical_source_hashes),
  scoped_source = canonical_sources,
  published_target = file.path(output_root, canonical_relative),
  byte_identical = TRUE,
  stringsAsFactors = FALSE
)
canonical_publication_manifest <- canonical_publication_manifest[order(
  canonical_publication_manifest$relative_path
), , drop = FALSE]

setting_paths <- file.path(output_root, "settings", vapply(TOLERANCES, tol_tag, ""))
completed <- file.path(setting_paths, "COMPLETED.txt")
if (!all(file.exists(completed))) {
  fail(
    "Not all four setting computations are complete: ",
    paste(TOLERANCES[!file.exists(completed)], collapse = ", ")
  )
}

verify_setting_checksum_ledger <- function(setting_dir, tol) {
  marker <- readLines(file.path(setting_dir, "COMPLETED.txt"), warn = FALSE)
  if (!any(marker == "SETTING_COMPLETE") ||
      !any(marker == paste0("setting_ppm=", tol))) {
    fail("Malformed setting completion marker for ", tol, " ppm")
  }
  checksum_path <- file.path(setting_dir, "setting_output_checksums.csv")
  checksums <- read_csv(checksum_path)
  require_columns(
    checksums, c("relative_path", "bytes", "sha256"),
    paste(tol, "ppm output checksum ledger")
  )
  relative <- as.character(checksums$relative_path)
  if (!nrow(checksums) || anyDuplicated(relative) ||
      !all(vapply(relative, safe_relative_path, logical(1)))) {
    fail("Unsafe, empty, or duplicate checksum-ledger path at ", tol, " ppm")
  }
  setting_normalized <- normalizePath(setting_dir, mustWork = TRUE)
  allowed_prefix <- paste0(setting_normalized, .Platform$file.sep)
  for (i in seq_len(nrow(checksums))) {
    path <- normalizePath(file.path(setting_dir, relative[[i]]), mustWork = TRUE)
    if (!startsWith(path, allowed_prefix)) {
      fail("Checksum-ledger path escapes its setting directory")
    }
    bytes <- numeric_strict(checksums$bytes[[i]], "setting output bytes")
    expected_hash <- tolower(as.character(checksums$sha256[[i]]))
    if (!grepl("^[0-9a-f]{64}$", expected_hash) ||
        file.info(path)$size != bytes ||
        !identical(sha256_file(path), expected_hash)) {
      fail("Setting output checksum mismatch: ", path)
    }
  }
  actual <- list.files(
    setting_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE,
    no.. = TRUE
  )
  actual <- actual[!file.info(actual)$isdir]
  actual_relative <- substring(actual, nchar(setting_dir) + 2L)
  actual_relative <- setdiff(
    actual_relative, c("COMPLETED.txt", "setting_output_checksums.csv")
  )
  if (!identical(sort(relative), sort(actual_relative))) {
    fail("Setting checksum ledger is not complete for ", tol, " ppm")
  }
  essential <- c(
    "configuration.csv", "setting_summary.csv", "setting_per_query.csv",
    "setting_tie_diagnostics.csv", "setting_matrix_validation.csv",
    "setting_runtime.csv", "composite_direction_audit.csv",
    "symmetric_method_direction_audit.csv", "sessionInfo.txt",
    "git_status_after.txt"
  )
  if (!all(essential %in% relative)) {
    fail("Setting checksum ledger omits an essential aggregate output")
  }
  invisible(checksums)
}
invisible(Map(verify_setting_checksum_ledger, setting_paths, TOLERANCES))

configuration_value <- function(configuration, parameter, tol) {
  hit <- which(configuration$parameter == parameter)
  if (length(hit) != 1L) {
    fail("Configuration ", tol, " ppm lacks unique parameter ", parameter)
  }
  as.character(configuration$value[[hit]])
}
configuration_hashes <- character(length(TOLERANCES))
compute_script_hashes <- character(length(TOLERANCES))
statistics_helper_hashes <- character(length(TOLERANCES))
fixed_id_hashes <- character(length(TOLERANCES))
msentropy_versions <- character(length(TOLERANCES))
transport_versions <- character(length(TOLERANCES))
for (i in seq_along(TOLERANCES)) {
  tol <- TOLERANCES[[i]]
  config_path <- file.path(setting_paths[[i]], "configuration.csv")
  configuration <- read_csv(config_path, colClasses = "character")
  require_columns(configuration, c("parameter", "value"), "setting configuration")
  if (anyDuplicated(configuration$parameter)) {
    fail("Duplicate setting-configuration parameter at ", tol, " ppm")
  }
  expected_numeric <- c(
    setting_ppm = tol,
    centroid_ppm = tol,
    comparator_hard_match_ppm = tol,
    ppmWass_ground_cost_base_ppm = tol,
    representation_Mref_estimation_ppm = 7000,
    representation_class_detection_ppm = 7000,
    scoring_class_detection_ppm = 7000,
    wasserstein_transition_mult = 3,
    w_frag = 0.70,
    w_loss = 0.30,
    mass_power = 3,
    intensity_power = 0.5
  )
  for (parameter in names(expected_numeric)) {
    observed <- suppressWarnings(as.numeric(configuration_value(
      configuration, parameter, tol
    )))
    if (!same_number(observed, expected_numeric[[parameter]], 1e-15)) {
      fail("Configuration mismatch for ", tol, " ppm / ", parameter)
    }
  }
  if (configuration_value(configuration, "package_commit", tol) != EXPECTED_COMMIT ||
      configuration_value(configuration, "ot_method", tol) != "exact" ||
      configuration_value(configuration, "methods", tol) != paste(METHODS, collapse = ",") ||
      configuration_value(configuration, "rng_kind", tol) != "L'Ecuyer-CMRG") {
    fail("A fixed categorical configuration differs at ", tol, " ppm")
  }
  n_cores <- suppressWarnings(as.numeric(configuration_value(
    configuration, "n_cores", tol
  )))
  if (!is.finite(n_cores) || n_cores < 1 || n_cores > 7 || n_cores %% 1 != 0) {
    fail("Invalid recorded core count at ", tol, " ppm")
  }
  for (parameter in c("msentropy_version", "transport_version")) {
    if (!nzchar(configuration_value(configuration, parameter, tol))) {
      fail("Missing dependency version in setting configuration: ", parameter)
    }
  }
  manifest_row <- representation_manifest[
    representation_manifest$setting_ppm == tol, , drop = FALSE
  ]
  if (configuration_value(configuration, "representation_sha256", tol) !=
      manifest_row$sha256[[1L]]) {
    fail("Setting configuration does not identify the scoped representation")
  }
  configuration_hashes[[i]] <- sha256_file(config_path)
  compute_script_hashes[[i]] <- configuration_value(
    configuration, "compute_script_sha256", tol
  )
  statistics_helper_hashes[[i]] <- configuration_value(
    configuration, "statistics_helper_sha256", tol
  )
  fixed_id_hashes[[i]] <- configuration_value(
    configuration, "fixed_record_ids_sha256", tol
  )
  msentropy_versions[[i]] <- configuration_value(
    configuration, "msentropy_version", tol
  )
  transport_versions[[i]] <- configuration_value(
    configuration, "transport_version", tol
  )
}
current_compute_script <- normalizePath(
  file.path(output_root, "commands", "compute_nominal_setting.R"),
  mustWork = TRUE
)
current_statistics_helper <- normalizePath(
  file.path(
    repo_dir, "inst", "scripts", "lib",
    "publication_retrieval_statistics.R"
  ),
  mustWork = TRUE
)
if (length(unique(compute_script_hashes)) != 1L ||
    !identical(unique(compute_script_hashes), sha256_file(current_compute_script)) ||
    length(unique(statistics_helper_hashes)) != 1L ||
    !identical(
      unique(statistics_helper_hashes), sha256_file(current_statistics_helper)
    ) || length(unique(fixed_id_hashes)) != 1L ||
    !identical(unique(fixed_id_hashes), sha256_text(record_ids)) ||
    length(unique(msentropy_versions)) != 1L ||
    length(unique(transport_versions)) != 1L) {
  fail(
    "Settings do not share the current compute/helper code, fixed-record ",
    "fingerprint, and dependency versions"
  )
}
configuration_audit <- data.frame(
  setting_ppm = TOLERANCES,
  configuration_sha256 = configuration_hashes,
  compute_script_sha256 = compute_script_hashes,
  statistics_helper_sha256 = statistics_helper_hashes,
  fixed_record_ids_sha256 = fixed_id_hashes,
  msentropy_version = msentropy_versions,
  transport_version = transport_versions,
  solver_backend = rep("transport::transport exact", length(TOLERANCES)),
  sinkhorn_epsilon = rep("NA/not used", length(TOLERANCES)),
  sinkhorn_iterations = rep("NA/not used", length(TOLERANCES)),
  stringsAsFactors = FALSE
)

read_component <- function(name) {
  values <- lapply(setting_paths, function(path) read_csv(file.path(path, name)))
  out <- do.call(rbind, values)
  rownames(out) <- NULL
  out
}

summary <- assert_cartesian(read_component("setting_summary.csv"), "summary")
per_query <- read_component("setting_per_query.csv")
tie_diagnostics <- read_component("setting_tie_diagnostics.csv")
matrix_validation <- assert_cartesian(
  read_component("setting_matrix_validation.csv"), "matrix validation"
)
runtime <- assert_cartesian(read_component("setting_runtime.csv"), "runtime")
composite_direction_audit <- read_component("composite_direction_audit.csv")
symmetric_direction_audit <- read_component(
  "symmetric_method_direction_audit.csv"
)

required_summary_columns <- c(
  "dataset", "setting_ppm", "method", "top1_fractional", "mrr",
  "connectivity_block_p_at_1", "top5_fractional", "top10_fractional",
  "rank1_tie_queries", "rank1_any_candidate_tie_queries",
  "full_inchikey_queries", "connectivity_block_queries", "tie_policy"
)
require_columns(summary, required_summary_columns, "summary")
if (!all(summary$dataset == DATASET) ||
    !all(summary$tie_policy ==
      "full_precision_exact_equality_fractional_expected")) {
  fail("Summary data set or tie policy differs from the fixed analysis")
}
metric_columns <- c(
  "top1_fractional", "mrr", "connectivity_block_p_at_1",
  "top5_fractional", "top10_fractional"
)
for (column in metric_columns) {
  value <- numeric_strict(summary[[column]], paste("summary", column))
  if (any(value < 0 | value > 1)) {
    fail("A summary point estimate is outside [0, 1]: ", column)
  }
  summary[[column]] <- value
}
assert_numeric_equal(
  summary$full_inchikey_queries, EXPECTED_FULL_QUERIES,
  "summary full-InChIKey query count"
)
assert_numeric_equal(
  summary$connectivity_block_queries, EXPECTED_PREFIX_QUERIES,
  "summary connectivity query count"
)
for (column in c("rank1_tie_queries", "rank1_any_candidate_tie_queries")) {
  value <- numeric_strict(summary[[column]], paste("summary", column))
  if (any(value < 0 | value > EXPECTED_FULL_QUERIES | value %% 1 != 0)) {
    fail("Invalid summary tie count: ", column)
  }
  summary[[column]] <- as.integer(value)
}

required_per_query_columns <- c(
  "dataset", "setting_ppm", "method", "query_id", "inchikey",
  "inchikey_prefix", "top1_fractional", "top5_fractional",
  "top10_fractional", "rr_fractional", "p_at_1_fractional",
  "full_n_better", "full_tie_size", "n_full_relevant",
  "n_prefix_relevant", "rank1_candidate_tie_size",
  "rank1_any_candidate_tie", "rank1_candidate_set_sha256"
)
require_columns(per_query, required_per_query_columns, "per-query results")
per_query$setting_ppm <- numeric_strict(
  per_query$setting_ppm, "per-query setting_ppm"
)
per_query$method <- as.character(per_query$method)
per_query$query_id <- as.character(per_query$query_id)
if (nrow(per_query) != EXPECTED_PER_QUERY_ROWS ||
    anyDuplicated(per_query[, c("setting_ppm", "method", "query_id")])) {
  fail("Per-query results do not have exactly 47,292 unique analysis keys")
}
if (!all(per_query$dataset == DATASET) ||
    !setequal(unique(per_query$setting_ppm), TOLERANCES) ||
    !setequal(unique(per_query$method), METHODS)) {
  fail("Per-query results contain an unexpected data set, setting, or method")
}

required_tie_columns <- c(
  "dataset", "setting_ppm", "method", "query_id", "full_n_better",
  "full_tie_size", "full_rank1_tie", "prefix_n_better",
  "prefix_tie_size", "prefix_rank1_tie", "rank1_candidate_tie_size",
  "rank1_any_candidate_tie", "rank1_candidate_set_sha256",
  "rank1_first_candidate_id"
)
require_columns(tie_diagnostics, required_tie_columns, "tie diagnostics")
tie_diagnostics$setting_ppm <- numeric_strict(
  tie_diagnostics$setting_ppm, "tie-diagnostic setting_ppm"
)
tie_diagnostics$method <- as.character(tie_diagnostics$method)
tie_diagnostics$query_id <- as.character(tie_diagnostics$query_id)
if (nrow(tie_diagnostics) != EXPECTED_PER_QUERY_ROWS ||
    anyDuplicated(tie_diagnostics[, c("setting_ppm", "method", "query_id")])) {
  fail("Tie diagnostics do not have exactly 47,292 unique analysis keys")
}
if (!all(tie_diagnostics$dataset == DATASET) ||
    !setequal(unique(tie_diagnostics$setting_ppm), TOLERANCES) ||
    !setequal(unique(tie_diagnostics$method), METHODS)) {
  fail("Tie diagnostics contain an unexpected data set, setting, or method")
}

finite_mean <- function(x) {
  value <- suppressWarnings(as.numeric(x))
  mean(value[is.finite(value)])
}
summary_key <- paste(summary$setting_ppm, summary$method, sep = "\034")
for (tol in TOLERANCES) {
  for (method in METHODS) {
    pq <- per_query[
      per_query$setting_ppm == tol & per_query$method == method, , drop = FALSE
    ]
    td <- tie_diagnostics[
      tie_diagnostics$setting_ppm == tol &
        tie_diagnostics$method == method, , drop = FALSE
    ]
    if (nrow(pq) != EXPECTED_PREFIX_QUERIES ||
        nrow(td) != EXPECTED_PREFIX_QUERIES ||
        anyDuplicated(pq$query_id) || anyDuplicated(td$query_id) ||
        !setequal(pq$query_id, query_ids) || !setequal(td$query_id, query_ids)) {
      fail("A setting/method does not contain the exact fixed query set")
    }
    pq <- pq[match(query_ids, pq$query_id), , drop = FALSE]
    td <- td[match(query_ids, td$query_id), , drop = FALSE]
    if (!identical(as.character(pq$query_id), query_ids) ||
        !identical(as.character(td$query_id), query_ids)) {
      fail("Safe query ordering failed during validation")
    }
    full_mask <- pq$query_id %in% full_query_ids
    prefix_mask <- pq$query_id %in% prefix_query_ids
    full_metric_names <- c(
      "top1_fractional", "top5_fractional", "top10_fractional",
      "rr_fractional"
    )
    for (column in full_metric_names) {
      value <- suppressWarnings(as.numeric(pq[[column]]))
      if (sum(is.finite(value)) != EXPECTED_FULL_QUERIES ||
          !all(is.finite(value[full_mask])) || any(is.finite(value[!full_mask]))) {
        fail("Full-InChIKey metric population mismatch: ", tol, "/", method)
      }
    }
    p_at_1 <- suppressWarnings(as.numeric(pq$p_at_1_fractional))
    if (sum(is.finite(p_at_1)) != EXPECTED_PREFIX_QUERIES ||
        !all(is.finite(p_at_1[prefix_mask]))) {
      fail("Connectivity P@1 population mismatch: ", tol, "/", method)
    }
    hashes <- as.character(pq$rank1_candidate_set_sha256)
    if (anyNA(hashes[full_mask]) || any(!grepl(
      "^[0-9a-f]{64}$", hashes[full_mask]
    ))) {
      fail("A full-InChIKey query lacks a rank-1 candidate-set hash")
    }
    for (column in c(
      "rank1_candidate_tie_size", "rank1_any_candidate_tie",
      "rank1_candidate_set_sha256"
    )) {
      left <- pq[[column]]
      right <- td[[column]]
      equal <- (is.na(left) & is.na(right)) |
        (!is.na(left) & !is.na(right) & as.character(left) == as.character(right))
      if (anyNA(equal) || !all(equal)) {
        fail("Per-query/tie-diagnostic mismatch in ", column)
      }
    }
    key <- paste(tol, method, sep = "\034")
    sr <- summary[match(key, summary_key), , drop = FALSE]
    expected_metrics <- c(
      top1_fractional = finite_mean(pq$top1_fractional),
      mrr = finite_mean(pq$rr_fractional),
      connectivity_block_p_at_1 = finite_mean(pq$p_at_1_fractional),
      top5_fractional = finite_mean(pq$top5_fractional),
      top10_fractional = finite_mean(pq$top10_fractional)
    )
    for (column in names(expected_metrics)) {
      if (!same_number(sr[[column]], expected_metrics[[column]], 1e-12)) {
        fail("Summary does not reproduce per-query metric: ", tol, "/", method,
             "/", column)
      }
    }
    full_n_better <- suppressWarnings(as.numeric(pq$full_n_better))
    full_tie_size <- suppressWarnings(as.numeric(pq$full_tie_size))
    relevant_tie_count <- sum(
      !is.na(full_n_better) & full_n_better == 0 &
        !is.na(full_tie_size) & full_tie_size > 1
    )
    any_tie_count <- sum(
      logical_strict(
        pq$rank1_any_candidate_tie[full_mask],
        "full-query any-candidate tie flag"
      )
    )
    if (sr$rank1_tie_queries != relevant_tie_count ||
        sr$rank1_any_candidate_tie_queries != any_tie_count) {
      fail("Summary tie counts do not reproduce per-query diagnostics")
    }
  }
}

required_matrix_columns <- c(
  "dataset", "setting_ppm", "method", "n_rows", "n_columns",
  "row_ids_exact", "column_ids_exact", "all_finite", "diagonal_zero",
  "classified_symmetric", "symmetry_or_direction_class_pass",
  "composite_query_to_library_audit_pass",
  "symmetric_direct_audit_finite", "effective_symmetric_matrix_pass",
  "canonical_upper_triangle_reproduction_pass",
  "symmetric_method_direct_audit_pass",
  "max_raw_direct_ab_ba_difference",
  "full_inchikey_query_mask_fixed_ledger_pass",
  "connectivity_query_mask_fixed_ledger_pass", "full_inchikey_queries",
  "connectivity_block_queries", "self_exclusion_pass",
  "candidate_library_records_after_self_exclusion", "exact_ot_requested",
  "exact_ot_backend", "matrix_sha256"
)
require_columns(matrix_validation, required_matrix_columns, "matrix validation")
if (!all(matrix_validation$dataset == DATASET)) {
  fail("Matrix validation contains an unexpected data set")
}
assert_numeric_equal(
  matrix_validation$n_rows, EXPECTED_RECORDS, "matrix row count"
)
assert_numeric_equal(
  matrix_validation$n_columns, EXPECTED_RECORDS, "matrix column count"
)
assert_numeric_equal(
  matrix_validation$candidate_library_records_after_self_exclusion,
  EXPECTED_RECORDS - 1L, "self-excluded candidate count"
)
for (column in c(
  "row_ids_exact", "column_ids_exact", "all_finite", "diagonal_zero",
  "symmetry_or_direction_class_pass",
  "full_inchikey_query_mask_fixed_ledger_pass",
  "connectivity_query_mask_fixed_ledger_pass", "self_exclusion_pass"
)) {
  assert_all_true(matrix_validation[[column]], paste("matrix validation", column))
}
assert_numeric_equal(
  matrix_validation$full_inchikey_queries, EXPECTED_FULL_QUERIES,
  "matrix-validation full-query count"
)
assert_numeric_equal(
  matrix_validation$connectivity_block_queries, EXPECTED_PREFIX_QUERIES,
  "matrix-validation connectivity-query count"
)
composite_rows <- matrix_validation$method == "composite"
symmetric_rows <- matrix_validation$method %in% SYMMETRIC_METHODS
if (sum(composite_rows) != length(TOLERANCES) ||
    sum(symmetric_rows) != length(TOLERANCES) * length(SYMMETRIC_METHODS)) {
  fail("Matrix validation method classes are incomplete")
}
assert_all_true(
  matrix_validation$composite_query_to_library_audit_pass[composite_rows],
  "composite query-to-library audit"
)
assert_all_true(
  matrix_validation$symmetric_direct_audit_finite[symmetric_rows],
  "finite symmetric direct AB/BA audit"
)
assert_all_true(
  matrix_validation$effective_symmetric_matrix_pass[symmetric_rows],
  "effective symmetric matrix audit"
)
assert_all_true(
  matrix_validation$canonical_upper_triangle_reproduction_pass[symmetric_rows],
  "canonical upper-triangle reproduction audit"
)
for (column in c(
  "symmetric_direct_audit_finite", "effective_symmetric_matrix_pass",
  "canonical_upper_triangle_reproduction_pass",
  "symmetric_method_direct_audit_pass",
  "max_raw_direct_ab_ba_difference"
)) {
  if (any(!is.na(matrix_validation[[column]][composite_rows]))) {
    fail("Composite rows must not carry symmetric-audit values: ", column)
  }
}
classified <- logical_strict(
  matrix_validation$classified_symmetric, "symmetry classification"
)
if (any(classified[composite_rows]) || !all(classified[symmetric_rows])) {
  fail("Composite/symmetric method classification is incorrect")
}
raw_direct_pass <- logical_strict(
  matrix_validation$symmetric_method_direct_audit_pass[symmetric_rows],
  "raw direct AB/BA symmetry pass"
)
symmetric_method_names <- matrix_validation$method[symmetric_rows]
entropy_symmetric <- symmetric_method_names %in%
  c("entropy_weighted", "entropy_unweighted")
raw_direct_asymmetry <- numeric_strict(
  matrix_validation$max_raw_direct_ab_ba_difference[symmetric_rows],
  "maximum raw direct AB/BA difference"
)
if (any(raw_direct_asymmetry < 0) ||
    any(raw_direct_pass != (raw_direct_asymmetry <= 1e-12)) ||
    !all(raw_direct_pass[!entropy_symmetric])) {
  fail("Raw direct AB/BA asymmetry magnitudes contradict the audit flags")
}
exact_requested <- logical_strict(
  matrix_validation$exact_ot_requested, "exact-OT requested flag"
)
if (!identical(exact_requested, matrix_validation$method == "ppm_wasserstein")) {
  fail("Exact unregularized OT is not confined to ppm_wasserstein")
}
exact_backend <- trimws(ifelse(
  is.na(matrix_validation$exact_ot_backend), "",
  as.character(matrix_validation$exact_ot_backend)
))
if (any(!nzchar(exact_backend[matrix_validation$method == "ppm_wasserstein"]))) {
  fail("A ppm_wasserstein row lacks its exact-OT backend declaration")
}
if (any(!grepl("^[0-9a-f]{64}$", matrix_validation$matrix_sha256))) {
  fail("A matrix validation row lacks a SHA-256 fingerprint")
}

require_columns(
  composite_direction_audit,
  c(
    "setting_ppm", "method", "pair_index", "query_id", "library_id",
    "matrix_query_to_library", "direct_query_to_library",
    "absolute_error_query_to_library", "matrix_reverse", "direct_reverse",
    "absolute_error_reverse"
  ),
  "composite direction audit"
)
composite_direction_audit$setting_ppm <- numeric_strict(
  composite_direction_audit$setting_ppm, "composite-audit setting"
)
if (nrow(composite_direction_audit) != length(TOLERANCES) * 25L ||
    anyDuplicated(composite_direction_audit[, c("setting_ppm", "pair_index")]) ||
    !setequal(unique(composite_direction_audit$setting_ppm), TOLERANCES) ||
    !all(composite_direction_audit$method == "composite")) {
  fail("Composite direction audit does not have exactly 25 pairs per setting")
}
for (column in c(
  "matrix_query_to_library", "direct_query_to_library",
  "absolute_error_query_to_library", "matrix_reverse", "direct_reverse",
  "absolute_error_reverse"
)) {
  value <- numeric_strict(
    composite_direction_audit[[column]], paste("composite audit", column)
  )
  if (grepl("absolute_error", column) && any(value > 1e-12)) {
    fail("Composite query-to-library direction audit exceeded tolerance")
  }
}

required_symmetric_audit_columns <- c(
  "setting_ppm", "method", "pair_index", "record_a_id", "record_b_id",
  "matrix_ab", "direct_ab", "matrix_ba", "direct_ba",
  "absolute_direct_ab_ba_difference", "absolute_matrix_ab_ba_difference",
  "raw_direct_values_finite", "raw_direct_ab_ba_within_tolerance",
  "matrix_ab_matches_direct_ab", "matrix_ba_matches_direct_ba",
  "matrix_ab_ba_exact_mirror", "canonical_upper_triangle_reproduction"
)
require_columns(
  symmetric_direction_audit, required_symmetric_audit_columns,
  "symmetric direction audit"
)
symmetric_direction_audit$setting_ppm <- numeric_strict(
  symmetric_direction_audit$setting_ppm, "symmetric-audit setting"
)
symmetric_direction_audit$method <- as.character(symmetric_direction_audit$method)
if (nrow(symmetric_direction_audit) !=
      length(TOLERANCES) * length(SYMMETRIC_METHODS) * 25L ||
    anyDuplicated(symmetric_direction_audit[, c(
      "setting_ppm", "method", "pair_index"
    )]) || !setequal(unique(symmetric_direction_audit$setting_ppm), TOLERANCES) ||
    !setequal(unique(symmetric_direction_audit$method), SYMMETRIC_METHODS)) {
  fail("Symmetric direction audit lacks the exact 4 x 6 x 25 key set")
}
for (tol in TOLERANCES) {
  for (method in SYMMETRIC_METHODS) {
    x <- symmetric_direction_audit[
      symmetric_direction_audit$setting_ppm == tol &
        symmetric_direction_audit$method == method, , drop = FALSE
    ]
    if (nrow(x) != 25L ||
        !identical(sort(numeric_strict(x$pair_index, "audit pair index")),
          as.numeric(seq_len(25L)))) {
      fail("A symmetric method lacks the fixed 25 audit pairs")
    }
    for (column in c(
      "matrix_ab", "direct_ab", "matrix_ba", "direct_ba",
      "absolute_direct_ab_ba_difference",
      "absolute_matrix_ab_ba_difference"
    )) {
      numeric_strict(x[[column]], paste("symmetric audit", column))
    }
    assert_all_true(x$raw_direct_values_finite, "raw audit finite values")
    assert_all_true(x$matrix_ab_ba_exact_mirror, "audit effective matrix mirror")
    assert_all_true(
      x$canonical_upper_triangle_reproduction,
      "audit canonical upper-triangle reproduction"
    )
    validation_row <- matrix_validation[
      matrix_validation$setting_ppm == tol &
        matrix_validation$method == method, , drop = FALSE
    ]
    derived_raw_pass <- all(logical_strict(
      x$raw_direct_ab_ba_within_tolerance, "raw audit tolerance flag"
    )) && all(logical_strict(
      x$matrix_ab_matches_direct_ab, "matrix/direct AB flag"
    )) && all(logical_strict(
      x$matrix_ba_matches_direct_ba, "matrix/direct BA flag"
    ))
    if (logical_strict(
      validation_row$symmetric_method_direct_audit_pass,
      "validation raw audit pass"
    ) != derived_raw_pass || !same_number(
      validation_row$max_raw_direct_ab_ba_difference,
      max(x$absolute_direct_ab_ba_difference), 1e-15
    )) {
      fail("Matrix-validation raw symmetry summary does not reproduce its audit")
    }
  }
}

required_runtime_columns <- c(
  "setting_ppm", "method", "elapsed_seconds_this_invocation",
  "resumed_matrix", "n_cores", "timestamp_utc"
)
require_columns(runtime, required_runtime_columns, "runtime")
elapsed <- numeric_strict(
  runtime$elapsed_seconds_this_invocation, "runtime elapsed seconds"
)
runtime_cores <- numeric_strict(runtime$n_cores, "runtime core count")
if (any(elapsed < 0) || any(runtime_cores < 1 | runtime_cores > 7 |
    runtime_cores %% 1 != 0) || any(!nzchar(runtime$timestamp_utc))) {
  fail("A runtime record is invalid")
}

# Compare full-InChIKey Top-1 outcomes without merge-based row loss. Each
# slice is first proven to be exactly the fixed 1,535-query set and then put
# into fixed-ledger order with match().
ordered_full_slice <- function(tol, method) {
  x <- per_query[
    per_query$setting_ppm == tol & per_query$method == method &
      per_query$query_id %in% full_query_ids,
    c("query_id", "top1_fractional", "rank1_candidate_set_sha256"),
    drop = FALSE
  ]
  if (nrow(x) != EXPECTED_FULL_QUERIES || anyDuplicated(x$query_id) ||
      !setequal(x$query_id, full_query_ids)) {
    fail("Top-1 change slice is not the exact fixed full-query set")
  }
  x <- x[match(full_query_ids, x$query_id), , drop = FALSE]
  if (!identical(as.character(x$query_id), full_query_ids) ||
      any(!is.finite(suppressWarnings(as.numeric(x$top1_fractional)))) ||
      anyNA(x$rank1_candidate_set_sha256)) {
    fail("Top-1 change slice failed fixed-order or finite-value validation")
  }
  x
}

summary$top1_outcome_changed_queries_from_7000 <- NA_integer_
summary$rank1_candidate_set_changed_queries_from_7000 <- NA_integer_
for (method in METHODS) {
  reference <- ordered_full_slice(7000, method)
  for (tol in TOLERANCES) {
    current_slice <- ordered_full_slice(tol, method)
    outcome_changed <- sum(abs(
      current_slice$top1_fractional - reference$top1_fractional
    ) > 1e-12)
    rank_set_changed <- sum(
      current_slice$rank1_candidate_set_sha256 !=
        reference$rank1_candidate_set_sha256
    )
    row <- summary$setting_ppm == tol & summary$method == method
    if (sum(row) != 1L) fail("Missing unique summary row during change counting")
    summary$top1_outcome_changed_queries_from_7000[row] <- outcome_changed
    summary$rank1_candidate_set_changed_queries_from_7000[row] <-
      rank_set_changed
  }
}
if (anyNA(summary$top1_outcome_changed_queries_from_7000) ||
    anyNA(summary$rank1_candidate_set_changed_queries_from_7000) ||
    any(summary$top1_outcome_changed_queries_from_7000[
      summary$setting_ppm == 7000
    ] != 0L) ||
    any(summary$rank1_candidate_set_changed_queries_from_7000[
      summary$setting_ppm == 7000
    ] != 0L)) {
  fail("Top-1 change counting against common 7,000 ppm failed")
}

for (metric in names(PRIMARY_METRICS)) {
  column <- PRIMARY_METRICS[[metric]]
  rank_column <- paste0("rank_", metric)
  summary[[rank_column]] <- NA_integer_
  for (tol in TOLERANCES) {
    rows <- summary$setting_ppm == tol
    summary[[rank_column]][rows] <- rank(
      -summary[[column]][rows], ties.method = "min"
    )
  }
}
method_order <- match(summary$method, METHODS)
summary <- summary[order(summary$setting_ppm, method_order), , drop = FALSE]
rownames(summary) <- NULL

decision_rows <- list()
row_index <- 0L
for (metric in names(PRIMARY_METRICS)) {
  column <- PRIMARY_METRICS[[metric]]
  baseline_setting <- summary[summary$setting_ppm == 7000, , drop = FALSE]
  baseline_ppm <- baseline_setting[
    baseline_setting$method == "ppm_wasserstein", , drop = FALSE
  ]
  baseline_other <- baseline_setting[
    baseline_setting$method != "ppm_wasserstein", , drop = FALSE
  ]
  baseline_best_other <- max(baseline_other[[column]])
  baseline_margin <- baseline_ppm[[column]] - baseline_best_other
  baseline_rank <- baseline_ppm[[paste0("rank_", metric)]]
  for (tol in TOLERANCES) {
    setting <- summary[summary$setting_ppm == tol, , drop = FALSE]
    ppm <- setting[setting$method == "ppm_wasserstein", , drop = FALSE]
    others <- setting[setting$method != "ppm_wasserstein", , drop = FALSE]
    if (nrow(ppm) != 1L || nrow(others) != length(METHODS) - 1L) {
      fail("Decision table lacks a unique ppmWass/comparator partition")
    }
    best_other <- max(others[[column]])
    best_other_methods <- paste(
      others$method[abs(others[[column]] - best_other) <= 1e-15],
      collapse = ";"
    )
    margin <- ppm[[column]] - best_other
    ppm_rank <- ppm[[paste0("rank_", metric)]]
    margin_change <- margin - baseline_margin
    rank_displacement <- abs(ppm_rank - baseline_rank)
    row_index <- row_index + 1L
    decision_rows[[row_index]] <- data.frame(
      setting_ppm = tol,
      metric = metric,
      ppmWass_estimate = ppm[[column]],
      ppmWass_rank = ppm_rank,
      best_other_method = best_other_methods,
      best_other_estimate = best_other,
      ppmWass_margin_over_best_other = margin,
      ppmWass_rank_at_common_7000 = baseline_rank,
      ppmWass_margin_at_common_7000 = baseline_margin,
      ordinal_rank_displacement_from_common_7000 = rank_displacement,
      rank_changed_from_common_7000 = ppm_rank != baseline_rank,
      margin_change_from_common_7000 = margin_change,
      absolute_margin_change_from_common_7000 = abs(margin_change),
      meaningful_ppmWass_highest = ppm_rank == 1L && margin >= THRESHOLD,
      material_relative_order_change =
        tol != 7000 && abs(margin_change) >= THRESHOLD,
      threshold = THRESHOLD,
      stringsAsFactors = FALSE
    )
  }
}
decision_metrics <- do.call(rbind, decision_rows)
rownames(decision_metrics) <- NULL
narrow <- decision_metrics$setting_ppm != 7000
configuration_dependent <-
  any(decision_metrics$meaningful_ppmWass_highest) ||
  any(decision_metrics$material_relative_order_change[narrow])
decision <- if (configuration_dependent) {
  "configuration-dependent"
} else {
  "stable"
}

bootstrap_candidates <- do.call(rbind, lapply(
  TOLERANCES[TOLERANCES != 7000],
  function(tol) {
    x <- decision_metrics[decision_metrics$setting_ppm == tol, , drop = FALSE]
    data.frame(
      setting_ppm = tol,
      max_ordinal_rank_displacement = max(
        x$ordinal_rank_displacement_from_common_7000
      ),
      max_absolute_margin_change = max(
        x$absolute_margin_change_from_common_7000
      ),
      stringsAsFactors = FALSE
    )
  }
))
bootstrap_candidates <- bootstrap_candidates[order(
  -bootstrap_candidates$max_ordinal_rank_displacement,
  -bootstrap_candidates$max_absolute_margin_change,
  bootstrap_candidates$setting_ppm
), , drop = FALSE]
bootstrap_setting <- if (configuration_dependent) {
  bootstrap_candidates$setting_ppm[[1L]]
} else {
  NA_real_
}

# The prior authoritative row is retained only to identify exactly which
# manuscript/Figure 2 numbers targeted the superseded hybrid configuration.
current_path <- normalizePath(
  file.path(
    bundle_root, "benchmark_output_revised", "controlled_nominal_tol7000",
    "combined_retrieval_per_query_tol7000.csv"
  ),
  mustWork = TRUE
)
if (!identical(sha256_file(current_path), EXPECTED_CURRENT_PER_QUERY_SHA256)) {
  fail("Historical authoritative per-query CSV checksum mismatch")
}
current <- read_csv(current_path)
require_columns(
  current,
  c(
    "dataset", "method", "query_id", "top1_fractional",
    "rr_fractional", "p_at_1_fractional", "top5_fractional",
    "top10_fractional"
  ),
  "historical authoritative per-query results"
)
current$method <- as.character(current$method)
current$query_id <- as.character(current$query_id)
if (nrow(current) != length(METHODS) * EXPECTED_PREFIX_QUERIES ||
    anyDuplicated(current[, c("method", "query_id")]) ||
    !all(current$dataset == DATASET) || !setequal(unique(current$method), METHODS)) {
  fail("Historical authoritative per-query results have an unexpected key set")
}
for (method in METHODS) {
  x <- current[current$method == method, , drop = FALSE]
  if (nrow(x) != EXPECTED_PREFIX_QUERIES || anyDuplicated(x$query_id) ||
      !setequal(x$query_id, query_ids)) {
    fail("Historical comparison is not based on the same fixed query set")
  }
  x <- x[match(query_ids, x$query_id), , drop = FALSE]
  current_full_mask <- x$query_id %in% full_query_ids
  for (column in c(
    "top1_fractional", "rr_fractional", "top5_fractional",
    "top10_fractional"
  )) {
    value <- suppressWarnings(as.numeric(x[[column]]))
    if (sum(is.finite(value)) != EXPECTED_FULL_QUERIES ||
        !all(is.finite(value[current_full_mask]))) {
      fail("Historical full-query metric population differs: ", column)
    }
  }
  if (sum(is.finite(suppressWarnings(as.numeric(x$p_at_1_fractional)))) !=
      EXPECTED_PREFIX_QUERIES) {
    fail("Historical connectivity metric population differs")
  }
}
current_summary <- do.call(rbind, lapply(METHODS, function(method) {
  x <- current[current$method == method, , drop = FALSE]
  data.frame(
    method = method,
    historical_centroid_ppm = 10,
    historical_match_and_base_ppm = 7000,
    historical_top1_fractional = finite_mean(x$top1_fractional),
    historical_mrr = finite_mean(x$rr_fractional),
    historical_connectivity_block_p_at_1 = finite_mean(x$p_at_1_fractional),
    historical_top5_fractional = finite_mean(x$top5_fractional),
    historical_top10_fractional = finite_mean(x$top10_fractional),
    stringsAsFactors = FALSE
  )
}))
closure_7000 <- summary[summary$setting_ppm == 7000, c(
  "method", "top1_fractional", "mrr", "connectivity_block_p_at_1",
  "top5_fractional", "top10_fractional"
), drop = FALSE]
closure_7000 <- closure_7000[match(METHODS, closure_7000$method), , drop = FALSE]
if (!identical(as.character(closure_7000$method), METHODS)) {
  fail("Common-7,000 summary cannot be safely put in fixed method order")
}
names(closure_7000)[-1L] <- paste0(
  "common_7000_", names(closure_7000)[-1L]
)
current_summary <- current_summary[match(METHODS, current_summary$method), ]
current_comparison <- cbind(
  current_summary,
  closure_7000[, setdiff(names(closure_7000), "method"), drop = FALSE]
)
for (metric in c(
  "top1_fractional", "mrr", "connectivity_block_p_at_1",
  "top5_fractional", "top10_fractional"
)) {
  current_comparison[[paste0("delta_common7000_minus_historical_", metric)]] <-
    current_comparison[[paste0("common_7000_", metric)]] -
    current_comparison[[paste0("historical_", metric)]]
}

atomic_write_csv(
  canonical_publication_manifest,
  file.path(
    output_root, "provenance", "scoped_preparation_publication_manifest.csv"
  )
)
atomic_write_csv(
  configuration_audit,
  file.path(output_root, "provenance", "setting_configuration_audit.csv")
)
atomic_write_csv(
  upstream_parser_evidence,
  file.path(output_root, "provenance", "upstream_parser_evidence_checksums.csv")
)
manuscript_gate <- data.frame(
  manuscript_file = manuscript_path,
  manuscript_sha256 = EXPECTED_MANUSCRIPT_SHA256,
  section = names(manuscript_snippet_counts),
  exact_snippet_occurrences = unname(manuscript_snippet_counts),
  gate_pass = manuscript_snippet_counts == 1L,
  stringsAsFactors = FALSE
)
atomic_write_csv(
  manuscript_gate,
  file.path(output_root, "provenance", "manuscript_replacement_gate.csv")
)
atomic_write_csv(
  warning_summary,
  file.path(output_root, "nominal_sensitivity_preparation_warning_summary.csv")
)
atomic_write_csv(
  summary, file.path(output_root, "nominal_sensitivity_summary.csv")
)
atomic_write_csv(
  per_query, file.path(output_root, "nominal_sensitivity_per_query.csv")
)
atomic_write_csv(
  tie_diagnostics,
  file.path(output_root, "nominal_sensitivity_tie_diagnostics.csv")
)
atomic_write_csv(
  matrix_validation,
  file.path(output_root, "nominal_sensitivity_matrix_validation.csv")
)
atomic_write_csv(
  runtime, file.path(output_root, "nominal_sensitivity_runtime.csv")
)
atomic_write_csv(
  composite_direction_audit,
  file.path(output_root, "nominal_sensitivity_composite_direction_audit.csv")
)
atomic_write_csv(
  symmetric_direction_audit,
  file.path(output_root, "nominal_sensitivity_symmetric_direction_audit.csv")
)
atomic_write_csv(
  decision_metrics,
  file.path(output_root, "nominal_sensitivity_decision_metrics.csv")
)
atomic_write_csv(
  bootstrap_candidates,
  file.path(output_root, "nominal_sensitivity_bootstrap_setting_selection.csv")
)
atomic_write_csv(
  current_comparison,
  file.path(
    output_root, "nominal_sensitivity_current_authoritative_comparison.csv"
  )
)

format_summary_row <- function(row) {
  paste0(
    "| ", format(row$setting_ppm, scientific = FALSE, trim = TRUE),
    " | ", row$method,
    " | ", sprintf("%.6f", row$top1_fractional),
    " | ", sprintf("%.6f", row$mrr),
    " | ", sprintf("%.6f", row$connectivity_block_p_at_1),
    " | ", sprintf("%.6f", row$top5_fractional),
    " | ", sprintf("%.6f", row$top10_fractional),
    " | ", row$rank1_tie_queries,
    " | ", row$rank1_any_candidate_tie_queries,
    " | ", row$top1_outcome_changed_queries_from_7000,
    " | ", row$rank1_candidate_set_changed_queries_from_7000,
    " |"
  )
}
summary_table_lines <- c(
  paste(
    "| setting ppm | method | fractional Top-1 | MRR | block P@1 |",
    "Top-5 | Top-10 | rank-1 relevant-tie queries |",
    "rank-1 any-candidate-tie queries | Top-1 outcomes changed vs common",
    "7,000 | rank-1 candidate sets changed vs common 7,000 |"
  ),
  paste(
    "|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|"
  ),
  vapply(seq_len(nrow(summary)), function(i) {
    format_summary_row(summary[i, , drop = FALSE])
  }, character(1))
)

format_decision_row <- function(row) {
  paste0(
    "| ", row$setting_ppm, " | ", row$metric,
    " | ", row$ppmWass_rank,
    " | ", sprintf("%+.6f", row$ppmWass_margin_over_best_other),
    " | ", row$ppmWass_rank_at_common_7000,
    " | ", row$ordinal_rank_displacement_from_common_7000,
    " | ", sprintf("%+.6f", row$margin_change_from_common_7000),
    " | ", ifelse(row$meaningful_ppmWass_highest, "yes", "no"),
    " | ", ifelse(row$material_relative_order_change, "yes", "no"),
    " |"
  )
}
decision_table_lines <- c(
  paste(
    "| setting ppm | metric | ppmWass rank | margin vs best comparator |",
    "common-7,000 rank | ordinal displacement | margin change vs common",
    "7,000 | meaningful ppmWass lead | material relative-order change |"
  ),
  "|---:|---|---:|---:|---:|---:|---:|---:|---:|",
  vapply(seq_len(nrow(decision_metrics)), function(i) {
    format_decision_row(decision_metrics[i, , drop = FALSE])
  }, character(1))
)

format_entropy_audit_row <- function(row) {
  paste0(
    "| ", row$setting_ppm, " | ", row$method,
    " | ", ifelse(row$symmetric_direct_audit_finite, "yes", "no"),
    " | ", ifelse(row$symmetric_method_direct_audit_pass, "yes", "no"),
    " | ", format(
      row$max_raw_direct_ab_ba_difference, scientific = TRUE, digits = 6
    ),
    " | ", ifelse(row$effective_symmetric_matrix_pass, "yes", "no"),
    " | ", ifelse(
      row$canonical_upper_triangle_reproduction_pass, "yes", "no"
    ),
    " |"
  )
}
entropy_audit <- matrix_validation[
  matrix_validation$method %in% c("entropy_weighted", "entropy_unweighted"),
  , drop = FALSE
]
entropy_audit <- entropy_audit[order(
  entropy_audit$setting_ppm, entropy_audit$method
), , drop = FALSE]
entropy_failed_audits <- sum(!logical_strict(
  entropy_audit$symmetric_method_direct_audit_pass,
  "entropy raw direct symmetry flag"
))
entropy_max_raw_asymmetry <- max(numeric_strict(
  entropy_audit$max_raw_direct_ab_ba_difference,
  "entropy raw direct asymmetry"
))
entropy_decision_note <- if (entropy_failed_audits > 0L) {
  paste(
    "Among 25 prespecified non-self pairs per setting-method, the independent",
    "raw `msentropy` A/B and B/A audit found at least one symmetry failure in",
    paste0(
      entropy_failed_audits, " of ", nrow(entropy_audit),
      " entropy setting-method audits; the maximum absolute difference among ",
      "the sampled pairs was ",
      format(entropy_max_raw_asymmetry, scientific = TRUE, digits = 6), "."
    ),
    "The frozen c17 effective matrices remained finite and exactly symmetric,",
    "and their canonical upper-triangle values were reproduced."
  )
} else {
  paste(
    "All raw `msentropy` A/B and B/A calls agreed within the audit tolerance",
    "among 25 prespecified non-self pairs per setting-method across all",
    paste0(
      nrow(entropy_audit), " entropy setting-method audits; the maximum ",
      "absolute difference among the sampled pairs was ",
      format(entropy_max_raw_asymmetry, scientific = TRUE, digits = 6), "."
    ),
    "This sampled audit is not an exhaustive symmetry proof. The frozen c17",
    "effective matrices were finite and exactly symmetric, and their canonical",
    "upper-triangle values were reproduced."
  )
}
atomic_write_csv(
  entropy_audit[, c(
    "setting_ppm", "method", "symmetric_direct_audit_finite",
    "symmetric_method_direct_audit_pass",
    "max_raw_direct_ab_ba_difference", "effective_symmetric_matrix_pass",
    "canonical_upper_triangle_reproduction_pass"
  ), drop = FALSE],
  file.path(output_root, "nominal_sensitivity_entropy_symmetry_caveat.csv")
)
entropy_audit_table <- c(
  paste(
    "| setting ppm | entropy method | raw audit finite | raw direct AB/BA",
    "symmetric | maximum sampled-pair raw AB/BA difference | effective matrix symmetric |",
    "canonical upper-triangle reproduced |"
  ),
  "|---:|---|---:|---:|---:|---:|---:|",
  vapply(seq_len(nrow(entropy_audit)), function(i) {
    format_entropy_audit_row(entropy_audit[i, , drop = FALSE])
  }, character(1))
)

meaningful_rows <- decision_metrics[decision_metrics$meaningful_ppmWass_highest, ]
material_rows <- decision_metrics[decision_metrics$material_relative_order_change, ]
trigger_description <- if (!configuration_dependent) {
  paste(
    "No setting/metric gave ppmWass a lead of at least 0.005 over the best",
    "comparator, and no narrower setting changed its margin to the best",
    "comparator by at least 0.005 relative to common 7,000 ppm."
  )
} else {
  pieces <- character()
  if (nrow(meaningful_rows)) {
    pieces <- c(pieces, paste0(
      "Meaningful ppmWass lead(s): ",
      paste(
        paste0(meaningful_rows$setting_ppm, " ppm/", meaningful_rows$metric),
        collapse = ", "
      ), "."
    ))
  }
  if (nrow(material_rows)) {
    pieces <- c(pieces, paste0(
      "Material margin change(s): ",
      paste(
        paste0(material_rows$setting_ppm, " ppm/", material_rows$metric),
        collapse = ", "
      ), "."
    ))
  }
  paste(pieces, collapse = " ")
}
preparation_warning_decision_note <- paste(
  paste0(
    "Each setting produced the same fixed source/parser-warning profile: ",
    warning_summary$exact_warning_message_types[[1L]],
    " exact warning-message types (",
    warning_summary$warning_category_types[[1L]],
    " warning category) and ",
    warning_summary$warning_occurrences_total[[1L]],
    " warning occurrences."
  ),
  if (is.na(source_declared_peak_count_issue_records)) {
    "The fixed ledger did not expose a source-declared peak-count issue flag."
  } else {
    paste0(
      "The fixed ledger marked ", source_declared_peak_count_issue_records,
      " of 2,004 selected records with a source-declared peak-count issue."
    )
  },
  paste(
    "These warnings are fixed source/parser diagnostics; all 2,004 selected",
    "records remained valid in every setting, no record ID was invalid, and",
    "no replacement record was added. Existing upstream parser evidence was",
    "checksum-pinned and was not rerun."
  )
)

decision_lines <- c(
  "# Nominal common-setting sensitivity decision",
  "",
  paste0("Decision: **", decision, "**."),
  "",
  "## Scope and fixed population",
  "",
  paste(
    "This single closure analysis evaluated only the prespecified common",
    "settings 1, 2,500, 5,000, and 7,000 ppm and the seven fixed methods.",
    "No additional tolerance, transition-width, Sinkhorn, mixture, runtime,",
    "parameter-optimization, or other grid was run."
  ),
  "",
  paste(
    "Every setting used the same ordered 2,004 record IDs, 1,535",
    "full-InChIKey queries, and 1,689 connectivity-block queries. All",
    "requested records were matched and valid, no record ID was invalid, and",
    "no replacement record was added."
  ),
  "",
  paste(
    "Within each row, the stated setting was used for within-spectrum",
    "centroiding, comparator hard matching, and the ppmWass ground-cost base",
    "scale. Mref estimation and class detection remained fixed at 7,000 ppm",
    "so that the closure isolated the three prespecified operations."
  ),
  "",
  "## Preparation warnings and upstream parser evidence",
  "",
  preparation_warning_decision_note,
  "",
  "## Correction to the historical nominal row",
  "",
  paste(
    "The historical authoritative nominal run used 10 ppm within-spectrum",
    "centroiding and 7,000 ppm for hard matching and the ppmWass base scale.",
    "It was therefore not a common-7,000 ppm reconstruction. Its point",
    "estimates and confidence intervals remain an audit trail for that hybrid",
    "configuration, but its confidence intervals cannot be transferred to",
    "the corrected common-7,000 ppm row."
  ),
  "",
  "## Four-setting point estimates",
  "",
  summary_table_lines,
  "",
  paste(
    "`rank-1 relevant-tie queries` counts full-InChIKey queries whose first",
    "relevant tie block begins at rank 1 and contains more than one candidate.",
    "`rank-1 any-candidate-tie queries` counts full-InChIKey queries for which",
    "the global minimum-distance candidate set contains more than one library",
    "candidate, regardless of relevance. Top-1 outcome changes are changes in",
    "the fractional full-InChIKey Top-1 value among the fixed 1,535 queries."
  ),
  "",
  "## Prespecified operational decision rule",
  "",
  paste(
    "For each of Top-1, MRR, and connectivity-block P@1, ppmWass was called",
    "meaningfully highest when it ranked first and exceeded the best other",
    "method by at least 0.005. This trigger was evaluated at all four settings.",
    "A narrower setting also triggered configuration dependence when the",
    "absolute change in the ppmWass margin to the best comparator, relative",
    "to common 7,000 ppm, was at least 0.005; an integer rank change was not",
    "required for this margin-based trigger."
  ),
  "",
  decision_table_lines,
  "",
  trigger_description,
  "",
  if (configuration_dependent) {
    paste0(
      "The result is **configuration-dependent**. No sensitivity setting is ",
      "promoted to a new primary analysis. The only permitted next analysis ",
      "is the prespecified 20,000-replicate cluster bootstrap at ",
      bootstrap_setting, " ppm. This point-estimate finalization is interim ",
      "and is not a terminal completion marker."
    )
  } else {
    paste(
      "The result is **stable**. The corrected common-7,000 ppm row, rather",
      "than the historical 10/7,000 ppm hybrid row, is retained as the main",
      "nominal point-estimate result, and all four point-estimate rows should",
      "be added to the SI. As required by the stable branch, no additional",
      "setting and no cluster bootstrap is run."
    )
  },
  "",
  "## Bootstrap-setting selection (used only if configuration-dependent)",
  "",
  paste(
    "Among the three narrower settings, selection is lexicographic: maximize",
    "the largest absolute ordinal ppmWass-rank displacement from common 7,000",
    "ppm across the three primary metrics; then maximize the largest absolute",
    "margin change; then choose the smaller ppm value only as a deterministic",
    "tie-break."
  ),
  "",
  paste0(
    "Selected setting: ",
    if (configuration_dependent) paste0("**", bootstrap_setting, " ppm**") else
      "not applicable (stable branch)",
    "."
  ),
  "",
  "## Entropy symmetry validation",
  "",
  entropy_decision_note,
  "",
  entropy_audit_table
)
atomic_write_lines(
  decision_lines, file.path(output_root, "nominal_sensitivity_decision.md")
)

method_labels <- c(
  ppm_wasserstein = "`ppm_wasserstein`",
  composite = "Composite",
  entropy_weighted = "entropy-weighted similarity",
  entropy_unweighted = "entropy-unweighted similarity",
  cosine = "cosine distance",
  weighted_cosine = "weighted cosine distance",
  hellinger = "Hellinger distance"
)
english_list <- function(x) {
  x <- unique(x)
  if (!length(x)) return("")
  if (length(x) == 1L) return(x)
  if (length(x) == 2L) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[[length(x)]])
}
metric_labels <- c(
  top1_fractional = "fractional Top-1",
  mrr = "MRR",
  connectivity_block_p_at_1 = "connectivity-block P@1"
)
common_7000 <- summary[summary$setting_ppm == 7000, , drop = FALSE]
ppm_7000 <- common_7000[
  common_7000$method == "ppm_wasserstein", , drop = FALSE
]
best_common_parts <- vapply(names(metric_labels), function(column) {
  best <- max(common_7000[[column]])
  methods <- common_7000$method[abs(common_7000[[column]] - best) <= 1e-15]
  paste0(
    metric_labels[[column]], " = ", sprintf("%.3f", best), " for ",
    english_list(unname(method_labels[methods]))
  )
}, character(1))
best_common_sentence <- paste0(
  "The highest common-7,000 ppm point estimates were ",
  best_common_parts[[1L]], ", ", best_common_parts[[2L]], ", and ",
  best_common_parts[[3L]], "."
)
ppm_7000_sentence <- paste0(
  "`ppm_wasserstein` had fractional Top-1 = ",
  sprintf("%.3f", ppm_7000$top1_fractional), ", MRR = ",
  sprintf("%.3f", ppm_7000$mrr), ", and connectivity-block P@1 = ",
  sprintf("%.3f", ppm_7000$connectivity_block_p_at_1), "."
)
abstract_replacement <- if (configuration_dependent) {
  paste(
    "In a fixed 2,004-spectrum NIST 2020/Wiley nominal-mass closure analysis,",
    "method ordering was configuration dependent across the prespecified",
    "common 1, 2,500, 5,000, and 7,000 ppm settings; no sensitivity setting",
    "was promoted to a new primary analysis."
  )
} else {
  paste(
    "In a fixed 2,004-spectrum NIST 2020/Wiley nominal-mass closure analysis,",
    "the absence of a meaningful ppmWass advantage was maintained across the",
    "prespecified common 1, 2,500, 5,000, and 7,000 ppm settings."
  )
}

methods_replacement <- paste(
  "MSP peak-pair m/z values were parsed at their recorded decimal precision.",
  "Fragment preprocessing retained m/z 35-650, removed peaks below 1% of the",
  "within-spectrum base-peak intensity, kept at most 200 peaks, and normalized",
  "retained intensities. Peaks were centroided within 10 ppm for the primary",
  "GC-HRMS analyses. Special derivatization-loss handling and typical-loss",
  "projection were disabled. We compared `ppm_wasserstein` with cosine",
  "distance, weighted cosine, composite distance, Hellinger distance,",
  "entropy-weighted similarity, and entropy-unweighted similarity. For cosine,",
  "weighted cosine, composite, and Hellinger scores, the 15 ppm GC-HRMS",
  "setting was a hard peak-matching tolerance. Weighted cosine and composite",
  "used Stein-style m/z and intensity powers (`mass_power = 3`,",
  "`intensity_power = 0.5`) [Stein and Scott, 1994; Kim et al., 2012]. Entropy",
  "scores used `msentropy` with its internal cleanup disabled to keep",
  "preprocessing common. At the frozen c17 package commit, the entropy",
  "comparators used the package's symmetric matrix path: the canonical upper",
  "triangle was calculated and mirrored. As a validation audit, raw A/B and",
  "B/A entropy calls were also evaluated for 25 prespecified non-self pairs",
  "per setting-method; this audit recorded raw direction dependence without",
  "changing the frozen comparator definition. For the nominal-mass closure",
  "analysis, the same ordered 2,004 NIST 2020/Wiley records, 1,535",
  "full-InChIKey queries, and 1,689 connectivity-block queries were",
  "reconstructed from the source MSP at common settings of 1, 2,500, 5,000,",
  "and 7,000 ppm.",
  "Within each reconstruction, the stated value was used for within-spectrum",
  "centroiding, comparator hard matching, and the ppmWass ground-cost base",
  "scale; Mref estimation and class detection were held at 7,000 ppm to",
  "isolate those three operations. `wasserstein_transition_mult` was 3, the",
  "ppmWass estimand was exact unregularized transport, and fragment and pooled",
  "derived weights were 0.70 and 0.30. The seven method definitions, component",
  "weights, metric, tie policy, self-exclusion rule, and candidate populations",
  "were fixed, and no method-specific parameter optimization was performed.",
  "No sensitivity setting was promoted to a new primary analysis. Under the",
  "prespecified decision rule, the result was stable only if ppmWass had no",
  "setting-metric lead of at least 0.005 over the best comparator and no",
  "narrower setting changed its margin to the best comparator by at least",
  "0.005 relative to common 7,000 ppm; the stable branch retained common",
  "7,000 ppm and permitted no new bootstrap. Only the configuration-dependent",
  "branch selected one narrower setting for a 20,000-replicate cluster",
  "bootstrap, first maximizing the largest absolute ordinal ppmWass-rank",
  "displacement from common 7,000 ppm and then the largest absolute margin",
  "change. Composite is directional; its complete",
  "query-to-library matrix was calculated with rows as queries and columns as",
  "library candidates rather than by mirroring one triangle."
)

results_replacement <- if (configuration_dependent) {
  paste(
    "Within the fixed 2,004-spectrum NIST 2020/Wiley nominal subset, the",
    "corrected common-7,000 ppm reconstruction used 7,000 ppm for",
    "within-spectrum centroiding, comparator hard matching, and the ppmWass",
    "ground-cost base scale.", ppm_7000_sentence, best_common_sentence,
    "Across the four prespecified common settings, the nominal method ordering",
    "was configuration dependent under the prespecified 0.005 rule. The",
    "corrected common-7,000 ppm row remained the main nominal reference, and",
    "no sensitivity setting was promoted to a new primary analysis.",
    paste0(
      bootstrap_setting, " ppm was selected as the sole setting for the ",
      "prespecified 20,000-replicate cluster bootstrap by the maximum-relative-",
      "order-change rule: maximum ordinal rank displacement from common ",
      "7,000 ppm, followed by maximum absolute margin change."
    ),
    "The HRMS and nominal analyses used different libraries, sample sizes,",
    "replicate densities, and mass scales. They therefore define within-regime",
    "operating behavior and must not be interpreted as a paired causal test of",
    "mass resolution.",
    "The previously reported nominal confidence intervals apply to the",
    "historical hybrid analysis with 10 ppm centroiding and 7,000 ppm hard",
    "matching/base cost and cannot be assigned to the corrected common-7,000",
    "ppm row. This replacement is interim until the selected bootstrap is",
    "complete."
  )
} else {
  paste(
    "Within the fixed 2,004-spectrum NIST 2020/Wiley nominal subset, the",
    "corrected common-7,000 ppm reconstruction used 7,000 ppm for",
    "within-spectrum centroiding, comparator hard matching, and the ppmWass",
    "ground-cost base scale.", ppm_7000_sentence, best_common_sentence,
    "Across the prespecified common 1, 2,500, 5,000, and 7,000 ppm settings,",
    "ppmWass did not lead the best comparator by at least 0.005 for Top-1,",
    "MRR, or connectivity-block P@1, and no narrower setting changed its",
    "margin to the best comparator by at least 0.005 relative to common 7,000",
    "ppm. Thus, the absence of a nominal-condition ppmWass advantage was",
    "maintained under prespecified setting sensitivity. The corrected",
    "common-7,000 ppm row was retained as the main nominal point-estimate",
    "result, and all four common-setting point-estimate rows were retained for",
    "the SI. The HRMS and nominal analyses used different libraries, sample",
    "sizes, replicate densities, and mass scales. They therefore define",
    "within-regime operating behavior and must not be interpreted as a paired",
    "causal test of mass resolution. The previously",
    "reported nominal confidence intervals apply to the historical hybrid",
    "analysis with 10 ppm centroiding and 7,000 ppm hard matching/base cost",
    "and cannot be assigned to the corrected common-7,000 ppm row. In",
    "accordance with the stable branch, no new cluster bootstrap was run, so",
    "the corrected common-setting results are reported as point estimates."
  )
}

entropy_limit_text <- if (entropy_failed_audits > 0L) {
  paste(
    "A further implementation caveat is that the frozen c17 package classified",
    "the entropy comparators as symmetric and generated their matrices by",
    "mirroring a canonical upper triangle, whereas independent raw `msentropy`",
    paste0(
      "A/B and B/A calls, evaluated among 25 prespecified non-self pairs per ",
      "setting-method, showed at least one raw symmetry failure in ",
      entropy_failed_audits, " of ", nrow(entropy_audit),
      " setting-method audits; the maximum raw absolute A/B-versus-B/A ",
      "difference among the sampled pairs was ",
      format(entropy_max_raw_asymmetry, scientific = TRUE, digits = 6), "."
    ),
    "The effective matrices were finite and exactly symmetric and their",
    "canonical upper-triangle values were reproduced, but the sampled raw",
    "direction dependence limits interpretation of the entropy comparisons.",
    "The comparator definition and package commit were not changed in this",
    "closure analysis."
  )
} else {
  paste(
    "The frozen c17 package classified the entropy comparators as symmetric",
    "and generated their matrices by mirroring a canonical upper triangle.",
    paste0(
      "All independent raw `msentropy` A/B and B/A calls agreed within the ",
      "audit tolerance among 25 prespecified non-self pairs per setting-method; ",
      "the maximum absolute difference among the sampled pairs was ",
      format(entropy_max_raw_asymmetry, scientific = TRUE, digits = 6), "."
    ),
    "This sampled audit is not an exhaustive symmetry proof. The effective",
    "matrices were finite and exactly symmetric, their canonical upper-triangle",
    "values were reproduced, and the comparator definition and package commit",
    "were not changed in this closure analysis."
  )
}
limitations_replacement <- paste(
  "The controlled nominal comparison used a different licensed library and",
  "mass scale and was not a paired resolution experiment. Its prespecified",
  "common-setting closure isolates the nominal tolerance used for centroiding,",
  "hard matching, and ppmWass base cost while holding Mref estimation and class",
  "detection fixed, and therefore does not evaluate every preprocessing",
  "choice.",
  if (configuration_dependent) {
    paste(
      "The observed nominal method ordering was configuration dependent, so",
      "no sensitivity setting should be interpreted as a new primary",
      "analysis."
    )
  } else {
    paste(
      "The absence of a meaningful ppmWass advantage was maintained across",
      "the four prespecified settings, but no additional setting grid or new",
      "cluster bootstrap was performed."
    )
  },
  entropy_limit_text
)

conclusions_replacement <- if (configuration_dependent) {
  paste(
    "Nominal-mass method ordering was configuration dependent across the four",
    "prespecified common-setting reconstructions, and no sensitivity setting was",
    "promoted to a new primary analysis; ppmWass is therefore best interpreted",
    "as a complementary accurate-mass reranking score rather than a generally",
    "superior nominal-mass search method."
  )
} else {
  paste(
    "The absence of a ppmWass advantage in the nominal-mass comparison was",
    "maintained across the four prespecified common-setting reconstructions,",
    "supporting its interpretation as a complementary accurate-mass reranking",
    "score rather than a generally superior nominal-mass search method."
  )
}

replacement_status <- if (configuration_dependent) {
  paste0(
    "Interim: the required single-setting bootstrap at ", bootstrap_setting,
    " ppm must complete before publication text is finalized."
  )
} else {
  "Final for author review under the stable, no-bootstrap branch."
}
replacement_lines <- c(
  "# Nominal sensitivity manuscript replacement text",
  "",
  paste0("Status: **", replacement_status, "**"),
  "",
  paste(
    "No manuscript source file was edited. The text below is returned for",
    "author review and deliberate insertion."
  ),
  "",
  "## Abstract",
  "",
  "Replace the current nominal-mass conclusion sentence with:",
  "",
  paste0("> ", abstract_replacement),
  "",
  "## Methods",
  "",
  "Replace the preprocessing/nominal-comparison paragraph with:",
  "",
  paste0("> ", methods_replacement),
  "",
  "## Results 3.3",
  "",
  "Replace the current 2,004-spectrum nominal-results paragraph with:",
  "",
  paste0("> ", results_replacement),
  "",
  "## Limitations",
  "",
  "Replace the current nominal-comparison limitation sentence with:",
  "",
  paste0("> ", limitations_replacement),
  "",
  "## Conclusions",
  "",
  paste(
    "The current manuscript has no standalone Conclusions section. If the",
    "journal or authors add one, use this exact nominal-condition sentence:"
  ),
  "",
  paste0("> ", conclusions_replacement),
  "",
  "## Entropy validation note for author review",
  "",
  paste0("> ", entropy_limit_text)
)
atomic_write_lines(
  replacement_lines,
  file.path(output_root, "nominal_sensitivity_manuscript_replacements.md")
)

historical_ci <- c(
  top1_fractional = "0.617-0.688",
  mrr = "0.705-0.760",
  connectivity_block_p_at_1 = "0.812-0.855"
)
primary_number_rows <- do.call(rbind, lapply(METHODS, function(method) {
  old <- current_comparison[current_comparison$method == method, , drop = FALSE]
  new <- common_7000[common_7000$method == method, , drop = FALSE]
  do.call(rbind, lapply(names(metric_labels), function(metric) {
    data.frame(
      method = method,
      metric = metric_labels[[metric]],
      historical_hybrid_point = old[[paste0("historical_", metric)]],
      corrected_common_7000_point = new[[metric]],
      delta = new[[metric]] - old[[paste0("historical_", metric)]],
      stringsAsFactors = FALSE
    )
  }))
}))
format_number_row <- function(row) {
  paste0(
    "| ", row$method, " | ", row$metric,
    " | ", sprintf("%.6f", row$historical_hybrid_point),
    " | ", sprintf("%.6f", row$corrected_common_7000_point),
    " | ", sprintf("%+.6f", row$delta), " |"
  )
}
number_table_lines <- c(
  paste(
    "| method | metric | historical hybrid point | corrected common-7,000",
    "point | corrected minus historical |"
  ),
  "|---|---|---:|---:|---:|",
  vapply(seq_len(nrow(primary_number_rows)), function(i) {
    format_number_row(primary_number_rows[i, , drop = FALSE])
  }, character(1))
)
number_replacement_lines <- c(
  "# Current nominal numbers requiring replacement",
  "",
  paste(
    "The current manuscript and nominal panel of Figure 2 use the historical",
    "hybrid configuration (10 ppm centroiding; 7,000 ppm hard matching and",
    "ppmWass base cost). Those values are not the corrected common-7,000 ppm",
    "closure values."
  ),
  "",
  "## Explicit prose replacements",
  "",
  paste0(
    "- Historical `ppm_wasserstein` Top-1 0.653 (95% CI ",
    historical_ci[["top1_fractional"]], ") -> corrected common-7,000 point ",
    sprintf("%.6f", ppm_7000$top1_fractional), "."
  ),
  "",
  paste0(
    "- Historical `ppm_wasserstein` MRR 0.733 (95% CI ",
    historical_ci[["mrr"]], ") -> corrected common-7,000 point ",
    sprintf("%.6f", ppm_7000$mrr), "."
  ),
  "",
  paste0(
    "- Historical `ppm_wasserstein` P@1 0.834 (95% CI ",
    historical_ci[["connectivity_block_p_at_1"]],
    ") -> corrected common-7,000 point ",
    sprintf("%.6f", ppm_7000$connectivity_block_p_at_1), "."
  ),
  "",
  paste0("- Historical best-method statement -> ", best_common_sentence),
  "",
  paste(
    "- The Abstract statement that Hellinger was highest for all three",
    "metrics must be replaced by the outcome-specific Abstract text in",
    "`nominal_sensitivity_manuscript_replacements.md`."
  ),
  "",
  paste(
    "- The Methods statements that all peaks were centroided within 10 ppm",
    "and that the nominal comparison used 7,000 ppm only for hard matching",
    "and base cost must be replaced by the common-setting design text."
  ),
  "",
  "## Figure 2 / table point values",
  "",
  number_table_lines,
  "",
  "## Confidence-interval handling",
  "",
  paste(
    "The historical nominal confidence intervals target the hybrid",
    "10/7,000 ppm configuration. They are invalid for the corrected",
    "common-7,000 ppm reconstruction and must not be copied, relabeled, or",
    "plotted as its intervals."
  ),
  "",
  if (configuration_dependent) {
    paste0(
      "The configuration-dependent branch permits only the selected ",
      "20,000-replicate cluster bootstrap at ", bootstrap_setting,
      " ppm; author-facing interval language remains interim until it completes."
    )
  } else {
    paste(
      "The stable branch prohibits an additional cluster bootstrap. The",
      "corrected common-setting nominal results and the four-setting SI",
      "sensitivity must therefore be presented as point estimates without",
      "reusing the historical intervals."
    )
  },
  "",
  "No manuscript or figure source file was edited by this script."
)
atomic_write_lines(
  number_replacement_lines,
  file.path(output_root, "nominal_sensitivity_current_number_replacements.md")
)

decision_status <- data.frame(
  decision = decision,
  threshold = THRESHOLD,
  configuration_dependent = configuration_dependent,
  bootstrap_required = configuration_dependent,
  bootstrap_setting_ppm = bootstrap_setting,
  bootstrap_replicates = if (configuration_dependent) 20000L else 0L,
  point_estimate_finalization_terminal = !configuration_dependent,
  stringsAsFactors = FALSE
)
atomic_write_csv(
  decision_status,
  file.path(output_root, "nominal_sensitivity_decision_status.csv")
)

atomic_write_lines(
  paste(c(file.path(R.home("bin"), "Rscript"), commandArgs()), collapse = " "),
  file.path(output_root, "provenance", "finalize_command.txt")
)
atomic_write_lines(
  capture.output(sessionInfo()),
  file.path(output_root, "provenance", "finalize_sessionInfo.txt")
)
git_status_after <- system2(
  "git", c("-C", repo_dir, "status", "--porcelain"), stdout = TRUE
)
atomic_write_lines(
  if (length(git_status_after)) git_status_after else "<clean>",
  file.path(output_root, "provenance", "finalize_package_git_status_after.txt")
)
if (length(git_status_after)) fail("Package tree became dirty during finalization")

if (configuration_dependent) {
  atomic_write_lines(
    c(
      "BOOTSTRAP_REQUIRED",
      paste0("selected_setting_ppm=", bootstrap_setting),
      "replicates=20000",
      "selection=max_ordinal_rank_displacement_then_max_absolute_margin_change",
      "No other setting may be bootstrapped."
    ),
    file.path(output_root, "validation", "BOOTSTRAP_REQUIRED.txt")
  )
  atomic_write_lines(
    c(
      "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP",
      "decision=configuration-dependent",
      paste0("selected_setting_ppm=", bootstrap_setting),
      "This is not terminal completion."
    ),
    file.path(
      output_root, "validation",
      "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP.txt"
    )
  )
} else {
  atomic_write_lines(
    c(
      "BOOTSTRAP_NOT_RUN",
      "decision=stable",
      "replicates=0",
      "No additional setting or cluster bootstrap is permitted."
    ),
    file.path(output_root, "validation", "BOOTSTRAP_NOT_RUN_STABLE.txt")
  )
  atomic_write_lines(
    c(
      "FINALIZATION_COMPLETE_STABLE",
      "decision=stable",
      "bootstrap_required=FALSE",
      "The corrected common-7000 row is the main nominal point-estimate row."
    ),
    file.path(
      output_root, "validation", "FINALIZATION_COMPLETE_STABLE.txt"
    )
  )
}
atomic_write_lines(
  c(
    "POINT_ESTIMATE_DECISION_COMPLETE",
    paste0("decision=", decision),
    paste0("bootstrap_required=", toupper(as.character(configuration_dependent))),
    paste0(
      "bootstrap_setting_ppm=",
      if (configuration_dependent) bootstrap_setting else "NA"
    ),
    "All branch-specific markers were written before this authoritative marker."
  ),
  point_decision_complete
)

message(
  "Finalized nominal sensitivity point estimates; decision=", decision,
  if (configuration_dependent) paste0(
    "; awaiting bootstrap at ", bootstrap_setting, " ppm"
  ) else "; stable branch is terminal"
)
}

main()
