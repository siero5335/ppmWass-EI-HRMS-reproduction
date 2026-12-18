#!/usr/bin/env Rscript

# Conditional inference for the nominal-setting closure analysis. This script
# is intentionally incapable of bootstrapping more than the one setting named
# by the point-estimate finalizer's BOOTSTRAP_REQUIRED marker.

# Keep locks and log sinks scoped to this invocation, including errors.
main <- function() {
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(name, default = NULL) {
  prefix <- paste0("--", name, "=")
  hit <- args[startsWith(args, prefix)]
  if (!length(hit)) return(default)
  substring(hit[[1L]], nchar(prefix) + 1L)
}
required_arg <- function(name) {
  value <- get_arg(name)
  if (is.null(value) || !nzchar(value)) {
    stop("Missing required argument --", name, "=...", call. = FALSE)
  }
  value
}

EXPECTED_COMMIT <- "c17d44d10ef37f233fde847a2a0ddfad5afabe28"
# The public tag v0.0.3 (commit 5ff9bb0) has the same file tree as the
# archived commit above, so the package is checked by its tree.
EXPECTED_TREE <- "4972883c9fd8e3bf952d22fa0825a38c03eb8ca2"
ALLOWED_SETTINGS <- c(1, 2500, 5000, 7000)
ALLOWED_SELECTED_SETTINGS <- c(1, 2500, 5000)
METHODS <- c(
  "ppm_wasserstein", "composite", "entropy_weighted",
  "entropy_unweighted", "cosine", "weighted_cosine", "hellinger"
)
COMPARATORS <- setdiff(METHODS, "ppm_wasserstein")
BOOTSTRAP_REPLICATES <- 20000L
BOOTSTRAP_SEED <- 20260430L
DATASET <- "NIST2020_WILEY_NOMINAL"

bundle_root <- normalizePath(required_arg("bundle-root"), mustWork = TRUE)
output_root <- normalizePath(required_arg("output-root"), mustWork = TRUE)
repo_dir <- normalizePath(file.path(bundle_root, "code", "ppmWass"), mustWork = TRUE)
preparation_root <- normalizePath(
  file.path(output_root, "scoped_preparation"), mustWork = TRUE
)
validation_dir <- file.path(output_root, "validation")
provenance_dir <- file.path(output_root, "provenance")
logs_dir <- file.path(output_root, "logs")
dir.create(validation_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(provenance_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)

fail <- function(...) stop(..., call. = FALSE)
if (!requireNamespace("digest", quietly = TRUE)) fail("digest is required")
sha256_file <- function(path) digest::digest(file = path, algo = "sha256")
atomic_write_lines <- function(lines, path) {
  temporary <- tempfile(pattern = ".partial_", tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  writeLines(lines, temporary, useBytes = TRUE)
  if (!file.rename(temporary, path)) fail("Could not atomically write ", path)
  invisible(path)
}
atomic_write_csv <- function(object, path) {
  temporary <- tempfile(pattern = ".partial_", tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  utils::write.csv(object, temporary, row.names = FALSE, na = "")
  if (!file.rename(temporary, path)) fail("Could not atomically write ", path)
  invisible(path)
}
git_output <- function(arguments) {
  suppressWarnings(system2(
    "git", c("-C", repo_dir, arguments), stdout = TRUE, stderr = TRUE
  ))
}
parse_marker_value <- function(lines, key) {
  prefix <- paste0(key, "=")
  hit <- lines[startsWith(lines, prefix)]
  if (length(hit) != 1L) fail("Marker must contain exactly one ", key, " entry")
  substring(hit[[1L]], nchar(prefix) + 1L)
}

required_marker <- file.path(validation_dir, "BOOTSTRAP_REQUIRED.txt")
stable_marker <- file.path(validation_dir, "BOOTSTRAP_NOT_RUN_STABLE.txt")
complete_marker <- file.path(validation_dir, "BOOTSTRAP_COMPLETED.txt")
awaiting_marker <- file.path(
  validation_dir, "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP.txt"
)
configuration_final_marker <- file.path(
  validation_dir, "FINALIZATION_COMPLETE_CONFIGURATION_DEPENDENT.txt"
)
point_decision_marker <- file.path(
  validation_dir, "POINT_ESTIMATE_DECISION_COMPLETE.txt"
)
result_path <- file.path(
  output_root, "nominal_sensitivity_selected_cluster_bootstrap.csv"
)
addendum_path <- file.path(
  output_root, "nominal_sensitivity_selected_cluster_bootstrap.md"
)
if (!file.exists(required_marker)) {
  fail("BOOTSTRAP_REQUIRED.txt is absent; conditional bootstrap is forbidden")
}
if (file.exists(stable_marker)) {
  fail("Stable marker and bootstrap-required marker cannot coexist")
}
if (!file.exists(awaiting_marker)) {
  fail("Point-estimate finalization is not marked as awaiting bootstrap")
}
if (!file.exists(point_decision_marker)) {
  fail("Authoritative point-estimate decision marker is absent")
}
if (file.exists(complete_marker) || file.exists(result_path) ||
    file.exists(addendum_path) || file.exists(configuration_final_marker)) {
  fail("Bootstrap output already exists; refusing to overwrite it")
}
marker_lines <- readLines(required_marker, warn = FALSE)
if (!length(marker_lines) ||
    !identical(marker_lines[[1L]], "BOOTSTRAP_REQUIRED")) {
  fail("Invalid BOOTSTRAP_REQUIRED marker header")
}
selected_setting <- suppressWarnings(as.numeric(
  parse_marker_value(marker_lines, "selected_setting_ppm")
))
marker_replicates <- suppressWarnings(as.integer(
  parse_marker_value(marker_lines, "replicates")
))
if (length(selected_setting) != 1L || !is.finite(selected_setting) ||
    !selected_setting %in% ALLOWED_SELECTED_SETTINGS) {
  fail("Marker selected_setting_ppm must be one of 1, 2500, or 5000 ppm")
}
if (!identical(marker_replicates, BOOTSTRAP_REPLICATES)) {
  fail("Marker must prescribe exactly 20,000 replicates")
}
if (!identical(
  parse_marker_value(marker_lines, "selection"),
  "max_ordinal_rank_displacement_then_max_absolute_margin_change"
)) {
  fail("BOOTSTRAP_REQUIRED marker has an unexpected setting-selection rule")
}

# All independently written point-decision records must agree before any
# resampling begins. This prevents a stale or manually altered marker from
# selecting an analysis that the prespecified lexicographic rule did not.
point_decision_lines <- readLines(point_decision_marker, warn = FALSE)
if (!length(point_decision_lines) ||
    !identical(point_decision_lines[[1L]],
               "POINT_ESTIMATE_DECISION_COMPLETE") ||
    !identical(
      parse_marker_value(point_decision_lines, "decision"),
      "configuration-dependent"
    ) ||
    !identical(
      parse_marker_value(point_decision_lines, "bootstrap_required"), "TRUE"
    ) ||
    !identical(
      suppressWarnings(as.numeric(parse_marker_value(
        point_decision_lines, "bootstrap_setting_ppm"
      ))),
      as.numeric(selected_setting)
    )) {
  fail("Authoritative point-estimate decision marker disagrees with bootstrap marker")
}
awaiting_lines <- readLines(awaiting_marker, warn = FALSE)
if (!length(awaiting_lines) ||
    !identical(awaiting_lines[[1L]],
               "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP") ||
    !identical(
      parse_marker_value(awaiting_lines, "decision"),
      "configuration-dependent"
    ) ||
    !identical(
      suppressWarnings(as.numeric(parse_marker_value(
        awaiting_lines, "selected_setting_ppm"
      ))),
      as.numeric(selected_setting)
    )) {
  fail("Awaiting-bootstrap marker disagrees with bootstrap marker")
}

lock_dir <- file.path(validation_dir, "BOOTSTRAP_LOCK")
if (!dir.create(lock_dir, showWarnings = FALSE)) {
  fail("Bootstrap is already running or a stale lock is present")
}
on.exit(unlink(lock_dir, recursive = TRUE, force = TRUE), add = TRUE)

commit_before <- trimws(git_output(c("rev-parse", "HEAD"))[[1L]])
status_before <- git_output(c("status", "--porcelain"))
tree_before <- trimws(git_output(c("rev-parse", "HEAD^{tree}"))[[1L]])
if (!identical(tree_before, EXPECTED_TREE)) fail("Package tree mismatch")
if (length(status_before)) fail("Package tree must be clean before bootstrap")

per_query_path <- file.path(output_root, "nominal_sensitivity_per_query.csv")
summary_path <- file.path(output_root, "nominal_sensitivity_summary.csv")
decision_path <- file.path(output_root, "nominal_sensitivity_decision_metrics.csv")
decision_markdown_path <- file.path(output_root, "nominal_sensitivity_decision.md")
decision_status_path <- file.path(
  output_root, "nominal_sensitivity_decision_status.csv"
)
selection_path <- file.path(
  output_root, "nominal_sensitivity_bootstrap_setting_selection.csv"
)
manuscript_replacements_path <- file.path(
  output_root, "nominal_sensitivity_manuscript_replacements.md"
)
number_replacements_path <- file.path(
  output_root, "nominal_sensitivity_current_number_replacements.md"
)
ledger_path <- file.path(
  preparation_root, "provenance", "fixed_record_population.csv"
)
stats_helper <- normalizePath(
  file.path(
    repo_dir, "inst", "scripts", "lib",
    "publication_retrieval_statistics.R"
  ),
  mustWork = TRUE
)
needed_inputs <- c(
  per_query_path, summary_path, decision_path, decision_markdown_path,
  decision_status_path, selection_path, manuscript_replacements_path,
  number_replacements_path, ledger_path, stats_helper
)
missing_inputs <- needed_inputs[!file.exists(needed_inputs)]
if (length(missing_inputs)) {
  fail("Missing bootstrap input(s): ", paste(missing_inputs, collapse = ", "))
}

per_query <- utils::read.csv(
  per_query_path, stringsAsFactors = FALSE, check.names = FALSE
)
summary <- utils::read.csv(
  summary_path, stringsAsFactors = FALSE, check.names = FALSE
)
decision_metrics <- utils::read.csv(
  decision_path, stringsAsFactors = FALSE, check.names = FALSE
)
decision_status_initial <- utils::read.csv(
  decision_status_path, stringsAsFactors = FALSE, check.names = FALSE
)
selection <- utils::read.csv(
  selection_path, stringsAsFactors = FALSE, check.names = FALSE
)
ledger <- utils::read.csv(
  ledger_path, stringsAsFactors = FALSE, check.names = FALSE
)
required_per_query_columns <- c(
  "dataset", "setting_ppm", "method", "query_id", "inchikey",
  "inchikey_prefix", "top1_fractional", "rr_fractional",
  "p_at_1_fractional"
)
if (!all(required_per_query_columns %in% names(per_query))) {
  fail("Aggregate per-query file lacks required columns")
}
required_summary_columns <- c(
  "setting_ppm", "method", "top1_fractional", "mrr",
  "connectivity_block_p_at_1"
)
if (!all(required_summary_columns %in% names(summary))) {
  fail("Aggregate summary lacks required columns")
}
if (!all(c(
  "record_id", "inchikey", "connectivity_prefix",
  "is_full_inchikey_query", "is_connectivity_block_query"
) %in% names(ledger))) {
  fail("Fixed-population ledger lacks required columns")
}

expected_query_ids <- as.character(ledger$record_id[
  ledger$is_full_inchikey_query | ledger$is_connectivity_block_query
])
if (length(expected_query_ids) != 1689L || anyDuplicated(expected_query_ids)) {
  fail("Fixed ledger does not define exactly 1,689 unique retrieval queries")
}
expected_rows <- length(ALLOWED_SETTINGS) * length(METHODS) *
  length(expected_query_ids)
keys <- paste(
  per_query$setting_ppm, per_query$method, per_query$query_id, sep = "\r"
)
if (nrow(per_query) != expected_rows || anyDuplicated(keys) ||
    !setequal(unique(per_query$setting_ppm), ALLOWED_SETTINGS) ||
    !setequal(unique(per_query$method), METHODS)) {
  fail("Per-query input is not exactly 4 settings x 7 methods x 1,689 queries")
}
for (setting in ALLOWED_SETTINGS) {
  for (method in METHODS) {
    ids <- as.character(per_query$query_id[
      per_query$setting_ppm == setting & per_query$method == method
    ])
    if (length(ids) != length(expected_query_ids) ||
        !setequal(ids, expected_query_ids)) {
      fail("Query population mismatch for ", setting, " ppm / ", method)
    }
  }
}

selected <- per_query[per_query$setting_ppm == selected_setting, , drop = FALSE]
ledger_index <- match(selected$query_id, ledger$record_id)
if (anyNA(ledger_index) ||
    !identical(
      as.character(selected$inchikey), as.character(ledger$inchikey[ledger_index])
    ) ||
    !identical(
      as.character(selected$inchikey_prefix),
      as.character(ledger$connectivity_prefix[ledger_index])
    ) ||
    !all(selected$dataset == DATASET)) {
  fail("Selected-setting query identity or cluster labels differ from ledger")
}

selected_summary <- summary[
  summary$setting_ppm == selected_setting, , drop = FALSE
]
if (nrow(selected_summary) != length(METHODS) ||
    anyDuplicated(selected_summary$method) ||
    !setequal(selected_summary$method, METHODS)) {
  fail("Selected setting does not contain exactly the seven summary methods")
}
if (nrow(decision_metrics) != 12L ||
    !selected_setting %in% decision_metrics$setting_ppm) {
  fail("Decision metrics do not support the selected setting")
}
required_status_columns <- c(
  "decision", "configuration_dependent", "bootstrap_required",
  "bootstrap_setting_ppm", "bootstrap_replicates",
  "point_estimate_finalization_terminal"
)
if (nrow(decision_status_initial) != 1L ||
    !all(required_status_columns %in% names(decision_status_initial)) ||
    !identical(
      as.character(decision_status_initial$decision),
      "configuration-dependent"
    ) ||
    !isTRUE(decision_status_initial$configuration_dependent[[1L]]) ||
    !isTRUE(decision_status_initial$bootstrap_required[[1L]]) ||
    !identical(
      suppressWarnings(as.numeric(
        decision_status_initial$bootstrap_setting_ppm[[1L]]
      )),
      as.numeric(selected_setting)
    ) ||
    !identical(
      suppressWarnings(as.integer(
        decision_status_initial$bootstrap_replicates[[1L]]
      )),
      BOOTSTRAP_REPLICATES
    ) ||
    !identical(
      decision_status_initial$point_estimate_finalization_terminal[[1L]],
      FALSE
    )) {
  fail("Decision-status row is not the expected nonterminal bootstrap branch")
}
required_decision_selection_columns <- c(
  "setting_ppm", "metric", "ordinal_rank_displacement_from_common_7000",
  "absolute_margin_change_from_common_7000"
)
required_selection_columns <- c(
  "setting_ppm", "max_ordinal_rank_displacement",
  "max_absolute_margin_change"
)
if (!all(required_decision_selection_columns %in% names(decision_metrics)) ||
    !all(required_selection_columns %in% names(selection)) ||
    nrow(decision_metrics) != 12L ||
    anyDuplicated(decision_metrics[, c("setting_ppm", "metric")]) ||
    !setequal(decision_metrics$setting_ppm, ALLOWED_SETTINGS) ||
    nrow(selection) != 3L || anyDuplicated(selection$setting_ppm) ||
    !setequal(selection$setting_ppm, ALLOWED_SELECTED_SETTINGS)) {
  fail("Bootstrap-setting selection inputs do not have the exact fixed key sets")
}
for (column in setdiff(required_decision_selection_columns, "metric")) {
  decision_metrics[[column]] <- suppressWarnings(as.numeric(
    decision_metrics[[column]]
  ))
}
if (any(!is.finite(as.matrix(decision_metrics[, setdiff(
  required_decision_selection_columns, "metric"
), drop = FALSE])))) {
  fail("Decision metrics used for setting selection must be finite numeric values")
}
reproduced_selection <- do.call(rbind, lapply(
  ALLOWED_SELECTED_SETTINGS,
  function(setting) {
    rows <- decision_metrics[
      decision_metrics$setting_ppm == setting, , drop = FALSE
    ]
    data.frame(
      setting_ppm = setting,
      max_ordinal_rank_displacement = max(
        rows$ordinal_rank_displacement_from_common_7000
      ),
      max_absolute_margin_change = max(
        rows$absolute_margin_change_from_common_7000
      ),
      stringsAsFactors = FALSE
    )
  }
))
reproduced_selection <- reproduced_selection[order(
  -reproduced_selection$max_ordinal_rank_displacement,
  -reproduced_selection$max_absolute_margin_change,
  reproduced_selection$setting_ppm
), , drop = FALSE]
rownames(reproduced_selection) <- NULL
selection_numeric <- selection
for (column in required_selection_columns) {
  selection_numeric[[column]] <- suppressWarnings(as.numeric(
    selection_numeric[[column]]
  ))
}
selection_pass <- identical(
  selection_numeric$setting_ppm, reproduced_selection$setting_ppm
) && all(abs(
  selection_numeric$max_ordinal_rank_displacement -
    reproduced_selection$max_ordinal_rank_displacement
) <= 1e-15) && all(abs(
  selection_numeric$max_absolute_margin_change -
    reproduced_selection$max_absolute_margin_change
) <= 1e-15)
if (!isTRUE(selection_pass) ||
    reproduced_selection$setting_ppm[[1L]] != selected_setting) {
  fail("Selected setting does not reproduce the prespecified lexicographic rule")
}

helper_environment <- new.env(parent = globalenv())
source(stats_helper, local = helper_environment)
paired_bootstrap <- get(
  "paired_cluster_bootstrap_difference",
  envir = helper_environment,
  inherits = FALSE
)
RNGkind("L'Ecuyer-CMRG")

specifications <- data.frame(
  metric = c("top1", "mrr", "p_at_1"),
  value_col = c("top1_fractional", "rr_fractional", "p_at_1_fractional"),
  summary_col = c(
    "top1_fractional", "mrr", "connectivity_block_p_at_1"
  ),
  cluster_col = c("inchikey", "inchikey", "inchikey_prefix"),
  cluster_unit = c("full_inchikey", "full_inchikey", "inchikey_prefix_14"),
  expected_queries = c(1535L, 1535L, 1689L),
  stringsAsFactors = FALSE
)

started <- Sys.time()
rows <- vector("list", length(COMPARATORS) * nrow(specifications))
row_index <- 0L
for (comparator in COMPARATORS) {
  reference_data <- selected[
    selected$method == "ppm_wasserstein", , drop = FALSE
  ]
  comparator_data <- selected[selected$method == comparator, , drop = FALSE]
  if (nrow(reference_data) != length(expected_query_ids) ||
      nrow(comparator_data) != length(expected_query_ids)) {
    fail("Missing selected-setting rows for comparator ", comparator)
  }
  for (spec_index in seq_len(nrow(specifications))) {
    row_index <- row_index + 1L
    spec <- specifications[spec_index, , drop = FALSE]
    seed <- BOOTSTRAP_SEED + 700000L + row_index
    difference <- paired_bootstrap(
      reference_data,
      comparator_data,
      value_col = spec$value_col[[1L]],
      cluster_col = spec$cluster_col[[1L]],
      R = BOOTSTRAP_REPLICATES,
      seed = seed
    )
    expected_difference <-
      mean(reference_data[[spec$value_col]][
        is.finite(reference_data[[spec$value_col]])
      ]) -
      mean(comparator_data[[spec$value_col]][
        is.finite(comparator_data[[spec$value_col]])
      ])
    other_values <- selected_summary[[spec$summary_col]][
      selected_summary$method != "ppm_wasserstein"
    ]
    comparator_value <- selected_summary[[spec$summary_col]][
      selected_summary$method == comparator
    ]
    is_best <- length(comparator_value) == 1L &&
      abs(comparator_value - max(other_values)) <= 1e-15
    if (!is.finite(difference[["estimate"]]) ||
        !is.finite(difference[["ci_low"]]) ||
        !is.finite(difference[["ci_high"]]) ||
        abs(difference[["estimate"]] - expected_difference) > 1e-12 ||
        as.integer(difference[["n_queries"]]) != spec$expected_queries[[1L]] ||
        difference[["ci_low"]] > difference[["ci_high"]]) {
      fail("Bootstrap validation failed for ", comparator, " / ", spec$metric)
    }
    rows[[row_index]] <- data.frame(
      dataset = DATASET,
      setting_ppm = selected_setting,
      reference = "ppm_wasserstein",
      comparator = comparator,
      metric = spec$metric,
      tie_policy = "fractional_expected",
      difference_reference_minus_comparator = difference[["estimate"]],
      ci_low = difference[["ci_low"]],
      ci_high = difference[["ci_high"]],
      n_queries = as.integer(difference[["n_queries"]]),
      n_clusters = as.integer(difference[["n_clusters"]]),
      bootstrap_replicates = BOOTSTRAP_REPLICATES,
      seed = seed,
      cluster_unit = spec$cluster_unit,
      best_point_comparator_for_metric = is_best,
      interval_interpretation = if (difference[["ci_low"]] > 0) {
        "ppmWass_higher"
      } else if (difference[["ci_high"]] < 0) {
        "ppmWass_lower"
      } else {
        "interval_includes_zero"
      },
      analysis_level = "paired_cluster",
      status = "conditional_followup",
      inference_method = "paired_cluster_bootstrap",
      estimand = paste0(
        "query_weighted_mean_paired_difference_ppmWass_minus_comparator_",
        "conditional_on_fixed_candidate_library; clusters_resampled_with_",
        "replacement_by_", spec$cluster_unit
      ),
      stringsAsFactors = FALSE
    )
  }
}
results <- do.call(rbind, rows)
rownames(results) <- NULL
if (nrow(results) != 18L ||
    anyDuplicated(paste(results$comparator, results$metric, sep = "\r")) ||
    !setequal(results$comparator, COMPARATORS) ||
    !setequal(results$metric, specifications$metric) ||
    !all(results$setting_ppm == selected_setting) ||
    !all(results$bootstrap_replicates == BOOTSTRAP_REPLICATES)) {
  fail("Bootstrap result is not exactly 6 comparators x 3 metrics")
}
elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))

effective <- data.frame(
  parameter = c(
    "package_commit", "selected_setting_ppm", "bootstrap_replicates",
    "bootstrap_seed_base", "reference", "comparators", "metrics",
    "top1_cluster_unit", "mrr_cluster_unit", "p_at_1_cluster_unit",
    "per_query_sha256", "summary_sha256", "decision_metrics_sha256",
    "decision_status_before_sha256", "setting_selection_sha256",
    "fixed_ledger_sha256", "statistics_helper_sha256",
    "bootstrap_script_sha256"
  ),
  value = as.character(c(
    EXPECTED_COMMIT, selected_setting, BOOTSTRAP_REPLICATES,
    BOOTSTRAP_SEED, "ppm_wasserstein", paste(COMPARATORS, collapse = ","),
    "top1,mrr,p_at_1", "full_inchikey", "full_inchikey",
    "inchikey_prefix_14", sha256_file(per_query_path),
    sha256_file(summary_path), sha256_file(decision_path),
    sha256_file(decision_status_path), sha256_file(selection_path),
    sha256_file(ledger_path), sha256_file(stats_helper),
    sha256_file(file.path(
      output_root, "commands", "run_nominal_sensitivity_bootstrap.R"
    ))
  )),
  stringsAsFactors = FALSE
)

atomic_write_csv(results, result_path)
atomic_write_csv(
  effective,
  file.path(provenance_dir, "bootstrap_effective_parameters.csv")
)
command_text <- paste(
  c(file.path(R.home("bin"), "Rscript"), commandArgs()), collapse = " "
)
atomic_write_lines(
  command_text, file.path(provenance_dir, "bootstrap_command.txt")
)
atomic_write_lines(
  commit_before, file.path(provenance_dir, "bootstrap_git_commit.txt")
)
atomic_write_lines(
  "<clean>", file.path(provenance_dir, "bootstrap_git_status_before.txt")
)
atomic_write_lines(
  capture.output(sessionInfo()),
  file.path(provenance_dir, "bootstrap_sessionInfo.txt")
)

format_result <- function(row) paste0(
  "| ", row$metric, " | ", row$comparator, " | ",
  sprintf("%.6f", row$difference_reference_minus_comparator), " | ",
  sprintf("%.6f", row$ci_low), " | ", sprintf("%.6f", row$ci_high),
  " | ", row$n_queries, " | ", row$n_clusters, " |"
)
addendum <- c(
  "# Conditional nominal-setting cluster bootstrap",
  "",
  paste0("Selected setting: **", selected_setting, " ppm**."),
  "",
  paste(
    "This is the only inferential follow-up permitted by the prespecified",
    "configuration-dependent branch. Each paired comparison used exactly",
    "20,000 connectivity-cluster resamples: full InChIKey clusters for",
    "Top-1/MRR and 14-character connectivity blocks for P@1."
  ),
  "",
  "| metric | comparator | ppmWass minus comparator | 95% CI low | 95% CI high | queries | clusters |",
  "|---|---|---:|---:|---:|---:|---:|",
  vapply(seq_len(nrow(results)), function(i) format_result(results[i, ]), ""),
  "",
  paste(
    "These intervals characterize the single selected sensitivity setting",
    "and do not select it as a new primary setting. No additional setting,",
    "bootstrap, or parameter grid was run."
  )
)
atomic_write_lines(addendum, addendum_path)

# Convert the point-estimate finalizer's deliberately interim author-facing
# outputs into terminal, bootstrap-aware outputs. The decision itself remains
# configuration-dependent and no selected setting is promoted to primary.
best_rows <- results[results$best_point_comparator_for_metric, , drop = FALSE]
best_rows <- best_rows[order(match(best_rows$metric, c("top1", "mrr", "p_at_1")),
                             best_rows$comparator), , drop = FALSE]
bootstrap_sentences <- vapply(seq_len(nrow(best_rows)), function(i) {
  row <- best_rows[i, , drop = FALSE]
  paste0(
    row$metric, " versus ", row$comparator, ": ppmWass minus comparator = ",
    sprintf("%.6f", row$difference_reference_minus_comparator),
    " (95% cluster-bootstrap CI ", sprintf("%.6f", row$ci_low), " to ",
    sprintf("%.6f", row$ci_high), ")"
  )
}, character(1))
bootstrap_result_sentence <- paste0(
  "At the prespecified selected ", selected_setting,
  " ppm setting, the 20,000-replicate paired cluster-bootstrap comparisons ",
  "against the best point-estimate comparator(s) were ",
  paste(bootstrap_sentences, collapse = "; "),
  ". These conditional intervals do not promote the selected setting to a ",
  "new primary analysis, and no additional setting or bootstrap was run."
)
replace_exact_once <- function(lines, old, replacement, label) {
  text <- paste(lines, collapse = "\n")
  locations <- gregexpr(old, text, fixed = TRUE)[[1L]]
  count <- if (identical(locations[[1L]], -1L)) 0L else length(locations)
  if (count != 1L) fail(label, " expected exactly one interim phrase, found ", count)
  strsplit(sub(old, replacement, text, fixed = TRUE), "\n", fixed = TRUE)[[1L]]
}

decision_markdown <- readLines(decision_markdown_path, warn = FALSE)
decision_markdown <- replace_exact_once(
  decision_markdown,
  paste0(
    "This point-estimate finalization is interim and is not a terminal ",
    "completion marker."
  ),
  paste0(
    "The single prespecified 20,000-replicate paired cluster bootstrap at ",
    selected_setting, " ppm has now been completed. No favorable setting is ",
    "promoted to a new primary analysis, and no further setting or bootstrap ",
    "is permitted."
  ),
  "Decision markdown"
)
decision_markdown <- c(
  decision_markdown,
  "",
  "## Conditional bootstrap completion",
  "",
  bootstrap_result_sentence,
  "",
  "Full paired results are in `nominal_sensitivity_selected_cluster_bootstrap.csv`."
)
atomic_write_lines(decision_markdown, decision_markdown_path)

manuscript_replacements <- readLines(
  manuscript_replacements_path, warn = FALSE
)
status_index <- grep("^Status: \\*\\*Interim:", manuscript_replacements)
if (length(status_index) != 1L) {
  fail("Manuscript replacements lack one interim status line")
}
manuscript_replacements[[status_index]] <- paste0(
  "Status: **Final for author review under the configuration-dependent ",
  "branch after the single permitted bootstrap.**"
)
manuscript_replacements <- replace_exact_once(
  manuscript_replacements,
  "This replacement is interim until the selected bootstrap is complete.",
  bootstrap_result_sentence,
  "Manuscript Results replacement"
)
atomic_write_lines(manuscript_replacements, manuscript_replacements_path)

number_replacements <- readLines(number_replacements_path, warn = FALSE)
number_replacements <- replace_exact_once(
  number_replacements,
  "author-facing interval language remains interim until it completes.",
  paste0(
    "the selected bootstrap is now complete. Its paired intervals are ",
    "reported in `nominal_sensitivity_selected_cluster_bootstrap.csv`; no ",
    "other setting or bootstrap was run."
  ),
  "Current-number replacement inventory"
)
atomic_write_lines(number_replacements, number_replacements_path)

decision_status <- decision_status_initial
if (nrow(decision_status) != 1L ||
    !identical(as.character(decision_status$decision),
               "configuration-dependent")) {
  fail("Decision status is not the expected configuration-dependent row")
}
decision_status$bootstrap_completed <- TRUE
decision_status$bootstrap_result_file <- basename(result_path)
decision_status$point_estimate_finalization_terminal <- TRUE
atomic_write_csv(decision_status, decision_status_path)

commit_after <- trimws(git_output(c("rev-parse", "HEAD"))[[1L]])
status_after <- git_output(c("status", "--porcelain"))
atomic_write_lines(
  if (length(status_after)) status_after else "<clean>",
  file.path(provenance_dir, "bootstrap_git_status_after.txt")
)
if (!identical(commit_after, commit_before) || length(status_after)) {
  fail("Package tree changed during bootstrap")
}
log_path <- file.path(logs_dir, "bootstrap_selected_setting.log")
atomic_write_lines(
  c(
    "Conditional paired cluster bootstrap completed.",
    paste0("setting_ppm=", selected_setting),
    paste0("comparisons=", nrow(results)),
    paste0("replicates_per_comparison=", BOOTSTRAP_REPLICATES),
    paste0("elapsed_seconds=", format(elapsed, digits = 12)),
    paste0("completed_at_utc=", format(Sys.time(), tz = "UTC", usetz = TRUE))
  ),
  log_path
)

archived_awaiting_marker <- file.path(
  provenance_dir, "POINT_ESTIMATES_FINALIZED_AWAITING_BOOTSTRAP.original.txt"
)
if (file.exists(archived_awaiting_marker)) {
  fail("Archived awaiting-bootstrap marker already exists")
}
if (!file.rename(awaiting_marker, archived_awaiting_marker)) {
  fail("Could not archive the consumed awaiting-bootstrap marker")
}

output_files <- c(
  result_path,
  addendum_path,
  decision_markdown_path,
  decision_status_path,
  manuscript_replacements_path,
  number_replacements_path,
  archived_awaiting_marker,
  file.path(provenance_dir, c(
    "bootstrap_effective_parameters.csv", "bootstrap_command.txt",
    "bootstrap_git_commit.txt", "bootstrap_git_status_before.txt",
    "bootstrap_sessionInfo.txt", "bootstrap_git_status_after.txt"
  )),
  log_path
)
bootstrap_checksums <- data.frame(
  relative_path = substring(output_files, nchar(output_root) + 2L),
  bytes = as.numeric(file.info(output_files)$size),
  sha256 = vapply(output_files, sha256_file, character(1)),
  stringsAsFactors = FALSE
)
bootstrap_checksums <- bootstrap_checksums[
  order(bootstrap_checksums$relative_path), , drop = FALSE
]
checksum_path <- file.path(provenance_dir, "bootstrap_output_checksums.csv")
atomic_write_csv(bootstrap_checksums, checksum_path)

atomic_write_lines(
  c(
    "BOOTSTRAP_COMPLETED",
    paste0("selected_setting_ppm=", selected_setting),
    paste0("replicates_per_comparison=", BOOTSTRAP_REPLICATES),
    "comparisons=18",
    paste0("result_sha256=", sha256_file(result_path)),
    paste0("output_checksum_manifest_sha256=", sha256_file(checksum_path)),
    "No other setting was bootstrapped."
  ),
  complete_marker
)
atomic_write_lines(
  c(
    "FINALIZATION_COMPLETE_CONFIGURATION_DEPENDENT",
    "decision=configuration-dependent",
    paste0("selected_setting_ppm=", selected_setting),
    "bootstrap_completed=TRUE",
    "bootstrap_replicates_per_comparison=20000",
    "No favorable setting was promoted and no further analysis is permitted."
  ),
  configuration_final_marker
)
message(
  "Completed the single conditional 20,000-replicate bootstrap at ",
  selected_setting, " ppm"
)
}

main()
