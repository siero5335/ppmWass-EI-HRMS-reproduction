# Common setup for the primary analysis. Scripts are run from the folder
# that contains R/, analysis/ and tests/. All output goes to output/.

required_path <- function(name) {
  path <- Sys.getenv(name)
  if (!dir.exists(path)) stop("Set ", name, " to a readable directory.")
  normalizePath(path)
}

package_dir <- required_path("PW_PACKAGE")
workers <- if (.Platform$OS.type == "windows") 1L else as.integer(Sys.getenv("PW_CORES", "5"))
stopifnot(is.finite(workers), workers >= 1)
dir.create("output", showWarnings = FALSE)

# TRUE for every element whose key occurs more than once.
multi <- function(key) duplicated(key) | duplicated(key, fromLast = TRUE)

# Tie-aware Top-1 and expected reciprocal rank (first_relevant_tie_metrics).
source(file.path(package_dir, "inst/scripts/lib/publication_retrieval_statistics.R"))

# Original analysis release and the public package used for validation.
pkg <- asNamespace("ppmWass")
stopifnot(as.character(packageVersion("ppmWass")) %in% c("0.0.3", "0.0.3.9001"))

# Processed spectra written by analysis/primary/01_prepare.R.
load_spectra <- function() {
  X <- readRDS("output/processed.rds")
  stopifnot(identical(names(X), c("RECETOX", "HREI-MSDB")))
  X
}
