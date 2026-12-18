# Reproduction code for "A ppm-aware optimal-transport dissimilarity for accurate-mass GC–EI–HRMS library search"

The reported analysis used **ppmWass 0.0.3** at archived commit
`c17d44d10ef37f233fde847a2a0ddfad5afabe28`. That commit is absent from the
public [ppmWass repository](https://github.com/siero5335/ppmWass) after its history reset.
The public checkout below provides an independently tested way to reproduce
the primary results. The saved tables retain their original provenance.

## Quick start

From the repository root, run `bash redraw_figures.sh` with R, ggplot2, patchwork and
ragg. This uses only saved summaries and writes Figure 1 and Figures S2–S6
to a new `redraw_*/output/` folder. Figure S1 requires licensed results.

## Contents

| Path | Contents |
|---|---|
| `run_primary.sh` | Primary fragment-only analysis (Table 1, Tables S10–S12, reranking, Figure 1). A few minutes with six cores. |
| `run_secondary.sh` | Public HRMS analyses (Tables S2–S3 and S7–S9, Figures S2–S6). Allow many hours. Licensed stages are optional. |
| `redraw_figures.sh` | Redraws Figure 1 and Figures S2–S6 from `results/` without spectra. |
| `config.sh` | Paths to the package, public inputs and optional original bundle. |
| `R/` | Shared functions: setup, relevance labels, scores, retrieval statistics, bootstrap draws. |
| `analysis/primary/` | Numbered scripts of the primary analysis, run in order by `run_primary.sh`. |
| `analysis/secondary/` | Driver for the combined-score analyses and the two additional perturbation methods. |
| `analysis/nominal/` | Nominal-mass sensitivity analysis; `subset_construction/` documents how the matched subset was built. |
| `analysis/checks/` | Numerical checks reported in SI Section S2.7 and the Table S13 recheck. |
| `figures/` | Plotting scripts. |
| `tests/` | Check of the adapted Identity formula against mssearchr and of the reported primary results. |
| `results/tables/` | Summary results behind the tables (no spectra). Nominal-mass results are excluded. Table S13 summarizes HRMS spectra selected by matching to the nominal library. |
| `results/figure_inputs/` | Data plotted in the figures. |

## Where each result comes from

| Manuscript | Code | Saved result |
|---|---|---|
| Figure 1 | `analysis/primary/08_figure1_data.R`, `figures/figure1.R` | `results/figure_inputs/figure1/` |
| Table 1, Table S10 | `analysis/primary/01`–`03`, `05` | `results/tables/primary/table1.csv`, `statistics.csv` |
| Tables S11, S12 | `analysis/primary/03`, `04_sensitivity_tables.R` | `results/tables/primary/S11_tolerance.csv`, `S12_sugars.csv` |
| Reranking (Results, SI S2.6) | `analysis/primary/06_rerank.R` | `results/tables/primary/rerank.csv` |
| Measured pairs (SI S2.1) | `analysis/primary/07_measured_pairs.R` | `results/tables/primary/window_summary.csv` |
| Library audit (SI S1.3) | `analysis/primary/09_library_audit.R` | written to `output/` when run |
| Tables S2, S3 | `analysis/secondary/run_secondary.R` (stage `main_clean`) | `results/tables/secondary/main_clean/` |
| Table S13 | stage `controlled`; recheck in `analysis/checks/s13_and_sinkhorn.R` | `results/tables/secondary/controlled/` |
| Tables S4–S6, Figure S1 | `analysis/nominal/` | not distributed (licensed libraries) |
| Tables S7, S8, Figure S2 | stage `ablation` | `results/tables/secondary/ablation/` |
| Figure S3 | stage `mixture` | `results/tables/secondary/mixture/` |
| Table S9, Figure S4 | stage `reranking` | `results/tables/secondary/reranking/` |
| Figure S5 | stage `runtime` | `results/tables/secondary/runtime/` |
| Figure S6 | stages `perturb_*`, `analysis/secondary/run_perturbation_extra.sh`, `compare.R`, `figures/figure_s6.R` | `results/figure_inputs/figure_s6/` |
| SI S2.7 | `analysis/checks/ot_audit.sh` | `results/tables/checks/` |

## Requirements

R 4.5.2 was used, with transport 0.15.4, msentropy 0.1.4, ggplot2 4.0.3,
patchwork 1.3.2 and ragg 1.5.2 (full session information in
`results/tables/primary/session.txt`). The package imports dplyr, tibble,
magrittr, stringr, readr, tidyr and Matrix. The secondary drivers also use
pkgload 1.5.3, digest 0.6.39, jsonlite 2.0.0 and approxOT 1.2 (Sinkhorn
diagnostic only; see `results/tables/secondary/main_clean/main_sessionInfo_tol15.txt`).

We used `ot_method = "exact"` with the R package `transport` for the reported
ppmWass searches and the primary reproduction run. The public version
(0.0.3.9001) also includes an optional `exact_sparse` solver. Building this
version from source requires Rcpp and a C++ compiler even though the study
did not use `exact_sparse`.

From this directory, get the public package source (0.0.3.9001) for validation:

```bash
git clone https://github.com/siero5335/ppmWass.git
git -C ppmWass checkout e00a901ffc57a2c5a2ca7210b57b2153af17f2c4
```

`run_primary.sh` installs this checkout into `lib/` and uses it for all
calculations.

## Input data

Use the original filenames below for the prepared inputs. Place them in `inputs/` (or set `PW_INPUTS` in `config.sh`):

- `RECETOX_merged.msp`: the RECETOX Metabolome HR-[EI+]-MS library
  (Zenodo, 10.5281/zenodo.5483565) followed by the Exposome HR-[EI+]-MS library
  (Zenodo, 10.5281/zenodo.4471217), concatenated byte for byte in that order.
  Expected MD5: `bb59c94c789f7f8202b758ae3fd0bf2f`.
- `HREI-MSDB.msp`: HREI-MSDB (Figshare, 10.6084/m9.figshare.29713460).

## Running

Run these commands in order from the root of a fresh checkout:

```bash
bash run_primary.sh
bash run_secondary.sh  # optional, after the primary run
```

The primary check compares the results in `output/` with the saved estimates.
The secondary script skips stages with a DONE marker. Reuse a working directory
only with the same inputs and package version. To change either, start fresh.
The public workflow does not require NIST or Wiley data.

**Original bundle only.** For Tables S4–S6, S13, Figure S1 and the historical
OT audit, see [restricted inputs](analysis/nominal/README.md). These stages
are excluded from the default run. The stored numerical checks are in
[results/tables/checks](results/tables/checks).

## Notes for readers of the code

- **Bootstrap draws.** `R/resampling.R` reproduces the random-number streams of
  the reported intervals. Some draws are generated and discarded because the
  original streams also served earlier definitions of relevance. Removing them
  would change the interval bounds.
- **Argument order.** Exact OT is called with the lower record index first
  (`R/scoring.R`), as in the original distance matrices, so that tied optimal
  plans give identical values.
- **Relevance.** The primary analysis uses the first 14 characters of the
  registered InChIKey. The secondary combined-score analyses keep the original
  definitions: full InChIKey for Top-1 and MRR, connectivity for P@1.
- **Additional perturbation methods.** `analysis/secondary/prepare.R` creates
  `perturb.R` from the package's perturbation driver by replacing two hooks,
  so that Composite (0.5, 0.5) and adapted Identity are scored with the same
  queries, plans and seeds as the other seven methods.
- **Timing** results depend on the hardware (Apple silicon, macOS 26.7.3).

## Verification

[PROVENANCE.csv](PROVENANCE.csv) maps the reorganized files to their sources.
On the analysis Mac, a primary rerun with public commit `e00a901` reproduced
all 17 CSV outputs, the eight distance files and Figure 1 (PNG) byte for byte.
The public package added a `name` column to the metadata in `processed.rds`.
All original columns and both spectral representations matched.

Redrawing from summaries reproduced all six distributed PNGs byte for byte.
Plot rendering can vary with fonts and operating systems. The secondary
workflow was tested by resuming from saved HRMS results. Full secondary
calculations and restricted stages were not repeated with the public checkout.
