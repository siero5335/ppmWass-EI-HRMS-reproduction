#!/bin/bash
# Run after run_primary.sh. By default only the two public HRMS libraries are used.
set -eu
cd "$(dirname "$0")"
source config.sh
export PW_INCLUDE_LICENSED=no
case "$#" in
  0) ;;
  1) if [ "$1" != "--with-licensed" ]; then echo "Usage: bash run_secondary.sh [--with-licensed]" >&2; exit 2; fi
     export PW_INCLUDE_LICENSED=yes ;;
  *) echo "Usage: bash run_secondary.sh [--with-licensed]" >&2; exit 2 ;;
esac
if [ ! -f output/session.txt ] || [ ! -f lib/ppmWass/DESCRIPTION ]; then
  echo "Run bash run_primary.sh first." >&2; exit 1
fi
if [ "$PW_INCLUDE_LICENSED" = yes ]; then
  if [ "$(git -C "$PW_PACKAGE" rev-parse HEAD)" != c17d44d10ef37f233fde847a2a0ddfad5afabe28 ] ||
     [ -n "$(git -C "$PW_PACKAGE" status --porcelain)" ]; then
    echo "Licensed runs require the clean archived ppmWass 0.0.3 checkout. See analysis/nominal/README.md." >&2
    exit 1
  fi
  : "${PW_BUNDLE:?Set PW_BUNDLE to the original analysis bundle. See analysis/nominal/README.md.}"
  PW_BUNDLE="$(cd "$PW_BUNDLE" && pwd -P)"
  export PW_LICENSED="$PW_BUNDLE/inputs"
  for f in inputs/combine_ei_matched_v3.msp inputs/provenance/recetox_mapping_v3.csv \
           benchmark_output_revised/controlled_prepared/controlled_nominal_spectra.rds \
           benchmark_output_revised/controlled_nominal_tol7000/combined_retrieval_per_query_tol7000.csv \
           audit/msp_precision_qc.csv audit/msp_record_qc.csv audit/msp_problem_records.txt \
           manuscripts/ppmWass_manuscript_v19_TechnicalNote_revised.md git_commit.txt; do
    test -r "$PW_BUNDLE/$f" || { echo "Missing $PW_BUNDLE/$f" >&2; exit 1; }
  done
fi
mkdir -p logs secondary manifest
Rscript --vanilla analysis/secondary/prepare_inputs.R
if [ "$PW_INCLUDE_LICENSED" = yes ]; then
  mkdir -p nominal
  if [ ! -e secondary/prepared/DONE ]; then
    Rscript --vanilla "$PW_PACKAGE/inst/scripts/prepare_controlled_publication_inputs.R" \
      --repo="$PW_PACKAGE" --recetox-msp="$PWD/secondary/inputs/RECETOX_merged.msp" \
      --nominal-msp="$PW_LICENSED/combine_ei_matched_v3.msp" \
      --mapping-csv="$PWD/secondary/inputs/mapping.csv" --output-dir="$PWD/secondary/prepared" \
      --max-per-prefix=10 --seed=42
    touch secondary/prepared/DONE
  fi
  bash analysis/nominal/run_nominal.sh > logs/nominal.log 2>&1
fi
Rscript --vanilla analysis/secondary/run_secondary.R > logs/secondary.log 2>&1
bash analysis/secondary/run_perturbation_extra.sh > logs/perturbation_extra.log 2>&1
if [ "$PW_INCLUDE_LICENSED" = yes ]; then
  bash analysis/checks/ot_audit.sh > logs/ot_audit.log 2>&1
fi
Rscript --vanilla figures/collect_figure_inputs.R
PW_FIGURE_INPUTS=figure_inputs Rscript --vanilla figures/supplementary_figures.R
PW_S6_INPUT=secondary/comparison/regenerated_representation.csv Rscript --vanilla figures/figure_s6.R
echo DONE
