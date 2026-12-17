#!/bin/bash
# Redraw Figure 1 and Figures S2-S6 from the saved results in results/.
# Figure S1 needs the nominal-mass results, which are not distributed.
# Needs only R with ggplot2, patchwork and ragg (no spectra or ppmWass).
# Output goes to a new folder redraw_XXXXXX/output.
set -eu
root="$(cd "$(dirname "$0")" && pwd)"
out=$(mktemp -d "$root/redraw_XXXXXX")
cd "$out"
mkdir output
cp "$root/results/figure_inputs/figure1/reference.csv" "$root/results/figure_inputs/figure1/sweep.csv" output/
Rscript --vanilla "$root/figures/figure1.R"
PW_FIGURE_INPUTS="$root/results/figure_inputs/summary_tables" \
  Rscript --vanilla "$root/figures/supplementary_figures.R"
PW_S6_INPUT="$root/results/figure_inputs/figure_s6/regenerated_representation.csv" \
  Rscript --vanilla "$root/figures/figure_s6.R"
echo "$out/output"
