#!/bin/bash
# Perturbation runs for Composite (0.5, 0.5) and adapted Identity, then the
# nine-method comparison used for Figure S6. Run from the top folder after
# run_secondary.sh has finished the seven-method perturbation stages.
set -eu
cd "$(dirname "$0")/../.."
source config.sh
Rscript --vanilla analysis/secondary/prepare.R
for method in comp05 identity_shared; do
  out="$PWD/secondary/perturb_extra/$method"
  mkdir -p "$out"
  if test -f "$out/DONE"; then continue; fi
  Rscript --vanilla analysis/secondary/perturb.R --repo="$PW_PACKAGE" --bundle-root="$PWD" \
   --output-dir="$out" --recetox-msp="$PWD/secondary/inputs/RECETOX_merged.msp" \
   --manifest-dir="$out/manifest" --methods="$method" --jitter-levels=30,100 \
   --drift-levels=30,100 --uniform-shift-levels=15,30,45,100 \
   --reference-anchor-error-ppm=0,5,10,20,50,100 --replicates=3 --seed=20260718 \
   --n-cores=2 --max-spectra=0 --smoke=false --save-distances=false \
   --tol-ppm=15 --transition-mult=3 --ot-method=exact --parallel=true --overwrite=true
  # The perturbation plans must equal those of the seven-method runs.
  for f in perturbation_conditions_and_seeds.csv reference_anchor_error_conditions_and_seeds.csv input_manifest.csv; do
    cmp "$out/manifest/$f" "manifest/composite/$f"
  done
  date > "$out/DONE"
done
Rscript --vanilla analysis/secondary/compare.R
