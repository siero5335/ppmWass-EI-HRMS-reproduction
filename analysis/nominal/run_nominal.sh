#!/bin/bash
# Historical nominal analysis only. Preserve the checks in the archived drivers.
set -eu
cd "$(dirname "$0")/../.."
source config.sh
bundle="${PW_BUNDLE:?The original analysis bundle is required}"
mkdir -p nominal/commands
for step in prepare_nominal_setting_sensitivity compute_nominal_setting finalize_nominal_setting_sensitivity run_nominal_sensitivity_bootstrap; do
  cp "analysis/nominal/commands/$step.R" nominal/commands/
done
step() {
  Rscript --vanilla "nominal/commands/$1.R" --bundle-root="$bundle" --output-root="$PWD/nominal" "${@:2}"
}
prep="$PWD/nominal/scoped_preparation"
if [ ! -f "$prep/validation/PREPARATION_COMPLETE.txt" ]; then
  Rscript --vanilla nominal/commands/prepare_nominal_setting_sensitivity.R \
    --bundle-root="$bundle" --output-root="$prep"
fi
for ppm in 1 2500 5000 7000; do
  tag=$(printf '%04d' "$ppm")
  if [ ! -f "nominal/settings/ppm_$tag/COMPLETED.txt" ]; then
    step compute_nominal_setting --tol-ppm="$ppm" --n-cores=2
  fi
done
if [ ! -f nominal/validation/POINT_ESTIMATE_DECISION_COMPLETE.txt ]; then
  step finalize_nominal_setting_sensitivity
fi
# A bootstrap comparison is run only if the predefined 0.005 rule is met.
if [ -f nominal/validation/BOOTSTRAP_REQUIRED.txt ] && \
   [ ! -f nominal/nominal_sensitivity_selected_cluster_bootstrap.csv ]; then
  step run_nominal_sensitivity_bootstrap
fi
touch nominal/DONE
