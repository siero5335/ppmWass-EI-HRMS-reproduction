#!/bin/bash
# SI Section S2.7. Recompute the combined matrices from a clean checkout of
# ppmWass 0.0.3 (tag v0.0.3 or the archived commit c17d44d, which share one
# file tree), compare them with secondary/main_clean, and run the
# exact-OT and Sinkhorn audit. Run from the top folder after run_secondary.sh.
set -eu
cd "$(dirname "$0")/../.."
source config.sh
test "$(git -C "$PW_PACKAGE" rev-parse "HEAD^{tree}")" = 4972883c9fd8e3bf952d22fa0825a38c03eb8ca2
test -z "$(git -C "$PW_PACKAGE" status --porcelain)"
main="$PWD/secondary/recomputed"
audit="$PWD/secondary/ot_audit_final"
mkdir -p "$main" "$audit"
if [[ ! -e "$main/DONE" ]]; then
  Rscript --vanilla "$PW_PACKAGE/inst/scripts/run_main_retrieval_publication.R" \
    --repo="$PW_PACKAGE" --output-dir="$main" --recetox-msp="$PWD/secondary/inputs/RECETOX_merged.msp" \
    --hrei-msp="$PWD/secondary/inputs/HREI-MSDB.msp" --datasets=RECETOX,HREI-MSDB \
    --methods=ppm_wasserstein,composite,entropy_weighted,entropy_unweighted,cosine,weighted_cosine,hellinger \
    --tol-ppm=15 --ot-method=exact --file-tag=tol15 --boot=1000 --cluster-boot=20000 \
    --seed=20260430 --parallel=true --n-cores=3
  touch "$main/DONE"
fi
Rscript --vanilla analysis/checks/verify_matrices.R
if [[ ! -e "$audit/DONE" ]]; then
  Rscript --vanilla "$PW_PACKAGE/inst/scripts/run_ot_backend_publication_audit.R" \
    --repo="$PW_PACKAGE" --main-dir="$main" --output-dir="$audit" --datasets=RECETOX,HREI-MSDB \
    --file-tag=tol15 --n-cores=3 --seed=20260718 --exact-sample-size=1000 --base-cost-ppm=15 \
    --transition-mult=3 --sinkhorn-epsilon=0.05 --sinkhorn-niter=100 --w-frag=0.70 --w-loss=0.30 \
    --exact-tolerance=1e-12 --main-tolerance=1e-12 --top-n=50 --max-pairs-per-dataset=0
  touch "$audit/DONE"
fi
Rscript --vanilla analysis/checks/s13_and_sinkhorn.R
