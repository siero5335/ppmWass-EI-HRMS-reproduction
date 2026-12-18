#!/bin/bash
# Primary fragment-only analysis: Table 1, Tables S10-S12, reranking,
# measured pairs, Figure 1 and the library audit. Takes a few minutes with
# six cores. Results are written to output/.
set -eu
cd "$(dirname "$0")"
source config.sh
if [ -e output/processed.rds ]; then
  echo "output/ already contains results. Use a fresh copy of this folder."; exit 1
fi
mkdir -p lib output
R CMD INSTALL -l lib "$PW_PACKAGE"
Rscript --vanilla tests/identity.R
for step in 01_prepare 02_distances 03_retrieval 04_sensitivity_tables 05_table1 \
            06_rerank 07_measured_pairs 08_figure1_data 09_library_audit; do
  echo "$(date) $step"
  Rscript --vanilla "analysis/primary/$step.R"
done
Rscript --vanilla figures/figure1.R
Rscript --vanilla tests/expected_results.R
Rscript --vanilla -e 'for (p in c("ppmWass", "transport", "msentropy")) loadNamespace(p); capture.output(sessionInfo(), file = "output/session.txt")'
echo DONE
