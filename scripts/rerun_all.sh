#!/bin/bash
# Re-run the full analysis from the terminal, in order (steps 4-6 take a few hours).
# Usage: bash scripts/rerun_all.sh   (switches to the project folder itself)
# Stops at the first script that fails.
cd "$(dirname "$0")/.." || exit 1
echo "##### start $(date '+%Y-%m-%d %H:%M:%S')"
# step 5b reads the .rds files saved by steps 4 and 6, so it runs after step 6
for s in step3_national step4_beijing_analysis step5_parks_analysis step5c_parks_distance_test \
         step6_robustness_window step5b_order_check step7_interactive_map \
         step8_static_maps step8b_kernel_map step8c_test_figures; do
  echo "===== $s  $(date +%H:%M:%S)"
  if ! Rscript -e "source('scripts/$s.R')"; then
    echo "!!!!! $s failed; stopping here"
    exit 1
  fi
done
echo "##### done $(date '+%Y-%m-%d %H:%M:%S')"
