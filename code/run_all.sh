#!/bin/sh
# Runs the full pipeline. Outputs: code/out (estimates), code/tables (LaTeX tables), code/figures (Figure_*.pdf and .png previews).
# Set PYTHON to a Python 3.11 interpreter with the packages in requirements.txt (default: python3).
set -e; cd "$(dirname "$0")"; mkdir -p out tables figures
for s in d7_ic_lags n0_markov n01_descriptive_figures n0b_markov_table n1_estimate n2_tables n3_figures n5_placebo_new n6_rest_estimate n7_rest_tables n8_rest_figures n10_v2_extras n12_17regions n13_descriptives n17_robust_avg_costlevel n19_cap_timing n20_credit_demand; do
  t0=$(date +%s); Rscript "$s.R" > "out/log_$s.txt" 2>&1 || { echo "FAILED: $s"; tail -20 "out/log_$s.txt"; exit 1; }; echo "$s $(( $(date +%s) - t0 ))s"
done
PY=${PYTHON:-python3}
$PY n11_fig_institutions.py > out/log_n11.txt 2>&1 || { echo "FAILED: n11"; tail -20 out/log_n11.txt; exit 1; }; echo "n11 done"
$PY finalize_tables.py
Rscript n21_full_tables.R > out/log_n21_full_tables.txt 2>&1 || { echo "FAILED: n21_full_tables"; tail -20 out/log_n21_full_tables.txt; exit 1; }; echo "n21_full_tables done"
for s in n23_cap_event n24_cap_event_tables n25_cap_event_figures; do
  $PY "$s.py" > "out/log_$s.txt" 2>&1 || { echo "FAILED: $s"; tail -20 "out/log_$s.txt"; exit 1; }; echo "$s done"
done
