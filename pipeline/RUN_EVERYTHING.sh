#!/bin/bash
# ==============================================================
# RUN_EVERYTHING.sh
# Raw CDPHE data in -> every manuscript number, figure and simulation out.
#
#   bash ~/Downloads/Suncor/rerun_pipeline/RUN_EVERYTHING.sh
#
# Stages, in order:
#   0  guard tests            ~1 min    fail here and nothing else runs
#   1  RUN_ALL_from_raw.R     ~5-7 h    every intermediate, from raw CSVs,
#                                       including the 300 m ATOPs-headquarters
#                                       exclusion (03_checks_flags.R section 3c)
#                                       and the HRRR + Gaussian plume branch
#   2  P09 / P10 simulations  ~20 min   need mobile_hrrr.RData from stage 1
#   3  MAKE_FIGURES.R         ~13-16 h  all groups. Groups A and L dominate
#                                       (~400 and ~250 min) and need a raised
#                                       vector limit (set below).
#
# Budget the better part of a day, and leave the machine plugged in (on macOS,
# run the whole script under `caffeinate -i` to stop the machine sleeping).
#
# Notes:
#   - R_MAX_VSIZE is set for stage 3; without it groups A and L die with
#     "vector memory exhausted".
#   - splitr is installed up front. It is not on CRAN, and group I (script 36,
#     the HYSPLIT trajectories behind Figure S4.8) cannot run without it.
#   - a pre-flight check refuses to start if plume_scripts/ or hrrr_scripts/
#     are missing, because R06 sources them.
#   - SKIP_PLUMES is explicitly unset: this driver runs the plume chain.
#
# Everything is logged to rerun_pipeline/logs/run_<timestamp>/. The script
# keeps going after a stage fails and prints a pass/fail summary at the end,
# except stage 0: if the guard tests fail, nothing else runs.
#
# Resume after a failure: comment out the stages that already succeeded, or
# run the single Rscript line for the stage you want. Stage 1 is the only one
# that quarantines intermediates (CLEAN=1), so re-running stages 2-3 alone is
# safe and does not destroy stage 1's output.
# ==============================================================
set -u

BASE="${SUNCOR_BASE:-$HOME/Downloads/Suncor}"; export SUNCOR_BASE="$BASE"
PIPE="$BASE/rerun_pipeline"
STAMP="$(date +%Y%m%d_%H%M%S)"
LOGDIR="$PIPE/logs/run_$STAMP"
mkdir -p "$LOGDIR"

echo "=============================================================="
echo " Suncor full re-run   $(date)"
echo " logs: $LOGDIR"
echo "=============================================================="

FAILED=()
run_stage () {           # run_stage <label> <logfile> <command...>
  local label="$1"; shift
  local log="$1"; shift
  echo
  echo "-------- $label --------"
  echo "         log: $log"
  local t0=$SECONDS
  if "$@" > "$log" 2>&1; then
    printf '         OK   (%d min)\n' $(( (SECONDS - t0) / 60 ))
  else
    printf '         FAIL (%d min)  <-- see the log\n' $(( (SECONDS - t0) / 60 ))
    FAILED+=("$label")
    tail -20 "$log" | sed 's/^/         | /'
  fi
}

# --------------------------------------------------------------
# 0) Guard tests. These are cheap and they gate everything else.
# --------------------------------------------------------------
# --------------------------------------------------------------
# 0a) Pre-flight: the plume chain must be present, and splitr installed.
# --------------------------------------------------------------
echo
echo "-------- stage 0a: pre-flight --------"
missing=0
for d in plume_scripts hrrr_scripts; do
  if [ ! -d "$PIPE/$d" ]; then
    echo "         MISSING: $PIPE/$d"
    missing=1
  else
    echo "         OK   $d ($(ls "$PIPE/$d"/*.R 2>/dev/null | wc -l | tr -d ' ') scripts)"
  fi
done
if [ "$missing" = 1 ]; then
  echo
  echo "         R06 sources plume_scripts/P01-P06 and would fail after stage 1"
  echo "         had already run for hours. Restore them from the repo:"
  echo "           cd ~/Downloads/Suncor && git clone https://github.com/pdez90/AirToxics_Colorado.git"
  echo "           cp -R AirToxics_Colorado/plume_scripts AirToxics_Colorado/hrrr_scripts $PIPE/"
  exit 1
fi
unset SKIP_PLUMES

# The methane CSVs moved out of Toxics_EST; resolve them here so a wrong path
# is caught in the pre-flight rather than 30 seconds into stage 1.
# A METHANE_DIR set by the user wins; otherwise the same candidates as
# RUN_ALL_from_raw.R and M01 (beside the analysis root, ~/Downloads, inside it).
METH=""
for c in "${METHANE_DIR:-}" "$(dirname "$BASE")/MethaneData" "$HOME/Downloads/MethaneData" "$BASE/MethaneData"; do
  if [ -n "$c" ] && [ -d "$c" ]; then METH="$c"; break; fi
done
if [ -z "$METH" ]; then
  echo "         MISSING: MethaneData folder (looked in \$METHANE_DIR, $(dirname "$BASE"), ~/Downloads, $BASE)"
  echo "                  set METHANE_DIR=/path/to/MethaneData and re-run"
  exit 1
fi
NMETH=$(find "$METH" -name "*_Methane.csv" 2>/dev/null | wc -l | tr -d ' ')
echo "         OK   MethaneData: $METH ($NMETH CSVs)"
if [ "$NMETH" -lt 290 ]; then
  echo "         STOP: expected at least 290 methane CSVs, found $NMETH"
  exit 1
fi
export METHANE_DIR="$METH"

echo "         installing splitr if needed (group I / Figure S4.8; not on CRAN)"
Rscript -e '
if (!requireNamespace("remotes", quietly = TRUE))
  install.packages("remotes", repos = "https://cloud.r-project.org")
if (!requireNamespace("splitr", quietly = TRUE))
  remotes::install_github("rich-iannone/splitr")
cat("splitr available:", requireNamespace("splitr", quietly = TRUE), "\n")'   > "$LOGDIR/00a_splitr.log" 2>&1
if grep -q "splitr available: TRUE" "$LOGDIR/00a_splitr.log"; then
  echo "         OK   splitr"
else
  echo "         WARN splitr not available - group I (Figure S4.8) will fail."
  echo "              See $LOGDIR/00a_splitr.log. Everything else still runs."
fi

echo
echo "-------- stage 0: guard tests --------"
cd "$BASE" || exit 1
# SUNCOR_CODE_DIRS is deliberately not set: the test's own default list covers
# both layouts (R_scripts, pipeline, plume_scripts, hrrr_scripts, methane,
# rerun_pipeline).
#
# SUNCOR_STRICT=1 turns "no data found, skipping" into a failure, so the gate
# for a 6-9 hour run cannot pass by finding nothing to check.
if SUNCOR_STRICT=1 SUNCOR_CSV_DIR="$BASE/Updated/csv" SUNCOR_BASE="$BASE" \
     Rscript tests/test_time_convention.R > "$LOGDIR/00_test_time.log" 2>&1 \
   && Rscript tests/test_p08_geometry.R > "$LOGDIR/00_test_geometry.log" 2>&1; then
  echo "         OK   time convention + P08 geometry"
else
  echo "         FAIL - stopping before the long run."
  echo
  cat "$LOGDIR/00_test_time.log" "$LOGDIR/00_test_geometry.log" 2>/dev/null | tail -40
  exit 1
fi

# --------------------------------------------------------------
# 1) The pipeline itself, from raw inputs.
#    CLEAN=1 quarantines every existing intermediate first, so the run
#    provably regenerates everything and nothing stale can leak in.
# --------------------------------------------------------------
cd "$PIPE" || exit 1
run_stage "stage 1: RUN_ALL_from_raw.R (CLEAN=1)  ~4-6 h" \
          "$LOGDIR/01_run_all.log" \
          env CLEAN=1 Rscript "$PIPE/RUN_ALL_from_raw.R"

# --------------------------------------------------------------
# 2) Plume simulations. Separate from stage 1 because they are validation
#    runs on synthetic sources; they read only the met fields from
#    mobile_hrrr.RData, which stage 1 regenerates.
# --------------------------------------------------------------
run_stage "stage 2a: P09 stack-height simulation" \
          "$LOGDIR/02a_P09.log" \
          Rscript "$PIPE/plume_scripts/P09_simulations_real_stack_height_varies.R"

run_stage "stage 2b: P10 crosswind simulation" \
          "$LOGDIR/02b_P10.log" \
          Rscript "$PIPE/plume_scripts/P10_simulations_cross_wind_distance_0.R"

# --------------------------------------------------------------
# 3) Figures. Group I is script 36, the HYSPLIT back-trajectories.
# --------------------------------------------------------------
run_stage "stage 3: MAKE_FIGURES.R (all groups, incl. HYSPLIT)  ~13-16 h" \
          "$LOGDIR/03_figures.log" \
          env R_MAX_VSIZE=100Gb Rscript "$PIPE/MAKE_FIGURES.R"

# MAKE_FIGURES exits 0 even when an individual group fails, so read the per-
# group logs rather than the exit code.
echo
echo "-------- stage 3 per-group result --------"
# MAKE_FIGURES writes its [PASS]/[FAIL] group lines to its own output
# (03_figures.log), not to the per-group FIG_<g>_console.txt files, so read
# 03_figures.log.
gfail=0
while read -r g; do
  [ -n "$g" ] || continue
  echo "         FAIL group $g   (log: logs/FIG_${g}_console.txt)"
  FAILED+=("fig_$g"); gfail=1
done < <(grep -aE '^[[:space:]]*\[FAIL\] group ' "$LOGDIR/03_figures.log" 2>/dev/null \
         | awk '{print $3}' | sort -u)
_started=$(grep -ac 'DIAG | GROUP ' "$LOGDIR/03_figures.log" 2>/dev/null || echo 0)
_ended=$(grep -acE '^[[:space:]]*\[(PASS|FAIL)\] group ' "$LOGDIR/03_figures.log" 2>/dev/null || echo 0)
if [ "$_started" -ne "$_ended" ]; then
  echo "         WARNING: $_started group(s) started but $_ended result line(s) written"
  FAILED+=("fig_incomplete"); gfail=1
fi
[ "$gfail" = 0 ] && echo "         all groups completed"

# --------------------------------------------------------------
echo
echo "=============================================================="
if [ ${#FAILED[@]} -eq 0 ]; then
  echo " ALL STAGES COMPLETED"
else
  echo " ${#FAILED[@]} STAGE(S) FAILED:"
  for f in "${FAILED[@]}"; do echo "   - $f"; done
fi
echo
echo " manuscript numbers : $PIPE/manuscript_numbers.csv"
echo " plume inversion    : $BASE/FinalFig/WWTP_H2S_inversion_*_METRIC_TPY.csv"
echo " plume funnel       : $BASE/WWTP_H2S_plume_funnel.csv"
echo " figures            : $BASE/FinalFig/"
echo " logs               : $LOGDIR"
echo
echo "=============================================================="
[ ${#FAILED[@]} -eq 0 ]
