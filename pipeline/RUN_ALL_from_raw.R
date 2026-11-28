# ==============================================================
# RUN_ALL_from_raw.R
# ONE COMMAND, RAW DATA IN -> MANUSCRIPT NUMBERS OUT.
# Accepts ONLY primary inputs (see manifest below); regenerates every
# intermediate. Optionally quarantines all pre-existing intermediates
# first so that every result comes from this run.
#
# Usage:
#   Rscript RUN_ALL_from_raw.R            # verify inputs, run everything
#   CLEAN=1 Rscript RUN_ALL_from_raw.R    # quarantine intermediates first (recommended)
#
# Expected runtime: ~4-6 h total; the HRRR join dominates (~3 h; much
# faster when hrrr_hour_cache/ is warm — the cache holds raw NOAA model
# fields keyed by UTC hour, so it is an input cache, not a derived product).
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("RUN_ALL_from_raw: reproducible pipeline (raw CDPHE inputs only)")

# ----------------------------------------------------------------
# 1) INPUT MANIFEST — primary data only. Fail fast if missing.
# ----------------------------------------------------------------
diag_section("Step 1: verify primary inputs")
raw_csv_dir <- file.path(BASE, "Updated", "csv")
mobile_csvs <- list.files(raw_csv_dir, pattern = "^(Suncor|Terminal)_.*\\.csv$", full.names = TRUE)

# Resolve the methane folder the same way M01 does (candidate list, METHANE_DIR honoured), so the gate and the stage that consumes it agree.
METH_DIR <- Sys.getenv("METHANE_DIR", "")
if (!nzchar(METH_DIR) || !dir.exists(METH_DIR)) {
  .cands <- c(file.path(path.expand("~"), "Downloads", "MethaneData"),
              file.path(path.expand("~"), "Toxics_EST", "MethaneData"),
              file.path(dirname(SUNCOR_BASE), "MethaneData"),
              file.path(BASE, "MethaneData"))
  .hit <- .cands[dir.exists(.cands)]
  METH_DIR <- if (length(.hit)) .hit[1] else NA_character_
}
.n_meth <- if (is.na(METH_DIR)) 0L else
  length(list.files(METH_DIR, pattern = "_Methane\\.csv$", recursive = TRUE))
diag_msg("  methane folder: ", if (is.na(METH_DIR)) "NOT FOUND" else METH_DIR,
         "  (", .n_meth, " CSVs)")

inputs <- list(
  "CDPHE mobile monthly CSVs (Updated/csv)" = length(mobile_csvs) >= 55,
  "CDPHE methane deployment CSVs"           = .n_meth >= 290,
  "EPA AQS wind 2023"                       = file.exists(file.path(BASE, "hourly_WIND_2023.csv")),
  "EPA AQS wind 2024"                       = file.exists(file.path(BASE, "hourly_WIND_2024.csv")),
  "EPA AQS wind 2025"                       = file.exists(file.path(BASE, "hourly_WIND_2025.csv")),
  "La Casa ASCENT 2023"                     = file.exists(file.path(BASE, "ascent_2023.csv")),
  "La Casa ASCENT 2024"                     = file.exists(file.path(BASE, "ascent_2024.csv")),
  "La Casa (lacasa3.csv)"                   = file.exists(file.path(BASE, "lacasa3.csv")),
  "EPA AirToxScreen (xlsx)"                 = file.exists(file.path(BASE, "airtoxscreen.xlsx")),
  "EPA AirToxScreen (csv, population)"      = file.exists(file.path(BASE, "airtoxscreen.csv")),
  "EPA TRI"                                 = file.exists(file.path(BASE, "TRI.csv"))
)
for (nm in names(inputs)) diag_msg(sprintf("  [%s] %s", ifelse(inputs[[nm]], "OK  ", "MISS"), nm))
stopifnot(all(unlist(inputs)))
diag_msg("  (Census blocks: fetched live via tigris; HRRR: fetched via Herbie/AWS.)")
diag_msg("  CDPHE mobile CSVs found: ", length(mobile_csvs))

# ----------------------------------------------------------------
# 2) Optional CLEAN: quarantine every pipeline intermediate so the
#    run provably regenerates everything from raw inputs.
# ----------------------------------------------------------------
if (nzchar(Sys.getenv("CLEAN"))) {
  diag_section("Step 2: CLEAN mode — quarantining intermediates")
  qdir <- file.path(BASE, paste0("quarantine_intermediates_", format(Sys.time(), "%Y%m%d_%H%M%S")))
  dir.create(qdir, showWarnings = FALSE)
  intermediates <- c(
    "mobile.RData", "mobile.csv", "wind_suncor_pueblo1.RData", "mobile_wswd.RData",
    "bgcorrected_out_merge_rolling.RData", "bgcorrected_out_merge.RData",
    "mobile_corrected.RData",
    "segment500_summaries_clean.RData", "segment500_summaries_acrossSites.RData",
    "lacasa_scaling_factors_option1_binweighted.RData",
    "censusblocks_suncor_terminal_BINWEIGHTED_AB.RData",
    "censusblocks_suncor_terminal_BINWEIGHTED_AB_overlap.RData",
    "TRI_subset.csv",
    "mobile_hrrr.RData", "mobile_hrrr_windfromwwtf.RData",
    "mobile_hrrr_windfromwwtf_stability_filtered.RData",
    "WWTP_H2S_plume_step_counts.csv", "WWTP_H2S_plume_funnel.csv",
    "mobile_methane.RData", "mobile_methane.csv", "mobile_methane_wind_bg.RData",
    "hs_df_methane.RData", "cent_out_methane_all.csv", "cent_out_methane_persistent.csv",
    "lacasa_pbl.RData"
  )
  # These seven files are quarantined: nothing in the pipeline writes
  # hs_df_benzene/toluene/trimethylbenzene/xylene/h2s/hcn (28_hotspot_analysis...R
  # keeps `hs_df` loop-local) or res_h2s.csv (P08 writes
  # FinalFig/WWTP_H2S_inversion_all_scenarios_METRIC_TPY.csv). R05, R07 and R99
  # read P08's and script 28's real outputs.
  .unwritten <- c(
    "hs_df_benzene.RData", "hs_df_toluene.RData", "hs_df_trimethylbenzene.RData",
    "hs_df_xylene.RData", "hs_df_h2s.RData", "hs_df_hcn.RData", "res_h2s.csv"
  )
  intermediates <- union(intermediates, .unwritten)
  cent_files <- list.files(BASE, pattern = "^cent_out_.*\\.csv$")
  intermediates <- union(intermediates, cent_files)

  # Derived CSVs are quarantined by pattern as well, including the four that later
  # stages test for (MASTER_hotspot_group_index.csv, pair_counts_persistent.csv,
  # hotspot_thresholds_summary.csv,
  # FinalFig/benzene_risk_summary_BINWEIGHTED_COMMONBLOCKS.csv), so a stale copy
  # cannot satisfy a check without having been regenerated.
  .derived_patterns <- c("^TABLE_.*\\.csv$", "^MASTER_.*\\.csv$",
                         "^pair_counts_.*\\.csv$", "^hotspot_thresholds_.*\\.csv$",
                         "^group_summary_.*\\.csv$", "^WWTP_H2S_.*\\.csv$",
                         "^figureS31_segment_speed\\.csv$")
  for (.pat in .derived_patterns)
    intermediates <- union(intermediates, list.files(BASE, pattern = .pat))
  # FinalFig holds derived CSVs too; keep the figures, move the tables.
  .ff <- file.path(BASE, "FinalFig")
  .ff_csv <- if (dir.exists(.ff)) file.path("FinalFig", list.files(.ff, pattern = "\\.csv$")) else character(0)
  intermediates <- union(intermediates, .ff_csv)
  if (length(.ff_csv)) dir.create(file.path(qdir, "FinalFig"), showWarnings = FALSE, recursive = TRUE)
  n_moved <- 0
  for (f in intermediates) {
    src <- file.path(BASE, f)
    if (file.exists(src)) {
      dst <- file.path(qdir, f)
      dir.create(dirname(dst), showWarnings = FALSE, recursive = TRUE)
      file.rename(src, dst); n_moved <- n_moved + 1
    }
  }
  # also any copy of mobile_corrected.RData in the parent folder
  .dl_root <- file.path(dirname(SUNCOR_BASE), "mobile_corrected.RData")
  if (file.exists(.dl_root)) {
    file.rename(.dl_root,
                file.path(qdir, "mobile_corrected_DOWNLOADSROOT.RData"))
    n_moved <- n_moved + 1
  }
  diag_msg("  quarantined ", n_moved, " files to ", qdir)
}

# ----------------------------------------------------------------
# 3) Run the full chain via the diagnostic wrappers, in DAG order
# ----------------------------------------------------------------
run_stage <- function(script) {
  diag_section(paste0("RUN: ", script))
  t0 <- Sys.time()
  # each wrapper runs in ITS OWN R process so package conflicts and
  # leftover objects cannot leak between stages
  status <- system2("Rscript", file.path(PIPE, script),
                    stdout = "", stderr = "")
  el <- round(difftime(Sys.time(), t0, units = "mins"), 1)
  if (status != 0) stop(script, " FAILED (exit ", status, ") after ", el, " min — stopping chain.")
  diag_msg(script, " finished in ", el, " min")
}

run_stage("R00a_verify_raw_inputs.R")          # official-repo inventory + coverage check
run_stage("R00b_make_grids.R")                 # generates 500 m + 5 km grids from scratch
run_stage("R01_delay_reprocessing.R")          # raw CSVs -> delay-corrected 1-s data
run_stage("R02_wind_merge.R")                  # + EPA AQS wind
run_stage("R03_background_segments.R")         # background + 500 m segments (Fig 2)
run_stage("R04_scaling_census_risk.R")         # La Casa scaling + census blocks
run_stage("R04b_build_block_sf_risk.R")        # CANONICAL block risk (mean of daily means, scaled; median basis via EXPOSURE_BASIS)
run_stage("R05_hotspots.R")                    # source-prob maps + hotspot groups (Figs 3-4)
# SKIP_PLUMES=1 skips the Gaussian plume branch.
if (!nzchar(Sys.getenv("SKIP_PLUMES"))) {
  run_stage("R06_hrrr_plume_prep.R")           # HRRR + WWTF + stability
  run_stage("R07_plume_inversion.R")           # H2S plumes + Gaussian inversion
} else diag_msg("SKIP_PLUMES set: R06/R07 (Gaussian plume branch) not run")
run_stage("methane/M01_ingest_delay_garage.R")
run_stage("methane/M02_wind_background.R")
run_stage("methane/M03_hotspots.R")
run_stage("methane/M04_sourceprob_map.R")
run_stage("R99_manuscript_numbers_report.R")

diag_section("RUN_ALL complete")
diag_msg("Every intermediate regenerated from primary inputs. Manuscript numbers in:")
diag_msg("  ", file.path(PIPE, "manuscript_numbers.csv"))
diag_msg("See REPRODUCIBILITY.md for the input manifest and DAG.")
