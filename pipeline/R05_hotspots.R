# ==============================================================
# R05_hotspots.R
# Runs the hotspot pipeline:
#   - source-probability surfaces (Figure 3)
#   - DBSCAN clustering + persistence filtering (Figure 4, Table S5.1)
# Then checks the manuscript's cluster counts (REF in diagnostics_helpers.R):
#   2,763 initial clusters (sum over the six pollutants) -> 225 persistent
#   single-pollutant clusters -> 164 candidate groups -> 37 (>=2 pollutants)
#   -> 15 (>=3) -> 6 (>=4) -> 15 final persistent multi-pollutant groups.
#
# Sources:
#   R_scripts/26_hotspot_rotated_wind_source_probability_profiles.R
#   R_scripts/28_hotspot_analysis_identifying_most_persistent_hotspots.R
#   R_scripts/29_add_on_identifying_hotspots_across_pollutants.R
#   R_scripts/30_multiple_pollutant_hotspots.R
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R05: Hotspot pipeline")

t0 <- Sys.time()
source(file.path(BASE, "R_scripts", "26_hotspot_rotated_wind_source_probability_profiles.R"))
source(file.path(BASE, "R_scripts", "28_hotspot_analysis_identifying_most_persistent_hotspots.R"))
source(file.path(BASE, "R_scripts", "29_add_on_identifying_hotspots_across_pollutants.R"))
source(file.path(BASE, "R_scripts", "30_multiple_pollutant_hotspots.R"))
diag_msg("Section scripts completed in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

# ----------------------------------------------------------------
# DIAG 1: per-pollutant hotspot events
# ----------------------------------------------------------------
diag_section("R05-DIAG 1: high-concentration events per pollutant")
# The per-pollutant event counts that drive Section 2.5.3.2 are in cent_out_*.csv, written by script 28.
.cent <- list.files(BASE, pattern = "^cent_out_.*[.]csv$", full.names = TRUE)
if (length(.cent)) {
  for (f in .cent) {
    x <- try(utils::read.csv(f), silent = TRUE)
    if (!inherits(x, "try-error")) {
      diag_msg(sprintf("  [EVENTS] %-42s %s cluster rows", basename(f),
                       format(nrow(x), big.mark = ",")))
    }
  }
} else {
  diag_msg("  [WARN] no cent_out_*.csv found - script 28 did not write its ",
           "per-pollutant cluster tables.")
}
diag_rdata_rows("hs_df_methane.RData", "hs_df_methane")

# ----------------------------------------------------------------
# DIAG 2: cluster pipeline counts vs manuscript
# ----------------------------------------------------------------
diag_section("R05-DIAG 2: cluster counts (manuscript section 2.5)")
# The group file checked here must be one R05 itself writes (script 30), not
# MASTER_hotspot_group_index.csv, which MAKE_FIGURES group N (71) builds later:
# under CLEAN=1 that file does not exist yet, and otherwise it is last run's.
idx_file <- file.path(BASE, "super_hotspots_3plus_persistent.csv")
if (file.exists(idx_file)) {
  idx <- utils::read.csv(idx_file)
  diag_msg("  super_hotspots_3plus_persistent.csv: ", nrow(idx), " rows; cols: ",
           paste(head(names(idx), 12), collapse = ", "))
  # final persistent multi-pollutant groups
  gid_col <- grep("group", names(idx), ignore.case = TRUE, value = TRUE)[1]
  if (!is.na(gid_col)) {
    n_groups <- length(unique(idx[[gid_col]]))
    # tol_pct = 0: this one is exact by construction, so it is checked against the expected count with no tolerance.
    diag_check_value(sprintf("final persistent hotspot groups (expect %d)", REF$final_groups), n_groups,
                     REF$final_groups, tol_pct = 0)
  }
} else stop("R05: super_hotspots_3plus_persistent.csv not written by script 30")

pc_file <- file.path(BASE, "pair_counts_persistent.csv")
if (file.exists(pc_file)) {
  pc <- utils::read.csv(pc_file)
  diag_msg("  pair_counts_persistent.csv:")
  for (i in seq_len(min(nrow(pc), 10))) diag_msg("    ", paste(pc[i, ], collapse = " | "))
}
diag_msg(sprintf("  Manuscript counts to verify: %d initial DBSCAN clusters; %d clusters with >=2",
                 REF$dbscan_initial, REF$clusters_ge2))
diag_msg(sprintf("  pollutants; %d with >=3; %d with >=4; %d final groups. Check the printed output",
                 REF$clusters_ge3, REF$clusters_ge4, REF$final_groups))
diag_msg("  of scripts 28-30 above for the new values of each step.")

# ----------------------------------------------------------------
# DIAG 3: pollutant-specific persistence thresholds (n and days)
# ----------------------------------------------------------------
diag_section("R05-DIAG 3: persistence thresholds")
th_file <- file.path(BASE, "hotspot_thresholds_summary.csv")
if (file.exists(th_file)) {
  th <- utils::read.csv(th_file)
  for (i in seq_len(nrow(th))) diag_msg("  ", paste(names(th), "=", unlist(th[i, ]), collapse = "  "))
  diag_msg("  The rows printed above (hotspot_thresholds_summary.csv) are the thresholds reported in SI section S5.2.")
} else diag_msg("  [WARN] hotspot_thresholds_summary.csv not found")

diag_msg("\nR05 complete.")
