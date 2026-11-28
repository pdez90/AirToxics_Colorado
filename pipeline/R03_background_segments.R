# ==============================================================
# R03_background_segments.R
# Runs background correction (rolling lowest-20th-percentile)
# and the 500 m segment aggregation feeding Figure 2, then checks
# the manuscript's segment-level concentration ranges.
#
# Sources:
#   R_scripts/10_calculating_background_air_pollution_concentrations_rolling_.R
#   R_scripts/11_correcting_for_background.R
#   R_scripts/12_finding_500_meter_road_segment.R
#   R_scripts/13_suncor_terminal_calculating_aggregate_stats_for_each_500_m_s.R
#   R_scripts/14_aggregate_stats_for_each_500_m_segment.R
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R03: Background correction + 500 m segments")

t0 <- Sys.time()
source(file.path(BASE, "R_scripts", "10_calculating_background_air_pollution_concentrations_rolling_.R"))
source(file.path(BASE, "R_scripts", "11_correcting_for_background.R"))
source(file.path(BASE, "R_scripts", "12_finding_500_meter_road_segment.R"))
source(file.path(BASE, "R_scripts", "13_suncor_terminal_calculating_aggregate_stats_for_each_500_m_s.R"))
source(file.path(BASE, "R_scripts", "14_aggregate_stats_for_each_500_m_segment.R"))
diag_msg("Section scripts completed in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

# ----------------------------------------------------------------
# DIAG 1: background-corrected dataset
# ----------------------------------------------------------------
diag_section("R03-DIAG 1: background-corrected dataset")
diag_rdata_rows("bgcorrected_out_merge.RData", "df")

e_new <- new.env(); load(file.path(BASE, "bgcorrected_out_merge.RData"), envir = e_new)
bg <- get(ls(e_new)[1], envir = e_new)
diag_df_summary(bg, "bgcorrected_out_merge (new)")

# Script 10 renames the pollutant columns to Benzene / H2S / HCN and script 11
# writes the corrected values to sBenzene / sH2S / sHCN. bg_correct() returns
# obs - baseline + median_bg, i.e. values centred on the daily median background,
# so each corrected median is compared against its own baseline median.
.bg_pairs <- list(Benzene          = c("sBenzene",          "baseline_Benzene"),
                  Toluene          = c("sToluene",          "baseline_Toluene"),
                  Trimethylbenzene = c("sTrimethylbenzene", "baseline_Trimethylbenzene"),
                  Xylene           = c("sXylene",           "baseline_Xylene"),
                  H2S              = c("sH2S",              "baseline_H2S"),
                  HCN              = c("sHCN",              "baseline_HCN"))
.ran <- 0L
for (nm in names(.bg_pairs)) {
  cc <- .bg_pairs[[nm]][1]; bb <- .bg_pairs[[nm]][2]
  if (!cc %in% names(bg)) next
  .ran <- .ran + 1L
  md <- stats::median(bg[[cc]], na.rm = TRUE)
  mb <- if (bb %in% names(bg)) stats::median(bg[[bb]], na.rm = TRUE) else NA_real_
  diag_msg(sprintf(
    "  [SANITY] median bg-corrected %-10s = %8.4f ppb | median baseline = %8.4f ppb | diff = %8.4f (expect near 0)",
    cc, md, mb, md - mb))
  if (is.finite(md) && md < 0) {
    diag_msg("           [WARN] negative median for ", cc,
             " - bg_correct() should not produce a net-negative distribution.")
  }
}
if (.ran == 0L) {
  diag_msg("  [CHECK-FAIL] no background-corrected columns (s*) found in ",
           "bgcorrected_out_merge.RData - names are: ",
           paste(head(names(bg), 30), collapse = ", "))
}

# ----------------------------------------------------------------
# DIAG 2: raw 99th percentiles (the hotspot event thresholds of manuscript
# section 2.5), compared against the expected values.
# ----------------------------------------------------------------
diag_section("R03-DIAG 2: 99th percentiles (manuscript section 2.5)")
e_m <- new.env(); load(file.path(BASE, "mobile.RData"), envir = e_m)
mob <- get(ls(e_m)[1], envir = e_m)
for (poll in names(REF$p99)) {
  if (poll %in% names(mob)) {
    p99_new <- as.numeric(stats::quantile(mob[[poll]], 0.99, na.rm = TRUE))
    diag_check_value(paste0("p99 ", poll), p99_new, REF$p99[[poll]], tol_pct = 10)
  }
}

# ----------------------------------------------------------------
# DIAG 3: segment-level ranges feeding Figure 2 text (Section 3.3)
# ----------------------------------------------------------------
diag_section("R03-DIAG 3: 500 m segment summaries (Figure 2 text ranges)")
segf <- file.path(BASE, "segment500_summaries_clean.RData")
if (file.exists(segf)) {
  e_s <- new.env(); load(segf, envir = e_s)
  segs <- get(ls(e_s)[1], envir = e_s)
  diag_msg("  Loaded segment summaries: ", paste(ls(e_s), collapse = ", "))
  if (is.data.frame(segs)) {
    num_cols <- names(segs)[vapply(segs, is.numeric, TRUE)]
    for (cc in num_cols[grepl("ppb|median|Benzene|Toluene|Xylene|Trimethyl|Sulfide|Cyanide",
                               num_cols, ignore.case = TRUE)]) {
      diag_msg(sprintf("  [RANGE] %-40s min: %-9s p99: %-9s max: %s",
                       cc, signif(min(segs[[cc]], na.rm = TRUE), 3),
                       signif(stats::quantile(segs[[cc]], 0.99, na.rm = TRUE), 3),
                       signif(max(segs[[cc]], na.rm = TRUE), 3)))
    }
  }
  diag_msg("  Manuscript ranges to verify against these (Section 3.3):")
  diag_msg("    benzene ~0-0.55 ppb; toluene up to ~1.2 ppb; H2S ~-1 to 2 ppb; HCN ~0.5-1.0 (max >=1.2) ppb")
} else diag_msg("  [WARN] segment summaries file not found: ", segf)

diag_msg("\nR03 complete. Regenerate Figure 2 with R_scripts/15_maps_for_500_m_segment.R when satisfied.")
