# ==============================================================
# R02_wind_merge.R
# Runs the EPA AQS wind merge on the delay-corrected dataset, then checks
# the join rate and the median station distance against the expected values.
#
# Sources:
#   R_scripts/05_wind_speed_and_direction.R
#   R_scripts/06_merge_with_wind.R
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R02: Wind merge")

t0 <- Sys.time()
source(file.path(BASE, "R_scripts", "05_wind_speed_and_direction.R"))
source(file.path(BASE, "R_scripts", "06_merge_with_wind.R"))
diag_msg("Section scripts completed in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

# The merge script produces the merged object; select it by content (the joined wind columns must be present) rather than by name order.
.has_wind <- function(nm) {
  o <- try(get(nm), silent = TRUE)
  !inherits(o, "try-error") && is.data.frame(o) && all(c("ws", "wd") %in% names(o))
}
cand <- intersect(c("df_out", "out", "df"), ls())
merged_name <- Filter(.has_wind, cand)
if (!length(merged_name)) {
  stop("R02: no post-merge object with ws/wd found among: ",
       paste(cand, collapse = ", "),
       " - script 06 did not produce a joined table, so the wind-join ",
       "diagnostics cannot run.")
}
merged_name <- merged_name[[1]]
m <- get(merged_name)
diag_msg("Using merged object: ", merged_name,
         "  (", nrow(m), " rows; has dist_km: ", "dist_km" %in% names(m), ")")

diag_section("R02-DIAG: wind join quality")
diag_df_summary(m, "merged mobile+wind", key_cols = c("ws", "wd"))

if (all(c("ws", "wd") %in% names(m))) {
  miss_pct <- 100 * mean(is.na(m$ws) | is.na(m$wd))
  diag_check_value("% rows missing wind", miss_pct, REF$missing_wind_pct, tol_pct = 25)
}
if ("dist_km" %in% names(m)) {
  diag_check_value("median distance to met station (km)", stats::median(m$dist_km, na.rm = TRUE),
                   REF$median_dist_met_km, tol_pct = 25)
}

# The object inside mobile_wswd.RData is `out` (06_merge_with_wind.R).
diag_rdata_rows("mobile_wswd.RData", "out")

diag_msg("\nR02 complete.")
