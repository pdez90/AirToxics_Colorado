# ==============================================================
# R07_plume_inversion.R
# Runs H2S plume identification + Gaussian plume inversion. This stage is
# sensitive to the H2S inlet delay (21 s CAT / 17 s EMU), which sets where
# along the route each plume is placed.
#
# Sources:
#   plume_scripts/P07_identify_and_plot_plumes_for_h2s.R
#   plume_scripts/P08_gaussian_plumes_h2s.R
# The simulations (P09, P10) depend only on synthetic data and are run separately.
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R07: H2S plume identification + Gaussian inversion")

t0 <- Sys.time()
source(file.path(PIPE, "plume_scripts", "P07_identify_and_plot_plumes_for_h2s.R"))
source(file.path(PIPE, "plume_scripts", "P08_gaussian_plumes_h2s.R"))
diag_msg("Plume scripts completed in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

# ----------------------------------------------------------------
# DIAG 1: plume funnel (candidates -> retained)
# ----------------------------------------------------------------
diag_section("R07-DIAG 1: plume filtering funnel")
fun_file <- file.path(BASE, "WWTP_H2S_plume_step_counts.csv")
if (file.exists(fun_file)) {
  fun <- utils::read.csv(fun_file)
  diag_msg("  Filtering funnel:")
  for (i in seq_len(nrow(fun))) diag_msg("    ", paste(names(fun), "=", unlist(fun[i, ]), collapse = "  "))
} else diag_msg("  [WARN] funnel file not found; read counts from script printout above.")
diag_msg(sprintf("  Expected: %d candidate events, %d retained.",
                 REF$plume_candidates, REF$plume_retained))

# ----------------------------------------------------------------
# DIAG 2: emission-rate estimates
# ----------------------------------------------------------------
diag_section("R07-DIAG 2: emission rates")
# P08_gaussian_plumes_h2s.R writes FinalFig/WWTP_H2S_inversion_all_scenarios_METRIC_TPY.csv (column tpy_metric).
.RES_REL <- file.path("FinalFig", "WWTP_H2S_inversion_all_scenarios_METRIC_TPY.csv")
res_new_f <- file.path(BASE, .RES_REL)
# Some scenarios intercept the plume beyond 2 sigma_y, where dividing by
# exp(-y^2/2 sigma_y^2) makes Q a property of the Gaussian tail rather than of
# the measurement; P08 flags those with `usable = FALSE`. The range is taken from
# the well-posed rows and the excluded ones are reported separately. Files
# without a `usable` column are reported with a warning that the range is unscreened.
summarize_res <- function(f, tag) {
  if (!file.exists(f)) { diag_msg("  [WARN] ", tag, " results not found: ", f); return(invisible(NULL)) }
  r <- utils::read.csv(f)
  er_col <- pick_emission_col(names(r))   # named, not guessed - see diagnostics_helpers.R

  if (!"usable" %in% names(r)) {
    v <- r[[er_col]]
    diag_msg(sprintf("  [%s] n=%d | %s: min %s | median %s | max %s",
                     tag, nrow(r), er_col, signif(min(v, na.rm = TRUE), 3),
                     signif(stats::median(v, na.rm = TRUE), 3), signif(max(v, na.rm = TRUE), 3)))
    diag_msg("  [", tag, "] NOTE: no `usable` column, so the range above is NOT ",
             "screened for ill-conditioned crosswind geometry.")
    return(invisible(v))
  }

  ok <- as.logical(r$usable) %in% TRUE
  v  <- r[[er_col]][ok]
  diag_msg(sprintf("  [%s] n=%d well-posed of %d | %s: min %s | median %s | max %s",
                   tag, sum(ok), nrow(r), er_col, signif(min(v, na.rm = TRUE), 3),
                   signif(stats::median(v, na.rm = TRUE), 3), signif(max(v, na.rm = TRUE), 3)))
  if (any(!ok)) {
    b <- r[[er_col]][!ok]
    diag_msg(sprintf(paste0("  [%s] EXCLUDED %d ill-conditioned rows (intercept beyond 2 sigma_y; ",
                            "they span %s-%s t/yr). These are not emission estimates and must not ",
                            "appear in the quoted range."),
                     tag, sum(!ok), signif(min(b, na.rm = TRUE), 3), signif(max(b, na.rm = TRUE), 3)))
  }
  invisible(v)
}
v_new <- summarize_res(res_new_f, "RUN")
if (!is.null(v_new)) {
  .rng <- REF$emission_range_tpy_wellposed
  in_range <- mean(v_new >= .rng[1] & v_new <= .rng[2], na.rm = TRUE)
  diag_msg(sprintf("  [CHECK] fraction of well-posed estimates within the expected %g-%g t/yr range: %.0f%%",
                   .rng[1], .rng[2], 100 * in_range))
  diag_msg(sprintf("  [RANGE] this run: min %s | median %s | max %s t/yr",
                   signif(min(v_new, na.rm = TRUE), 3),
                   signif(stats::median(v_new, na.rm = TRUE), 3),
                   signif(max(v_new, na.rm = TRUE), 3)))
}

# ----------------------------------------------------------------
# DIAG 3: physical sanity of retained plumes
# ----------------------------------------------------------------
diag_section("R07-DIAG 3: retained plume physical sanity")
diag_msg("  For each retained plume verify (from script output/figures):")
diag_msg("   - downwind distance in the robust window (~2-5 km per section 3.5);")
diag_msg("   - wind speed > 1 m/s and stable wind direction during transect;")
diag_msg("   - stability class consistent with daytime touchdown (A-D);")
diag_msg("   - plume shape approximately Gaussian (see FIG_H2S_* diagnostics PNGs).")
diag_msg("  QA figures regenerated by P07/P08 in ", BASE, " (FIG_H2S_*, QA_H2S_*).")

diag_msg("\nR07 complete.")
