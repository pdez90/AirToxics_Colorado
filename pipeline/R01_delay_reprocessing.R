# ==============================================================
# R01_delay_reprocessing.R
# Runs raw-data loading + the asset-specific delay alignment
# (CAT: BTEX 4 s, HCN 6 s, H2S 21 s; EMU: BTEX 5 s, HCN 3 s, H2S 17 s),
# producing mobile.csv / mobile.RData, then runs diagnostics.
#
# Sources the section scripts:
#   R_scripts/01_libraries.R
#   R_scripts/02_newmobile_data.R
#   R_scripts/03_checks_flags.R   <- contains .asset_delay()
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R01: Raw data, QA/QC and asset-specific delays")

t0 <- Sys.time()
source(file.path(BASE, "R_scripts", "01_libraries.R"))
source(file.path(BASE, "R_scripts", "02_newmobile_data.R"))
source(file.path(BASE, "R_scripts", "03_checks_flags.R"))
diag_msg("Section scripts completed in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

# ----------------------------------------------------------------
# DIAG 1: unit-test the delay function itself
# ----------------------------------------------------------------
diag_section("R01-DIAG 1: .asset_delay() unit tests")
tests <- list(
  c("CAT", "btex", 4),  c("CAT", "hcn", 6),  c("CAT", "h2s", 21),
  c("EMU", "btex", 5),  c("EMU", "hcn", 3),  c("EMU", "h2s", 17),
  c("cat", "h2s", 21),                      # case-insensitivity
  c(" CAT ", "btex", 4),
  c("Emu", "hcn", 3)
)
all_pass <- TRUE
for (tt in tests) {
  got <- .asset_delay(tt[1], tt[2])
  pass <- isTRUE(all.equal(as.numeric(got), as.numeric(tt[3])))
  if (!pass) all_pass <- FALSE
  diag_msg(sprintf("  [%s] .asset_delay('%s','%s') = %s (expected %s)",
                   ifelse(pass, "PASS", "FAIL"), tt[1], tt[2], got, tt[3]))
}
# vectorized behaviour (per-row delays)
v <- .asset_delay(c("CAT", "EMU", "CAT"), "h2s")
diag_msg(sprintf("  [%s] vectorized h2s delays for c(CAT,EMU,CAT): %s (expected 21,17,21)",
                 ifelse(identical(as.numeric(v), c(21, 17, 21)), "PASS", "FAIL"),
                 paste(v, collapse = ",")))
if (!all_pass) stop("Delay unit tests FAILED — do not proceed.")

# ----------------------------------------------------------------
# DIAG 2: dataset health report
# ----------------------------------------------------------------
diag_section("R01-DIAG 2: mobile.RData health")
diag_df_summary(df_out, "df_out")

diag_msg("\nR01 complete. Outputs: mobile.csv, mobile.RData.")
