# ==============================================================
# diagnostics_helpers.R
# Shared diagnostics for the pipeline wrappers.
# Source this at the top of every R* wrapper script.
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
BASE    <- SUNCOR_BASE
PIPE    <- file.path(BASE, "rerun_pipeline")
LOGDIR  <- file.path(PIPE, "logs")
dir.create(LOGDIR, showWarnings = FALSE, recursive = TRUE)

# One log file per pipeline run-session (set once, reused if already set)
if (!exists(".DIAG_LOG")) {
  .DIAG_LOG <<- file.path(LOGDIR, paste0("diagnostics_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
}

diag_msg <- function(...) {
  txt <- paste0(...)
  message(txt)
  cat(txt, "\n", file = .DIAG_LOG, append = TRUE)
}

diag_section <- function(title) {
  bar <- strrep("=", 66)
  diag_msg("\n", bar, "\nDIAG | ", title, "   [", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "]\n", bar)
}

# Compare a computed value against its expected value. Flags relative
# differences larger than tol_pct.
diag_check_value <- function(label, new, reference, tol_pct = 15) {
  if (is.null(new) || length(new) == 0 || all(is.na(new))) {
    diag_msg(sprintf("  [CHECK-FAIL] %-45s computed value is NA/empty (expected: %s)", label, paste(signif(reference, 4), collapse = ", ")))
    return(invisible(FALSE))
  }
  pct <- 100 * (new - reference) / ifelse(reference == 0, NA, reference)
  flag <- ifelse(is.na(pct) | abs(pct) > tol_pct, "  <-- differs from the expected value beyond tolerance", "")
  diag_msg(sprintf("  [CHECK] %-45s expected: %-10s computed: %-10s (%+.1f%%)%s",
                   label, paste(signif(reference, 4), collapse = ","),
                   paste(signif(new, 4), collapse = ","), pct, flag))
  invisible(abs(pct) <= tol_pct)
}

# Quick data.frame health report
diag_df_summary <- function(df, name, key_cols = NULL) {
  diag_msg(sprintf("  [DF] %s: %s rows x %s cols", name, format(nrow(df), big.mark = ","), ncol(df)))
  if ("date" %in% names(df)) {
    diag_msg(sprintf("       date range: %s to %s", min(df$date, na.rm = TRUE), max(df$date, na.rm = TRUE)))
  }
  if ("Asset" %in% names(df)) {
    tb <- table(df$Asset, useNA = "ifany")
    diag_msg(paste0("       Asset counts: ", paste(names(tb), format(as.integer(tb), big.mark = ","), sep = "=", collapse = " | ")))
  }
  cols <- if (is.null(key_cols)) intersect(
    c("Benzene_ppb","Toluene_ppb","Trimethylbenzene_ppb","Xylene_ppb",
      "Hydrogen_Sulfide_ppb","Hydrogen_Cyanide_ppb","ws","wd","Latitude","Longitude"),
    names(df)) else intersect(key_cols, names(df))
  for (cc in cols) {
    v <- df[[cc]]
    diag_msg(sprintf("       %-24s NA: %5.1f%%  median: %-10s p99: %-10s max: %s",
                     cc, 100 * mean(is.na(v)),
                     signif(stats::median(v, na.rm = TRUE), 4),
                     signif(stats::quantile(v, 0.99, na.rm = TRUE), 4),
                     signif(max(v, na.rm = TRUE), 4)))
  }
  invisible(NULL)
}

# Report the row count of an .RData output.
# obj_name = name of the object inside the RData (e.g., "df_out").
diag_rdata_rows <- function(filename, obj_name) {
  f <- file.path(BASE, filename)
  n <- NA_integer_
  if (file.exists(f)) {
    e <- new.env(); load(f, envir = e)
    nm <- if (obj_name %in% ls(e)) obj_name else ls(e)[1]
    obj <- get(nm, envir = e)
    if (is.data.frame(obj)) n <- nrow(obj)
  }
  diag_msg(sprintf("  [ROWS] %-50s %s", filename, format(n, big.mark = ",")))
  invisible(n)
}

# ---------------------------------------------------------------
# Expected values. Every stage checks the numbers it computes against these;
# differences beyond tolerance are flagged.
# ---------------------------------------------------------------
REF <- list(
  # instrument delays (seconds)
  delay_cat = c(btex = 4,   hcn = 6,   h2s = 21),
  delay_emu = c(btex = 5,   hcn = 3,   h2s = 17),

  # wind merge (manuscript section 2.3)
  missing_wind_pct = 0,
  median_dist_met_km = 4.51,

  # pollutant-specific 99th percentiles (ppb; manuscript section 2.5).
  # H2S and HCN hold one value per 5-s / 2-s bin.
  p99 = c(Benzene_ppb = 1.8, Toluene_ppb = 3.8, Trimethylbenzene_ppb = 2.14,
          Xylene_ppb = 2.83, Hydrogen_Sulfide_ppb = 5.0, Hydrogen_Cyanide_ppb = 11),

  # La Casa temporal scaling factors (manuscript section 2.2, Figure S4.1).
  # Benzene comes from the summer-2024 Vocus 2R deployment only.
  scaling = c(benzene = 1.309, toluene = 1.274, xylene = 1.443),

  # block benzene risk on the mean-of-daily-means basis (manuscript section 3.2)
  n_blocks = 1667, population = 126527,
  risk_airtox = c(0.117, 0.416), risk_mobile = c(0.165, 0.587), risk_ratio = 1.41,

  # hotspot pipeline counts (manuscript section 2.5)
  dbscan_initial = 2763, clusters_ge2 = 37, clusters_ge3 = 15, clusters_ge4 = 6,
  final_groups = 15,

  # plume inversion (manuscript section 3.5)
  plume_candidates = 37, plume_retained = 4,
  emission_range_tpy_wellposed = c(126, 3929),
  emission_baseline_mean_tpy = 1036
)

# The emission column of P08's output is `tpy_metric` (metric tons/year);
# `Q_ppm_m3_s` is a volumetric quantity in ppm*m3/s. Name the column rather than
# matching on words, and refuse to fall back to a unit we cannot identify.
pick_emission_col <- function(nms) {
  if ("tpy_metric" %in% nms) return("tpy_metric")
  hit <- grep("^tpy|tons_per_year|t_per_yr|_tpy$", nms, ignore.case = TRUE, value = TRUE)
  if (length(hit)) return(hit[1])
  stop("No metric-tons/year column found (looked for `tpy_metric`). Columns present: ",
       paste(nms, collapse = ", "),
       ". Refusing to guess - `Q_ppm_m3_s` and `kg_s` are NOT t/yr.")
}

diag_msg("diagnostics_helpers.R loaded. Log: ", .DIAG_LOG)
