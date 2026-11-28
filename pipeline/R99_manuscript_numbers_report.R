# ==============================================================
# R99_manuscript_numbers_report.R
# Run LAST. Collates the manuscript-relevant numbers computed by the
# pipeline, beside their expected values (REF in diagnostics_helpers.R),
# into one CSV + console report.
# Output: rerun_pipeline/manuscript_numbers.csv
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
source(file.path(SUNCOR_BASE, "rerun_pipeline/diagnostics_helpers.R"))
diag_section("R99: Manuscript numbers")

rows <- list()
add_row <- function(section, item, expected, value) {
  rows[[length(rows) + 1]] <<- data.frame(
    manuscript_section = section, item = item,
    expected = as.character(expected), value = as.character(value),
    stringsAsFactors = FALSE)
  diag_msg(sprintf("  %-10s %-46s expected: %-22s value: %s", section, item, expected, value))
}

load_first <- function(f) {
  if (!file.exists(f)) return(NULL)
  e <- new.env(); load(f, envir = e); get(ls(e)[1], envir = e)
}

# ---- 1. dataset size (section 3.1) ----
mob <- load_first(file.path(BASE, "mobile.RData"))
add_row("3.1", "mobile record (rows)", "-",
        ifelse(is.null(mob), NA, format(nrow(mob), big.mark = ",")))

# ---- 2. 99th percentile thresholds (section 2.5) ----
if (!is.null(mob)) {
  for (poll in names(REF$p99)) {
    if (poll %in% names(mob)) {
      add_row("2.5", paste0("99th percentile ", poll, " (ppb)"), REF$p99[[poll]],
              signif(stats::quantile(mob[[poll]], .99, na.rm = TRUE), 3))
    }
  }
}

# ---- 3. medians (section 3.1) ----
if (!is.null(mob)) {
  for (poll in c("Benzene_ppb", "Hydrogen_Sulfide_ppb", "Hydrogen_Cyanide_ppb")) {
    if (poll %in% names(mob)) {
      add_row("3.1", paste0("median ", poll, " (ppb)"), "-",
              signif(stats::median(mob[[poll]], na.rm = TRUE), 3))
    }
  }
}

# ---- 4. scaling factors (section 2.2, Figure S4.1) ----
sf <- load_first(file.path(BASE, "lacasa_scaling_factors_option1_binweighted.RData"))
# Read the ratios by name (unlist() would flatten the 3 x 4 scale_factors table column-major).
.sf_str <- function(o) {
  if (is.null(o)) return(NA_character_)
  if (!all(c("pollutant", "ratio_all_over_mobilelike") %in% names(o))) return(NA_character_)
  paste(signif(as.numeric(o[["ratio_all_over_mobilelike"]])[
          match(c("benzene", "toluene", "xylene"), o[["pollutant"]])], 4), collapse = "/")
}
add_row("2.2", "La Casa scaling factors (benzene/toluene/xylene)",
        paste(REF$scaling, collapse = "/"), .sf_str(sf))

# ---- 5. blocks + population (section 3.2) ----
# The block file is script 18's censusblocks_..._BINWEIGHTED_AB.RData.
.BLOCKS_FILE <- "censusblocks_suncor_terminal_BINWEIGHTED_AB.RData"
bl <- load_first(file.path(BASE, .BLOCKS_FILE))
add_row("3.2", "census blocks with >=1 mobile point", "-",
        ifelse(is.null(bl), NA, nrow(bl)))

# The row above counts blocks with mobile coverage. The manuscript's block and
# resident counts are the common blocks (AirToxScreen benzene + mobile benzene +
# population > 0) written by 20_census_block_level_health_risks.R to
# BASE/FinalFig/. Name the exact file script 20 writes and warn if it is absent.
.rc <- file.path(BASE, "FinalFig", "benzene_risk_summary_BINWEIGHTED_COMMONBLOCKS.csv")
if (file.exists(.rc)) {
  .rcx <- try(utils::read.csv(.rc), silent = TRUE)
  if (!inherits(.rcx, "try-error") && "n_blocks" %in% names(.rcx)) {
    add_row("3.2", "common census blocks", REF$n_blocks, .rcx$n_blocks[1])
    # script 20 names this column `total_population_used`, not `population`
    .popcol <- intersect(c("total_population_used", "population"), names(.rcx))
    if (length(.popcol)) {
      add_row("3.2", "population in common blocks", REF$population, .rcx[[.popcol[1]]][1])
    }
    add_row("3.2", "common-blocks file last written", "-",
            format(file.info(.rc)$mtime, "%Y-%m-%d %H:%M"))
    if (all(c("risk_5_75", "risk_20_40") %in% names(.rcx))) {
      for (k in seq_len(nrow(.rcx)))
        add_row("3.2", paste0("benzene risk, ", .rcx$metric[k]),
                paste0("AirToxScreen ", paste(REF$risk_airtox, collapse = "-"), " / mobile ",
                       paste(REF$risk_mobile, collapse = "-")),
                sprintf("%.3f (5.75) / %.3f (20.40)", .rcx$risk_5_75[k], .rcx$risk_20_40[k]))
    }
  }
} else {
  warning("R99: ", basename(.rc), " not found - run R04b (which sources ",
          "script 20) before reporting manuscript numbers")
  add_row("3.2", "common census blocks", REF$n_blocks, "NOT FOUND - run R04b")
}

# ---- 6. hotspot groups (sections 2.5 and 3.4) ----
gcount <- function(f) {
  if (!file.exists(f)) return(NA)
  x <- utils::read.csv(f)
  gc <- grep("group", names(x), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(gc)) nrow(x) else length(unique(x[[gc]]))
}
add_row("3.4", "persistent multi-pollutant hotspot groups", REF$final_groups,
        gcount(file.path(BASE, "MASTER_hotspot_group_index.csv")))

# ---- 7. plume funnel + emission rates (section 3.5) ----
fun_str <- function(f) {
  if (!file.exists(f)) return(NA)
  x <- utils::read.csv(f); paste(apply(x, 1, paste, collapse = ":"), collapse = " | ")
}
add_row("3.5", "plume filtering funnel",
        sprintf("%d candidates, %d retained", REF$plume_candidates, REF$plume_retained),
        fun_str(file.path(BASE, "WWTP_H2S_plume_step_counts.csv")))

# The range is screened to the scenarios P08 marks `usable = TRUE` (intercepts within 2 sigma_y); the excluded span is reported separately.
res_str <- function(f) {
  if (!file.exists(f)) return(NA)
  r <- utils::read.csv(f)
  er <- pick_emission_col(names(r))
  if (!"usable" %in% names(r))
    return(sprintf("n=%d, range %s-%s t/yr (not screened for well-posedness)",
                   nrow(r), signif(min(r[[er]], na.rm = TRUE), 3),
                   signif(max(r[[er]], na.rm = TRUE), 3)))
  ok <- as.logical(r$usable) %in% TRUE
  v  <- r[[er]][ok]
  out <- sprintf("n=%d well-posed of %d, range %s-%s t/yr", sum(ok), nrow(r),
                 signif(min(v, na.rm = TRUE), 3), signif(max(v, na.rm = TRUE), 3))
  if (any(!ok)) {
    b <- r[[er]][!ok]
    out <- paste0(out, sprintf(", %d ill-conditioned rows excluded (%s-%s t/yr, not emission estimates)",
                               sum(!ok), signif(min(b, na.rm = TRUE), 3),
                               signif(max(b, na.rm = TRUE), 3)))
  }
  out
}
# P08 writes FinalFig/WWTP_H2S_inversion_all_scenarios_METRIC_TPY.csv.
add_row("3.5", "H2S emission rates (t/yr, metric)",
        paste0(paste(REF$emission_range_tpy_wellposed, collapse = "-"), " t/yr (well-posed)"),
        res_str(file.path(BASE, "FinalFig", "WWTP_H2S_inversion_all_scenarios_METRIC_TPY.csv")))

# ---- write report ----
rep <- do.call(rbind, rows)
out_csv <- file.path(PIPE, "manuscript_numbers.csv")
utils::write.csv(rep, out_csv, row.names = FALSE)
diag_msg("\nReport written: ", out_csv)
