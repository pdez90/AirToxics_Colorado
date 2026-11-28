# ==============================================================
# 48  LA CASA SCALING-FACTOR SENSITIVITY (SI)
# Recomputes the temporal scaling factor under five constructions
# and propagates each to the benzene risk comparison. Because the
# scaling is a single multiplicative factor applied to block
# concentrations, and risk is linear in concentration, the risk
# range and the mobile:AirToxScreen ratio scale exactly with s.
# Constructions:
#   A binweighted  - baseline: La Casa 24/7 mean / mobile-bin-weighted
#                    La Casa mean (weekday x hour bins; script 17)
#   B window       - La Casa 24/7 mean / La Casa weekday 08-15h mean
#   C hour_only    - weights by hour of day only (ignore weekday)
#   D median       - medians in place of means (24/7 median /
#                    weighted median-of-bin-medians)
#   E none         - no scaling (s = 1)
# Outputs:
#   TABLE_scaling_sensitivity.csv
#   FinalFig/FIG_scaling_sensitivity.png
# ==============================================================

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
suppressPackageStartupMessages({
  library(data.table); library(lubridate); library(ggplot2); library(scales)
})

BASE <- SUNCOR_BASE

# canonical anchors (delay-corrected pipeline)

# Scaling factors are read from the file R04 writes rather than hard-coded, so this table and the block surface always use the same factors.
.sf_file <- file.path(SUNCOR_BASE, "lacasa_scaling_factors_option1_binweighted.RData")
.sf_get <- function(pol, fallback = NULL) {
  # The factor is read from the La Casa output of script 17; a missing or
  # malformed file stops the script rather than falling back to a typed-in
  # constant that could be stale.
  if (!file.exists(.sf_file))
    stop("[SCALING] ", basename(.sf_file), " not found - run R_scripts/17 (pipeline R04) first.")
  e <- new.env(); load(.sf_file, envir = e)
  o <- get(ls(e)[1], envir = e)
  if (!all(c("pollutant", "ratio_all_over_mobilelike") %in% names(o)))
    stop("[SCALING] ", basename(.sf_file), " lacks pollutant / ratio_all_over_mobilelike columns.")
  r <- as.numeric(o[["ratio_all_over_mobilelike"]])[match(pol, o[["pollutant"]])]
  if (length(r) != 1L || !is.finite(r)) stop("[SCALING] no finite factor for ", pol, " in ", basename(.sf_file))
  r
}
S_BASE_BENZ <- .sf_get("benzene", 1.149)   # baseline benzene factor, from R04

# Risk anchors are read from the file 19/R05 writes rather than hard-coded, so every row of TABLE_scaling_sensitivity_risk.csv and Figure S4.9 sit on the current surface.
.risk_file <- file.path(BASE, "FinalFig",
                        "benzene_risk_summary_BINWEIGHTED_COMMONBLOCKS.csv")
.risk_anchor <- function() {
  if (!file.exists(.risk_file))   # no typed-in fallback: those were median-basis values
    stop("[RISK] ", basename(.risk_file), " absent - run 19/20 (block risk) first")
  r <- data.table::fread(.risk_file)
  g <- function(pat, col) as.numeric(r[[col]][grep(pat, r$metric)][1])
  lo <- g("^Mobile", "risk_5_75");  hi <- g("^Mobile", "risk_20_40")
  al <- g("^AirToxScreen", "risk_5_75"); ah <- g("^AirToxScreen", "risk_20_40")
  pm <- g("^Mobile", "pop_weighted_mean_ppb"); pa <- g("^AirToxScreen", "pop_weighted_mean_ppb")
  nb <- g("^Mobile", "n_blocks")
  stopifnot(all(is.finite(c(lo, hi, al, ah, pm, pa, nb))))
  # the ratio must agree whether taken on concentrations or on either risk
  # endpoint - excess risk is linear in concentration, so a disagreement here
  # means the file is not what this script thinks it is
  rr <- c(pm / pa, lo / al, hi / ah)
  if (diff(range(rr)) > 1e-6)
    warning("[RISK] ratio disagrees across metrics: ", paste(round(rr, 6), collapse = " / "))
  list(lo = lo, hi = hi, ats_lo = al, ats_hi = ah, ratio = mean(rr), n_blocks = nb)
}
.ra <- .risk_anchor()
RISK_LO <- .ra$lo; RISK_HI <- .ra$hi     # mobile risk range at S_BASE_BENZ
ATS_LO  <- .ra$ats_lo; ATS_HI <- .ra$ats_hi
RATIO_BASE <- .ra$ratio; N_BLOCKS <- .ra$n_blocks
message(sprintf("[RISK] baseline anchors: mobile %.3f-%.3f | AirToxScreen %.3f-%.3f | ratio %.3f",
                RISK_LO, RISK_HI, ATS_LO, ATS_HI, RATIO_BASE))

# ---- mobile bin weights ---------------------------------------
message("Loading mobile data for bin weights...")
load(file.path(BASE, "mobile_wswd.RData"))   # out
DT <- as.data.table(out); rm(out); gc()
DT <- DT[Site != "Goodrich Corporation (Collins Aerospace)"]
DT[, `:=`(wday_num = as.integer(strftime(date, "%u")),
          hour_of_day = hour(date))]
mob_w <- DT[, .N, by = .(wday_num, hour_of_day)][, w := N / sum(N)][]
mob_h <- DT[, .N, by = hour_of_day][, w := N / sum(N)][]
message("  mobile bins: ", nrow(mob_w), " (weekday x hour), ",
        nrow(mob_h), " (hour only)")
rm(DT); gc()

# ---- La Casa (same three files as script 17) ------------------
# The ascent files carry four time columns: 1 MST clock, 2 MST as YYYYMMDDhhmmss,
# 3 MDT clock, 4 MDT as YYYYMMDDhhmmss. The mobile record carries the MST wall
# clock, so La Casa is read from column 1 (MST).
rd <- function(f, cn, parser) {
  x <- read.csv(file.path(BASE, f), stringsAsFactors = FALSE)
  colnames(x) <- cn
  x$date <- parser(x$date)
  if ("date_mst" %in% cn) {                 # ascent files: use the MST column
    .mst <- parser(x$date_mst)
    .off <- as.numeric(difftime(x$date, .mst, units = "hours"))
    stopifnot(all(is.na(.off) | .off %in% c(0, 1)))
    x$date <- .mst
  }
  x
}
cn12 <- c("date_mst","date_mst1","date","date_mdt","benzene","toluene",
          "xylene","wd","ws","temp_far","temp_c","rh")
lc1 <- rd("ascent_2023.csv", cn12, dmy_hm)
# The summer-2023 deployment is the Vocus Elf, whose benzene is not reported
# (MS 2.2: unit-mass-resolution interference; it averages ~1.8 ppb against ~0.16 ppb
# from the Vocus 2R in summer 2024). La Casa benzene therefore comes from the
# summer-2024 Vocus 2R only; toluene and xylene use all three deployments.
lc1$benzene <- NA_real_
lc2 <- rd("ascent_2024.csv", cn12, dmy_hm)
lc3 <- rd("lacasa3.csv", c("date","toluene","xylene"), mdy_hm)
lc3$benzene <- NA_real_
lc <- rbindlist(list(lc1[, c("date","benzene","toluene","xylene")],
                     lc2[, c("date","benzene","toluene","xylene")],
                     lc3[, c("date","benzene","toluene","xylene")]),
                use.names = TRUE)
lc <- lc[!is.na(date)]
lc[, `:=`(wday_num = as.integer(strftime(date, "%u")),
          hour_of_day = hour(date))]
message("La Casa rows: ", nrow(lc), " | span ", min(lc$date), " - ", max(lc$date))

wmean <- function(x, w) { ok <- is.finite(x) & is.finite(w)
  if (!any(ok)) return(NA_real_); sum(x[ok] * w[ok]) / sum(w[ok]) }

factors <- list(); factors_raw <- list()
for (poll in c("benzene", "toluene", "xylene")) {
  v <- lc[[poll]]
  overall_mean <- mean(v, na.rm = TRUE)
  overall_med  <- median(v, na.rm = TRUE)
  # A binweighted (baseline construction)
  binm <- lc[, .(m = mean(get(poll), na.rm = TRUE),
                 md = median(get(poll), na.rm = TRUE)),
             by = .(wday_num, hour_of_day)]
  binm <- merge(binm, mob_w, by = c("wday_num", "hour_of_day"))
  sA <- overall_mean / wmean(binm$m, binm$w)
  # B simple weekday-daytime window
  win <- lc[wday_num <= 5 & hour_of_day >= 8 & hour_of_day <= 15]
  sB <- overall_mean / mean(win[[poll]], na.rm = TRUE)
  # C hour-only weights
  hm <- lc[, .(m = mean(get(poll), na.rm = TRUE)), by = hour_of_day]
  hm <- merge(hm, mob_h, by = "hour_of_day")
  sC <- overall_mean / wmean(hm$m, hm$w)
  # D median-based
  sD <- overall_med / wmean(binm$md, binm$w)
  factors[[poll]] <- data.table(
    pollutant = poll,
    A_binweighted = round(sA, 3), B_window = round(sB, 3),
    C_hour_only = round(sC, 3), D_median = round(sD, 3), E_none = 1)
  # unrounded factors for the risk propagation, so that the baseline row reproduces
  # the section 3.2 risk range exactly (rounding s first moved 0.1655 to 0.166)
  factors_raw[[poll]] <- data.table(pollutant = poll, A_binweighted = sA, B_window = sB,
                                    C_hour_only = sC, D_median = sD, E_none = 1)
  message(sprintf("%-8s A=%.3f  B=%.3f  C=%.3f  D=%.3f", poll, sA, sB, sC, sD))
}
factors <- rbindlist(factors); factors_raw <- rbindlist(factors_raw)

# validate baseline reproduction
sA_benz <- factors[pollutant == "benzene", A_binweighted]
message("Baseline benzene factor reproduced: ", sA_benz,
        " (canonical ", S_BASE_BENZ, "; should agree within ~2%)")

# ---- propagate to benzene risk --------------------------------
risk <- factors_raw[pollutant == "benzene",
                    .(construction = c("A_binweighted", "B_window",
                                       "C_hour_only", "D_median", "E_none"),
                      s = c(A_binweighted, B_window, C_hour_only, D_median, 1))]
risk[, `:=`(
  risk_lo = round(RISK_LO * s / S_BASE_BENZ, 3),
  risk_hi = round(RISK_HI * s / S_BASE_BENZ, 3),
  ratio_vs_ATS = round(RATIO_BASE * s / S_BASE_BENZ, 2))]
out <- merge(factors, risk[construction == "A_binweighted",
                           .(pollutant = "benzene")], by = "pollutant",
             all.x = TRUE)
fwrite(factors, file.path(BASE, "TABLE_scaling_sensitivity_factors.csv"))
fwrite(risk, file.path(BASE, "TABLE_scaling_sensitivity_risk.csv"))
print(factors); print(risk)

# ---- figure ---------------------------------------------------
lab <- c(A_binweighted = "A: bin-weighted\n(baseline)",
         B_window = "B: weekday\n08-15h window", C_hour_only = "C: hour-only\nweights",
         D_median = "D: median-\nbased", E_none = "E: no\nscaling")
risk[, clab := factor(lab[construction], levels = lab)]
# CAPTION. Built from the anchors and wrapped to the width of the panel.
CAP <- paste(
  sprintf(paste0("Red dashed line: parity with AirToxScreen (%.3f-%.3f excess cases ",
                 "across %s common blocks)."), ATS_LO, ATS_HI,
          format(N_BLOCKS, big.mark = ",")),
  paste0("Labels give the benzene scaling factor s and the resulting mobile risk range; ",
         "risk scales exactly linearly with s."),
  sep = "\n")
# Wrap at 125 characters: a 114-character line renders with clear margin inside the 8.5 in panel at 8.5 pt.
stopifnot(max(nchar(strsplit(CAP, "\n", fixed = TRUE)[[1]])) <= 125)

p <- ggplot(risk, aes(clab, ratio_vs_ATS)) +
  geom_col(fill = "#4292c6", width = 0.6, color = "grey20", linewidth = 0.2) +
  geom_hline(yintercept = 1, linetype = 2, color = "red") +
  geom_text(aes(label = sprintf("s = %.3f\nrisk %.3f-%.3f", s, risk_lo, risk_hi)),   # 3 dp, matching the factor table
            vjust = -0.25, size = 3.1, lineheight = 0.95) +
  scale_y_continuous(limits = c(0, max(risk$ratio_vs_ATS) * 1.25)) +
  labs(x = NULL,
       y = "Aggregate mobile : AirToxScreen risk ratio",
       caption = CAP) +
  theme_bw(base_size = 12) +
  theme(plot.caption = element_text(size = 8.5, hjust = 0))
ggsave(file.path(BASE, "FinalFig", "FIG_scaling_sensitivity.png"),
       p, width = 8.5, height = 5.2, dpi = 400, bg = "white")
message("[Saved] FinalFig/FIG_scaling_sensitivity.png")
message("DONE.")
