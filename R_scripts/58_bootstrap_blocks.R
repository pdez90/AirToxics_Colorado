# ==============================================================
# 58  DAY-BOOTSTRAP UNCERTAINTY — block benzene + aggregate ratio
# Resamples sampling days with replacement (B=500), recomputing
# (a) each block's benzene median-of-daily-medians and
# (b) the population-weighted aggregate mobile:AirToxScreen ratio
#     (scaled x1.149; unit risk cancels).
# Reports: 95% CI on the aggregate ratio; for blocks whose point
# estimate exceeds 2x ATS, the bootstrap probability of remaining
# >2x; count of "robust" blocks (Pr >= 0.95).
# Outputs: TABLE_bootstrap_ratio.csv, TABLE_bootstrap_blocks.csv,
#          FinalFig/FIG_bootstrap_blocks.png
# Runtime ~10-20 min.
# ==============================================================
suppressPackageStartupMessages({ library(data.table); library(sf); library(ggplot2); library(scales) })
set.seed(42)
BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # was hard-coded to one machine

# Scaling factors are read from the file R04 writes rather than hard-coded, so this table and the block surface always use the same factors.
.sf_file <- file.path(BASE, "lacasa_scaling_factors_option1_binweighted.RData")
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
B <- 500; SCALE <- .sf_get("benzene", 1.149)
# Exposure basis: the mean of daily means is the primary statistic for
# concentrations, exposure and health; the median of daily medians is the
# supplementary analysis. EXPOSURE_BASIS=med_of_daily_med runs the supplementary
# version, written with a _medianbasis suffix so it never overwrites the primary.
EXPOSURE_BASIS <- Sys.getenv("EXPOSURE_BASIS", "mean_of_daily_mean")
stopifnot(EXPOSURE_BASIS %in% c("mean_of_daily_mean", "med_of_daily_med"))
.agg <- if (EXPOSURE_BASIS == "mean_of_daily_mean") mean else stats::median
.sfx <- if (EXPOSURE_BASIS == "mean_of_daily_mean") "" else "_medianbasis"
message("[BASIS] ", EXPOSURE_BASIS)
message(sprintf("[SCALING] benzene factor %.4f", SCALE))
# Use the background-corrected record: the statistic being bootstrapped is the population-weighted mobile : AirToxScreen ratio of 20_census_block_level_health_risks.R, computed from the background-corrected, scaled sBenzene surface.
load(file.path(BASE, "bgcorrected_out_merge.RData")); df <- as.data.table(df); gc()
df <- df[is.finite(sBenzene) & is.finite(Latitude) & is.finite(Longitude) &
         Site != "Goodrich Corporation (Collins Aerospace)"]
df[, day := as.Date(date)]
g <- st_read(file.path(BASE,"censusblocks_suncor_terminal_BINWEIGHTED_AB_COMMONBLOCKS.gpkg"), quiet=TRUE)
gll <- st_transform(g, 4326)
idcol <- grep("GEOID", names(gll), value=TRUE)[1]
# Assign points to blocks exactly as script 18 does: exact coordinates in the block CRS with st_join(join = st_within), so the bootstrap puts an interval on the same block surface.
gblk <- gll[, idcol]
pts <- st_as_sf(df[, .(row_id = .I, Longitude, Latitude)], coords = c("Longitude", "Latitude"), crs = 4326)
pts <- st_transform(pts, st_crs(g))
j <- st_join(pts, st_transform(gblk, st_crs(g)), join = st_within, left = FALSE)
j <- as.data.table(st_drop_geometry(j))[, .(row_id, block = get(idcol))]
df[, row_id := .I]
df <- merge(df, j, by = "row_id", allow.cartesian = TRUE)[!is.na(block)]
rm(pts, j); gc()
daily <- df[, .(dmed = .agg(sBenzene)), by=.(block, day)]
days <- sort(unique(daily$day))
message(uniqueN(daily$block), " blocks | ", length(days), " days | ",
        nrow(daily), " block-day rows")
ats <- as.data.table(st_drop_geometry(gll))
ats <- ats[, .(block=get(idcol), ats=benzene_ppb_airtox, pop=Population_airtox)]

full <- daily[, .(bval = .agg(dmed)), by=block]
full <- merge(full, ats, by="block")
# Restrict once to blocks where population, mobile value and AirToxScreen value are all usable, so numerator and denominator use the same blocks; no na.rm, so a future NA is an error.
.keep <- with(full, is.finite(bval) & is.finite(ats) & is.finite(pop) & pop > 0)
message(sprintf("  [BLOCKS] %d of %d blocks have finite mobile + AirToxScreen + population (%d dropped)",
                sum(.keep), nrow(full), sum(!.keep)))
full <- full[.keep]
ratio_full <- with(full, sum(pop*bval*SCALE)/sum(pop*ats))
gt2_full <- full[bval*SCALE/ats > 2, block]
message(sprintf("Point estimates: aggregate ratio %.3f | blocks >2x: %d",
                ratio_full, length(gt2_full)))

setkey(daily, day)
ratios <- numeric(B)
# number of blocks above 2x AirToxScreen in each replicate, over all blocks (the stability of the upper tail as a whole).
n_gt2_rep <- integer(B)
gt2_count <- setNames(integer(length(gt2_full)), gt2_full)
t0 <- Sys.time()
for (b in seq_len(B)) {
  sel <- data.table(day = sample(days, replace=TRUE))
  dd <- daily[sel, on="day", allow.cartesian=TRUE]
  bs <- dd[, .(bval = .agg(dmed)), by=block]
  bs <- merge(bs, ats, by="block")
  bs <- bs[is.finite(bval) & is.finite(ats) & is.finite(pop) & pop > 0]   # blocks where all three values are usable
  ratios[b] <- with(bs, sum(pop*bval*SCALE)/sum(pop*ats))
  n_gt2_rep[b] <- bs[bval*SCALE/ats > 2, .N]
  hit <- bs[block %in% gt2_full & bval*SCALE/ats > 2, block]
  gt2_count[hit] <- gt2_count[hit] + 1L
  if (b %% 50 == 0) message("  ", b, "/", B, " (",
      round(difftime(Sys.time(), t0, units="mins"),1), " min)")
}
ci <- quantile(ratios, c(.025,.975))
ci_n <- quantile(n_gt2_rep, c(.025, .5, .975), names = FALSE)
out1 <- data.table(ratio_point=round(ratio_full,3),
                   ci_lo=round(ci[1],3), ci_hi=round(ci[2],3), B=B,
                   n_gt2_point = length(gt2_full),
                   n_gt2_lo = ci_n[1], n_gt2_med = ci_n[2], n_gt2_hi = ci_n[3],
                   n_gt2_min = min(n_gt2_rep))
fwrite(out1, file.path(BASE, paste0("TABLE_bootstrap_ratio", .sfx, ".csv"))); print(out1)
out2 <- data.table(block=names(gt2_count),
                   pr_gt2 = round(gt2_count/B, 3))[order(-pr_gt2)]
fwrite(out2, file.path(BASE, paste0("TABLE_bootstrap_blocks", .sfx, ".csv")))
message("Blocks >2x with bootstrap Pr>=0.95: ", sum(out2$pr_gt2 >= 0.95),
        " | >=0.80: ", sum(out2$pr_gt2 >= 0.80), " | of ", nrow(out2))
pA <- ggplot(data.frame(r=ratios), aes(r)) +
  geom_histogram(bins=40, fill="#4292c6", color="grey30", linewidth=0.2) +
  geom_vline(xintercept=c(1, ratio_full), linetype=c(2,1),
             color=c("red","black")) +
  labs(title=sprintf("A) Aggregate mobile:AirToxScreen ratio  (point %.2f; 95%% CI %.2f-%.2f)",
                     ratio_full, ci[1], ci[2]),
       x="Bootstrap ratio (500 day-resamples)", y="Count") + theme_bw(base_size=11)
pB <- ggplot(out2, aes(pr_gt2)) +
  geom_histogram(bins=20, fill="#e34a33", color="grey30", linewidth=0.2) +
  geom_vline(xintercept=0.95, linetype=2) +
  labs(title=sprintf("B) Robustness of the %d blocks exceeding 2x AirToxScreen", nrow(out2)),
       x="Bootstrap probability the block remains >2x", y="Blocks") +
  theme_bw(base_size=11)
library(patchwork)
ggsave(file.path(BASE,"FinalFig", paste0("FIG_bootstrap_blocks", .sfx, ".png")), pA/pB,
       width=8.5, height=7, dpi=400, bg="white")
message("[Saved] FinalFig/FIG_bootstrap_blocks.png  DONE.")
