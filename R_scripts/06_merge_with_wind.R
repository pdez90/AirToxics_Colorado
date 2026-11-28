# ==============================================================
# 06  Merge with wind
# ==============================================================

#Merge with wind

# ============================================================
# Join MOBILE (df) to WIND (wind) by:
#   - same-hour (floor to hour) wind values
#   - choose the CLOSEST station that has NON-NA ws & wd for that hour
#   - optional max distance cap (km)
# Efficient approach: compute station rank once using sf, then pick first
# station with available wind for each (Asset,Site,hour).
# ============================================================
SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
require(tidyverse)
suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(lubridate)
  library(units)
})

load(file.path(SUNCOR_BASE, "wind_suncor_pueblo1.RData"))
wind <- wind_2023 %>%
  dplyr::rename(
    Lat = Latitude,
    Lon = Longitude
  )
rm(wind_2023)

load(file.path(SUNCOR_BASE, "mobile.RData"))
df <- df_out
rm(df_out)

# The *_raw columns carry the delivered (un-averaged) H2S/HCN signal that the plume
# detector in P07 needs; native-cadence averaging (03, section 3b) flattens the plume
# shape. They exist only when NATIVE_CADENCE is TRUE in 03_checks_flags.R, so fail if
# they are missing.
stopifnot(
  "mobile.RData lacks the *_raw columns: set NATIVE_CADENCE <- TRUE in 03_checks_flags.R and re-run 03 before 06" =
    all(c("Hydrogen_Sulfide_ppb_raw", "Hydrogen_Cyanide_ppb_raw") %in% names(df))
)
message("[GUARD] raw (un-averaged) H2S/HCN columns present - plume exemption will be available downstream.")

df <- df %>%
   dplyr::select(
    date,
    Asset,
    Site,
    Latitude,
    Longitude,
    ws,
    wd,
    Relative_Humidity_percent,
    Pressure_mb,
    Temperature_F,
    Benzene_ppb,
    Toluene_ppb,
    Trimethylbenzene_ppb,
    Xylene_ppb,
    Hydrogen_Sulfide_ppb,
    Hydrogen_Cyanide_ppb,
    dplyr::all_of(c("Hydrogen_Sulfide_ppb_raw", "Hydrogen_Cyanide_ppb_raw")),  # raw H2S/HCN for the plume branch
    # The bin means repeated on every delivered second (03, section 3d) are needed for row-by-row correlations with the 1-s aromatics (07, FIG_A, tests).
    dplyr::any_of(c("Hydrogen_Sulfide_ppb_rep", "Hydrogen_Cyanide_ppb_rep")),
    AssetSiteDay,
    interpolated
  ) %>%
  dplyr::rename(
    ws_mobile = ws,
    wd_mobile = wd
  )

# ---- ensure POSIXct + same tz
# This join works on clock readings: mobile `date` is the fixed-MST wall clock stored
# with a UTC attribute (see 02_newmobile_data.R) and AQS Date.Local/Time.Local are local
# standard time, parsed as UTC in 05. The two lines below re-label only. A `date`
# labelled "America/Denver" would pair each observation with wind measured 6-7 h
# later without any error, hence the hard stop.
.tz_df <- attr(df$date, "tzone"); .tz_wd <- attr(wind$date, "tzone")
if (!identical(.tz_df, "UTC") || !identical(.tz_wd, "UTC")) {
  stop("06: expected both `df$date` (", paste(.tz_df, collapse = "/"), ") and `wind$date` (",
       paste(.tz_wd, collapse = "/"), ") to be fixed-MST wall clocks stored with a UTC ",
       "attribute, not absolute UTC instants. ",
       "See the time-convention note in 02_newmobile_data.R. Joining hours across ",
       "two different conventions pairs each mobile record with wind from 6-7 hours away.")
}
message("[TIME] mobile and AQS wind are both fixed-MST wall clocks stored with a UTC attribute - hourly join is like-for-like.")

df$date   <- as.POSIXct(df$date,   tz = attr(df$date, "tzone"))
wind$date <- as.POSIXct(wind$date, tz = attr(df$date, "tzone"))

df_dt  <- as.data.table(df)
wnd_dt <- as.data.table(wind)
# ============================================================
# 0) Prep: hourly wind with NON-NA ws & wd
# ============================================================
wnd_dt[, hour := floor_date(date, "hour")]
# Keep only non-NA ws & wd for the hour selection logic
wnd_ok <- wnd_dt[!is.na(ws) & !is.na(wd)]

# If wind has multiple rows within an hour, keep the latest row in that hour
dup_hour_rows <- wnd_ok[
  wnd_ok[, .N, by = .(SiteNum, hour)][N > 1],
  on = .(SiteNum, hour)
]

setorder(wnd_ok, SiteNum, hour, date)
wnd_ok_hour <- wnd_ok[, .SD[.N], by = .(SiteNum, hour)]

setkey(wnd_ok_hour, SiteNum, hour)

# Station locations (one per SiteNum)
stn_loc <- unique(wnd_dt[, .(SiteNum, Lat, Lon)])
stn_loc <- stn_loc[order(SiteNum)]

# ============================================================
# 1) For each (Asset,Site,hour) mobile group, find closest station with wind
# ============================================================
df_dt[, hour := floor_date(date, "hour")]

# representative location per hour-group (median is robust)
grp <- df_dt[, .(
  Latitude  = median(Latitude,  na.rm = TRUE),
  Longitude = median(Longitude, na.rm = TRUE)
), by = .(Asset, Site, hour)]

# build sf and compute station ranking by distance (per group)
grp_sf <- st_as_sf(grp, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)
stn_sf <- st_as_sf(stn_loc, coords = c("Lon", "Lat"), crs = 4326, remove = FALSE)

# distance matrix: groups x stations (OK because groups << rows; stations ~ 20)
Dm <- drop_units(st_distance(grp_sf, stn_sf))  # numeric matrix, meters

# build long table of station candidates ranked by distance for each group
cand <- as.data.table(
  expand.grid(
    grp_idx = seq_len(nrow(Dm)),
    stn_idx = seq_len(ncol(Dm))
  )
)

# fill distances in the same order as expand.grid created rows
# (grp_idx varies slowest, stn_idx varies fastest)
cand[, dist_m := as.vector(Dm)]
cand[, dist_km := dist_m / 1000]

# rank stations by distance within each group
setorder(cand, grp_idx, dist_km)
cand[, rank := seq_len(.N), by = grp_idx]
# attach keys + station ids/coords
grp_dt <- as.data.table(grp)
cand[, `:=`(
  Asset = grp_dt$Asset[grp_idx],
  Site  = grp_dt$Site[grp_idx],
  hour  = grp_dt$hour[grp_idx],
  SiteNum = stn_loc$SiteNum[stn_idx],
  Lat_wind = stn_loc$Lat[stn_idx],
  Lon_wind = stn_loc$Lon[stn_idx]
)]

# optional distance cap (set to Inf to disable)
max_km <- 50
cand <- cand[dist_km <= max_km]

# ============================================================
# 2) Keep the FIRST (closest) station that has NON-NA wind in that hour
# ============================================================
# join candidate stations to hourly wind availability
setkey(cand, SiteNum, hour)
cand_w <- wnd_ok_hour[cand, on = .(SiteNum, hour), nomatch = 0L]

# pick closest available station per (Asset,Site,hour)
setorder(cand_w, Asset, Site, hour, dist_km, rank)
best <- cand_w[, .SD[1], by = .(Asset, Site, hour)]

# Wind fallback accounting (manuscript section 2.3): rank > 1 means the nearest station
# had no observation in the sampling hour and a more distant one was used. Kept as a
# separate table because downstream scripts rely on the positional indices of `out`.
.best_rank <- best[, .(Asset, Site, hour, .rank_used = rank)]

# keep only what we need to merge back
best <- best[, .(
  Asset, Site, hour,
  SiteNum_wind = SiteNum,
  Lat_wind, Lon_wind,
  dist_km,
  wind_date = date,
  ws_wind = ws,
  wd_wind = wd
)]

setkey(best, Asset, Site, hour)
setkey(df_dt, Asset, Site, hour)

# merge onto all df rows by hour-group
out <- best[df_dt]

# ============================================================
# 3) Aave
# ============================================================

message("Rows with matched wind (same-hour, fallback to next closest): ",
        sum(!is.na(out$ws_wind) & !is.na(out$wd_wind)), " / ", nrow(out))

# ---- fallback rate, weighted by the number of measurements per group -------
.gn <- df_dt[, .(.n_rows = .N), by = .(Asset, Site, hour)]
.fb <- merge(.best_rank, .gn, by = c("Asset", "Site", "hour"), all.x = TRUE)
.fb[is.na(.n_rows), .n_rows := 0L]
.n_tot  <- sum(.fb$.n_rows)
.n_back <- sum(.fb[.rank_used > 1L, .n_rows])
message(sprintf(
  "[WIND] nearest station reported that hour: %s rows (%.1f%%); fell back to a farther station: %s rows (%.1f%%)",
  format(.n_tot - .n_back, big.mark = ","), 100 * (.n_tot - .n_back) / .n_tot,
  format(.n_back, big.mark = ","), 100 * .n_back / .n_tot))
message("[WIND] the second figure is what section 2.3 quotes.")
message("Unique wind stations used: ", uniqueN(out$SiteNum_wind))
message("Median distance (km): ", round(median(out$dist_km, na.rm = TRUE), 2))

out <- out %>%
  dplyr::rename(
    ws = ws_wind,
    wd = wd_wind
  )

save(out, file = file.path(SUNCOR_BASE, "mobile_wswd.RData"))

head(out)
