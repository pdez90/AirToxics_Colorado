# ==============================================================
# prep_hotspot_detail.R
# Builds shiny_app/data/hotspot_detail.rds for the "Explore a hotspot group"
# panel of the app's Hotspots page: every mobile observation within 100 m of
# each persistent multi-pollutant group centroid, and the per-pollutant days
# above the campaign 99th percentile within that 100 m circle (SI Table S5.1).
#
# The selection and thresholds follow R_scripts/76_group_exceedance_days.R
# exactly, so the day counts reproduce Table S5.1.
#
# `date` in mobile_wswd.RData is a fixed Mountain Standard Time clock stored
# with a UTC attribute (REPRODUCIBILITY.md), so it is formatted in UTC here to
# recover the MST clock reading, as 34_fancy_plots_of_hotspots.R does for
# Figure 4C.
#
# Run from the repository root:
#   SUNCOR_BASE=~/Downloads/Suncor Rscript shiny_app/prep_hotspot_detail.R
# ==============================================================
SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))
suppressPackageStartupMessages({ library(data.table); library(sf) })
BASE <- SUNCOR_BASE

load(file.path(BASE, "mobile_wswd.RData")); df <- as.data.table(out); rm(out); gc()
df <- df[is.finite(Latitude) & is.finite(Longitude) &
         Site != "Goodrich Corporation (Collins Aerospace)"]
df[, day := as.Date(date)]

POLLS <- c(Benzene = "Benzene_ppb", Toluene = "Toluene_ppb",
           Trimethylbenzene = "Trimethylbenzene_ppb", Xylene = "Xylene_ppb",
           H2S = "Hydrogen_Sulfide_ppb", HCN = "Hydrogen_Cyanide_ppb")
stopifnot(all(POLLS %in% names(df)))

# Laboratory identifier, if the merged file carries one.
lab_col <- intersect(c("Asset", "asset", "Van", "van", "Lab", "lab", "Vehicle"), names(df))[1]
wd_col  <- intersect(c("wd", "WD", "wind_dir", "WindDirection"), names(df))[1]
ws_col  <- intersect(c("ws", "WS", "wind_speed", "WindSpeed"), names(df))[1]

thr <- vapply(POLLS, function(cn) {
  v <- df[[cn]]; as.numeric(stats::quantile(v[is.finite(v)], .99)) }, numeric(1))
cat("campaign p99 thresholds (ppb):\n"); print(round(thr, 3))

pts <- st_transform(st_as_sf(df[, .(Longitude, Latitude)],
        coords = c("Longitude", "Latitude"), crs = 4326), 32613)
xy <- st_coordinates(pts); df[, `:=`(px = xy[, 1], py = xy[, 2])]; rm(pts, xy); gc()

master <- fread(file.path(BASE, "MASTER_hotspot_group_index.csv"))
mxy <- st_coordinates(st_transform(st_as_sf(master[, .(Longitude, Latitude)],
        coords = c("Longitude", "Latitude"), crs = 4326), 32613))

obs <- list(); days <- list()
for (i in seq_len(nrow(master))) {
  d2  <- (df$px - mxy[i, 1])^2 + (df$py - mxy[i, 2])^2
  sub <- df[d2 <= 100^2]
  o <- data.table(
    group_id  = master$group_id[i],
    time_mst  = format(sub$date, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    hour      = as.integer(format(sub$date, "%H", tz = "UTC")),
    day       = sub$day,
    lab       = if (is.na(lab_col)) NA_character_ else as.character(sub[[lab_col]]),
    route     = as.character(sub$Site),
    lon       = round(sub$Longitude, 6),
    lat       = round(sub$Latitude, 6),
    dist_m    = round(sqrt(d2[d2 <= 100^2]), 1),
    wd        = if (is.na(wd_col)) NA_real_ else round(as.numeric(sub[[wd_col]]), 1),
    ws        = if (is.na(ws_col)) NA_real_ else round(as.numeric(sub[[ws_col]]), 2))
  for (pn in names(POLLS)) set(o, j = pn, value = round(as.numeric(sub[[POLLS[[pn]]]]), 3))
  obs[[i]] <- o

  dd <- data.table(group_id = master$group_id[i], n_rows_100m = nrow(sub),
                   n_days_100m = uniqueN(sub$day))
  for (pn in names(POLLS)) {
    v <- sub[[POLLS[[pn]]]]; ok <- is.finite(v) & v > thr[[pn]]
    set(dd, j = pn, value = if (any(ok)) uniqueN(sub$day[ok]) else 0L)
  }
  days[[i]] <- dd
}
obs  <- rbindlist(obs); days <- rbindlist(days)
setorder(days, group_id)

saveRDS(list(obs = obs, days = days, thr = thr,
             note = paste("Observations within 100 m of each group centroid, from",
                          "mobile_wswd.RData (delay-corrected, not background-corrected).",
                          "time_mst is Mountain Standard Time.")),
        file.path("shiny_app", "data", "hotspot_detail.rds"), compress = "xz")
cat("\nrows per group:\n"); print(obs[, .N, by = group_id])
cat("\nper-pollutant days above p99 within 100 m (compare SI Table S5.1):\n"); print(days)
cat("\nwrote shiny_app/data/hotspot_detail.rds (",
    round(file.size(file.path("shiny_app", "data", "hotspot_detail.rds")) / 1e6, 1), "MB )\n")

# Register the new data file in manifest.json so Posit Connect deploys it.
mf <- file.path("shiny_app", "manifest.json")
if (file.exists(mf)) {
  L <- readLines(mf)
  md5 <- unname(tools::md5sum(file.path("shiny_app", "data", "hotspot_detail.rds")))
  i <- grep('"data/hotspot_detail.rds"', L, fixed = TRUE)
  if (length(i)) {
    L[i + 1] <- sprintf('      "checksum": "%s"', md5)
  } else {
    j <- grep('"files": {', L, fixed = TRUE)[1]
    L <- append(L, c('    "data/hotspot_detail.rds": {',
                     sprintf('      "checksum": "%s"', md5), '    },'), after = j)
  }
  writeLines(L, mf)
  cat("manifest.json updated\n")
}
