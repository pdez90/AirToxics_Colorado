# ==============================================================
# P04  Join with Mobile Toxics Data
# ==============================================================

#Join with Mobile Toxics Data

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
library(future)
options(future.globals.maxSize = 20 * 1024^3)

# ==============================================================
# HRRR fetch runs sequentially by default. worker_fetch() in P03 calls
# reticulate into Python (Herbie -> boto3 -> S3, xarray, cfgrib), and a forked
# (multicore) worker that inherits a live multi-threaded Python interpreter
# deadlocks on its first Python call. multisession workers would need
# use_virtualenv("r-reticulate") re-applied before reticulate could find Herbie.
# Cost: roughly 1-2 h for ~1,000 hour-groups. Set HRRR_PARALLEL=1 to opt into
# the parallel path.
# ==============================================================
.HRRR_PAR <- nzchar(Sys.getenv("HRRR_PARALLEL"))
if (.HRRR_PAR) {
  plan(multisession, workers = max(1, parallel::detectCores() - 1))
  message("[HRRR] HRRR_PARALLEL set: using multisession. If workers fail to ",
          "find the herbie module, unset it and re-run sequentially.")
} else {
  plan(sequential)
  message("[HRRR] sequential fetch (fork + reticulate deadlocks; see the note ",
          "in P04). Expect roughly 1-2 h. Progress prints every 25 hour-groups.")
}

load(file.path(SUNCOR_BASE, "bgcorrected_out_merge.RData"))
df<-df[!is.na(df$Longitude),]
df<-df[!is.na(df$Latitude),]
# ===============================================================
# TIME CONVENTION
#
# `df$date` is the fixed-MST wall clock stored with a UTC attribute, not an
# absolute UTC instant (see 02_newmobile_data.R). HRRR is indexed by real UTC
# hours, so these three lines round the clock to the hour, assert that the clock
# is MST (force_tz replaces the label without moving the reading), then convert
# that instant to UTC.
#
# force_tz("MST"), not "America/Denver": Local_Time_MST is fixed UTC-7 year
# round. "America/Denver" would fetch HRRR one hour early for every
# daylight-saving record and change the wind direction, the plume admission
# test, the stability class and the inversion.
#
# The assertion below stops the run if script 02 ever parses Local_Time_MST with
# a different zone label.
if (!identical(attr(df$date, "tzone"), "UTC")) {
  stop("P04: `date` is labelled `", paste(attr(df$date, "tzone"), collapse = "/"),
       "`, not `UTC`. This pipeline stores a fixed-MST wall clock with a UTC ",
       "attribute, not an absolute UTC instant (see ",
       "02_newmobile_data.R). Re-run 02 with that convention before joining HRRR, ",
       "or the HRRR hour will be wrong.")
}
df$hour<-round(df$date, "hour")
df$hour<-force_tz(df$hour, "MST")   # the reading IS MST; assert it, do not convert
df$hour<-with_tz(df$hour, "UTC")
message(sprintf("[TIME] first record: clock %s MST -> HRRR hour %s UTC",
                format(df$date[1], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                format(df$hour[1], "%Y-%m-%d %H:%M", tz = "UTC")))


message(sprintf("[HRRR] %s rows across %s distinct hours to fetch",
                format(nrow(df), big.mark = ","),
                format(length(unique(df$hour)), big.mark = ",")))
.t_hrrr <- Sys.time()
out_hrrr <- run_hrrr_uv_pbl_clouds_on_df_fast(
  df,
  time_col = "hour",
  lat_col  = "Latitude",
  lon_col  = "Longitude",
  fxx      = 0,
  parallel = .HRRR_PAR
)
message(sprintf("[HRRR] fetch completed in %.1f min",
                as.numeric(difftime(Sys.time(), .t_hrrr, units = "mins"))))
print(out_hrrr)

res <- out_hrrr %>%
  dplyr::mutate(
    windspd = sqrt(u10^2 + v10^2),
    winddir = (270 - atan2(v10, u10) * 180/pi) %% 360
  )

cor(res$windspd, res$ws, use="pairwise.complete.obs")
cor(res$winddir, res$wd, use="pairwise.complete.obs")

save(res, file=file.path(SUNCOR_BASE, "mobile_hrrr.RData"))
