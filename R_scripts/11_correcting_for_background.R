# ==============================================================
# 11  Correcting for background
# ==============================================================

#Correcting for background

SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))  # analysis root; override with the env var
load(file.path(SUNCOR_BASE, "bgcorrected_out_merge_rolling.RData"))

library(dplyr)

df <- df %>%
  dplyr::mutate(day = as.Date(date))

# The daily median background is per vehicle, matching the rolling window in script 10.
stopifnot("Asset" %in% names(df))

# --- compute daily/site/asset median of baseline_* (NA-safe, finite-safe)
medianpollutants <- df %>%
  dplyr::group_by(day, Site, Asset) %>%
  dplyr::summarise(
    median_bgBenzene          = median(baseline_Benzene[is.finite(baseline_Benzene)], na.rm = TRUE),
    median_bgToluene          = median(baseline_Toluene[is.finite(baseline_Toluene)], na.rm = TRUE),
    median_bgTrimethylbenzene = median(baseline_Trimethylbenzene[is.finite(baseline_Trimethylbenzene)], na.rm = TRUE),
    median_bgXylene           = median(baseline_Xylene[is.finite(baseline_Xylene)], na.rm = TRUE),
    median_bgH2S              = median(baseline_H2S[is.finite(baseline_H2S)], na.rm = TRUE),
    median_bgHCN              = median(baseline_HCN[is.finite(baseline_HCN)], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # median(numeric(0)) becomes Inf/-Inf with na.rm sometimes; coerce non-finite to NA
  dplyr::mutate(across(starts_with("median_bg"), ~ ifelse(is.finite(.x), .x, NA_real_)))

df <- df %>%
  left_join(medianpollutants, by = c("day", "Site", "Asset"))

rm(medianpollutants); gc()

# --- helper: the correction rule, with NA + zero guards
# If baseline <= obs: obs - baseline + median_bg
# Else: obs * median_bg / baseline
# Returns NA if any needed piece missing; avoids division by 0
bg_correct <- function(obs, base, med) {
  # Negative readings are retained in this pipeline, so the lowest-20th-percentile
  # baseline of a 20-minute window is often <= 0 for H2S and benzene. The
  # multiplicative form (SI Equation S2) is only meaningful for a positive baseline;
  # fall back to the additive form (SI Equation S1) whenever the baseline is not
  # strictly positive, which leaves a negative observation negative (SI section S4.1.1).
  out <- rep(NA_real_, length(obs))
  ok  <- is.finite(obs) & is.finite(base) & is.finite(med)

  # SI Equation S1 (additive): baseline at or below the observation, OR any
  # baseline that is not strictly positive.
  ok_add <- ok & ((base <= obs) | (base <= 0))
  out[ok_add] <- obs[ok_add] - base[ok_add] + med[ok_add]

  # SI Equation S2 (multiplicative): only when a STRICTLY POSITIVE baseline
  # exceeds the observation.
  ok_ratio <- ok & (base > obs) & (base > 0)
  out[ok_ratio] <- obs[ok_ratio] * med[ok_ratio] / base[ok_ratio]

  .n_np <- sum(ok & (base <= 0) & (base > obs))
  if (.n_np > 0) {
    message(sprintf("[BG] %s rows had a non-positive baseline above the observation; the additive form was used instead of the multiplicative form",
                    format(.n_np, big.mark = ",")))
  }
  out
}

df$sBenzene          <- bg_correct(df$Benzene,          df$baseline_Benzene,          df$median_bgBenzene)
df$sToluene          <- bg_correct(df$Toluene,          df$baseline_Toluene,          df$median_bgToluene)
df$sTrimethylbenzene <- bg_correct(df$Trimethylbenzene, df$baseline_Trimethylbenzene, df$median_bgTrimethylbenzene)
df$sXylene           <- bg_correct(df$Xylene,           df$baseline_Xylene,           df$median_bgXylene)
df$sH2S              <- bg_correct(df$H2S,              df$baseline_H2S,              df$median_bgH2S)
df$sHCN              <- bg_correct(df$HCN,              df$baseline_HCN,              df$median_bgHCN)

# --- Checking difference between measured and corrected pollutants (finite-safe)
rel_diff <- function(obs, corr) {
  out <- rep(NA_real_, length(obs))
  ok <- is.finite(obs) & obs > 0 & is.finite(corr)
  out[ok] <- (obs[ok] - corr[ok]) / obs[ok]
  out
}

b1 <- rel_diff(df$Benzene,          df$sBenzene);          print(summary(b1))
b2 <- rel_diff(df$Toluene,          df$sToluene);          print(summary(b2))
b3 <- rel_diff(df$Trimethylbenzene, df$sTrimethylbenzene); print(summary(b3))
b4 <- rel_diff(df$Xylene,           df$sXylene);           print(summary(b4))
b5 <- rel_diff(df$H2S,              df$sH2S);              print(summary(b5))
b6 <- rel_diff(df$HCN,              df$sHCN);              print(summary(b6))

rm(b1, b2, b3, b4, b5, b6); gc()

save(df, file = file.path(SUNCOR_BASE, "bgcorrected_out_merge.RData"))
