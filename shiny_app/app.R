# ==============================================================
# CDPHE Mobile Air Toxics Explorer — Shiny app
# Pages: 1 Raw data | 2 AirToxScreen vs Mobile | 3 Plumes |
#        4 Hotspots | 5 Source association | 6 Methane |
#        7 Study context | 8 Health screening | 9 Contact
# Run prep_app_data.R first, then:  shiny::runApp("shiny_app")
# ==============================================================

library(shiny)
library(leaflet)
library(data.table)
library(sf)
library(ggplot2)
library(DT)

DATA <- "data"
cells   <- readRDS(file.path(DATA, "cells_summary.rds"))
summ    <- readRDS(file.path(DATA, "summary_stats.rds"))
events  <- readRDS(file.path(DATA, "events.rds"))
blocks  <- readRDS(file.path(DATA, "blocks.rds"))
plumes  <- readRDS(file.path(DATA, "plumes.rds"))
hs      <- readRDS(file.path(DATA, "hotspots.rds"))
# ---- two exposure statistics ----------------------------------------------
# The paper's primary statistic is the mean of daily means (maps, benzene risk,
# hazard screen); the median of daily medians is the SI's supplementary analysis.
# Every number quoted on pages 2 and 8 is computed here from the block table or
# read from the written SI tables for the basis selected, never typed.
BASIS_CHOICES <- c("Mean of daily means (the paper's primary statistic)"            = "mean",
                   "Median of daily medians (supplementary analysis in the SI)"     = "med")
BASIS_SHORT <- c(med = "median of daily medians", mean = "mean of daily means")
.bdf <- sf::st_drop_geometry(blocks)
MOB_COL <- c(med = "sBenzene_med_of_daily_med_scaled", mean = "sBenzene_mean_of_daily_mean_scaled")
if (!MOB_COL[["mean"]] %in% names(.bdf)) {   # blocks.rds lacks the mean-basis column
  warning("blocks.rds has no mean-of-daily-means column (the paper's primary statistic); ",
          "the median column is shown in its place - rerun prep_app_data.R")
  MOB_COL[["mean"]] <- MOB_COL[["med"]]
}
IUR_PPB <- c(lo = 5.75e-6, hi = 20.40e-6)   # IRIS benzene IUR per ppb (paper section 2.4)
block_stats <- function(b) {
  x <- .bdf[[MOB_COL[[b]]]]; a <- .bdf$benzene_ppb_airtox; p <- .bdf$Population_airtox
  k <- is.finite(x) & is.finite(a) & is.finite(p) & a > 0
  r <- x[k] / a[k]
  list(n = sum(k), pop = sum(p[k]),
       pw_mob = stats::weighted.mean(x[k], p[k]), pw_ats = stats::weighted.mean(a[k], p[k]),
       cases_mob = sum(p[k] * x[k]) * IUR_PPB, cases_ats = sum(p[k] * a[k]) * IUR_PPB,
       gt2 = sum(r > 2), gt5 = sum(r > 5), rmax = max(r), med_ratio = stats::median(r),
       pct_below = 100 * mean(r < 1),
       pearson = stats::cor(x[k], a[k]), spearman = stats::cor(x[k], a[k], method = "spearman"),
       mob_rng = range(x[k]), ats_rng = range(a[k]))
}
BSTAT <- list(med = block_stats("med"), mean = block_stats("mean"))
BSTAT$med$ratio <- BSTAT$med$pw_mob / BSTAT$med$pw_ats
BSTAT$mean$ratio <- BSTAT$mean$pw_mob / BSTAT$mean$pw_ats
.pw_mob <- BSTAT$mean$pw_mob; .pw_ats <- BSTAT$mean$pw_ats
ctx     <- readRDS(file.path(DATA, "context.rds"))
camp    <- if (file.exists(file.path(DATA, "campaign.rds")))
             readRDS(file.path(DATA, "campaign.rds")) else NULL
tracks  <- if (file.exists(file.path(DATA, "daily_tracks.rds")))
             readRDS(file.path(DATA, "daily_tracks.rds")) else NULL
haz     <- if (file.exists(file.path(DATA, "hazard.rds")))
             readRDS(file.path(DATA, "hazard.rds")) else NULL
ch4     <- if (file.exists(file.path(DATA, "methane.rds")))
             readRDS(file.path(DATA, "methane.rds")) else NULL
udays   <- if (!is.null(tracks)) sort(unique(tracks$day)) else NULL
# Observations within 100 m of each hotspot group and the per-pollutant days above
# the campaign 99th percentile within that circle (SI Table S5.1); written by
# prep_hotspot_detail.R. The Hotspots page works without it, minus the detail plots.
hsd     <- if (file.exists(file.path(DATA, "hotspot_detail.rds")))
             readRDS(file.path(DATA, "hotspot_detail.rds")) else NULL
HSD_POLLS <- c("Benzene", "Toluene", "Trimethylbenzene", "Xylene", "H2S", "HCN")
# hazard tables for one basis; the top level of hazard.rds is the primary basis
haz_basis <- function(b) {
  if (is.null(haz)) return(NULL)
  if (!is.null(haz$bases) && b %in% names(haz$bases)) haz$bases[[b]] else haz
}
.hi_endo <- function(b) {
  h <- haz_basis(b); if (is.null(h) || is.null(h$hi)) return(NA_real_)
  as.numeric(h$hi$HI_pwmean[match("Endocrine", h$hi$target_organ)])
}
.hi_endo_max <- function(b) {
  h <- haz_basis(b); if (is.null(h) || is.null(h$hi)) return(NA_real_)
  as.numeric(h$hi$HI_maxblock[match("Endocrine", h$hi$target_organ)])
}

# One explanation, shown on both pages that carry the toggle.
# Collapsible methods box for the sidebars: a one-line summary stays visible,
# the detail opens on click (plain HTML <details>, no extra package).
fold <- function(title, ...) tags$details(
  style = "margin:4px 0 10px 0",
  tags$summary(style = "cursor:pointer;font-weight:bold;font-size:13px;color:#2c3e50", title),
  tags$div(style = "margin-top:4px", ...))

BASIS_EXPLAIN <- tags$div(
  style = paste0("background:#F4F6F8;border-left:5px solid #555;padding:9px 12px;",
                 "margin:6px 0 12px 0;border-radius:4px;font-size:12.5px;line-height:1.5"),
  tags$b("Which statistic should I use?"),
  tags$p(style = "margin:6px 0 0 0",
    "Each census block (or 500 m cell) was driven on a limited number of weekday ",
    "daytimes. Both statistics first summarize every sampling day, so a day with ",
    "many measurements does not outweigh a day with few."),
  tags$ul(style = "margin:4px 0 0 0;padding-left:18px",
    tags$li(tags$b("Mean of daily means"), " (the paper's primary statistic) keeps the ",
            "high days and plumes. It is the statistic a lifetime-average risk estimate, a ",
            "chronic reference concentration and AirToxScreen's annual-average model ",
            "presume, but with few visits per block it depends strongly on which days ",
            "were sampled."),
    tags$li(tags$b("Median of daily medians"), " (a supplementary analysis in the SI) ",
            "takes the typical day. It is robust to the one or two unusually high days a ",
            "block may happen to have been visited on, and to short plume spikes, but by ",
            "construction it discards the episodic upper tail.")),
  tags$p(style = "margin:6px 0 0 0",
    "The paper leads with the mean and reports the median as a supplementary analysis. ",
    sprintf(paste0("For benzene the population-weighted mobile mixing ratio is %.3f ppb ",
                   "on the median basis and %.3f ppb on the mean basis, against %.3f ppb ",
                   "from AirToxScreen (ratios %.2f and %.2f; %d and %d blocks above twice ",
                   "AirToxScreen)."),
            BSTAT$med$pw_mob, BSTAT$mean$pw_mob, BSTAT$med$pw_ats,
            BSTAT$med$ratio, BSTAT$mean$ratio, BSTAT$med$gt2, BSTAT$mean$gt2),
    if (is.finite(.hi_endo("med")) && is.finite(.hi_endo("mean")))
      sprintf(paste0(" The community-average endocrine (HCN) hazard index is %.2f on the ",
                     "median basis and %.2f on the mean basis, so whether it exceeds 1 depends ",
                     "on the statistic; in the most-exposed block it exceeds 1 on both (%.2f and %.2f)."),
              .hi_endo("med"), .hi_endo("mean"), .hi_endo_max("med"), .hi_endo_max("mean")),
    " Conclusions that hold on both are robust to this choice; those that hold on only one ",
    "should be read as conditional on it."))

# ---- S7.4 temporal-scaling scenarios --------------------------------------
# Mobile sampling is weekday-daytime, so a campaign mean is not a 24-h mean.
# The La Casa stationary monitor measures that gap directly - but only for
# benzene, toluene and the C8 aromatics. 1,2,4-TMB, H2S and HCN have no La
# Casa channel, and H2S and HCN are exactly the two species that drive every
# number on page 7. The toggle exposes that, rather than leaving the reader to
# find it in the SI. Labels here; every value comes from hazard.rds.
SCEN_LAB <- c(
  A_none      = "A - no scaling (the basis used in the paper)",
  B_aromatics = "B - measured aromatics scaled; H\u2082S and HCN unscaled",
  C_borrowed  = "C - B, plus H\u2082S/HCN at the mean aromatic factor",
  D_upper     = "D - B, plus H\u2082S/HCN at the largest aromatic factor")
SCEN_CHOICES <- if (!is.null(haz) && !is.null(haz$scen)) {
  .u <- unique(as.character(haz$scen$scenario))
  stats::setNames(.u, ifelse(.u %in% names(SCEN_LAB), SCEN_LAB[.u], .u))
} else stats::setNames("A_none", SCEN_LAB[["A_none"]])

# The measured-factor range and the break-even factors are quoted in the
# sidebar text. Both are read from the written SI tables for the selected
# basis, so the sentence always follows the data and the toggle.
# Basis-aware: an index BELOW 1 unscaled reaches 1 at f* and is carried across
# by any factor >= f*; an index ABOVE 1 falls to 1 at f* and is carried across
# by any factor <= f*.
scale_window_txt <- function(b) {
  h <- haz_basis(b)
  if (is.null(h) || is.null(h$scen_poll) || is.null(h$breakeven)) return(NULL)
  meas <- h$scen_poll[grepl("^La Casa", factor_source), unique(factor)]
  be <- h$breakeven
  if (!length(meas)) return(NULL)
  bget <- function(org, col) if (!org %in% be$organ) NA_real_ else as.numeric(be[[col]][match(org, be$organ)])
  clause <- function(org, species) {
    f <- bget(org, "f_breakeven_pwmean"); h0 <- bget(org, "HI_pwmean_unscaled")
    if (!is.finite(f) || !is.finite(h0)) return(NULL)
    if (h0 < 1) sprintf("%s would need a 24-h factor of %.2f or more before the community-average %s hazard index reached 1", species, f, tolower(org))
    else        sprintf("%s would need a 24-h factor below %.2f before the community-average %s hazard index fell to 1", species, f, tolower(org))
  }
  cl <- c(clause("Respiratory", "H\u2082S"), clause("Endocrine", "HCN"))
  fs <- c(bget("Respiratory", "f_breakeven_pwmean"), bget("Endocrine", "f_breakeven_pwmean"))
  h0 <- c(bget("Respiratory", "HI_pwmean_unscaled"), bget("Endocrine", "HI_pwmean_unscaled"))
  reaches <- is.finite(fs) & is.finite(h0) & ifelse(h0 < 1, max(meas) >= fs, min(meas) <= fs)
  paste0("How wrong would a borrowed factor have to be to matter? On the ", BASIS_SHORT[[b]],
         ", ", paste(cl, collapse = ", and "),
         sprintf(". The measured aromatic factors span %.2f to %.2f", min(meas), max(meas)),
         if (any(reaches)) paste0("; borrowing any of them would carry the ",
                                  paste(c("respiratory", "endocrine")[reaches], collapse = " and "),
                                  " index across 1, so that community-level conclusion depends on the scaling assumption for a species with no measured factor.")
         else ", which would not carry either index across 1, so no community-level conclusion moves between scenarios A and D on this statistic.")
}

POLLS <- sort(unique(cells$pollutant))
unit_of <- function(p) if (p == "Methane") "ppm" else "ppb"
# Display-only helpers: subscripted H2S / CH4 and "16 February 2023"-style dates in user-visible text. Choice values, data columns and the strings compared in code are left as they are.
sub_txt  <- function(x) gsub("CH4", "CH\u2084", gsub("H2S", "H\u2082S",
                        gsub("\\bh2s\\b", "H2S", as.character(x), perl = TRUE), fixed = TRUE), fixed = TRUE)
sub_html <- function(x) gsub("CH4", "CH<sub>4</sub>", gsub("H2S", "H<sub>2</sub>S",
                        gsub("\\bh2s\\b", "H2S", as.character(x), perl = TRUE), fixed = TRUE), fixed = TRUE)
fmt_dmy <- function(x) {
  d <- if (inherits(x, c("Date", "POSIXt"))) as.Date(x) else
    as.Date(as.character(x), tryFormats = c("%Y-%m-%d", "%b %d, %Y"), optional = TRUE)
  ifelse(is.na(d), as.character(x),
         sprintf("%d %s %s", as.integer(format(d, "%d")),
                 month.name[as.integer(format(d, "%m"))], format(d, "%Y")))
}
fmt_dmy_time <- function(x) {   # "2023-04-26 09:20:57" -> "26 April 2023, 09:20:57"
  x <- if (inherits(x, "POSIXt")) format(x, "%Y-%m-%d %H:%M:%S") else as.character(x)
  ifelse(nchar(x) > 10, paste0(fmt_dmy(substr(x, 1, 10)), ", ", substr(x, 12, nchar(x))), fmt_dmy(x))
}
WWTP_LL <- c(39.81000447, -104.95562510)
# Robert W. Hite Treatment Facility (Metro Water Recovery), CDPHE AIRS ID 001-0097.
# CDPHE's public records portal has no per-facility deep link, so the app links the
# portal and states the search to run; one recent APEN (docid 51122967) is linked directly.
HITE_AIRS <- "001-0097"
HITE_APEN_SEARCH_URL <- "https://oitco.hylandcloud.com/CDPHERMPublicAccess/index.html"
HITE_APEN_LATEST_URL <- "https://oitco.hylandcloud.com/cdphermpop/docpop/docpop.aspx?docid=51122967"
# Public CDPHE permit documents served from www/, and the EPA inventory folder, so that every
# permit figure and stack height quoted in the paper (section 3.5, SI S6.1, S6.4, S6.7) can be opened.
HITE_TRD_URL    <- "Hite_95OPAD072_technical_review_2019.pdf"
HITE_PERMIT_URL <- "Hite_95OPAD072_operating_permit_2019.pdf"
NTP_PA_URL      <- "NTP_12WE2479_preliminary_analysis_2012.pdf"
NTP_PERMIT_URL  <- "NTP_12WE2479_permit_2013.pdf"
NTP_MOD_URL     <- "NTP_12WE2479_modification_application_2017.pdf"
EPA_PLATFORM_URL <- "https://gaftp.epa.gov/air/emismod/2020/2020emissions/"
HITE_POPUP <- sprintf(paste0(
  "<b>Robert W. Hite Treatment Facility</b><br>Metro Water Recovery; CDPHE AIRS ID %s<br>",
  "<a href=\"%s\" target=\"_blank\">CDPHE APEN records</a> ",
  "(search type &ldquo;CDPHERM Air Stationary Source APENs&rdquo;, AIRS ID %s)<br>",
  "<a href=\"%s\" target=\"_blank\">APEN received 12 August 2025 (permit 25AD0306)</a><br>",
  "<a href=\"%s\" target=\"_blank\">CDPHE technical review of operating permit 95OPAD072 (2019)</a>"),
  HITE_AIRS, HITE_APEN_SEARCH_URL, HITE_AIRS, HITE_APEN_LATEST_URL, HITE_TRD_URL)

# ---- shared overlay helper --------------------------------------
# Context features are drawn as STARS (SVG icons) so they are visually
# distinct from data markers (circles) on every page.
star_uri <- function(fill, stroke = "black") {
  svg <- sprintf(paste0(
    "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24'>",
    "<path d='M12 1.8l3.1 6.5 7.1.8-5.3 4.9 1.4 7-6.3-3.5-6.3 3.5 1.4-7L1.8 9.1l7.1-.8z'",
    " fill='%s' stroke='%s' stroke-width='1.3'/></svg>"), fill, stroke)
  paste0("data:image/svg+xml;base64,", base64enc::base64encode(charToRaw(svg)))
}
star_icon <- function(fill, size = 20, stroke = "black")
  makeIcon(iconUrl = star_uri(fill, stroke), iconWidth = size, iconHeight = size,
           iconAnchorX = size / 2, iconAnchorY = size / 2)
add_context <- function(map, layers) {
  k <- ctx$key
  if ("Covered facilities" %in% layers)
    map <- addMarkers(map, data = k[k$type == "Covered facility (HB21-1189)", ],
      ~lon, ~lat, icon = star_icon("red", 24), label = ~name,
      group = "Covered facilities")
  if ("Wastewater treatment" %in% layers)
    map <- addMarkers(map, data = k[k$type == "Wastewater treatment", ],
      ~lon, ~lat, icon = star_icon("green", 24), label = ~name, group = "WWTFs",
      popup = ~ifelse(grepl("Hite", name), HITE_POPUP, name))
  if ("Woodshop" %in% layers)
    map <- addMarkers(map, data = k[k$type == "Woodshop", ],
      ~lon, ~lat, icon = star_icon("purple", 21), label = ~name, group = "Woodshop")
  if ("Refueling stations" %in% layers)
    map <- addMarkers(map, data = k[k$type == "Refueling station", ],
      ~lon, ~lat, icon = star_icon("dodgerblue", 21), label = ~name,
      group = "Refueling")
  if ("TRI facilities" %in% layers)
    map <- addMarkers(map, data = ctx$tri, ~lon, ~lat,
      icon = star_icon("white", 12, stroke = "grey40"), label = ~name,
      group = "TRI")
  if ("Wind sites" %in% layers)
    map <- addMarkers(map, data = ctx$wind, ~lon, ~lat,
      icon = star_icon("orange", 19), label = "EPA AQS wind site",
      group = "Wind sites")
  if ("La Casa" %in% layers)
    map <- addMarkers(map, data = ctx$lacasa, ~lon, ~lat,
      icon = star_icon("gold", 24), label = ~name, group = "La Casa")
  sel <- intersect(names(CTX_COLS), layers)
  if (length(sel)) {
    leg <- paste0(
      "<div style='background:rgba(255,255,255,0.92);padding:6px 10px;",
      "border-radius:5px;box-shadow:0 1px 4px rgba(0,0,0,0.3);",
      "line-height:1.6;font-size:12px'><b>Context (&#9733;)</b><br>",
      paste(sprintf(
        "<span style='color:%s;text-shadow:0 0 1.5px black;font-size:15px'>&#9733;</span> %s",
        CTX_COLS[sel], sel), collapse = "<br>"), "</div>")
    map <- addControl(map, html = leg, position = "bottomleft")
  }
  map
}

# ---- Gaussian plume simulator (page 3b) ------------------------------------
# The same physics as the WWTF inversion (P08) and the detection-limit curves
# (46_min_detectable_rate.R): Briggs urban sigmas, ground and boundary-layer
# reflections summed to convergence with the uniform-mixing switch at
# sigma_z > 1.6 L, receptor height 1.5 m, no plume rise, and the site air
# density of 33.48 mol/m3 (25 C, 830 hPa). Illustrative only.
SIM_Z_M <- 1.5; SIM_MW_H2S <- 34.08; SIM_MOL_M3 <- 830 * 100 / (8.314462618 * 298.15)
SIM_SEC_YR <- 365.25 * 24 * 3600
sim_sigma_y <- function(cat, x_m) {
  k <- c(A = .32, B = .32, C = .22, D = .16, E = .11, F = .11)[[cat]]
  k * x_m * (1 + 0.0004 * x_m)^(-0.5)
}
sim_sigma_z <- function(cat, x_m) {
  switch(cat,
    A = , B = 0.24 * x_m * (1 + 0.001 * x_m)^(0.5),
    C = 0.20 * x_m,
    D = 0.14 * x_m * (1 + 0.0003 * x_m)^(-0.5),
    E = , F = 0.08 * x_m * (1 + 0.0015 * x_m)^(-0.5))
}
sim_vert <- function(z, H, sz, L) {
  v <- exp(-0.5 * ((z - H) / sz)^2) + exp(-0.5 * ((z + H) / sz)^2)
  for (n in 1:20) v <- v + exp(-0.5 * ((z - H + 2 * n * L) / sz)^2) +
    exp(-0.5 * ((z + H + 2 * n * L) / sz)^2) + exp(-0.5 * ((z - H - 2 * n * L) / sz)^2) +
    exp(-0.5 * ((z + H - 2 * n * L) / sz)^2)
  ifelse(sz > 1.6 * L, sqrt(2 * pi) * sz / L, v)
}
# Mixing ratio (ppb) at along-wind x_m and crosswind y_m for a source of q_tpy
# metric tons/yr.
sim_ppb <- function(q_tpy, x_m, y_m, u, cat, H, L) {
  x_m <- pmax(x_m, 1)
  sy <- sim_sigma_y(cat, x_m); sz <- sim_sigma_z(cat, x_m)
  q_ppm_m3_s <- (q_tpy * 1000 / SIM_SEC_YR) / (SIM_MOL_M3 * 1e-6 * SIM_MW_H2S / 1000)
  1000 * q_ppm_m3_s / (2 * pi * u * sy * sz) * exp(-0.5 * (y_m / sy)^2) *
    sim_vert(SIM_Z_M, H, sz, L)
}
# Rate the inversion would infer from a reading c_ppb when it places the van at
# distance d_m and angle phi_deg from the plume axis.
sim_invert <- function(c_ppb, d_m, phi_deg, u, cat, H, L) {
  ph <- phi_deg * pi / 180
  c_ppb / sim_ppb(1, d_m * cos(ph), d_m * sin(ph), u, cat, H, L)
}

# ---- hotspot group detail --------------------------------------------------
# Great-circle distance (m) from one point to vectors of points.
dist_m <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 +
       cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  2 * 6371008.8 * asin(pmin(1, sqrt(a)))
}
# Distances from a group centroid to the contextual sites, nearest first.
group_context <- function(gid, max_km = 1.5) {
  g <- hs$groups[hs$groups$group_id == gid, ]
  k <- ctx$key
  d <- dist_m(g$Latitude, g$Longitude, k$lat, k$lon)
  o <- order(d)
  data.frame(name = k$name[o], type = k$type[o], m = d[o])[d[o] <= max_km * 1000, ]
}
# Factual notes shown for a group, as stated in the paper (sections 3.4 and S5.2).
group_notes <- function(gid) {
  cx <- group_context(gid, max_km = 0.1)
  notes <- character()
  for (i in seq_len(nrow(cx))) {
    if (cx$type[i] == "Refueling station")
      notes <- c(notes, sprintf(paste(
        "About %.0f m from a refueling station where the mobile laboratories",
        "refuel, so readings here may partly reflect fuel vapors from the",
        "laboratories' own stops."), cx$m[i]))
    else if (cx$type[i] == "Woodshop")
      notes <- c(notes, sprintf("About %.0f m from a woodshop.", cx$m[i]))
    else notes <- c(notes, sprintf("About %.0f m from %s.", cx$m[i], cx$name[i]))
  }
  if (gid == 13)
    notes <- c(notes, paste(
      "447 m from CDPHE's mobile-laboratory headquarters, where the instruments",
      "are calibrated before each deployment. Records within 300 m of",
      "headquarters were excluded, but start-up activity there cannot be ruled",
      "out as a contributor (SI S5.2)."))
  if (length(cx) && nrow(cx))
    notes <- c(notes, paste(
      "A source this close lies inside the 100 m circle, so wind direction",
      "cannot point to it."))
  notes
}
# Per-pollutant days above the campaign 99th percentile within 100 m (Table S5.1).
group_days_txt <- function(gid) {
  if (is.null(hsd)) return(NA_character_)
  d <- hsd$days[hsd$days$group_id == gid, ]
  if (!nrow(d)) return(NA_character_)
  v <- unlist(d[1, HSD_POLLS, with = FALSE])
  v <- v[v > 0]
  if (!length(v)) return("none")
  paste(sprintf("%s %d", sub_txt(names(v)), as.integer(v)), collapse = ", ")
}
p4_obs <- function(gid, poll) {
  o <- hsd$obs[hsd$obs$group_id == gid, ]
  o$value <- o[[poll]]
  o[is.finite(o$value), ]
}
plot_group_daily <- function(o, poll, thr) {
  d <- o[, .(vmax = max(value), n = .N), by = day]
  ggplot(d, aes(as.Date(day), vmax)) +
    geom_hline(yintercept = thr, colour = "firebrick", linetype = "dashed") +
    geom_point(aes(colour = vmax > thr), size = 2) +
    scale_colour_manual(values = c(`FALSE` = "grey40", `TRUE` = "firebrick"),
                        guide = "none") +
    labs(x = NULL, y = sprintf("Daily maximum %s (%s)", sub_txt(poll), unit_of(poll)),
         title = "Each sampling day within 100 m",
         subtitle = "Red: above the campaign 99th percentile (dashed line)") +
    theme_bw(base_size = 12)
}
plot_group_hour <- function(o, poll, thr) {
  lim <- stats::quantile(o$value, c(.005, .995), na.rm = TRUE)
  ggplot(o, aes(factor(hour), value)) +
    geom_boxplot(outlier.size = 0.6, outlier.alpha = 0.4, fill = "grey90") +
    geom_hline(yintercept = thr, colour = "firebrick", linetype = "dashed") +
    coord_cartesian(ylim = range(c(lim, thr))) +
    labs(x = "Hour of day (MST)", y = sprintf("%s (%s)", sub_txt(poll), unit_of(poll)),
         title = "By hour of day",
         subtitle = "Axis trimmed to the 0.5-99.5th percentiles") +
    theme_bw(base_size = 12)
}
plot_group_wind <- function(o, poll, thr) {
  o <- o[is.finite(o$wd), ]
  ggplot(o, aes(wd, value)) +
    geom_point(aes(colour = ws), size = 1, alpha = 0.6) +
    geom_hline(yintercept = thr, colour = "firebrick", linetype = "dashed") +
    scale_x_continuous(limits = c(0, 360), breaks = seq(0, 360, 90),
                       labels = c("N", "E", "S", "W", "N")) +
    scale_colour_viridis_c(name = "Wind speed\n(m/s)") +
    labs(x = "Wind direction (from)", y = sprintf("%s (%s)", sub_txt(poll), unit_of(poll)),
         title = "By wind direction",
         subtitle = "Hourly wind from the assigned EPA station") +
    theme_bw(base_size = 12)
}

# Campaign 95th percentiles (the "high" threshold of the directional analysis, SI S5.2).
THR95 <- local({
  e <- unique(as.data.frame(events)[, c("pollutant", "thr95")])
  stats::setNames(e$thr95, e$pollutant)
})
bearing_deg <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  y <- sin((lon2 - lon1) * r) * cos(lat2 * r)
  x <- cos(lat1 * r) * sin(lat2 * r) - sin(lat1 * r) * cos(lat2 * r) * cos((lon2 - lon1) * r)
  (atan2(y, x) / r + 360) %% 360
}
# Directional enrichment toward every contextual site, as defined in SI S5.2 and
# Figures S5.4-S5.5: a reading is "high" if any pollutant exceeds its campaign
# 95th percentile; a site is upwind when the wind direction lies within 30 degrees
# of the bearing from the group centroid to the site; enrichment is the high
# fraction when upwind divided by the overall high fraction. Unlike the SI
# figures, each refueling station is listed separately.
group_sources <- function(gid) {
  g <- hs$groups[hs$groups$group_id == gid, ]
  o <- hsd$obs[hsd$obs$group_id == gid & is.finite(hsd$obs$wd), ]
  hi <- Reduce(`|`, lapply(HSD_POLLS, function(p) {
    v <- o[[p]]; is.finite(v) & v > THR95[[p]] }))
  base <- mean(hi)
  k <- ctx$key
  out <- do.call(rbind, lapply(seq_len(nrow(k)), function(i) {
    b  <- bearing_deg(g$Latitude, g$Longitude, k$lat[i], k$lon[i])
    al <- abs(((o$wd - b + 180) %% 360) - 180) <= 30
    data.frame(Site = k$name[i], Type = k$type[i],
               `Distance (km)` = round(dist_m(g$Latitude, g$Longitude, k$lat[i], k$lon[i]) / 1000, 2),
               `Bearing (deg)` = round(b), `Readings with site upwind` = sum(al),
               `Enrichment ratio` = if (sum(al) && base > 0) round(mean(hi[al]) / base, 1) else NA,
               check.names = FALSE)
  }))
  out$Note <- ifelse(out$`Distance (km)` <= 0.1,
                     "Inside the 100 m circle: wind direction cannot point to it",
              ifelse(out$`Readings with site upwind` < 100, "Few readings: provisional", ""))
  out[order(out$`Distance (km)`), ]
}
# Readings within 100 m in which at least one pollutant exceeded its campaign 99th
# percentile (the hotspot event threshold, SI Table S5.1).
group_high <- function(gid) {
  o <- hsd$obs[hsd$obs$group_id == gid, ]
  flag <- sapply(HSD_POLLS, function(p) { v <- o[[p]]; is.finite(v) & v > hsd$thr[[p]] })
  if (!is.matrix(flag)) flag <- matrix(flag, nrow = 1, dimnames = list(NULL, HSD_POLLS))
  keep <- rowSums(flag) > 0
  if (!any(keep)) return(NULL)
  o <- o[keep, ]; flag <- flag[keep, , drop = FALSE]
  above <- apply(flag, 1, function(r) paste(sub_txt(HSD_POLLS[r]), collapse = ", "))
  out <- data.frame(`Time (MST)` = o$time_mst, `Above 99th percentile` = above,
                    check.names = FALSE)
  for (p in HSD_POLLS) out[[paste0(sub_txt(p), " (ppb)")]] <- o[[p]]
  out$`Wind from (deg)` <- o$wd; out$`Wind speed (m/s)` <- o$ws
  out[order(out$`Time (MST)`), ]
}
WIND_SECTORS <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
wind_sector <- function(wd) factor(WIND_SECTORS[(floor(((wd + 22.5) %% 360) / 45)) + 1],
                                   levels = WIND_SECTORS)
plot_group_pair <- function(o, px, py) {
  o <- o[is.finite(o[[px]]) & is.finite(o[[py]]), ]
  o$sector <- wind_sector(o$wd)
  ggplot(o, aes(.data[[px]], .data[[py]], colour = sector)) +
    geom_point(size = 1, alpha = 0.6) +
    scale_colour_brewer(palette = "Dark2", name = "Wind from", na.value = "grey60", drop = FALSE) +
    labs(x = sprintf("%s (ppb)", sub_txt(px)), y = sprintf("%s (ppb)", sub_txt(py)),
         title = sprintf("%s vs %s within 100 m", sub_txt(py), sub_txt(px)),
         subtitle = sprintf("%s paired readings, coloured by wind direction", format(nrow(o), big.mark = ","))) +
    theme_bw(base_size = 12)
}
# Mean mixing ratio by wind direction (16 sectors) and wind speed, the binned
# counterpart of the polar plots in SI Table S5.1. Cells with fewer than 5
# readings are left blank.
plot_group_polar <- function(o, poll) {
  o <- o[is.finite(o$value) & is.finite(o$wd) & is.finite(o$ws), ]
  o$sec <- (floor(((o$wd + 11.25) %% 360) / 22.5)) * 22.5
  o$wsb <- cut(o$ws, c(0, 1, 2, 3, 4, 6, Inf), right = FALSE,
               labels = c("0-1", "1-2", "2-3", "3-4", "4-6", "6+"))
  a <- as.data.table(o)[, .(m = mean(value), n = .N), by = .(sec, wsb)][n >= 5]
  ggplot(a, aes(sec, as.integer(wsb), fill = m)) +
    geom_tile(width = 22.5, height = 1, colour = "white") +
    coord_polar(start = -11.25 * pi / 180) +
    scale_x_continuous(limits = c(-11.25, 348.75), breaks = c(0, 90, 180, 270),
                       labels = c("N", "E", "S", "W")) +
    scale_y_continuous(breaks = 1:6, labels = c("0-1", "1-2", "2-3", "3-4", "4-6", "6+"),
                       limits = c(0.5, 6.5)) +
    scale_fill_viridis_c(option = "plasma", name = sprintf("Mean %s\n(ppb)", sub_txt(poll))) +
    labs(x = NULL, y = "Wind speed (m/s)", title = sprintf("Mean %s by wind direction and speed", sub_txt(poll)),
         subtitle = "Within 100 m; blank where fewer than 5 readings") +
    theme_bw(base_size = 12)
}
HS_IMG <- function(gid, panel) sprintf("hotspots/group_%s_%s.jpg", gid, panel)
HS_IMG_OK <- dir.exists("www/hotspots")

CTX_CHOICES <- c("Covered facilities", "Wastewater treatment", "Woodshop",
                 "Refueling stations", "TRI facilities", "Wind sites", "La Casa")
CTX_COLS <- c("Covered facilities" = "red", "Wastewater treatment" = "green",
              "Woodshop" = "purple", "Refueling stations" = "dodgerblue",
              "TRI facilities" = "white", "Wind sites" = "orange",
              "La Casa" = "gold")
# CARTO began watermarking its keyless raster basemap tiles with "API KEY
# REQUIRED", which printed diagonally across every map in the deployed app.
# Esri's light grey canvas needs no key, is equally recessive under a
# sequential ramp, and keeps the data the darkest thing on the page. The
# fallback keeps the app running on any leaflet build that lacks the entry.
# Three keyless basemaps behind a switcher (top right), so a tile service that
# changes its terms cannot blank or watermark the maps: Esri light grey canvas
# (default), OpenStreetMap, and CARTO Positron (basemaps.cartocdn.com). None
# needs an API key; entries missing from the installed leaflet.providers are
# dropped.
BASEMAPS <- c("Grey (Esri)" = "Esri.WorldGrayCanvas",
              "OpenStreetMap" = "OpenStreetMap.Mapnik",
              "Light (CARTO)" = "CartoDB.Positron")
BASEMAPS <- BASEMAPS[BASEMAPS %in% names(providers)]
add_basemaps <- function(m) {
  for (nm in names(BASEMAPS)) m <- addProviderTiles(m, BASEMAPS[[nm]], group = nm)
  addLayersControl(m, baseGroups = names(BASEMAPS), position = "topright",
                   options = layersControlOptions(collapsed = TRUE))
}
base_map <- function() leaflet() |> add_basemaps() |>
  setView(-104.95, 39.82, zoom = 11)


# ---- plume emission-rate caveats ------------------------------------------
# The plume page reports inverse Gaussian-plume emission rates. The H2S data
# behind them ARE quality assured, so this is not a data caveat - it is an
# interpretation caveat about the inversion, and it is deliberately styled
# differently from the amber "not QA/QC'd" callout on the methane page so the
# two are not conflated. Every number that can be derived from plumes.rds is
# derived from it here rather than typed, so the text cannot drift from the
# data the page is drawing. The four values that cannot be (the candidate
# count, the traverse-mean re-inversion, the minimum detectable rate and the
# scenario range) are quoted from the paper and SI, with the section given:
#   37 candidates / 4 retained ....... paper section 3.5, SI S6.3 (Fig. S6.1)
#   858 t/yr on traverse means ....... SI S6.5.2
#   Qmin 358-701 t/yr, peak/MDL ...... SI S6.6
#   scenario means 420-2,223 t/yr .... SI S6.5.2
#   10-15 transects for a mean ....... SI S6.4
#   HRRR vs station wind direction ... paper section 3.7 (median 27 deg, p95 128 deg)
#   refinery bearing 2-17 deg ......... paper section 3.5, SI S6.8 (P11)
H2S_MDL_PPB <- 5   # SI Table S1.2: audited Picarro G2204 MDL used throughout S6.6
EMIS_CAVEAT <- local({
  r  <- sort(plumes$rate_tpy)
  mn <- mean(plumes$rate_tpy)
  dl <- range(plumes$dH2S_ppb / H2S_MDL_PPB)
  li <- function(...) tags$li(style = "margin-bottom:6px", ...)
  tags$div(
    style = paste0("background:#EEF3F8;border-left:5px solid #2166AC;",
                   "padding:10px 14px;margin:0 0 12px 0;border-radius:4px;",
                   "font-size:13px;line-height:1.55"),
    tags$b("How to read these emission rates."),
    sprintf(" Each rate is an inverse Gaussian-plume estimate from a single
             traverse. The %s retained intercepts give %s and %s metric tons/yr,
             and their mean of %s metric tons/yr should not be read as the
             facility's average emission rate. Six things limit it:",
            if (nrow(plumes) <= 10)
              c("one", "two", "three", "four", "five", "six", "seven", "eight",
                "nine", "ten")[nrow(plumes)] else format(nrow(plumes)),
            paste(format(r[-length(r)], big.mark = ","), collapse = ", "),
            format(r[length(r)], big.mark = ","),
            format(round(mn), big.mark = ",")),
    tags$ul(style = "margin:8px 0 0 0;padding-left:20px",
      li(tags$b("Four intercepts, not a sample. "),
         "37 candidate events were segmented and 4 survived the minimum-observation,
          shape, wind-consistency and stability filters (SI S6.3, Figure S6.1).
          Controlled-release work indicates that of order ten
          to fifteen transects are needed before the mean of transect-based
          estimates approaches the true release rate (SI S6.4), so four
          realizations cannot establish a long-run rate for any source."),
      li(tags$b("Censored from below. "),
         sprintf("At these distances, wind speeds and stability classes the
                  minimum detectable rate was 358-701 metric tons/yr, and the
                  observed peaks exceeded the %g ppb detection limit by only
                  %.1f-%.1fx: three of the four were detected essentially at the
                  threshold. Smaller continuous releases - including rates well
                  above zero - would not have produced a detectable enhancement
                  at all. These are therefore the largest releases the campaign
                  was able to resolve, not typical operation (SI S6.6).",
                 H2S_MDL_PPB, dl[1], dl[2])),
      li(tags$b("Peak versus within-plume mean: 17%. "),
         sprintf("Re-inverting on the mean of each traverse's in-plume points
                  instead of its peak moves the four-intercept mean from %s to
                  858 metric tons/yr. Those points are flagged as in-plume and so
                  lie near the peak by construction, which makes this a bound on
                  the choice of statistic rather than on averaging time.",
                 format(round(mn), big.mark = ","))),
      li(tags$b("The averaging-time mismatch is unresolved. "),
         "The traverses last 30-172 s, while the Pasquill-Gifford dispersion
          coefficients describe a plume averaged over of order ten minutes. This
          is potentially the leading uncertainty, but it cannot be varied on its
          own: Q is divided by ",
         # One HTML() node per formula, so the browser does not insert spaces between sub/superscripts.
         HTML("exp(&minus;<i>y</i><sup>2</sup>/2&sigma;<sub>y</sub><sup>2</sup>),"),
         " and at the measured angular offsets the receptor already sits off the
          plume axis, so narrowing ", HTML("&sigma;<sub>y</sub>"),
         " toward an instantaneous width drives that divisor toward zero and
          inflates the estimate rather than reducing it. A crosswind-integrated
          or instantaneous-width treatment should not be assumed to collapse
          these numbers to tens of metric tons/yr (SI S6.5.2)."),
      li(tags$b("Continuous operation is assumed. "),
         "Each value is the constant release rate that would have produced the
          observed peak enhancement, annualized. It is not a measured emission
          total and carries no information about duty cycle or duration."),
      li(tags$b("Attribution is not unique. "),
         "Several potential emitters lie close together. From the four intercept
          points the Suncor refinery lies within 2-17 degrees of the same bearing
          as the wastewater facility (0.8 km along it, between the van and the
          facility, for the 16 November 2023 plume), so the wind geometry is
          consistent with a wastewater origin but does not distinguish the
          facility from the refinery. The chemical fingerprint (no co-located
          aromatics or HCN) could not be evaluated - none of the four plume
          windows holds a usable aromatic or HCN measurement - and the methane
          cross-check was inconclusive. The HRRR and nearest-station wind
          directions also differ by a median of 27 degrees (95th percentile 128
          degrees; paper section 3.7). The four plumes therefore cannot be attributed
          to a single facility. The rates above are computed under the
          wastewater-facility geometry: attributing a plume to the refinery would
          change its distance and crosswind offset and require a new inversion
          (paper section 3.5, SI S6.8, Table S6.2).")),
    tags$div(style = "margin-top:8px",
      "Structured sensitivity scenarios place the four-intercept mean anywhere
       between 420 and 2,223 metric tons/yr (SI S6.5.2). The four values are
       single-traverse realizations, not facility emission rates or annual
       emissions. As a screening comparison only, they are about 100-400 times
       the hydrogen sulfide that the units burning the facility's digester gas
       are permitted to emit (4.8 metric tons/yr) and about 430-1,800 times what
       those units were listed as emitting in 2017-2018 (1.1 metric tons/yr). The
       permit record lists no hydrogen sulfide quantity for the wastewater
       treatment operations themselves (paper section 3.5, SI S6.7). The
       comparison does not establish an exceedance. The values are best read as
       motivating targeted follow-up measurement nearer the fence line, not as a
       compliance or regulatory quantification."))
})

# ---- methane caveat -------------------------------------------------------
# The methane channel is NOT in CDPHE's QA/QC'd public repository and was not
# routinely calibrated. The paper confines methane to secondary analyses for
# exactly that reason. A caveat that only appears on the Contact page is a
# caveat nobody reads, so it is rendered at the top of the methane page itself.
CH4_CAVEAT <- tags$div(
  style = paste0("background:#FFF4E5;border-left:5px solid #D94801;",
                 "padding:10px 14px;margin:0 0 12px 0;border-radius:4px;",
                 "font-size:13px;line-height:1.55"),
  tags$b("These methane data are not QA/QC'd."),
  " The Picarro methane channel is not part of CDPHE's quality-assured public ",
  "air-toxics repository and was not routinely calibrated over the campaign. ",
  "Methane is therefore used here only in ", tags$b("relative"), " terms: where it ",
  "is elevated against its own local background, and which toxics hotspots it ",
  "coincides with. The absolute mixing ratios shown should not be read as ",
  "calibrated values, compared against other studies, or used for any ",
  "regulatory purpose. Everything on this page is a secondary analysis ",
  "(paper section 3.6, SI section S8), processed with the same delay, cadence, ",
  "background and hotspot procedures as the quality-assured species.")

# ================= UI =================
ui <- navbarPage(
  "CDPHE Mobile Air Toxics Explorer (North Denver / Commerce City, 2023-2025)",
  collapsible = TRUE,

  tabPanel("1. Raw data",
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("p1_poll", "Pollutant", stats::setNames(POLLS, sub_txt(POLLS)), selected = "Benzene"),
        radioButtons("p1_stat", "Cell statistic",
                     c("Mean of daily means (primary)" = "dmeanmean",
                       "Median of daily medians" = "dmedmed",
                       "Median of all measurements" = "median",
                       "95th percentile" = "p95",
                       "Maximum" = "max", "Number of measurements" = "n")),
        helpText("The two day-based statistics first summarize each sampling ",
                 "day in the cell and then take the median or the mean across ",
                 "days - the two exposure statistics used in the paper (see ",
                 "page 2 for which to use). These are delay-corrected values ",
                 "before background correction, so they are not the ",
                 "background-corrected surfaces of Figure 2."),
        checkboxGroupInput("p1_ctx", "Show context layers", CTX_CHOICES,
                           selected = c("Covered facilities", "Wastewater treatment",
                                        "Refueling stations")),
        h4("Play through sampling days"),
        checkboxInput("p1_daily", "Show one day at a time", FALSE),
        conditionalPanel("input.p1_daily",
          uiOutput("p1_day_ui"),
          textOutput("p1_day_info"),
          helpText("Press the play button under the slider to animate. Blue ",
                   "= Suncor & Phillips 66 route, dark red = Sinclair ",
                   "Terminal route (points thinned for display).")),
        h4("Campaign summary"), tableOutput("p1_summary"),
        h4("Sampling coverage"), htmlOutput("p1_coverage"),
        fold("Platform, instruments and data processing",
        h4("Platform and instruments"),
        helpText("Measurements were made by two CDPHE mobile laboratories: ",
                 "the Community Air Toxics (CAT) lab and its duplicate, the ",
                 "Emissions Monitoring Utility (EMU), in service from ",
                 "December 2023 - both Mercedes Sprinter vans operated by ",
                 "CDPHE's Air Toxics and Ozone Precursors (ATOPs) program. ",
                 "Each carries a Vocus Eiger PTR-ToF-MS (benzene, toluene, ",
                 "xylene, trimethylbenzene), a Vocus CI-ToF-MS (HCN), and a ",
                 "Picarro G2204 cavity ring-down spectrometer (H\u2082S and ",
                 "methane). Nominal acquisition cadences are 1 s for the Eiger, ",
                 "2 s for HCN on the CI-ToF-MS and 5 s for H\u2082S and methane on ",
                 "the Picarro."),
        helpText("Because sampled air travels through ~3 m of inlet tubing ",
                 "and instrument response times differ, each measurement was ",
                 "shifted back in time by an instrument- and vehicle-specific ",
                 "inlet delay measured by CDPHE (CAT: 4 s aromatics, 6 s HCN, ",
                 "21 s H\u2082S/CH\u2084; EMU: 5 s aromatics, 3 s HCN, 17 s H\u2082S/CH\u2084), ",
                 "so every value aligns with the GPS position where the ",
                 "sampled air entered the inlet. All data shown are ",
                 "delay-corrected."),
        helpText("CDPHE delivers every channel on a nominal one-second grid, ",
                 "although consecutive rows are 1-2 s apart depending on the ",
                 "laboratory and year. H\u2082S and HCN are reported in whole ppb, ",
                 "and a reading from the slower instruments often repeats over ",
                 "several seconds, but individual acquisitions cannot be ",
                 "identified in the delivered files. After the delay ",
                 "correction, HCN is therefore averaged within fixed 2-s bins ",
                 "and H\u2082S and methane within fixed 5-s bins of the delivery ",
                 "clock, and each bin contributes ONE value (placed at its ",
                 "middle delivered second) to every map, statistic and health ",
                 "estimate, so repeated seconds are not counted as separate ",
                 "measurements. This smooths toward the instruments' cadence ",
                 "rather than reconstructing individual acquisitions; the ",
                 "aromatics are not averaged. Two analyses keep one-second ",
                 "rows: correlations of H\u2082S and HCN with the aromatics, which ",
                 "need time-matched rows (the bin mean is repeated on each ",
                 "delivered second there), and plume detection (page 3), which ",
                 "uses the as-delivered H\u2082S series."),
        helpText("Measurements taken within 300 m of CDPHE's ATOPs ",
                 "headquarters in Wheat Ridge are excluded throughout. The ",
                 "vehicles are garaged there and run start-up and shut-down ",
                 "procedures, including calibrations, before and after each ",
                 "deployment, so those readings describe warehouse air rather ",
                 "than ambient conditions. The screen uses the delay-corrected ",
                 "position and removes about 1.8% of the record."),
        tags$p(tags$a(href = "https://cdphe.colorado.gov/apcd/monitoring",
                      target = "_blank",
                      "More on CDPHE air quality monitoring")),
        helpText("Cells are the 500 m analysis grid; values summarize the ",
                 "delay-corrected measurements in each cell after the averaging ",
                 "described above. Negative values and values below the ",
                 "detection limit are kept. % below MDL compares each value ",
                 "with CDPHE's quarterly audit method detection limit for that ",
                 "laboratory and quarter (SI Table S1.2).")
        )),
      mainPanel(width = 9, leafletOutput("p1_map", height = 640)))),

  tabPanel("2. AirToxScreen vs Mobile",
    sidebarLayout(
      sidebarPanel(width = 3,
        radioButtons("p2_basis", "Block statistic (mobile data)", BASIS_CHOICES),
        radioButtons("p2_layer", "Map layer",
                     c("AirToxScreen benzene" = "ats",
                       "Mobile benzene (scaled)" = "mob",
                       "Ratio mobile / AirToxScreen" = "ratio")),
        h4(paste0("Across ", format(nrow(blocks), big.mark = ","),
                  " common blocks")), tableOutput("p2_stats"),
        fold("How the comparison is built and which statistic to use",
        h4("How the mobile surface was built"),
        helpText("Every one-second benzene measurement is assigned to its ",
                 "census block. A rolling-window background computed from the ",
                 "mobile data itself separates the regional background from ",
                 "local enhancements. Within a block, each sampling day is ",
                 "summarized by its median (or mean), and the block value is ",
                 "the median of those daily medians (or the mean of the daily ",
                 "means) - the toggle above. Because driving occurred mainly on ",
                 "weekday daytimes, block values are scaled to 24-h-equivalent ",
                 "mixing ratios using the diurnal pattern measured at the La ",
                 "Casa stationary site (benzene factor from the summer-2024 ",
                 "Vocus 2R deployment only; toluene and xylene from all three ",
                 "deployments). EPA AirToxScreen values are modeled 2020 ",
                 "annual-average ambient benzene for the same blocks; the ",
                 "comparison uses only the ",
                 format(nrow(blocks), big.mark = ","), " blocks covered by ",
                 "both datasets."),
        h4("What the comparison shows"),
        uiOutput("p2_text"),
        BASIS_EXPLAIN
        )),
      mainPanel(width = 9, leafletOutput("p2_map", height = 380),
                plotOutput("p2_scatter", height = 420)))),

  tabPanel("3. H\u2082S plumes",
    sidebarLayout(
      sidebarPanel(width = 3,
        h4("Retained plume events"),
        helpText("Plumes were identified as transient H\u2082S enhancements above ",
                 "the rolling background, measured while the van was downwind ",
                 "of the wastewater treatment facility (wind direction at the ",
                 "van consistent with transport from the facility). ",
                 "Candidates were segmented by time gaps and retained only ",
                 "with at least three plume-flagged points, a coherent ",
                 "single-peak shape, consistent winds, and a defined ",
                 "atmospheric stability class (Pasquill B-D): 37 candidates, ",
                 "4 retained. ",
                 "Emission rates are inverse Gaussian-plume estimates from ",
                 "the peak enhancement, distance to the facility, wind speed, ",
                 "and Pasquill-Gifford stability, assuming continuous ",
                 "operation. Winds and boundary-layer depth come from NOAA's ",
                 "3-km hourly HRRR model at the measurement times."),
        tableOutput("p3_table"),
        helpText(sprintf(paste0("Peak/MDL is the observed peak enhancement ",
                                "divided by the %g ppb H\u2082S detection limit; a ",
                                "value near 1 means the plume was detected ",
                                "essentially at the threshold."),
                         H2S_MDL_PPB)),
        h4("Facility emission notices"),
        # One HTML() string, so no stray spaces appear before ")" and ":".
        helpText(HTML(sprintf(paste0(
          "The wastewater treatment facility is Metro Water Recovery's Robert W. ",
          "Hite Treatment Facility (CDPHE AIRS ID %s). Its Air Pollutant Emission ",
          "Notices (APENs), which list the emission points and the emissions the ",
          "operator reports to CDPHE, are public in ",
          "<a href=\"%s\" target=\"_blank\">CDPHE's records portal</a>: choose ",
          "the search type &ldquo;CDPHERM Air Stationary Source APENs&rdquo; and ",
          "enter AIRS ID %s. The facility has filed many APENs (one per emission ",
          "point and revision); <a href=\"%s\" target=\"_blank\">this one</a>, ",
          "received on 12 August 2025, is for a tail-gas control unit with a ",
          "projected start-up in 2026 and lists 118.99 tons/yr of hydrogen sulfide ",
          "before control and 2.38 tons/yr after. Click the facility star on the ",
          "map for the same links."),
          HITE_AIRS, HITE_APEN_SEARCH_URL, HITE_AIRS, HITE_APEN_LATEST_URL))),
        h4("Permit records and sources"),
        helpText(HTML(sprintf(paste0(
          "The documents behind the permit figures in the paper (section 3.5, ",
          "SI S6.1, S6.4 and S6.7). All quantities are in US short tons.<ul>",
          "<li><a href=\"%s\" target=\"_blank\">CDPHE technical review of operating ",
          "permit 95OPAD072</a> (issued 1 September 2019): hydrogen sulfide potential ",
          "to emit of 5.3 tons/yr (page 3) and actual emissions of 1.2 tons/yr for ",
          "2017-2018 (page 4), both for the co-located units that burn the ",
          "facility's digester gas (permit 01OPAD212). No hydrogen sulfide quantity ",
          "is listed for the wastewater treatment operations.</li>",
          "<li><a href=\"%s\" target=\"_blank\">Operating permit 95OPAD072</a> ",
          "(2019): the wastewater treatment operations are a permitted source of ",
          "fugitive VOC (limit 11.1 tons/yr), and hydrogen sulfide from digester ",
          "maintenance is listed as an insignificant activity.</li>",
          "<li>Northern Treatment Plant, permit 12WE2479: ",
          "<a href=\"%s\" target=\"_blank\">preliminary analysis (2012)</a>, ",
          "<a href=\"%s\" target=\"_blank\">permit (2013)</a> and ",
          "<a href=\"%s\" target=\"_blank\">modification application (2017)</a>: ",
          "flare hydrogen sulfide of 340 lb/yr, a design concentration of 2,500 ppmv ",
          "(8.1 tons/yr in the flared gas), 2%% uncombusted, and recent ",
          "concentrations below 300 ppmv.</li>",
          "<li><a href=\"%s\" target=\"_blank\">EPA 2020 emissions modeling ",
          "platform</a>, point-source inventory: stack heights of 40 ft (12.2 m, the ",
          "source height used in the inversion) and 49 ft for the facility's ",
          "combustion release points, and 30 ft for the wastewater treatment ",
          "fugitive source.</li></ul>"),
          HITE_TRD_URL, HITE_PERMIT_URL, NTP_PA_URL, NTP_PERMIT_URL, NTP_MOD_URL,
          EPA_PLATFORM_URL)))),
      mainPanel(width = 9,
        EMIS_CAVEAT,
        leafletOutput("p3_map", height = 640)))),

  tabPanel("3b. Plume simulator",
    sidebarLayout(
      sidebarPanel(width = 3,
        helpText("Simulate H₂S from a point source such as the wastewater ",
                 "treatment facility, as the van would see it, and see how the ",
                 "inversion behaves. The model is the one used for the paper's ",
                 "plume rates (SI S6.4)."),
        numericInput("sim_q", "True emission rate (metric tons/yr)", 500, min = 1, max = 5000, step = 50),
        sliderInput("sim_d", "Distance from the source (km)", 0.5, 5, 2, step = 0.25),
        sliderInput("sim_u", "Wind speed (m/s)", 1, 8, 3.2, step = 0.2),
        selectInput("sim_cat", "Pasquill stability class",
                    c("A (very unstable)" = "A", "B" = "B", "C" = "C",
                      "D (neutral)" = "D", "E" = "E", "F (stable)" = "F"), selected = "C"),
        sliderInput("sim_h", "Source height (m)", 1, 50, 12.2, step = 0.1),
        sliderInput("sim_l", "Mixing depth (m)", 300, 2500, 1500, step = 50),
        sliderInput("sim_phi", "Van's true angle from the plume axis (degrees)", 0, 15, 0, step = 0.5),
        sliderInput("sim_err", "Wind-direction error in the inversion (degrees)", -15, 15, 5, step = 0.5),
        numericInput("sim_mdl", "Detection limit (ppb)", 5, min = 0.1, max = 20, step = 0.5),
        fold("How the simulator works",
          helpText("A steady Gaussian plume with Briggs urban dispersion ",
                   "coefficients, ground and boundary-layer reflections summed to ",
                   "convergence (uniform mixing once the vertical spread exceeds 1.6 ",
                   "times the mixing depth), a receptor 1.5 m above ground, no plume ",
                   "rise, and the site air density (25 °C, 830 hPa). The van ",
                   "drives across the plume at the chosen distance. The inversion ",
                   "takes the reading at the van's position and divides it by the ",
                   "model's prediction there for a unit source. If the wind direction ",
                   "it uses is wrong, it places the van at the wrong angle from the ",
                   "plume axis and the inferred rate is biased. Real plumes meander ",
                   "and are intermittent, so a single crossing scatters far more ",
                   "than this steady model shows (SI S6.4)."))),
      mainPanel(width = 9,
        uiOutput("sim_summary"),
        fluidRow(column(6, plotOutput("sim_transect", height = 330)),
                 column(6, plotOutput("sim_bias", height = 330))),
        plotOutput("sim_distance", height = 300)))),

  tabPanel("4. Hotspots",
    sidebarLayout(
      sidebarPanel(width = 3,
        checkboxInput("p4_groups",
                      paste(nrow(hs$groups),
                            "persistent multi-pollutant groups"), TRUE),
        selectInput("p4_grp", "Explore one group",
                    c("All groups (overview)" = "",
                      stats::setNames(as.character(sort(hs$groups$group_id)),
                                      paste("Group", sort(hs$groups$group_id))))),
        conditionalPanel("input.p4_grp != ''",
          selectInput("p4_dpoll", "Pollutant shown for this group",
                      stats::setNames(HSD_POLLS, sub_txt(HSD_POLLS))),
          selectInput("p4_px", "Scatterplot: x axis",
                      stats::setNames(HSD_POLLS, sub_txt(HSD_POLLS)), selected = "Benzene"),
          selectInput("p4_py", "Scatterplot: y axis",
                      stats::setNames(HSD_POLLS, sub_txt(HSD_POLLS)), selected = "Toluene"),
          if (!is.null(hsd))
            downloadButton("p4_dl", "Download this group's measurements (CSV)")),
        selectInput("p4_poll", "Per-pollutant persistent clusters",
                    c("(none)", unique(hs$clusters$pollutant), "methane")),
        checkboxGroupInput("p4_ctx", "Context layers", CTX_CHOICES,
                           selected = c("Covered facilities", "Wastewater treatment",
                                        "Woodshop", "Refueling stations")),
        fold("How hotspots were identified",
        h4("How hotspots were identified"),
        helpText("For each pollutant, readings above its campaign 99th ",
                 "percentile were clustered on their geographic coordinates ",
                 "with DBSCAN (100 m radius). A cluster was called persistent ",
                 "if it fell in the top decile of that pollutant's own ",
                 "distribution on both the number of high readings and the ",
                 "number of days carrying them (",
                 if (is.null(hs$n_initial) || is.na(hs$n_initial))
                   "the initial clusters reduced to " else
                   paste0(format(hs$n_initial, big.mark = ","),
                          " clusters reduced to "),
                 format(nrow(hs$clusters), big.mark = ","),
                 " persistent). Overlapping persistent clusters of different ",
                 "pollutants were then merged into groups, and the ",
                 nrow(hs$groups), " groups ",
                 "persistent in three or more pollutants are the ",
                 "multi-pollutant hotspots mapped here. Methane, measured ",
                 "alongside H\u2082S, is run through the same event-selection and ",
                 "clustering steps but with a separate, methane-specific ",
                 "persistence screen and minimum-cluster-size setting (SI S8), ",
                 "so its hotspots are not strictly comparable; it is overlaid as a ",
                 "co-elevation class on each group.")
        ),
        helpText("Group markers scale with persistence; click for pollutant ",
                 "make-up, exceedance-days, nearest TRI facility, and methane ",
                 "co-elevation class.")),
      mainPanel(width = 9, leafletOutput("p4_map", height = 560),
                uiOutput("p4_detail"),
                h4("Group composition and nearby facilities"),
                helpText("Composition classes (aromatics-only, reduced-species, BTEX-dominated) describe ",
                         "persistent pollutant combinations and do not identify source types. ",
                         "Nearby facilities are listed as context, not as attributions ",
                         "(paper section 3.4). Pick a group in the sidebar to see its ",
                         "measurements."),
                DT::DTOutput("p4_table")))),

  tabPanel("5. Source association",
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput("p5_poll", "Pollutant",
                    stats::setNames(unique(events$pollutant), sub_txt(unique(events$pollutant))),
                    selected = "Benzene"),
        radioButtons("p5_thr", "Event threshold",
                     c("99th percentile" = "p99", "95th percentile" = "p95")),
        sliderInput("p5_ray", "Upwind ray length (km)", 5, 20, 15, step = 5),
        selectInput("p5_sigma", "Smoothing sigma (m)",
                    c(500, 900, 1200, 1800), selected = 900),
        actionButton("p5_go", "Compute surface", class = "btn-primary"),
        fold("How the surface is created",
        h4("How the surface is created"),
        helpText("A wind back-projection: every measurement above the chosen ",
                 "percentile threshold is an exceedance event. From each ",
                 "event location a ray is cast upwind (toward where the wind ",
                 "came from), weighted by the enhancement magnitude and ",
                 "decaying with distance. Weights accumulate on a 250-m grid ",
                 "and are smoothed with a Gaussian kernel; the surface is ",
                 "scaled to its maximum, giving a ", tags$b("relative source-association index"),
                 " (0-1). It is not a calibrated probability and does not ",
                 "attribute readings to a unique source: bright areas are the ",
                 "places most often upwind of high readings - candidate source ",
                 "regions, which several facilities along the same bearing can share. ",
                 "Winds are taken from the nearest EPA AQS meteorological ",
                 "station. Defaults: p99 threshold, 15 km rays, 900 m ",
                 "smoothing. Here the thresholds are campaign-wide percentiles of ",
                 "all readings and the wind screen keeps speeds above 1 m/s; the ",
                 "paper's Figure 3 computes its thresholds after a wind screen of ",
                 "at least 1 m/s, so the maps can differ slightly from it.")
        ),
        textOutput("p5_info")),
      mainPanel(width = 9, leafletOutput("p5_map", height = 640)))),

  tabPanel("6. Methane",
    sidebarLayout(
      sidebarPanel(width = 3,
        radioButtons("pch4_stat", "Cell statistic",
                     c("Median" = "median", "95th percentile" = "p95",
                       "Maximum" = "max", "Number of measurements" = "n")),
        checkboxGroupInput("pch4_layers", "Methane hotspot overlays",
                           c("Methane clusters (all)", "Persistent methane clusters"),
                           selected = "Persistent methane clusters"),
        checkboxGroupInput("pch4_ctx", "Show context layers", CTX_CHOICES,
                           selected = c("Covered facilities", "Wastewater treatment")),
        fold("Methane hotspot screen: method and caveats",
        h4("Methane hotspot screen"), htmlOutput("pch4_summary"),
        helpText("Methane was recorded by the same Picarro G2204 that measures ",
                 "H\u2082S, at a 5 s acquisition cadence, and is processed through ",
                 "the same chain as H\u2082S: inlet-delay correction, one value per ",
                 "5-s bin, and the rolling local background of SI section S4.1. ",
                 "Its hotspot screen differs from the one used for the ",
                 "quality-assured species on page 4 (DBSCAN minPts = 5 and the ",
                 "persistence rule below; paper section 3.6)."),
        helpText("Clusters are built from observations at or above the ",
                 "campaign 99th percentile, grouped spatially; a cluster is ",
                 "persistent when it carries more than 10% of all ",
                 "high-methane events and recurs on more than 10% of the days ",
                 "carrying them. The hotspot table below uses a separate, ",
                 "lower reference - the share of observations at or above the ",
                 "95th percentile - because it measures co-elevation at a ",
                 "toxics hotspot rather than isolating a methane source. ",
                 "Because the channel is uncalibrated, read the enhancement ",
                 "above local background rather than the absolute value."),
        helpText("The table shows, for each multi-pollutant toxics hotspot on ",
                 "page 4, whether methane is co-elevated there. The test asks ",
                 "whether methane separates gas-associated hotspots from the ",
                 "other composition classes. In this campaign no group reached ",
                 "the enrichment criterion (at least 15% of observations above ",
                 "the 95th percentile on five or more days), so methane did not ",
                 "separate the classes (paper section 3.6).")
        )),
      mainPanel(width = 9,
        CH4_CAVEAT,
        leafletOutput("pch4_map", height = 560),
        h4("Methane at the multi-pollutant toxics hotspots"),
        DT::DTOutput("pch4_table"),
        htmlOutput("pch4_legend")))),

  tabPanel("7. Study context",
    sidebarLayout(
      sidebarPanel(width = 3,
        checkboxGroupInput("p6_ctx", "Layers", CTX_CHOICES, selected = CTX_CHOICES),
        helpText("All contextual features used in the study: the three ",
                 "covered facilities in the Denver metro area (HB21-1189) - ",
                 "the covered facility in Pueblo is outside this study - two ",
                 "wastewater treatment facilities, refueling stations and a ",
                 "woodshop identified during the campaign, the Toxics Release ",
                 "Inventory (TRI) facilities inside the route domain, the ",
                 "four EPA AQS meteorological stations, and the La Casa ",
                 "stationary monitoring site. TRI is the US EPA's annual ",
                 "public inventory of industrial chemical releases.")),
      mainPanel(width = 9, leafletOutput("p6_map", height = 640)))),

  tabPanel("8. Health screening",
    sidebarLayout(
      sidebarPanel(width = 3,
        radioButtons("p7_basis", "Block / cell statistic", BASIS_CHOICES),
        radioButtons("p7_scen", "Temporal scaling of mixing ratios",
                     choices = SCEN_CHOICES, selected = SCEN_CHOICES[[1]]),
        fold("Temporal scaling scenarios: what A-D mean",
        helpText("Sampling ran on weekday daytimes, so a campaign mean is not ",
                 "a 24-hour mean. The La Casa stationary monitor measures that ",
                 "gap at its own location for benzene, toluene and the C8 aromatics: ",
                 "there, daytime-only sampling understates the 24-hour mean. That ",
                 "shows the direction of the adjustment at La Casa; it does not ",
                 "establish it at every mobile location. The La Casa ",
                 "trimethylbenzene channel was not included in the record ",
                 "supplied for this analysis, and ", tags$b("H\u2082S and HCN are not measured there"),
                 " - the two species that set the endocrine and respiratory indices, the largest on this page. ",
                 "Scenario A scales nothing and is what the paper reports. B ",
                 "applies each measured aromatic's own factor and gives ",
                 "1,2,4-TMB the mean of the three. C and D additionally ",
                 tags$i("borrow"), " a factor for H\u2082S and HCN."),
        helpText(tags$b("C and D are sensitivity scenarios, not established bounds. "),
                 "Borrowing assumes the unmeasured species share the aromatics' ",
                 "diurnal shape. Within 500 m cells they do not: toluene, xylenes ",
                 "and trimethylbenzene fall across the sampling window while H\u2082S ",
                 "and HCN rise - and so does benzene, which nevertheless carries a ",
                 "measured factor above 1, because the factor is set largely by ",
                 "overnight hours the vans never sampled. The within-window shape ",
                 "therefore neither supports borrowing a factor nor shows that the ",
                 "H\u2082S and HCN factors are below 1; read C and D as what scaling ",
                 "could do, not as estimates or bounds (SI S7.4).")
        ),
        uiOutput("p7_window"),
        radioButtons("p7_organ", "Organ-system hazard index",
                     choices = if (!is.null(haz) && !is.null(haz$cells))
                                 sort(unique(haz$cells$organ)) else "none"),
        h4("Organ-system hazard indices"), uiOutput("p7_flag"), tableOutput("p7_hi"),
        fold("What is shown and which statistic to use",
        h4("What is shown"),
        helpText("A screening-level cumulative noncancer assessment. Each ",
                 "pollutant is expressed as a hazard quotient - its exposure ",
                 "concentration divided by the EPA IRIS chronic inhalation ",
                 "reference concentration - and the quotients of pollutants ",
                 "acting on the same target organ system are summed into a ",
                 "hazard index. A value at or above 1 flags an exposure above ",
                 "the level judged to be without appreciable risk of that ",
                 "effect over a lifetime. The table gives the two exposure ",
                 "metrics used: the population-weighted community average and ",
                 "the single most-exposed census block. Each community-average ",
                 "quotient is weighted over the blocks where that pollutant is ",
                 "available (HCN 1,186 blocks and 89,132 residents; H\u2082S 1,843 ",
                 "blocks and 139,399 residents), so the community neurological ",
                 "index, which sums the toluene, xylene and trimethylbenzene ",
                 "quotients over slightly different block populations, is an ",
                 "approximate aggregate. The most-exposed-block index uses only ",
                 "blocks with all of an organ system's pollutants (1,615 for the ",
                 "neurological system) and sums within each block, so it never ",
                 "mixes maxima from different blocks. The map ",
                 "resolves the same indices onto the 500 m grid, using the same ",
                 "statistic as the tables (cells sampled on at least ten ",
                 "days)."),
        BASIS_EXPLAIN
        ),
        helpText(tags$b("Read the H\u2082S and HCN values with care. "),
                 "Their reference concentrations (2 and 0.8 ug/m3; 1.75 and 0.88 ppb ",
                 "at site pressure) lie below the detection limits of the instruments ",
                 "that measured them (H\u2082S 2-6 ppb, HCN 2-18 ppb over the campaign), so ",
                 "individual readings cannot resolve mixing ratios at the level of the ",
                 "health benchmark. The community-average values behind these indices ",
                 "lie at or below the detection limits; the H\u2082S value in the most-exposed ",
                 "block and cell exceeds the detection limits but is set by a few days ",
                 "with very high readings. Neither establishes chronic exposure above the ",
                 "benchmark: read the indices as a screening flag and a ",
                 "measurement-capability gap, not a demonstrated exceedance (SI S3.1, S7.3)."),
        helpText("This is a screening assessment, not a formal exposure or ",
                 "risk assessment: it rests on repeated short visits rather ",
                 "than continuous exposure monitoring, and assumes ",
                 "dose-additivity within an organ system.")),
      mainPanel(width = 9,
                leafletOutput("p7_map", height = 420),
                h4("Chronic hazard quotients by pollutant"),
                helpText("The factor column is the multiplier the selected ",
                         "scenario applies to each species, and its basis says ",
                         "whether that multiplier was measured at La Casa or ",
                         "borrowed from the aromatics."),
                tableOutput("p7_chronic"),
                h4("How much scaling would it take to change a conclusion?"),
                helpText("For each organ system: the hazard index with nothing ",
                         "scaled, with only the measured aromatics scaled, and ",
                         "the factor that would have to apply to the species ",
                         "with no La Casa factor for that index to reach 1. A ",
                         "blank means no unscalable species contributes, so no ",
                         "borrowed factor can move that row."),
                tableOutput("p7_breakeven"),
                h4("Acute screen: short-term peaks vs 1-hour reference exposure levels"),
                helpText("Campaign 99th-percentile and maximum short-term ",
                         "concentrations against the California OEHHA 1-hour ",
                         "acute RELs. Both are short-duration comparisons: the ",
                         "maximum bounds the contribution of the observed peak ",
                         "to any hour containing it, but it is not an upper ",
                         "bound on that hour's exposure, because the rest of the ",
                         "hour was not sampled at that location, and the 99th ",
                         "percentile bounds nothing. Neither estimates a realized ",
                         "one-hour exposure. For H\u2082S and HCN, which are averaged ",
                         "within 5-s and 2-s bins, the delivered columns repeat the ",
                         "comparison before that averaging, which lowers peaks. ",
                         "The statistic and scaling toggles ",
                         "do not apply here: both concern long-term means, not ",
                         "short-term peaks."),
                tableOutput("p7_acute")))),

  tabPanel("9. Contact",
    fluidRow(column(width = 8, offset = 2,
      h3("Contact"),
      p("Questions about the data, the analysis, or how to use this application:"),
      tags$div(style = "border-left: 4px solid #2c7fb8; padding: 10px 16px; margin: 12px 0;",
        tags$b("Dr. Priyanka deSouza"), tags$br(),
        "Assistant Professor, Department of Urban and Regional Planning", tags$br(),
        "University of Colorado Denver", tags$br(),
        tags$a(href = "mailto:priyanka.desouza@ucdenver.edu", "priyanka.desouza@ucdenver.edu")),
      h4("About this application"),
      p("This application accompanies the manuscript ",
        tags$i("Leveraging Air Toxics From a Mobile Monitoring Campaign To Better Inform ",
               "Exposure Reduction Policies: Methods Development"),
        " (deSouza et al., submitted to Environmental Science & Technology). Every map, table and number shown here is generated by the same ",
        "reproducible pipeline as the paper, from the public CDPHE mobile air-toxics data ",
        "packets, and is redeployed automatically when the analysis code is updated."),
      tags$ul(
        tags$li(tags$a(href = "https://github.com/pdez90/AirToxics_Colorado", target = "_blank",
                       "Analysis code and application source (GitHub)")),
        tags$li(tags$a(href = "https://www.colorado.gov/airquality/air_toxics_repo.aspx", target = "_blank",
                       "CDPHE air toxics data repository (source data)"))),
      helpText("Methane results are secondary analyses: the methane channel is not part of the ",
               "QA/QC'd public repository and is interpreted in relative terms only."))))
)

# ---- concentration colour scale -------------------------------------------
# Sequential, light -> dark, so higher concentration reads as darker. Binned
# rather than continuous so the legend can be drawn in explicit order (leaflet
# renders a continuous legend minimum-first).
#
# Deliberately not the US AQI green/yellow/orange/red/purple scheme: these are
# raw pollutant mixing ratios, not AQI categories, and no AQI breakpoints exist
# for most of these species at these levels.
CONC_RAMP <- c("#FDD0A2", "#FDAE6B", "#FD8D3C", "#F16913",
               "#D94801", "#A63603", "#7F2704")

conc_scale <- function(v, n = length(CONC_RAMP)) {
  v <- v[is.finite(v)]
  if (!length(v) || diff(range(v)) == 0)
    return(list(pal = function(x) CONC_RAMP[1], cols = CONC_RAMP[1], labs = "n/a"))
  brk <- unique(stats::quantile(v, probs = seq(0, 1, length.out = n + 1),
                                na.rm = TRUE, type = 7))
  if (length(brk) < 3) brk <- unique(pretty(v, n))
  if (length(brk) < 3) brk <- range(v)
  k <- length(brk) - 1
  cols <- grDevices::colorRampPalette(CONC_RAMP)(k)
  pal <- leaflet::colorBin(cols, domain = v, bins = brk, na.color = "transparent")
  fmt <- function(x) formatC(signif(x, 3), format = "fg", big.mark = ",")
  labs <- sprintf("%s - %s", fmt(brk[-length(brk)]), fmt(brk[-1]))
  list(pal = pal, cols = cols, labs = labs, brk = brk)
}

# Legend with the LARGEST value at the top, which is how a vertical colour key
# is normally read. addLegend(colors=, labels=) renders in the order supplied.
add_conc_legend <- function(map, sc, title, position = "bottomright")
  leaflet::addLegend(map, position = position, colors = rev(sc$cols),
                     labels = rev(sc$labs), title = title, opacity = 0.9)

# Fixed-domain version, for layers whose scale is pinned rather than data-driven.
conc_scale_fixed <- function(dom, n = 6, digits = 3) {
  brk <- seq(dom[1], dom[2], length.out = n + 1)
  cols <- grDevices::colorRampPalette(CONC_RAMP)(n)
  fmt <- function(x) formatC(signif(x, digits), format = "fg")
  list(pal = leaflet::colorBin(cols, domain = dom, bins = brk,
                               na.color = "transparent"),
       cols = cols,
       labs = sprintf("%s - %s", fmt(brk[-length(brk)]), fmt(brk[-1])),
       brk = brk)
}

# The mobile : AirToxScreen ratio is a polarity, not a magnitude: 1 means the
# two agree, and the question is which side a block falls on. That is a
# diverging scale with a neutral midpoint, and the breaks are symmetric in log
# space about 1 so no bin straddles agreement.
# The IRIS reference concentration for trimethylbenzene applies to any TMB
# isomer or mixture (IRIS 2016), and the instruments do not resolve a single
# isomer, so the health tables name the species "Trimethylbenzenes". The
# pipeline CSVs keep their own column names.
tidy_pollutant <- function(x)
  sub("^1,2,4-Trimethylbenzene$", "Trimethylbenzenes",
      sub("^Trimethylbenzene$", "Trimethylbenzenes", as.character(x)))

RATIO_BRK  <- c(0, 1/3, 1/2, 2/3, 1, 1.5, 2, 3)
RATIO_COLS <- c("#2166AC", "#4393C3", "#92C5DE", "#D1E5F0",
                "#FDDBC7", "#EF8A62", "#B2182B")
ratio_scale <- function() {
  fmt <- function(x) formatC(signif(x, 2), format = "fg")
  list(pal = leaflet::colorBin(RATIO_COLS, domain = c(0, 3), bins = RATIO_BRK,
                               na.color = "transparent"),
       cols = RATIO_COLS,
       labs = c(sprintf("%s - %s", fmt(RATIO_BRK[-length(RATIO_BRK)]),
                        fmt(RATIO_BRK[-1]))),
       brk = RATIO_BRK)
}

# ================= SERVER =================
server <- function(input, output, session) {

  # ---- page 1 ----
  output$p1_map <- renderLeaflet({
    d <- cells[pollutant == input$p1_poll]
    if (!input$p1_stat %in% names(d)) d[, (input$p1_stat) := NA_real_]   # older cells_summary.rds
    v <- d[[input$p1_stat]]
    .vv <- if (input$p1_stat == "n") log10(v) else v
    sc  <- conc_scale(.vv)
    col <- sc$pal(.vv)
    m <- base_map() |>
      addRectangles(d$lon - 0.00292, d$lat - 0.00226, d$lon + 0.00292,
                    d$lat + 0.00226, fillColor = col, fillOpacity = 0.65,
                    weight = 0, popup = sprintf(
                      "n = %s values on %s days<br>median of daily medians = %s<br>mean of daily means = %s<br>median of all values = %s %s<br>p95 = %s<br>max = %s",
                      format(d$n, big.mark = ","),
                      if ("n_days" %in% names(d)) d$n_days else "?",
                      if ("dmedmed" %in% names(d)) d$dmedmed else "n/a",
                      if ("dmeanmean" %in% names(d)) d$dmeanmean else "n/a",
                      d$median, unit_of(input$p1_poll), d$p95, d$max))
    m <- add_context(m, input$p1_ctx)
    if (input$p1_stat == "n") {
      .sc2 <- sc
      .sc2$labs <- sprintf("%s - %s",
                           formatC(signif(10^sc$brk[-length(sc$brk)], 2), format = "d", big.mark = ","),
                           formatC(signif(10^sc$brk[-1], 2), format = "d", big.mark = ","))
      add_conc_legend(m, .sc2, "1-s measurements<br>per 500 m cell")
    } else {
      .stat_lab <- c(dmedmed = "median of daily medians", dmeanmean = "mean of daily means",
                     median = "median", p95 = "95th percentile", max = "maximum")
      add_conc_legend(m, sc,
                title = sprintf("%s<br>%s (%s)", sub_html(input$p1_poll), .stat_lab[[input$p1_stat]],
                                unit_of(input$p1_poll)))
    }
  })
  output$p1_summary <- renderTable({
    s <- summ[pollutant == input$p1_poll]
    if (nrow(s) == 0) return(data.frame(note = "campaign stats: see manuscript"))
    n_lab <- if (input$p1_poll %in% c("H2S", "HCN"))
      sprintf("Values (one per %s bin; analysis set)", if (input$p1_poll == "H2S") "5-s" else "2-s")
      else "One-second values (analysis set)"
    out <- data.frame(Metric = c(n_lab, "% below audit MDL",
                                 "Median", "p95", "p99", "Max"),
                      Value = c(format(s$n, big.mark = ","),
                                paste0(s$pct_below_mdl, "%"), s$median, s$p95, s$p99, s$max))
    # H2S and HCN are averaged within 5-s / 2-s bins; show the delivered values too
    if ("max_delivered" %in% names(s) && is.finite(s$max_delivered))
      out <- rbind(out, data.frame(
        Metric = c("Median, delivered (before bin averaging)", "p99, delivered", "Max, delivered"),
        Value = c(s$median_delivered, s$p99_delivered, s$max_delivered)))
    out
  }, colnames = FALSE)
  output$p1_day_ui <- renderUI({
    if (is.null(tracks))
      return(helpText("Rerun prep_app_data.R to enable the day slider."))
    sliderInput("p1_day", NULL, min = 1, max = length(udays), value = 1,
                step = 1, ticks = FALSE, width = "100%",
                animate = animationOptions(interval = 600, loop = TRUE))
  })
  observe({
    proxy <- leafletProxy("p1_map")
    if (!isTRUE(input$p1_daily) || is.null(tracks)) {
      clearGroup(proxy, "daily"); return(invisible())
    }
    req(input$p1_day)
    d <- udays[input$p1_day]
    sub <- tracks[day == d]
    proxy <- clearGroup(proxy, "daily")
    addCircleMarkers(proxy, data = sub, ~Longitude, ~Latitude,
      radius = 2.5, stroke = FALSE, group = "daily",
      fillColor = ifelse(sub$Route == "Sinclair Terminal",
                         "#b2182b", "#2166ac"),
      fillOpacity = 0.75)
  })
  output$p1_day_info <- renderText({
    req(isTRUE(input$p1_daily), input$p1_day, !is.null(tracks))
    d <- udays[input$p1_day]
    sprintf("%s — sampling day %d of %d", paste0(format(d, "%A"), ", ", fmt_dmy(d)),
            input$p1_day, length(udays))
  })
  output$p1_coverage <- renderUI({
    if (is.null(camp))
      return(helpText("Rerun prep_app_data.R to generate coverage stats."))
    wk <- camp$wk
    HTML(sprintf(paste0(
      "Measurements were collected on <b>%s sampling days</b> between %s ",
      "and %s.<br>%s%% of 1-s measurements were made on weekdays ",
      "(days by weekday: %s).<br>Driving hours: roughly %02d:00&ndash;%02d:00 ",
      "local time."),
      format(camp$n_days, big.mark = ","), fmt_dmy(camp$first), fmt_dmy(camp$last),
      camp$pct_weekday,
      paste(sprintf("%s %d", names(wk), as.integer(wk)), collapse = ", "),
      camp$h_lo, camp$h_hi))
  })

  # ---- page 2 ----
  # The statistic toggle lives on pages 2 and 8; keep the two in step.
  observeEvent(input$p2_basis, if (!identical(input$p2_basis, input$p7_basis))
    updateRadioButtons(session, "p7_basis", selected = input$p2_basis), ignoreInit = TRUE)
  observeEvent(input$p7_basis, if (!identical(input$p7_basis, input$p2_basis))
    updateRadioButtons(session, "p2_basis", selected = input$p7_basis), ignoreInit = TRUE)
  p2_b <- reactive(if (is.null(input$p2_basis)) "mean" else input$p2_basis)

  output$p2_map <- renderLeaflet({
    b <- blocks
    mob <- b[[MOB_COL[[p2_b()]]]]
    rat <- ifelse(b$benzene_ppb_airtox > 0, mob / b$benzene_ppb_airtox, NA)
    val <- switch(input$p2_layer, ats = b$benzene_ppb_airtox, mob = mob, ratio = rat)
    dom <- switch(input$p2_layer,
                  ats = c(0.1, 0.35), mob = c(0, 1), ratio = c(0, 3))
    sc <- if (input$p2_layer == "ratio") ratio_scale() else conc_scale_fixed(dom)
    leaflet(b) |> add_basemaps() |>
      setView(-104.93, 39.82, zoom = 11) |>
      addPolygons(fillColor = sc$pal(pmin(pmax(val, dom[1]), dom[2])),
                  fillOpacity = 0.75, weight = 0.3, color = "grey40",
                  popup = sprintf(
                    "AirToxScreen: %.3f ppb<br>Mobile (scaled, %s): %.3f ppb<br>Ratio: %.2f<br>Population: %s",
                    b$benzene_ppb_airtox, BASIS_SHORT[[p2_b()]], mob, rat,
                    format(b$Population_airtox, big.mark = ","))) |>
      add_conc_legend(sc, switch(input$p2_layer,
                ats = "AirToxScreen (ppb)",
                mob = sprintf("Mobile (ppb)<br><span style='font-weight:normal'>%s</span>", BASIS_SHORT[[p2_b()]]),
                ratio = sprintf("Mobile : AirToxScreen<br>(1 = agreement)<br><span style='font-weight:normal'>%s</span>", BASIS_SHORT[[p2_b()]])))
  })
  output$p2_stats <- renderTable({
    st <- BSTAT[[p2_b()]]
    data.frame(Metric = c("Blocks", "Population",
                          "Pop.-weighted benzene, mobile (ppb)",
                          "Pop.-weighted benzene, AirToxScreen (ppb)",
                          "Mobile : AirToxScreen (aggregate)",
                          "Excess cancer cases, mobile",
                          "Excess cancer cases, AirToxScreen",
                          "AirToxScreen range (ppb)", "Mobile range (ppb)",
                          "Blocks >2x AirToxScreen", "Blocks >5x",
                          "Blocks below AirToxScreen", "Median block ratio",
                          "Block-level Pearson r"),
               Value = c(format(st$n, big.mark = ","), format(st$pop, big.mark = ","),
                         sprintf("%.3f", st$pw_mob), sprintf("%.3f", st$pw_ats),
                         sprintf("%.2f", st$ratio),
                         sprintf("%.3f-%.3f", st$cases_mob[1], st$cases_mob[2]),
                         sprintf("%.3f-%.3f", st$cases_ats[1], st$cases_ats[2]),
                         sprintf("%.3f-%.3f", st$ats_rng[1], st$ats_rng[2]),
                         sprintf("%.2f-%.2f", st$mob_rng[1], st$mob_rng[2]),
                         st$gt2, st$gt5, sprintf("%.0f%%", st$pct_below),
                         sprintf("%.2f", st$med_ratio), sprintf("%.2f", st$pearson)))
  }, colnames = FALSE)
  output$p2_text <- renderUI({
    b <- p2_b(); st <- BSTAT[[b]]
    helpText(
      sprintf(paste0("On the %s, the population-weighted mean benzene mixing ratio is %.3f ppb from the ",
                     "mobile data against %.3f ppb from AirToxScreen (ratio %.2f; %.3f-%.3f ",
                     "excess lifetime cancer cases against %.3f-%.3f, using IRIS inhalation unit ",
                     "risks of 5.75 and 20.40 per million per ppb). "),
              BASIS_SHORT[[b]], st$pw_mob, st$pw_ats, st$ratio,
              st$cases_mob[1], st$cases_mob[2], st$cases_ats[1], st$cases_ats[2]),
      if (b == "med")
        "In aggregate the two datasets are therefore close on this statistic, but they "
      else
        "On this statistic, which retains the episodic plumes and high days, mobile-derived exposure exceeds AirToxScreen overall, and the two datasets ",
      sprintf(paste0("disagree almost completely block by block (Pearson r = %.2f, Spearman ",
                     "r = %.2f): %d blocks exceed twice AirToxScreen, while %.0f%% of blocks ",
                     "fall below it. The screening model spans only a %.1f-fold range across ",
                     "the domain, whereas the mobile surface spans more than an order of ",
                     "magnitude. What holds on both statistics is this block-level ",
                     "disagreement: the two datasets place exposure in different blocks. ",
                     "AirToxScreen models 2020 and the mobile data were collected in 2023-2025, ",
                     "so part of the difference may reflect changes between those years ",
                     "(paper section 3.2)."),
              st$pearson, st$spearman, st$gt2, st$pct_below,
              st$ats_rng[2] / st$ats_rng[1]))
  })
  output$p2_scatter <- renderPlot({
    b <- st_drop_geometry(blocks)
    b$mob <- b[[MOB_COL[[p2_b()]]]]
    ggplot(b, aes(benzene_ppb_airtox, mob)) +
      geom_point(alpha = 0.25, size = 0.9) +
      geom_abline(slope = 1, intercept = 0, color = "red", linetype = 2) +
      labs(x = "AirToxScreen benzene (ppb)",
           y = sprintf("Mobile scaled benzene (ppb), %s", BASIS_SHORT[[p2_b()]]),
           subtitle = sprintf("Red line = 1:1. Aggregate ratio %.2f; block-level Pearson r = %.2f.",
                              BSTAT[[p2_b()]]$ratio, BSTAT[[p2_b()]]$pearson)) +
      theme_bw()
  })

  # ---- page 3 ----
  output$p3_map <- renderLeaflet({
    m <- base_map() |> setView(WWTP_LL[2], WWTP_LL[1], zoom = 13) |>
      addMarkers(lng = WWTP_LL[2], lat = WWTP_LL[1],
                 icon = star_icon("green", 28),
                 label = "Wastewater treatment facility",
                 popup = HITE_POPUP,
                 labelOptions = labelOptions(permanent = TRUE,
                                             direction = "left"))
    cols <- c("#d73027", "#fc8d59", "#7b3294", "#4575b4")
    has_loc <- all(c("lat", "lon") %in% names(plumes))
    for (i in seq_len(nrow(plumes))) {
      pop <- sprintf(
        "<b>Plume %s</b><br>%s<br>ΔH<sub>2</sub>S: %s ppb<br>Wind: %s m/s | Stability %s<br>Distance from WWTF: %s km<br><b>Inverse estimate: %s t/yr</b><br><span style=\"font-size:11px;color:#555\">Peak-based; assumes continuous operation. See the caveats above this map.</span>",
        plumes$plume_id[i], fmt_dmy_time(plumes$datetime[i]), plumes$dH2S_ppb[i],
        plumes$wind_ms[i], plumes$stability[i], plumes$dist_km[i],
        format(plumes$rate_tpy[i], big.mark = ","))
      if (has_loc && is.finite(plumes$lat[i])) {
        m <- addPolylines(m, lng = c(WWTP_LL[2], plumes$lon[i]),
                          lat = c(WWTP_LL[1], plumes$lat[i]),
                          color = cols[i], weight = 2, dashArray = "5,6")
        m <- addCircleMarkers(m, lng = plumes$lon[i], lat = plumes$lat[i],
          radius = 9, color = "black", weight = 1.5, fillColor = cols[i],
          fillOpacity = 0.95, popup = pop,
          label = sprintf("Plume %s: %s", plumes$plume_id[i], fmt_dmy_time(plumes$datetime[i])),
          labelOptions = labelOptions(permanent = TRUE, direction = "auto",
                                      textsize = "11px"))
      } else {
        m <- addCircles(m, lng = WWTP_LL[2], lat = WWTP_LL[1],
                        radius = plumes$dist_km[i] * 1000, weight = 2,
                        fill = FALSE, color = cols[i], popup = pop)
      }
    }
    m
  })
  output$p3_table <- renderTable({
    data.frame(Plume = plumes$plume_id,
               `Date/time` = fmt_dmy_time(plumes$datetime),
               `Rate (t/yr)` = format(plumes$rate_tpy, big.mark = ","),
               `Peak/MDL` = sprintf("%.1f", plumes$dH2S_ppb / H2S_MDL_PPB),
               check.names = FALSE)
  })

  # ---- page 4 ----
  output$p4_map <- renderLeaflet({
    m <- base_map()
    if (isTRUE(input$p4_groups)) {
      g <- hs$groups
      colv <- if ("ch4_class" %in% names(g))
        c("CH4-enriched" = "red", "CH4-intermediate" = "orange",
          "CH4-quiet" = "steelblue")[g$ch4_class] else "steelblue"
      colv[is.na(colv)] <- "steelblue"
      m <- addCircleMarkers(m, data = g, ~Longitude, ~Latitude,
        radius = ~pmax(6, sqrt(persistence_index_weighted) / 3),
        color = "black", weight = 1.5, fillColor = colv, fillOpacity = 0.85,
        label = ~sprintf("Group %s", group_id),
        labelOptions = labelOptions(direction = "top", textsize = "13px",
                                    style = list("font-weight" = "bold")),
        # addCircleMarkers takes no highlight argument (that is polygons and
        # polylines only); the hover label is what identifies the group.
        popup = ~sprintf(
          "<b>Group %s</b><br>Pollutants: %s<br>Persistence: %s days (largest single-pollutant cluster)<br>Cluster-days summed over pollutants: %s<br>Nearest TRI: %s (%.1f km)%s",
          group_id, sub_html(gsub("\\+", " + ", pollutants)), max_n_days, total_n_days,
          ifelse(is.na(tri_name), "n/a", tri_name), tri_dist_km,
          if ("ch4_class" %in% names(g))
            sprintf("<br>Methane: %s (%.1f%% obs ≥ p95)", sub_html(ch4_class), pct_ge_p95)
          else ""))
    }
    if (input$p4_poll != "(none)") {
      if (input$p4_poll == "methane" && !is.null(hs$methane)) {
        cl <- hs$methane
        m <- addCircleMarkers(m, data = cl, ~lon, ~lat, radius = 4,
          color = "grey20", fillColor = ifelse(cl$persistent, "red", "grey70"),
          fillOpacity = 0.7, weight = 1,
          popup = ~sprintf("CH<sub>4</sub> cluster %s<br>n=%s on %s days<br>max %.1f ppm%s",
                           cluster, n_events, n_days, ch4_max,
                           ifelse(persistent, "<br><b>PERSISTENT</b>", "")))
      } else {
        cl <- hs$clusters[pollutant == input$p4_poll]
        if (nrow(cl) > 0)
          m <- addCircleMarkers(m, data = cl, ~Longitude, ~Latitude, radius = 4,
            color = "grey20", fillColor = "grey60", fillOpacity = 0.7, weight = 1,
            popup = ~sprintf("%s cluster %s<br>n=%s on %s days",
                             pollutant, clust, n, n_days))
      }
    }
    if (nzchar(input$p4_grp)) {
      gid <- as.integer(input$p4_grp)
      g <- hs$groups[hs$groups$group_id == gid, ]
      m <- setView(m, g$Longitude, g$Latitude, zoom = 16)
      m <- addCircles(m, lng = g$Longitude, lat = g$Latitude, radius = 100,
                      color = "black", weight = 2, fill = FALSE,
                      label = sprintf("Group %s: 100 m circle", gid))
      if (!is.null(hsd)) {
        poll <- input$p4_dpoll
        o <- p4_obs(gid, poll)
        if (nrow(o)) {
          thr <- hsd$thr[[poll]]
          # Every reading above the 99th percentile is drawn; the rest are thinned
          # to at most 4,000 so the map stays responsive.
          hi <- o[o$value > thr, ]; lo <- o[o$value <= thr, ]
          if (nrow(lo) > 4000) { set.seed(1); lo <- lo[sample(nrow(lo), 4000), ] }
          o2 <- rbind(lo, hi)
          lim <- stats::quantile(o$value, c(.01, .99), na.rm = TRUE)
          pal <- colorNumeric("viridis", domain = lim, na.color = "#FDE725")
          m <- addCircleMarkers(m, data = o2, ~lon, ~lat, radius = 3,
            stroke = TRUE, weight = ifelse(o2$value > thr, 2, 0),
            color = "firebrick", fillColor = pal(pmin(pmax(o2$value, lim[1]), lim[2])),
            fillOpacity = 0.85,
            popup = sprintf("%s MST<br>%s: %.2f %s%s<br>Wind %s deg at %s m/s",
                            o2$time_mst, sub_html(poll), o2$value, unit_of(poll),
                            ifelse(o2$value > thr, " (above campaign 99th percentile)", ""),
                            o2$wd, o2$ws))
          m <- addLegend(m, "bottomright", pal = pal, values = lim,
                         title = sprintf("%s (%s)", sub_html(poll), unit_of(poll)),
                         opacity = 0.9)
        }
      }
    }
    add_context(m, input$p4_ctx)
  })
  output$p4_detail <- renderUI({
    if (!nzchar(input$p4_grp)) return(NULL)
    gid <- as.integer(input$p4_grp)
    g <- hs$groups[hs$groups$group_id == gid, ]
    cx <- group_context(gid)
    nt <- group_notes(gid)
    dd <- if (!is.null(hsd)) hsd$days[hsd$days$group_id == gid, ] else NULL
    tagList(
      tags$div(style = paste0("background:#F4F6F8;border-left:5px solid #2c3e50;",
                              "padding:9px 14px;margin:12px 0;border-radius:4px;",
                              "font-size:13px;line-height:1.55"),
        tags$b(sprintf("Group %s", gid)),
        tags$ul(style = "margin:6px 0 0 0;padding-left:18px",
          tags$li("Persistent pollutants: ",
                  sub_txt(gsub("\\+", ", ", g$pollutants))),
          tags$li(sprintf(paste("Group persistence: %s days (the largest number of",
                                "exceedance days among the group's clusters)."), g$max_n_days)),
          if (!is.null(dd) && nrow(dd))
            tags$li(sprintf("Readings within 100 m: %s on %s sampling days.",
                            format(dd$n_rows_100m, big.mark = ","), dd$n_days_100m)),
          if (!is.null(dd) && nrow(dd))
            tags$li("Days above the campaign 99th percentile within 100 m ",
                    "(SI Table S5.1): ", group_days_txt(gid), "."),
          tags$li(sprintf("Nearest TRI facility: %s (%.2f km).",
                          ifelse(is.na(g$tri_name), "none", g$tri_name), g$tri_dist_km)),
          tags$li("Candidate nearby sources within 1.5 km: ",
                  if (nrow(cx)) paste(sprintf("%s (%.0f m)", cx$name, cx$m), collapse = "; ")
                  else "none of the contextual sites."),
          {
            tri <- ctx$tri
            dt <- dist_m(g$Latitude, g$Longitude, tri$lat, tri$lon)
            w <- order(dt)[dt[order(dt)] <= 1000]
            tags$li("TRI facilities within 1 km: ",
                    if (length(w)) paste(sprintf("%s (%.2f km)", tri$name[w], dt[w] / 1000), collapse = "; ")
                    else "none.")
          },
          lapply(nt, tags$li)),
        tags$p(style = "margin:6px 0 0 0;color:#555",
          "Nearby sites are candidates, not attributions (paper section 3.4). Day counts use the same ",
          "100 m circle for every pollutant and are usually lower than group ",
          "persistence, which is measured over the full clusters.")),
      if (is.null(hsd))
        helpText("Measurement-level detail for this group is not loaded in this deployment.")
      else tabsetPanel(id = "p4_tabs",
        tabPanel("Readings",
          uiOutput("p4_thr_txt"),
          fluidRow(column(12, plotOutput("p4_daily", height = 260))),
          fluidRow(column(6, plotOutput("p4_hour", height = 280)),
                   column(6, plotOutput("p4_wind", height = 280)))),
        tabPanel("Candidate sources",
          helpText("Directional enrichment for every contextual site, defined as in SI ",
                   "S5.2: a reading is high if any pollutant exceeds its campaign 95th ",
                   "percentile, a site counts as upwind when the wind blows from within ",
                   "30 degrees of its bearing, and the ratio compares the high fraction ",
                   "when the site is upwind with the group's overall high fraction. Values ",
                   "above 1 mean high readings were more common with that site upwind. ",
                   "Sites at a similar bearing get similar values, and a site far away can ",
                   "share a bearing with a closer one, so a high ratio does not identify ",
                   "the source. Figures S5.4-S5.5 show only the largest value over the four ",
                   "refueling stations. Here each station is listed with its distance."),
          DT::DTOutput("p4_src")),
        tabPanel("High readings",
          helpText("Every reading within 100 m in which at least one pollutant exceeded its ",
                   "campaign 99th percentile, the threshold that defines hotspot events. ",
                   "Times are Mountain Standard Time."),
          DT::DTOutput("p4_high")),
        tabPanel("Scatterplots",
          helpText("Choose the two pollutants in the sidebar. SI Table S5.1 shows every pair ",
                   "(Paper figures tab)."),
          plotOutput("p4_pair", height = 420)),
        tabPanel("Polar plot",
          helpText("For the pollutant chosen in the sidebar. SI Table S5.1 shows the ",
                   "smoothed polar plots for all six pollutants (Paper figures tab)."),
          plotOutput("p4_polar", height = 460)),
        if (HS_IMG_OK) tabPanel("Paper figures (SI Table S5.1)",
          helpText("The four panels for this group from SI Table S5.1."),
          fluidRow(
            column(6, tags$h5("Local view, 100 m circle"),
                   tags$img(src = HS_IMG(gid, "local"), style = "width:100%")),
            column(6, tags$h5("Position among all groups"),
                   tags$img(src = HS_IMG(gid, "regional"), style = "width:100%"))),
          tags$h5("Pairwise scatterplots coloured by wind direction"),
          tags$img(src = HS_IMG(gid, "scatter"), style = "width:100%;max-width:1000px"),
          tags$h5("Polar plots (openair, nonparametric wind regression)"),
          tags$img(src = HS_IMG(gid, "polar"), style = "width:100%;max-width:1000px"))))
  })
  output$p4_thr_txt <- renderUI({
    req(!is.null(hsd))
    helpText(sprintf(paste(
      "All readings within 100 m of the group centroid, as delivered and",
      "delay-corrected (not background-corrected). Times are Mountain Standard",
      "Time. Campaign 99th percentile for %s: %.2f %s."),
      sub_txt(input$p4_dpoll), hsd$thr[[input$p4_dpoll]], unit_of(input$p4_dpoll)))
  })
  output$p4_src <- DT::renderDT({
    req(nzchar(input$p4_grp), !is.null(hsd))
    DT::datatable(group_sources(as.integer(input$p4_grp)), rownames = FALSE,
                  options = list(pageLength = 15, dom = "t", scrollX = TRUE))
  })
  output$p4_high <- DT::renderDT({
    req(nzchar(input$p4_grp), !is.null(hsd))
    h <- group_high(as.integer(input$p4_grp))
    validate(need(!is.null(h), "No reading within 100 m exceeded a 99th percentile."))
    DT::datatable(h, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  })
  output$p4_pair <- renderPlot({
    req(nzchar(input$p4_grp), !is.null(hsd))
    validate(need(input$p4_px != input$p4_py, "Choose two different pollutants."))
    o <- hsd$obs[hsd$obs$group_id == as.integer(input$p4_grp), ]
    validate(need(sum(is.finite(o[[input$p4_px]]) & is.finite(o[[input$p4_py]])) > 0,
                  "These two pollutants were never measured together here."))
    plot_group_pair(o, input$p4_px, input$p4_py)
  })
  output$p4_polar <- renderPlot({
    o <- p4_sel()
    validate(need(sum(is.finite(o$value) & is.finite(o$wd)) >= 20, "Too few readings with wind data."))
    plot_group_polar(o, input$p4_dpoll)
  })
  p4_sel <- reactive({
    req(nzchar(input$p4_grp), !is.null(hsd))
    p4_obs(as.integer(input$p4_grp), input$p4_dpoll)
  })
  output$p4_daily <- renderPlot({
    o <- p4_sel(); validate(need(nrow(o) > 0, "No readings of this pollutant within 100 m."))
    plot_group_daily(o, input$p4_dpoll, hsd$thr[[input$p4_dpoll]])
  })
  output$p4_hour <- renderPlot({
    o <- p4_sel(); validate(need(nrow(o) > 0, "No readings of this pollutant within 100 m."))
    plot_group_hour(o, input$p4_dpoll, hsd$thr[[input$p4_dpoll]])
  })
  output$p4_wind <- renderPlot({
    o <- p4_sel(); validate(need(sum(is.finite(o$wd)) > 0, "No wind data for these readings."))
    plot_group_wind(o, input$p4_dpoll, hsd$thr[[input$p4_dpoll]])
  })
  output$p4_dl <- downloadHandler(
    filename = function() sprintf("hotspot_group_%s_within_100m.csv", input$p4_grp),
    content = function(file) {
      o <- hsd$obs[hsd$obs$group_id == as.integer(input$p4_grp), ]
      utils::write.csv(o, file, row.names = FALSE)
    })
  output$p4_table <- DT::renderDT({
    g <- as.data.table(hs$groups)
    has_ch4 <- "ch4_class" %in% names(g)
    near_txt <- vapply(g$group_id, function(gid) {
      cx <- group_context(gid)
      if (nrow(cx)) paste(sprintf("%s (%.2f km)", cx$name, cx$m / 1000), collapse = "; ")
      else "none within 1.5 km"
    }, character(1))
    out <- data.frame(
      Group = g$group_id,
      Pollutants = sub_txt(gsub("\\+", " + ", g$pollutants)),
      `N pollutants` = g$n_pollutants,
      `Persistence (days)` = g$max_n_days,
      `Days above p99 within 100 m` = vapply(g$group_id, group_days_txt, character(1)),
      Methane = if (has_ch4)
        ifelse(is.na(g$ch4_class), "-",
               sprintf("%s (%.1f%% \u2265 p95)", sub_txt(g$ch4_class), g$pct_ge_p95))
        else "-",
      `Nearest TRI` = ifelse(is.na(g$tri_name), "-",
                             sprintf("%s (%.2f km)", g$tri_name, g$tri_dist_km)),
      `Contextual sites within 1.5 km` = near_txt, check.names = FALSE)
    if (is.null(hsd)) out$`Days above p99 within 100 m` <- NULL
    out <- out[order(-g$max_n_days, -g$total_n_days), ]
    DT::datatable(out, rownames = FALSE,
      options = list(pageLength = 20, dom = "t", scrollX = TRUE),
      caption = paste("The persistent multi-pollutant hotspot groups (SI Table S5.1).",
        "Persistence is the largest number of exceedance days among the group's",
        "clusters. Days above p99 within 100 m count, for each pollutant, the days",
        "with a reading above its campaign 99th percentile inside a 100 m circle",
        "around the centroid. They are descriptive and do not affect which groups",
        "exist. Methane co-elevation is the share of methane readings within 100 m",
        "at or above the campaign 95th percentile (about 5% campaign-wide). Contextual",
        "sites are listed by distance as context, not as attributions. The refueling",
        "stations are where the mobile laboratories refuel."))
  })

  # ---- page 3b: plume simulator ----
  sim_par <- reactive({
    req(input$sim_q > 0, input$sim_mdl > 0)
    list(q = input$sim_q, d = input$sim_d * 1000, u = input$sim_u, cat = input$sim_cat,
         H = input$sim_h, L = input$sim_l, phi = input$sim_phi, err = input$sim_err,
         mdl = input$sim_mdl)
  })
  output$sim_summary <- renderUI({
    p <- sim_par(); ph <- p$phi * pi / 180
    c_van <- sim_ppb(p$q, p$d * cos(ph), p$d * sin(ph), p$u, p$cat, p$H, p$L)
    c_axis <- sim_ppb(p$q, p$d, 0, p$u, p$cat, p$H, p$L)
    q_hat <- sim_invert(c_van, p$d, p$phi + p$err, p$u, p$cat, p$H, p$L)
    q_min <- p$mdl / sim_ppb(1, p$d, 0, p$u, p$cat, p$H, p$L)
    off_m <- p$d * sin((p$phi + p$err) * pi / 180)
    sy <- sim_sigma_y(p$cat, p$d)
    unstable <- abs(off_m) > 2 * sy
    tags$div(style = paste0("background:#F4F6F8;border-left:5px solid #2c3e50;",
                            "padding:9px 14px;margin:0 0 12px 0;border-radius:4px;",
                            "font-size:13.5px;line-height:1.6"),
      tags$b("At this distance"),
      tags$ul(style = "margin:4px 0 0 0;padding-left:18px",
        tags$li(sprintf("Peak H₂S on the plume axis: %.1f ppb. At the van's position: %.1f ppb (%s the %.1f ppb detection limit).",
                        c_axis, c_van, ifelse(c_van >= p$mdl, "above", "below"), p$mdl)),
        tags$li(sprintf("Plume half-width (one standard deviation): %.0f m.", sy)),
        tags$li(sprintf("Smallest detectable source for a van on the plume axis: %s metric tons/yr.",
                        format(round(q_min), big.mark = ","))),
        tags$li(sprintf(paste("Rate the inversion would infer with a %+.1f° wind-direction error:",
                              "%s metric tons/yr (%s of the true %s)."),
                        p$err, format(round(q_hat), big.mark = ","),
                        sprintf("%.0f%%", 100 * q_hat / p$q), format(p$q, big.mark = ","))),
        if (unstable) tags$li(style = "color:#b03a2e", sprintf(paste(
          "With that error the inversion places the van %.0f m from the plume axis,",
          "more than two plume half-widths, where the model predicts almost no H₂S.",
          "The inferred rate is unstable here, which is why such cases were excluded",
          "from the paper's sensitivity range (SI S6.5.2)."), abs(off_m)))))
  })
  output$sim_transect <- renderPlot({
    p <- sim_par(); sy <- sim_sigma_y(p$cat, p$d)
    yy <- seq(-max(4 * sy, 300), max(4 * sy, 300), length.out = 401)
    df <- data.frame(y = yy, c = sim_ppb(p$q, p$d, yy, p$u, p$cat, p$H, p$L))
    van_y <- p$d * sin(p$phi * pi / 180)
    ggplot(df, aes(y, c)) +
      geom_area(fill = "grey85") + geom_line(linewidth = 0.8) +
      geom_hline(yintercept = p$mdl, colour = "firebrick", linetype = "dashed") +
      geom_vline(xintercept = van_y, colour = "steelblue", linewidth = 0.8) +
      labs(x = "Crosswind distance from the plume axis (m)", y = "H₂S (ppb)",
           title = sprintf("Crossing the plume %.2f km downwind", p$d / 1000),
           subtitle = "Blue: the van's position. Dashed red: detection limit") +
      theme_bw(base_size = 12)
  })
  output$sim_bias <- renderPlot({
    p <- sim_par(); ph <- p$phi * pi / 180
    c_van <- sim_ppb(p$q, p$d * cos(ph), p$d * sin(ph), p$u, p$cat, p$H, p$L)
    ee <- seq(-15, 15, by = 0.25)
    r <- vapply(ee, function(e) sim_invert(c_van, p$d, p$phi + e, p$u, p$cat, p$H, p$L), 0) / p$q
    df <- data.frame(e = ee, r = pmin(r, 50))
    ggplot(df, aes(e, r)) +
      geom_hline(yintercept = 1, colour = "grey40") +
      geom_line(linewidth = 0.8) +
      geom_vline(xintercept = p$err, colour = "steelblue", linetype = "dashed") +
      scale_y_log10() +
      labs(x = "Wind-direction error in the inversion (degrees)",
           y = "Inferred / true rate (log scale)",
           title = "How wind-direction error biases the inferred rate",
           subtitle = "Values above 50 times the true rate are drawn at 50") +
      theme_bw(base_size = 12)
  })
  output$sim_distance <- renderPlot({
    p <- sim_par()
    dd <- seq(250, 5000, by = 50)
    df <- rbind(
      data.frame(d = dd / 1000, v = sim_ppb(p$q, dd, 0, p$u, p$cat, p$H, p$L),
                 what = "Peak H₂S on the plume axis (ppb)"),
      data.frame(d = dd / 1000, v = p$mdl / sim_ppb(1, dd, 0, p$u, p$cat, p$H, p$L),
                 what = "Smallest detectable source (metric tons/yr)"))
    ggplot(df, aes(d, v)) + geom_line(linewidth = 0.8) +
      geom_vline(xintercept = p$d / 1000, colour = "steelblue", linetype = "dashed") +
      facet_wrap(~what, scales = "free_y") + scale_y_log10() +
      labs(x = "Distance from the source (km)", y = NULL,
           title = "Change with distance, for the current settings") +
      theme_bw(base_size = 12)
  })

  # ---- page 5 ----
  surface <- eventReactive(input$p5_go, ignoreNULL = FALSE, {
    withProgress(message = "Computing source-association surface...", {
      tryCatch({
        ev <- events[pollutant == input$p5_poll]
        thr <- if (input$p5_thr == "p99") ev$thr99[1] else ev$thr95[1]
        ev <- ev[value >= thr & is.finite(wd)]
        if (nrow(ev) < 10) stop("too few events for this pollutant/threshold")
        if (nrow(ev) > 20000)   # cap for server memory; deterministic thinning
          ev <- ev[unique(round(seq(1, .N, length.out = 20000)))]
        n <- nrow(ev)
        lat0 <- median(ev$lat); lon0 <- median(ev$lon)
        ex <- (ev$lon - lon0) * cos(lat0 * pi / 180) * 111320
        ey <- (ev$lat - lat0) * 110540
        w0 <- pmin(ev$value / thr, 5); th <- ev$wd * pi / 180
        steps <- seq(150, input$p5_ray * 1000, by = 150); ns <- length(steps)
        x <- rep(ex, each = ns) + rep(sin(th), each = ns) * steps
        y <- rep(ey, each = ns) + rep(cos(th), each = ns) * steps
        w <- rep(w0, each = ns) * exp(-steps / 12000)
        G <- 250
        gr <- data.table(gx = round(x / G) * G,
                         gy = round(y / G) * G, w = w)[, .(w = sum(w)),
                                                       by = .(gx, gy)]
        xr <- range(gr$gx); yr <- range(gr$gy)
        nx <- (xr[2] - xr[1]) / G + 1; ny <- (yr[2] - yr[1]) / G + 1
        M <- matrix(0, ny, nx)
        M[cbind((gr$gy - yr[1]) / G + 1, (gr$gx - xr[1]) / G + 1)] <- gr$w
        sg <- as.numeric(input$p5_sigma)
        k1 <- dnorm(seq(-3 * sg, 3 * sg, by = G), sd = sg); k1 <- k1 / sum(k1)
        sm <- function(v) as.numeric(stats::filter(
          c(rep(0, length(k1) %/% 2), v, rep(0, length(k1) %/% 2)), k1, sides = 2)
        )[(length(k1) %/% 2 + 1):(length(k1) %/% 2 + length(v))]
        M <- apply(M, 2, sm); M <- t(apply(M, 1, sm))
        M[is.na(M)] <- 0
        if (max(M) <= 0) stop("empty surface (no weighted events)")
        M <- M / max(M)
        list(M = M, xr = xr, yr = yr, G = G, lat0 = lat0, lon0 = lon0,
             n = n, thr = thr, err = NULL)
      }, error = function(e) list(err = conditionMessage(e)))
    })
  })
  output$p5_map <- renderLeaflet({
    s <- surface()
    req(s)
    validate(need(is.null(s$err), paste("Computation failed:", s$err)))
    # Render the surface as an in-memory PNG placed with L.imageOverlay —
    # avoids the raster/terra dependency (terra fails to compile on
    # Connect Cloud); png/base64enc/htmlwidgets are all pre-built there.
    M <- s$M[nrow(s$M):1, , drop = FALSE]                    # row 1 = north
    ramp <- grDevices::colorRampPalette(
      c("#000004", "#420A68", "#932667", "#DD513A",
        "#FCA50A", "#FCFFA4"))(256)                          # inferno
    idx <- pmin(pmax(round(M * 255) + 1L, 1L), 256L)
    rgbm <- grDevices::col2rgb(ramp[idx]) / 255              # column-major
    arr <- array(0, dim = c(nrow(M), ncol(M), 4))
    arr[, , 1] <- matrix(rgbm[1, ], nrow(M))
    arr[, , 2] <- matrix(rgbm[2, ], nrow(M))
    arr[, , 3] <- matrix(rgbm[3, ], nrow(M))
    arr[, , 4] <- 0.75 * sqrt(M)                             # fade near-zero
    f <- tempfile(fileext = ".png")
    png::writePNG(arr, f)
    uri <- base64enc::dataURI(file = f, mime = "image/png")
    west  <- s$lon0 + s$xr[1] / (cos(s$lat0 * pi / 180) * 111320)
    east  <- s$lon0 + s$xr[2] / (cos(s$lat0 * pi / 180) * 111320)
    south <- s$lat0 + s$yr[1] / 110540
    north <- s$lat0 + s$yr[2] / 110540
    pal <- colorNumeric("inferno", c(0, 1), na.color = "transparent")
    m <- base_map() |>
      addLegend(pal = pal, values = c(0, 1), title = "Relative source-<br>association index")
    m <- add_context(m, c("Covered facilities", "Wastewater treatment",
                          "Woodshop", "Refueling stations"))
    htmlwidgets::onRender(m, sprintf(
      "function(el, x) { L.imageOverlay('%s', [[%.6f, %.6f], [%.6f, %.6f]], {opacity: 1}).addTo(this); }",
      uri, south, west, north, east))
  })
  output$p5_info <- renderText({
    s <- surface(); req(s)
    if (!is.null(s$err)) paste("Error:", s$err)
    else sprintf("%s events ≥ threshold (%.3g %s) with valid wind.",
                 format(s$n, big.mark = ","), s$thr, unit_of(input$p5_poll))
  })

  # ---- page 6 ----
  output$p6_map <- renderLeaflet(add_context(base_map(), input$p6_ctx))

  # ---- page 7: screening health hazard (SI S7) ----
  # Which scenario is live. Falls back to the unscaled baseline whenever
  # hazard.rds predates 77_health_scaling_sensitivity.R, so an app deployed
  # against older data still runs - it just shows scenario A with no toggle.
  p7_scen <- reactive(if (is.null(input$p7_scen)) "A_none" else input$p7_scen)
  # Which exposure statistic is live (mean of daily means is the primary).
  p7_b <- reactive(if (is.null(input$p7_basis)) "mean" else input$p7_basis)
  hb   <- reactive(haz_basis(p7_b()))
  output$p7_window <- renderUI({
    txt <- scale_window_txt(p7_b())
    if (is.null(txt)) {
      if (p7_b() == "med" && (is.null(hb()$scen_poll) || identical(hb(), haz)))
        return(helpText("Scaling scenarios on the median of daily medians are not in this ",
                        "build: run 77_health_scaling_sensitivity.R with ",
                        "HAZARD_BASIS=med_of_daily_med, then prep_app_data.R."))
      return(NULL)
    }
    helpText(txt)
  })

  # organ-system indices for the live basis and scenario, in one shape
  p7_hi_tab <- reactive({
    req(haz)
    h <- hb()
    if (!is.null(h$scen)) {
      d <- h$scen[scenario == p7_scen()]; req(nrow(d) > 0)
      data.table(organ = d$organ, pw = as.numeric(d$HI_pwmean), mx = as.numeric(d$HI_maxblock))
    } else {
      data.table(organ = h$hi$target_organ, pw = as.numeric(h$hi$HI_pwmean), mx = as.numeric(h$hi$HI_maxblock))
    }
  })
  # which indices are at or above 1 is the result of this page: say it, and mark
  # those cells in the table, for whichever statistic and scenario is selected
  output$p7_flag <- renderUI({
    d <- p7_hi_tab()[order(-pw)]
    both <- d[pw >= 1 & mx >= 1, organ]; mxo <- d[pw < 1 & mx >= 1, organ]; none <- d[pw < 1 & mx < 1, organ]
    lab <- function(x) if (length(x)) paste(tolower(x), collapse = " and ") else NULL
    parts <- c(
      if (length(both)) sprintf("%s at or above 1 for both the community average and the most-exposed block", lab(both)),
      if (length(mxo))  sprintf("%s at or above 1 in the most-exposed block only", lab(mxo)),
      if (length(none)) sprintf("%s below 1 on both metrics", lab(none)))
    tags$p(style = "font-size:12.5px;line-height:1.45;margin:0 0 6px 0",
      tags$b(sprintf("On the %s%s: ", BASIS_SHORT[[p7_b()]],
                     if (!is.null(hb()$scen)) sprintf(", scenario %s", substr(p7_scen(), 1, 1)) else "")),
      paste0(paste(parts, collapse = "; "), "."),
      if (nrow(d[organ == "Neurological" & pw < 1 & mx < 1]) == 1 && !any(c("Neurological") %in% c(both, mxo)))
        paste0(" Each index at or above 1 is set by a single pollutant (endocrine by HCN, respiratory by H\u2082S); ",
               "the neurological index, the one that sums several pollutants, stays below 1."))
  })
  output$p7_hi <- renderTable({
    d <- p7_hi_tab()[order(-pw)]
    mark <- function(v) ifelse(v >= 1, sprintf('<span style="color:#B22222;font-weight:bold">%.3g</span>', v), sprintf("%.3g", v))
    data.frame(`Organ system` = d$organ,
               `Community avg` = mark(d$pw),
               `Most-exposed block` = mark(d$mx),
               check.names = FALSE)
  }, sanitize.text.function = identity)   # keeps the <span> markup that marks indices at or above 1

  output$p7_chronic <- renderTable({
    req(haz)
    h <- hb()
    if (!is.null(h$scen_poll)) {
      d <- h$scen_poll[scenario == p7_scen()]
      req(nrow(d) > 0)
      data.frame(Pollutant = sub_txt(tidy_pollutant(d$pollutant)),
                 `Target organ` = d$organ,
                 `IRIS RfC (ug/m3)` = format(d$RfC_ugm3, big.mark = ","),
                 `Scaling factor` = sprintf("%.3f", d$factor),
                 `Basis of factor` = d$factor_source,
                 `Community avg (ug/m3)` = sprintf("%.3g", d$pwmean_ugm3),
                 `HQ (community avg)` = sprintf("%.3g", d$HQ_pwmean),
                 `HQ (most-exposed block)` = sprintf("%.3g", d$HQ_maxblock),
                 check.names = FALSE)
    } else {
      d <- h$chronic
      data.frame(Pollutant = sub_txt(tidy_pollutant(d$pollutant)),
                 `Target organ` = d$target_organ,
                 `IRIS RfC (ug/m3)` = format(d$RfC_ugm3, big.mark = ","),
                 `Community avg (ug/m3)` = sprintf("%.3g", d$pwmean_ugm3),
                 `HQ (community avg)` = sprintf("%.3g", d$HQ_pwmean),
                 `HQ (most-exposed block)` = sprintf("%.3g", d$HQ_maxblock),
                 check.names = FALSE)
    }
  })

  output$p7_breakeven <- renderTable({
    req(haz, hb()$breakeven)
    d <- hb()$breakeven
    fmt <- function(x) ifelse(is.finite(x), sprintf("%.3g", x), "")
    # these two columns hold "A + B + C" lists, so the anchored tidy_pollutant()
    # would not touch them - substitute the token wherever it appears instead
    tidy_list <- function(x) gsub("1,2,4-Trimethylbenzene", "Trimethylbenzenes",
                                  as.character(x), fixed = TRUE)
    data.frame(`Organ system` = d$organ,
               `Driven by` = sub_txt(tidy_list(d$driven_by)),
               `No La Casa factor` = sub_txt(tidy_list(d$no_lacasa_factor)),
               `HI unscaled` = fmt(d$HI_pwmean_unscaled),
               `HI aromatics scaled` = fmt(d$HI_pwmean_aromscaled),
               `Break-even factor (community avg)` = fmt(d$f_breakeven_pwmean),
               `Break-even factor (most-exposed block)` = fmt(d$f_breakeven_maxblock),
               check.names = FALSE)
  })

  output$p7_acute <- renderTable({
    req(haz)
    d <- haz$acute
    data.frame(Pollutant = sub_txt(tidy_pollutant(d$pollutant)),
               `OEHHA 1-h REL (ug/m3)` = format(d$acuteREL_ugm3, big.mark = ","),
               `p99 (ug/m3)` = sprintf("%.3g", d$p99_ugm3),
               `HQ at p99` = sprintf("%.3g", d$HQ_p99),
               `Max (ug/m3)` = sprintf("%.4g", d$max_ugm3),
               `HQ at max` = sprintf("%.3g", d$HQ_max),
               `HQ at p99, delivered` = if ("HQ_p99_delivered" %in% names(d))
                 ifelse(is.finite(d$HQ_p99_delivered), sprintf("%.3g", d$HQ_p99_delivered), "") else "",
               `HQ at max, delivered` = if ("HQ_max_delivered" %in% names(d))
                 ifelse(is.finite(d$HQ_max_delivered), sprintf("%.3g", d$HQ_max_delivered), "") else "",
               check.names = FALSE)
  })

  # Fixed HI bins with a break exactly at the screening benchmark. The
  # bins are pinned rather than data-driven so that switching scenario or organ
  # moves the map, not the meaning of a colour.
  HI_BRK  <- c(-Inf, 0.1, 0.25, 0.5, 1, 2.5, 5, Inf)
  HI_LABS <- c("under 0.1", "0.1 - 0.25", "0.25 - 0.5", "0.5 - 1",
               "1 - 2.5  (at or above benchmark)",
               "2.5 - 5  (at or above benchmark)",
               "over 5  (at or above benchmark)")

  output$p7_map <- renderLeaflet({
    req(haz, hb()$cells)
    d <- hb()$cells
    if ("scenario" %in% names(d)) d <- d[scenario == p7_scen()]
    d <- d[organ == input$p7_organ]
    req(nrow(d) > 0)
    hi_col <- function(v) {
      # right = FALSE so an HI of exactly 1 lands in the "at or above the
      # benchmark" bin, which is what "at or above 1" means in S7.
      i <- cut(v, HI_BRK, labels = FALSE, include.lowest = TRUE, right = FALSE)
      out <- CONC_RAMP[i]; out[is.na(i)] <- "#BDBDBD"; out
    }
    base_map() |>
      addRectangles(d$lon - 0.00292, d$lat - 0.00226,
                    d$lon + 0.00292, d$lat + 0.00226,
                    fillColor = hi_col(d$HI), fillOpacity = 0.75, weight = 0,
                    popup = sprintf(
                      "<b>%s hazard index: %.3g</b><br>%s<br>%s sampling days<br>cell %s<br><i>%s</i>",
                      d$organ, d$HI, sub_html(d$pollutants), d$n_days, BASIS_SHORT[[p7_b()]],
                      names(SCEN_CHOICES)[match(p7_scen(), SCEN_CHOICES)])) |>
      add_context(c("Covered facilities", "Wastewater treatment")) |>
      addLegend("bottomright", colors = rev(CONC_RAMP), labels = rev(HI_LABS),
                opacity = 0.9,
                title = sprintf("%s hazard index<br><span style='font-weight:normal'>%s, scenario %s</span>",
                                input$p7_organ, BASIS_SHORT[[p7_b()]], sub("_.*$", "", p7_scen())))
  })

  # ---- page 6: methane ----
  # Every value here is relative; see CH4_CAVEAT at the top of the page.
  output$pch4_map <- renderLeaflet({
    d <- cells[pollutant == "Methane"]
    validate(need(nrow(d) > 0,
                  "No methane cell summary in this build - re-run prep_app_data.R."))
    v   <- d[[input$pch4_stat]]
    .vv <- if (input$pch4_stat == "n") log10(v) else v
    sc  <- conc_scale(.vv)
    m <- base_map() |>
      addRectangles(d$lon - 0.00292, d$lat - 0.00226, d$lon + 0.00292,
                    d$lat + 0.00226, fillColor = sc$pal(.vv), fillOpacity = 0.65,
                    weight = 0, popup = sprintf(
                      "n = %s<br>median = %s ppm<br>p95 = %s<br>max = %s",
                      format(d$n, big.mark = ","), d$median, d$p95, d$max))
    m <- add_context(m, input$pch4_ctx)
    if ("Methane clusters (all)" %in% input$pch4_layers && !is.null(hs$methane)) {
      cl <- hs$methane
      m <- addCircleMarkers(m, cl$lon, cl$lat, radius = 4, color = "#7F2704",
             weight = 1, fillColor = "#FD8D3C", fillOpacity = 0.30,
             popup = sprintf("Methane cluster %s<br>%s high-CH<sub>4</sub> events on %s days",
                             cl$cluster, format(cl$n_events, big.mark = ","), cl$n_days))
    }
    if ("Persistent methane clusters" %in% input$pch4_layers &&
        !is.null(ch4) && !is.null(ch4$persistent) && nrow(ch4$persistent)) {
      p <- ch4$persistent
      m <- addCircleMarkers(m, p$lon, p$lat, radius = 11, color = "black",
             weight = 2, fillColor = "#D94801", fillOpacity = 0.85,
             popup = sprintf(paste0("<b>Persistent methane cluster %s</b><br>",
               "%s high-CH<sub>4</sub> events on %s days<br>",
               "median %.2f ppm, max %.2f ppm (uncalibrated)<br>",
               "median enhancement %.2f ppm above local background<br>%s to %s"),
               p$cluster, format(p$n_events, big.mark = ","), p$n_days,
               p$ch4_med, p$ch4_max, p$enh_med, fmt_dmy(p$first), fmt_dmy(p$last)))
    }
    if (input$pch4_stat == "n") {
      .sc2 <- sc
      .sc2$labs <- sprintf("%s - %s",
        formatC(signif(10^sc$brk[-length(sc$brk)], 2), format = "d", big.mark = ","),
        formatC(signif(10^sc$brk[-1], 2), format = "d", big.mark = ","))
      add_conc_legend(m, .sc2, "Methane measurements<br>per 500 m cell")
    } else {
      add_conc_legend(m, sc, sprintf("Methane %s (ppm,<br>uncalibrated)",
                                     input$pch4_stat))
    }
  })

  output$pch4_summary <- renderUI({
    if (is.null(ch4) || is.null(ch4$summary) || !nrow(ch4$summary))
      return(helpText("Methane summary not available in this build."))
    s <- ch4$summary[1]
    np <- if (!is.null(ch4$persistent)) nrow(ch4$persistent) else NA_integer_
    HTML(sprintf(paste0(
      "Clustering threshold (campaign 99th percentile): <b>%.3f ppm</b><br>",
      "High-methane observations at that threshold: <b>%s</b> on %s sampling days<br>",
      "Spatial clusters: <b>%s</b>, of which <b>%s persistent</b><br>",
      "Co-elevation reference (95th percentile): %.3f ppm"),
      s$p99, format(s$n_high_events, big.mark = ","), s$n_days_high,
      s$n_clusters, if (is.na(np)) s$n_persistent else np, s$p95))
  })


  # The class thresholds live in M06_methane_at_toxics_hotspots.R; the sentence
  # is built from the data so it cannot claim a category the run does not
  # contain. No group reaches CH4-enriched in the current run, and a legend
  # entry for a class that never appears would mislead.
  output$pch4_legend <- renderUI({
    if (is.null(ch4) || is.null(ch4$at_hotspots) || !nrow(ch4$at_hotspots))
      return(NULL)
    a <- as.data.table(ch4$at_hotspots)
    top <- a[order(-pct_ge_p95)][1:2]
    nlo <- sum(a$pct_ge_p95 < 5)
    none_enriched <- if (!any(a$ch4_class == "CH4-enriched"))
      sprintf(paste0("No group reaches CH<sub>4</sub>-enriched in this run: co-elevation is ",
                     "strongest at Group %s (%.1f%%) and Group %s (%.1f%%), while ",
                     "%d of the %d groups fall below 5%%. "),
              top$group_id[1], top$pct_ge_p95[1], top$group_id[2], top$pct_ge_p95[2],
              nlo, nrow(a)) else ""
    helpText(HTML(paste0(
      "Classes follow the pipeline rule: <b>CH<sub>4</sub>-enriched</b> needs at least 15% of ",
      "observations at or above the campaign 95th percentile on five or more days ",
      "carrying a 99th-percentile event; <b>CH<sub>4</sub>-intermediate</b> at least 5%; ",
      "<b>CH<sub>4</sub>-quiet</b> below that. ", none_enriched,
      "'% obs &ge; p95' is the share of methane observations within 100 m of the ",
      "group centroid at or above the campaign 95th percentile; 'Days with high ",
      "CH<sub>4</sub>' counts days carrying a 99th-percentile methane event.")))
  })

  output$pch4_table <- DT::renderDT({
    if (is.null(ch4) || is.null(ch4$at_hotspots) || !nrow(ch4$at_hotspots))
      return(DT::datatable(data.frame(
        Note = "Methane-at-hotspots table not available in this build."),
        options = list(dom = "t"), rownames = FALSE))
    a <- as.data.table(ch4$at_hotspots)
    out <- data.frame(
      Group          = a$group_id,
      Pollutants     = sub_txt(gsub("\\+", " + ", a$pollutants)),
      `Methane class`= sub_txt(a$ch4_class),
      `Median CH4 (ppm)` = round(a$ch4_med, 2),
      `% obs >= p95` = round(a$pct_ge_p95, 1),
      `Days with high CH4` = a$days_with_high,
      `Nearest persistent CH4 cluster (km)` = round(a$dist_nearest_persistent_ch4_km, 2),
      check.names = FALSE)
    names(out) <- sub_txt(names(out))   # CH4 -> subscripted, display only
    DT::datatable(out, rownames = FALSE,
      options = list(pageLength = 15, dom = "tip", order = list(list(4, "desc"))))
  })
}

shinyApp(ui, server)
