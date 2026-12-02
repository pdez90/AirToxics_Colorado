# ==============================================================
# M04b_sourceprob_map_basemap.R
# Redraws the methane source-association surface written by M04_sourceprob_map.R
# (methane_sourceprob.RData) on an OpenStreetMap basemap with the contextual
# sites, in the style of Figure 3. Output: methane_sourceprob_map_basemap.png
# (SI Figure S8.1). The surface itself is not recomputed.
#
# Run: SUNCOR_BASE=~/Downloads/Suncor Rscript methane/M04b_sourceprob_map_basemap.R
# Needs internet access for the map tiles (ggspatial / rosm), as script 34 does.
# ==============================================================
SUNCOR_BASE <- path.expand(Sys.getenv("SUNCOR_BASE", "~/Downloads/Suncor"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(ggspatial) })
tile_type <- Sys.getenv("SUNCOR_TILES", "osm")

load(file.path(SUNCOR_BASE, "methane_sourceprob.RData"))   # sourceprob_ch4
S <- sourceprob_ch4; ctr <- S$center
gdf <- as.data.table(expand.grid(gx = seq(S$xr[1], S$xr[2], S$grid_m),
                                 gy = seq(S$yr[1], S$yr[2], S$grid_m)))
gdf[, prob := as.vector(t(S$M))]
gdf[, `:=`(lon = ctr["lon"] + gx / (cos(ctr["lat"] * pi / 180) * 111320),
           lat = ctr["lat"] + gy / 110540)]
w_lon <- S$grid_m / (cos(ctr["lat"] * pi / 180) * 111320)
w_lat <- S$grid_m / 110540
gdf <- gdf[prob > 0.02]

# Contextual sites, as in Figure 3 and the app's context layer.
sites <- data.table(
  label = c("Suncor", "Sinclair", "Phillips 66", "WWTF1", "WWTF2", "Woodshop",
            "Refuel", "Refuel", "Refuel", "Refuel"),
  group = c(rep("Covered facility", 3), rep("WWTF", 2), "Woodshop", rep("Refueling", 4)),
  lat = c(39.803333, 39.872400, 39.796680, 39.808228, 39.873048, 39.791382,
          39.799356, 39.783339, 39.886063, 39.886596),
  lon = c(-104.945556, -104.886100, -104.942360, -104.955325, -104.912047, -104.947545,
          -104.883764, -105.109182, -104.845314, -104.883714))
site_cols <- c("Covered facility" = "red", "WWTF" = "green3", "Woodshop" = "purple",
               "Refueling" = "dodgerblue")

p <- ggplot() +
  annotation_map_tile(type = tile_type, zoomin = 0, progress = "none") +
  geom_tile(data = gdf, aes(lon, lat, fill = prob), width = w_lon, height = w_lat,
            alpha = 0.6) +
  scale_fill_viridis_c(option = "inferno", name = "Relative\nassociation", limits = c(0, 1)) +
  geom_point(data = sites, aes(lon, lat, colour = group), size = 2.8) +
  geom_text(data = sites[label != "Refuel"], aes(lon, lat, label = label, colour = group),
            fontface = "bold", size = 3, vjust = -1, show.legend = FALSE) +
  scale_colour_manual(values = site_cols, name = NULL) +
  coord_sf(crs = 4326, xlim = range(gdf$lon), ylim = range(gdf$lat), expand = FALSE) +
  labs(x = NULL, y = NULL,
       title = "Methane source-association surface (99th-percentile events, 15 km upwind rays)",
       subtitle = sprintf("p99 = %.3f ppm | 150 m grid | normalized to the domain maximum", S$p99)) +
  theme_bw(base_size = 11)
out <- file.path(SUNCOR_BASE, "methane_sourceprob_map_basemap.png")
ggsave(out, p, width = 9, height = 7.5, dpi = 300, bg = "white")
cat("Saved:", out, "\n")
