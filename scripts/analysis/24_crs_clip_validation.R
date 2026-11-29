# Overlay check of hazard raster and buildings

sf::sf_use_s2(FALSE)

library(terra)
library(sf)

cat("CRS and clip check, L27 Shisper Mid\n")

h4_raster <- terra::rast("data/processed/h4_zones/L27_Mid_H4.tif")
osm_buildings <- sf::st_read("data/processed/OSM_buildings_GB_Chitral.gpkg", quiet = TRUE)

h4_crs_orig  <- terra::crs(h4_raster, describe = TRUE)
osm_crs_orig <- sf::st_crs(osm_buildings)

cat("H4 raster CRS   : EPSG:", h4_crs_orig$code, " (", h4_crs_orig$name, ")\n", sep = "")
cat("OSM buildings CRS: EPSG:", osm_crs_orig$epsg, " (", osm_crs_orig$input, ")\n", sep = "")

same_crs_before <- !is.na(h4_crs_orig$code) && !is.na(osm_crs_orig$epsg) &&
  as.character(h4_crs_orig$code) == as.character(osm_crs_orig$epsg)

if (same_crs_before) {
  cat("Same CRS on disk\n")
} else {
  cat("Different CRS on disk; the H4 polygon is reprojected to the OSM CRS\n")
}

h4_poly <- terra::as.polygons(h4_raster, dissolve = TRUE) |> sf::st_as_sf()
cat("H4 polygon CRS before transform: EPSG:", sf::st_crs(h4_poly)$epsg, "\n")

h4_poly <- sf::st_transform(h4_poly, sf::st_crs(osm_buildings))
h4_poly <- sf::st_make_valid(h4_poly)
cat("H4 polygon CRS AFTER transform : EPSG:", sf::st_crs(h4_poly)$epsg, "\n")

crs_match_after <- sf::st_crs(h4_poly) == sf::st_crs(osm_buildings)
cat("CRS of H4 polygon now matches OSM buildings CRS: ", crs_match_after, "\n\n")

h4_area_m2 <- as.numeric(sf::st_area(sf::st_union(h4_poly)))
cat("H4 polygon area after reprojection:", round(h4_area_m2 / 1e6, 4), "km2\n")

n_osm_total <- nrow(osm_buildings)
bld_hits <- sf::st_filter(osm_buildings, h4_poly, .predicate = sf::st_intersects)
n_hits <- nrow(bld_hits)

cat("OSM buildings layer total features (whole study area):", n_osm_total, "\n")
cat("OSM buildings intersecting the H4 zone                :", n_hits, "\n\n")

clip_is_empty <- n_hits == 0

t4 <- read.csv("figures/table04_h4_exposure.csv", check.names = FALSE)
n_table4 <- t4[t4$Lake == "L27 Shisper" & t4$Scenario == "Mid (baseline)", "Buildings (n)"]

if (clip_is_empty) {
  cat("No buildings in the intersection\n")
} else {
  cat(n_hits, " buildings; Table 4: ", n_table4, "\n", sep = "")
}

# Write the record
out <- data.frame(
  check = c("h4_raster_epsg_before", "osm_epsg", "h4_polygon_epsg_after_transform",
            "crs_match_after_transform", "h4_polygon_area_km2", "osm_buildings_total_n",
            "osm_buildings_intersecting_h4_n", "clip_returned_empty",
            "matches_table4_reported_n"),
  value = c(as.character(h4_crs_orig$code), as.character(osm_crs_orig$epsg),
            as.character(sf::st_crs(h4_poly)$epsg), crs_match_after,
            round(h4_area_m2 / 1e6, 4), n_osm_total, n_hits, clip_is_empty,
            n_hits == n_table4),
  stringsAsFactors = FALSE
)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
write.csv(out, "data/processed/crs_clip_validation.csv", row.names = FALSE)
cat("Saved: data/processed/crs_clip_validation.csv\n")
