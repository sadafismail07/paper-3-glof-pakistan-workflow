# Join lakes to districts

sf::sf_use_s2(FALSE)

library(sf)
library(dplyr)

lakes <- sf::st_read(
  "data/processed/lakes_vulnerable_GB_Chitral.gpkg",
  quiet = TRUE
)

study_area <- sf::st_read(
  "data/processed/study_area_districts.gpkg",
  quiet = TRUE
)

lakes_assigned <- sf::st_join(
  lakes, study_area, join = sf::st_intersects
)

# Flag lakes outside the study area
lakes_assigned <- lakes_assigned |>
  dplyr::mutate(
    in_study_area       = !is.na(adm2_name),
    out_of_scope_reason = ifelse(
      !in_study_area,
      "Coordinate falls outside GB+Chitral study area",
      NA
    )
  )

cat("In-study-area lakes:", sum(lakes_assigned$in_study_area), "\n")
cat("Out-of-scope lakes :", sum(!lakes_assigned$in_study_area), "\n")

# Save full set and analysis subset
sf::st_write(
  lakes_assigned,
  "data/processed/lakes_with_district.gpkg",
  delete_dsn = TRUE, quiet = TRUE
)

lakes_analysis <- lakes_assigned |> dplyr::filter(in_study_area)
sf::st_write(
  lakes_analysis,
  "data/processed/lakes_analysis_set.gpkg",
  delete_dsn = TRUE, quiet = TRUE
)

cat("\nSaved:\n")
cat("  data/processed/lakes_with_district.gpkg (full)\n")
cat("  data/processed/lakes_analysis_set.gpkg  (in-study-area only)\n")
