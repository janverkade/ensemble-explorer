library(sf)

build_cell_lookup <- function(grid, basins, id_col, cache = "data/grid/cell_lookup.rds") {
  if (file.exists(cache)) return(readRDS(cache))
  pts <- st_as_sf(grid, coords = c("lon", "lat"), crs = 4326)
  basins <- st_transform(basins, 4326) |>
    select(subbasin_id = {{ id_col }})
  lookup <- st_join(pts, basins, join = st_within) |>
    st_drop_geometry() |>
    filter(!is.na(subbasin_id)) |>
    select(cell_id, subbasin_id)
  saveRDS(lookup, cache)
  lookup
}