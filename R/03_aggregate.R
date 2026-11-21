# 03_aggregate.R -------------------------------------------------------------
# Sub-basin shapefile -> unit metadata, and the cell-to-unit area weights.
# The weights are built ONCE and cached; every run then only needs a weighted sum.

library(sf)
library(tidyverse)

load_basins <- function(path = paths$basins) {
  st_read(path, quiet = TRUE) |> st_make_valid()
}

# Upstream -> downstream order of the sub-basins, per basin. Units are ordered by
# where they join the main stem (the "tot X" units end at X). This comes from
# geographic knowledge, not from the shapefile: check it and edit freely.
# Names must match the `name` column of the shapefile exactly.
unit_order <- c(
  # Meuse
  "Maas tot Verdun", "Chiers", "S\u00e9mois", "Viroin", "Maas tot Chooz",
  "Lesse", "Sambre", "M\u00e9haigne", "Ambl\u00e8ve", "Ourthe", "Vesdre",
  "Jeker", "Maas tot Maastricht",
  # Rhine
  "Swiss Rhine", "Rijn tot Karlsruhe", "Neckar", "Main", "Rijn tot Mainz",
  "Nahe", "Lahn", "Moezel", "Sieg", "Rijn tot Keulen", "Erft", "Ruhr",
  "Lippe", "Rijn tot Lobith"
)

# One row per unit. level: "basin" (entire Maas / Rijn) or "subbasin".
# order: position upstream -> downstream within the basin (whole basins last).
load_units <- function(path = paths$basins) {
  u <- st_read(path, quiet = TRUE) |>
    st_drop_geometry() |>
    as_tibble() |>
    transmute(subbasin_id = as.character(id), name, basin,
              level = if_else(name %in% c("Maas", "Rijn"), "basin", "subbasin"),
              order = if_else(level == "basin", 1000L, match(name, unit_order)))
  missing <- u$name[is.na(u$order)]
  if (length(missing)) stop("Not in unit_order: ", paste(missing, collapse = ", "))
  u
}

# Voronoi cells around the grid-cell centres (an approximation of the ICON
# cell footprints), intersected with every unit. weight = share of the unit's
# area covered by the cell (sums to 1 per unit). Units may overlap (the whole
# basins contain their sub-basins), so a cell can appear in several units.
build_cell_weights <- function(grid, basins, id_col = "id",
                               cache = file.path(paths$grid, "cell_weights.rds")) {
  if (file.exists(cache)) return(as_tibble(readRDS(cache)))
  dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)

  b <- basins |>
    st_make_valid() |>
    st_transform(3035) |>                              # equal-area, metres
    transmute(subbasin_id = as.character(.data[[id_col]]))

  area_of_interest <- st_buffer(st_union(b), 50000)    # 50 km margin
  pts <- grid |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
    st_transform(3035) |>
    st_filter(area_of_interest)

  vor <- st_voronoi(st_union(st_geometry(pts)),
                    envelope = st_geometry(area_of_interest)) |>
    st_collection_extract("POLYGON") |>
    st_sf(geometry = _) |>
    st_join(pts["cell_id"], join = st_contains)

  stopifnot(!anyNA(vor$cell_id), !anyDuplicated(vor$cell_id))

  w <- st_intersection(vor, b) |>
    mutate(a = as.numeric(st_area(geometry))) |>
    st_drop_geometry() |>
    as_tibble() |>
    mutate(weight = a / sum(a), .by = subbasin_id) |>
    select(cell_id, subbasin_id, weight, area_m2 = a)

  saveRDS(w, cache)
  w
}

# Per unit: cells touched and the effective number of cells (1 / sum w^2),
# which is the real measure of how much spatial information the mean rests on.
weights_summary <- function(w, units) {
  w |>
    summarise(sum_w = sum(weight), n_touch = n(), n_eff = 1 / sum(weight^2),
              area_km2 = sum(area_m2) / 1e6, .by = subbasin_id) |>
    left_join(units, by = "subbasin_id") |>
    arrange(n_eff) |>
    select(subbasin_id, name, basin, level, area_km2, n_touch, n_eff, sum_w)
}
