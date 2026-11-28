# 07_map.R -------------------------------------------------------------------
# Maps of basin-averaged values: precipitation of one member, a quantile over
# the members, or the probability of an event. One value per unit and period,
# where period = a calendar day in the display time zone, or the whole forecast.
# Uses the same hourly disaggregation (to_hourly) and event definitions as the
# tables, so map and tables always agree.

library(sf)
library(dplyr)
library(tidyr)
library(lubridate)

# Unit polygons, simplified for fast drawing (about 500 m); cached.
load_map_polygons <- function(cache = file.path(paths$grid, "basins_simplified.rds")) {
  if (file.exists(cache)) return(readRDS(cache))
  dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)
  b <- load_basins() |>
    st_transform(4326) |>
    transmute(subbasin_id = as.character(id))
  b <- suppressWarnings(st_simplify(b, preserveTopology = TRUE, dTolerance = 0.005))
  saveRDS(b, cache)
  b
}

# Per unit, member and period: precipitation (mm). Periods k = 1..K are the
# calendar days in time zone tz, period K + 1 is the whole forecast.
# Returns list(long = tibble(subbasin_id, member, k, x), hdr = day headers).
map_units_long <- function(p, tz = "UTC") {
  slices <- p |>
    to_hourly() |>
    mutate(day = as_date(with_tz(slice_start, tz)))

  # does a 3 h / 6 h interval straddle local midnight? (same for every unit/member)
  straddle <- slices |>
    distinct(interval_id, interval_h, day) |>
    summarise(straddles = first(interval_h) > 1 && n() > 1, .by = interval_id)

  dm <- slices |>
    left_join(straddle, by = "interval_id") |>
    summarise(precip_mm = sum(mm), hours = n(), prorated = any(straddles),
              .by = c(subbasin_id, member, day))

  hdr <- day_header_tbl(dm)
  long <- bind_rows(
    dm |> left_join(select(hdr, day, k), by = "day") |>
      transmute(subbasin_id, member, k, x = precip_mm),
    dm |> summarise(x = sum(precip_mm), .by = c(subbasin_id, member)) |>
      mutate(k = nrow(hdr) + 1L))
  list(long = long, hdr = hdr)
}

# One value per unit for the chosen quantity and period k.
#   what = "member":   param = member number
#   what = "quantile": param = "0".."100" (percent) or "mean"
#   what = "event":    param = one of event_labels
map_values <- function(ml, what, param, k) {
  long <- ml$long |> filter(k == !!k)
  switch(what,
    member   = long |> filter(member == as.integer(param)) |>
                 select(subbasin_id, value = x),
    quantile = long |>
                 summarise(value = if (param == "mean") mean(x)
                                   else quantile(x, as.numeric(param) / 100,
                                                 type = 7, names = FALSE),
                           .by = subbasin_id),
    event    = long |>
                 summarise(value = event_p(x)[match(param, event_labels)],
                           .by = subbasin_id))
}

# Colour classes. cuts are lower bounds of the classes above the first one, so a
# value equal to a cut falls in the upper class (">=", as in the tables).
# Daily mm use the same yellow / orange / red as the tables (>= 5 / 10 / 20 mm).
map_scale <- function(what, is_total) {
  if (what == "event") {
    cuts <- c(0.01, 10, 25, 50, 75, 90)
    cols <- c("#f7f7f7", "#e1d5ee", "#c2a5de", "#9c78c8", "#7648ad", "#4a1486", "#2a0a52")
    unit <- "%"
    title <- "Probability (%)"
  } else if (is_total) {
    cuts <- c(0.1, 5, 10, 20, 40, 80)
    cols <- c("#f7fbff", "#c6dbef", "#6baed6", day_class_cols, "#8e24aa")
    unit <- "mm"
    title <- "Total (mm)"
  } else {
    cuts <- c(0.1, 1, 5, 10, 20)
    cols <- c("#f7fbff", "#c6dbef", "#6baed6", day_class_cols)
    unit <- "mm"
    title <- "Daily total (mm)"
  }
  n <- length(cuts)
  labels <- c(paste0("< ", cuts[1]),
              paste0(cuts[-n], "–", cuts[-1]),
              paste0("≥ ", cuts[n]))
  if (what == "event") labels[1] <- "0"
  if (what == "event") labels[2] <- paste0("0–", cuts[2])
  stopifnot(length(cols) == n + 1L)
  list(cuts = cuts, cols = cols, labels = labels, unit = unit, title = title)
}

map_colour <- function(v, sc) {
  out <- sc$cols[findInterval(v, sc$cuts) + 1L]
  replace_na(out, "#cccccc")
}

map_fmt <- function(v, sc) {
  ifelse(is.na(v), "–",
         if (sc$unit == "%") paste0(sub("\\.0$", "", sprintf("%.1f", v)), " %")
         else sprintf("%.1f mm", v))
}
