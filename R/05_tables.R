# 05_tables.R ----------------------------------------------------------------
# Display-side computations. The database holds native intervals in UTC; here
# they are disaggregated to hourly slices (uniform within each native interval)
# so that calendar days can be built in ANY display time zone.
# Every table uses to_hourly(), so they cannot disagree about the rule.

library(tidyverse)

# native intervals -> hourly slices, uniform within each interval
to_hourly <- function(p) {
  p |>
    mutate(step = map(interval_h, seq_len)) |>
    unnest(step) |>
    mutate(slice_start = valid_time - hours(interval_h - step + 1L),
           mm          = precip_mm / interval_h,
           interval_id = valid_time) |>
    select(any_of(c("source", "run_time", "member", "subbasin_id")),
           slice_start, interval_h, interval_id, mm)
}

# Calendar-day totals for one member, in display time zone tz.
#   hours:    number of forecast hours covered by that day
#   partial:  day not fully covered by the forecast (first / last day)
#   prorated: day contains a share of a 3 h / 6 h interval that straddles
#             local midnight, so the total is approximate
# (UTC days are never prorated.)
table_calendar_day <- function(p, m, tz = "UTC") {
  p |>
    filter(member == m) |>
    to_hourly() |>
    mutate(day = as_date(with_tz(slice_start, tz))) |>
    mutate(prorated = interval_h > 1 & n_distinct(day) > 1,
           .by = c(subbasin_id, interval_id)) |>
    summarise(precip_mm = sum(mm), hours = n(), prorated = any(prorated),
              .by = c(subbasin_id, day)) |>
    mutate(partial = hours < 24)
}

# Table I for one basin ("Rijn" or "Maas"): its sub-basins, then the whole
# basin as a closing total row. Long format; see table_I_wide() for display.
table_I <- function(daily, units, basin_name) {
  u <- units |>
    filter(basin == basin_name) |>
    arrange(level == "basin", name) |>
    select(subbasin_id, name, level)
  daily |>
    inner_join(u, by = "subbasin_id") |>
    mutate(label = if_else(level == "basin", paste0("\u03A3 ", name), name)) |>
    arrange(match(subbasin_id, u$subbasin_id), day)
}

# Wide display: rows = units, columns = days, values in mm (1 decimal)
table_I_wide <- function(tab) {
  tab |>
    mutate(precip_mm = round(precip_mm, 1)) |>
    select(label, day, precip_mm) |>
    pivot_wider(names_from = day, values_from = precip_mm)
}

# Sanity check: whatever the display time zone, the sum over all days must
# equal the sum of the native intervals. Returns the largest absolute error.
check_day_totals <- function(p, m = 1, tzs = c("UTC", "Europe/Amsterdam")) {
  native <- p |> filter(member == m) |>
    summarise(t_native = sum(precip_mm), .by = subbasin_id)
  map(tzs, \(tz) {
    table_calendar_day(p, m, tz) |>
      summarise(t_days = sum(precip_mm), .by = subbasin_id) |>
      left_join(native, by = "subbasin_id") |>
      summarise(tz = tz, max_abs_err = max(abs(t_days - t_native)))
  }) |> list_rbind()
}
