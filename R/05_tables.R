# 05_tables.R ----------------------------------------------------------------
# Display-side computations. The database holds native intervals in UTC; here
# they are disaggregated to hourly slices (uniform within each native interval)
# so that calendar days can be built in ANY display time zone.
# Every table uses to_hourly(), so they cannot disagree about the rule.

library(dplyr)
library(tidyr)
library(purrr)
library(lubridate)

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

# Table I for one basin ("Rijn" or "Maas"): its sub-basins from upstream to
# downstream, then the whole basin as a closing total row. Long format.
table_I <- function(daily, units, basin_name) {
  u <- units |>
    filter(basin == basin_name) |>
    arrange(level == "basin", order) |>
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

# Dutch day label, independent of the system locale: "za21nov"
fmt_day_nl <- function(day) {
  wd  <- c("ma", "di", "wo", "do", "vr", "za", "zo")
  mon <- c("jan", "feb", "mrt", "apr", "mei", "jun",
           "jul", "aug", "sep", "okt", "nov", "dec")
  sprintf("%s%d%s", wd[lubridate::wday(day, week_start = 1)],
          lubridate::mday(day), mon[lubridate::month(day)])
}

# Colour classes for daily totals (mm/day): >= 5 yellow, >= 10 orange, >= 20 red
day_class_cuts <- c(5, 10, 20)
day_class_cols <- c("#fff176", "#ffb74d", "#e57373")

# Display version of Table I: units as rows, days as columns (text cells), plus a
# Total column. Returns a list:
#   data      Unit + one text column per day + Total + hidden numeric columns
#             v_tot, v_1..v_k (used for the colours)
#   day_cols  names of the day columns;  val_cols  names of the numeric columns
# "\u2248" after a value = approximate (a 3 h / 6 h interval was split at local
# midnight); "(n u)" in a day header = the forecast covers only n hours of that
# day. Total = sum over all days shown (the whole forecast, never approximate).
table_I_display <- function(tab) {
  hdr <- tab |>
    summarise(hours = max(hours), .by = day) |>
    arrange(day) |>
    mutate(k   = row_number(),
           lab = fmt_day_nl(day),
           col = if_else(hours < 24, sprintf("%s (%d u)", lab, hours), lab))

  tab <- tab |> left_join(select(hdr, day, col, k), by = "day")

  text_wide <- tab |>
    mutate(txt = paste0(formatC(round(precip_mm, 1), format = "f", digits = 1),
                        if_else(prorated, "\u2248", ""))) |>
    select(label, col, txt) |>
    pivot_wider(names_from = col, values_from = txt) |>
    select(label, all_of(hdr$col))

  val_wide <- tab |>
    mutate(vname = paste0("v_", k)) |>
    select(label, vname, precip_mm) |>
    pivot_wider(names_from = vname, values_from = precip_mm) |>
    select(label, all_of(paste0("v_", hdr$k)))

  total <- tab |>
    summarise(Total = formatC(round(sum(precip_mm), 1), format = "f", digits = 1),
              v_tot = sum(precip_mm),
              .by = label)

  list(data     = text_wide |> left_join(total, by = "label") |>
                    left_join(val_wide, by = "label"),
       day_cols = hdr$col,
       val_cols = paste0("v_", hdr$k))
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


# =============================================================================
# Tables II and III: statistics ACROSS the ensemble members, for ONE unit
# =============================================================================

# Calendar-day totals per member for one unit (any of the 29), in time zone tz.
# Same hourly disaggregation as table_calendar_day(), but keeping the members.
table_members_day <- function(p, unit_id, tz = "UTC") {
  p |>
    filter(subbasin_id == unit_id) |>
    to_hourly() |>
    mutate(day = as_date(with_tz(slice_start, tz))) |>
    mutate(prorated = interval_h > 1 & n_distinct(day) > 1,
           .by = c(member, interval_id)) |>
    summarise(precip_mm = sum(mm), hours = n(), prorated = any(prorated),
              .by = c(member, day))
}

# Column headers: Dutch day label, "(n u)" for partly covered days, "\u2248" when
# the day total is approximate (a 3 h / 6 h interval was split at local midnight)
day_header_tbl <- function(dm) {
  dm |>
    summarise(hours = max(hours), prorated = any(prorated), .by = day) |>
    arrange(day) |>
    mutate(k   = row_number(),
           col = paste0(fmt_day_nl(day),
                        if_else(hours < 24, sprintf(" (%d u)", hours), ""),
                        if_else(prorated, " \u2248", "")))
}

# One value per member and column: every calendar day, plus "Total" = the
# per-member total over the WHOLE forecast (not a sum of day statistics).
members_long <- function(dm, hdr) {
  bind_rows(
    dm |> left_join(select(hdr, day, col), by = "day") |> select(member, col, x = precip_mm),
    dm |> summarise(x = sum(precip_mm), .by = member) |> mutate(col = "Total")
  )
}

# Quantile levels (percent) of table II
quantile_levels <- c(0, 1, 5, 10, 20, 30, 40, 50, 60, 70, 80, 90, 95, 99, 100)
quantile_labels <- paste0("P", quantile_levels)
quantile_labels[quantile_levels == 0]   <- "P0 (min)"
quantile_labels[quantile_levels == 50]  <- "P50 (median)"
quantile_labels[quantile_levels == 100] <- "P100 (max)"

# Relative spread is meaningless when (nearly) all members are dry
min_mean_for_ratio <- 0.1   # mm

# kind: "mm" = value in mm that gets the day colours; "range" = mm, no colours;
#       "ratio" = dimensionless spread relative to the mean
dist_stats <- function(x) {
  q   <- unname(quantile(x, quantile_levels / 100, type = 7))
  m   <- mean(x)
  rng <- max(x) - min(x)
  ok  <- m >= min_mean_for_ratio
  tibble(
    stat  = c(quantile_labels, "Mean", "Range (P100 \u2212 P0)", "Range / mean", "SD / mean"),
    value = c(q, m, rng, if (ok) rng / m else NA_real_, if (ok) sd(x) / m else NA_real_),
    kind  = c(rep("mm", length(q) + 1), "range", "ratio", "ratio"))
}

fmt_stat <- function(value, kind) {
  digits <- if_else(kind == "ratio", 2L, 1L)
  if_else(is.na(value), "\u2013",
          map2_chr(value, digits, \(v, d) formatC(round(v, d), format = "f", digits = d)))
}

# Table II: quantiles, mean, range and relative spread; columns = days + Total.
# Returns list(data, day_cols, val_cols) like table_I_display(): text cells plus
# hidden numeric columns v_1..v_k that drive the colours (mm rows only).
table_II <- function(dm) {
  hdr   <- day_header_tbl(dm)
  stats <- members_long(dm, hdr) |>
    reframe(dist_stats(x), .by = col)

  text_wide <- stats |>
    mutate(txt = fmt_stat(value, kind)) |>
    select(stat, col, txt) |>
    pivot_wider(names_from = col, values_from = txt) |>
    select(Statistic = stat, all_of(c(hdr$col, "Total")))

  val_wide <- stats |>
    filter(col != "Total") |>
    left_join(select(hdr, col, k), by = "col") |>
    mutate(v = if_else(kind == "mm", value, NA_real_), vname = paste0("v_", k)) |>
    select(Statistic = stat, vname, v) |>
    pivot_wider(names_from = vname, values_from = v) |>
    select(Statistic, all_of(paste0("v_", hdr$k)))

  tot_wide <- stats |>
    filter(col == "Total") |>
    transmute(Statistic = stat, v_tot = if_else(kind == "mm", value, NA_real_))

  list(data     = text_wide |>
                    left_join(tot_wide, by = "Statistic") |>
                    left_join(val_wide, by = "Statistic"),
       day_cols = hdr$col,
       val_cols = paste0("v_", hdr$k))
}

# Table III: probability (%) of EVENTS, as the share of ensemble members.
#   P = 0 mm   at most 0.01 mm (the tolerance removes numerical noise)
#   P > 0 mm   more than 0.01 mm (complement of the first event)
#   P >= x mm  at least x mm
event_thresholds <- c(5, 10, 20, 30, 40, 50, 100)
event_labels <- c("P = 0 mm", "P > 0 mm",
                  sprintf("P \u2265 %d mm", as.integer(event_thresholds)))
event_p <- function(x) {
  100 * c(mean(x <= 0.01), mean(x > 0.01),
          map_dbl(event_thresholds, \(t) mean(x >= t)))
}

table_III <- function(dm) {
  hdr <- day_header_tbl(dm)
  members_long(dm, hdr) |>
    reframe(event = event_labels, p = event_p(x), .by = col) |>
    mutate(txt = sub("\\.0$", "", sprintf("%.1f", p))) |>
    select(Event = event, col, txt) |>
    pivot_wider(names_from = col, values_from = txt) |>
    select(Event, all_of(c(hdr$col, "Total")))
}
