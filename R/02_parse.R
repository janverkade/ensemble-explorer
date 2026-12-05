# 02_parse.R -----------------------------------------------------------------
# Read the GRIB files (via ecCodes' grib_filter; terra/GDAL cannot read the
# unstructured ICON grid) and aggregate to sub-basin means.
# Requires the ecCodes command-line tools:  sudo apt install libeccodes-tools

library(dplyr)
library(purrr)
library(stringr)
library(lubridate)
library(furrr)

# All values of one GRIB file (one member), or the single message of a
# time-invariant file such as clon/clat.
dump_values <- function(grib, member = NULL) {
  rules <- tempfile(fileext = ".rules")
  on.exit(unlink(rules), add = TRUE)
  writeLines(
    if (is.null(member)) 'print "[values]";'
    else sprintf('if (perturbationNumber == %d) { print "[values]"; }', member),
    rules)
  scan(text = system2("grib_filter", c(rules, shQuote(grib)), stdout = TRUE),
       quiet = TRUE)
}

# All members of one file, restricted to the given cell ids.
# Returns tibble(member, cell_id, value); value = accumulation since run start (mm).
read_members <- function(grib, cells) {
  rules <- tempfile(fileext = ".rules")
  on.exit(unlink(rules), add = TRUE)
  writeLines('print "MEMBER [perturbationNumber]"; print "[values]";', rules)
  out    <- system2("grib_filter", c(rules, shQuote(grib)), stdout = TRUE)
  starts <- which(startsWith(out, "MEMBER"))
  ends   <- c(starts[-1] - 1L, length(out))
  map2(starts, ends, \(s, e) {
    v <- scan(text = out[(s + 1):e], quiet = TRUE)
    tibble(member  = as.integer(sub("MEMBER ", "", out[s])),
           cell_id = cells,
           value   = v[cells])
  }) |> list_rbind()
}

# Parse a whole run.
#   files:   GRIB paths of one run, one file per lead time with all members
#            (from download_run())
#   weights: tibble(cell_id, subbasin_id, weight) from build_cell_weights()
#   init:    run init time (POSIXct, UTC)
# Returns the tidy table stored in the database:
#   source, run_time, member, valid_time, subbasin_id, interval_h, precip_mm
# precip_mm is the precipitation in the interval ENDING at valid_time and
# lasting interval_h hours (the native time step: 1, 3 or 6 h).
parse_run <- function(src, files, weights, init, workers = 2) {
  if (workers > 1) plan(multisession, workers = workers) else plan(sequential)
  on.exit(plan(sequential), add = TRUE)

  cells <- sort(unique(weights$cell_id))
  lead  <- str_extract(basename(files), "(?<=_)\\d{3}(?=_tot_prec)") |> as.integer()
  stopifnot(!anyNA(lead), all(file.exists(files)))

  cum <- future_map2(files, lead, \(f, l) {
    read_members(f, cells) |>
      inner_join(weights, by = "cell_id", relationship = "many-to-many") |>
      summarise(cum_mm = sum(value * weight), .by = c(member, subbasin_id)) |>
      mutate(lead = l)
  }) |> list_rbind()

  if (anyNA(cum$cum_mm)) stop("Missing values in the precipitation fields")

  cum |>
    arrange(member, subbasin_id, lead) |>
    mutate(precip_mm  = cum_mm - lag(cum_mm),
           interval_h = lead - lag(lead),
           .by = c(member, subbasin_id)) |>
    filter(!is.na(precip_mm)) |>
    transmute(source = src$id, run_time = init, member,
              valid_time = init + hours(lead), subbasin_id,
              interval_h = as.integer(interval_h), precip_mm)
}
