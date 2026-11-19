library(tidyverse)

dump_values <- function(grib, member = NULL) {
  rules <- tempfile(fileext = ".rules")
  writeLines(
    if (is.null(member)) 'print "[values]";'
    else sprintf('if (perturbationNumber == %d) { print "[values]"; }', member),
    rules)
  scan(text = system2("grib_filter", c(rules, shQuote(grib)), stdout = TRUE),
       quiet = TRUE)
}

grid <- tibble(
  cell_id = 1:342428,
  lon = dump_values("data/raw/icon-eu-eps_europe_icosahedral_time-invariant_2026111900_clon.grib2"),
  lat = dump_values("data/raw/icon-eu-eps_europe_icosahedral_time-invariant_2026111900_clat.grib2")
)
summary(grid)

p <- dump_values("data/raw/icon-eu-eps_europe_icosahedral_single-level_2026111900_024_tot_prec.grib2",
                 member = 1)

grid |>
  mutate(precip = p) |>
  ggplot(aes(lon, lat, colour = pmin(precip, 30))) +
  geom_point(size = 0.1) +
  coord_quickmap() +
  scale_colour_viridis_c(direction = -1)