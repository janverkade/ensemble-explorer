library(tidyverse)
library(rvest)

base_url <- "https://opendata.dwd.de/weather/nwp/icon-eu-eps/grib/"

list_dir <- function(url) {
  read_html(url) |>
    html_elements("a") |>
    html_attr("href") |>
    discard(~ .x %in% c("../", "")) 
}

runs <- list_dir(base_url)          # expect run hours, e.g. "00/" "06/" ...
runs

vars <- list_dir(paste0(base_url, runs[1]))
vars                                 # look for tot_prec

files <- list_dir(paste0(base_url, runs[1], "tot_prec/"))
head(files, 10)
length(files)