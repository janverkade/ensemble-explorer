# ensemble-explorer

Download, parse, map and tabulate ensemble precipitation forecasts (first product:
DWD ICON-EU-EPS) for the Meuse and Rhine basins. R, tidyverse, SQLite, later Shiny.

## Layout

```
load_all.R              sources R/*.R in order
R/00_sources.R          config: products, paths
R/01_download.R         latest complete run, download + decompress, grid
R/02_parse.R            GRIB -> sub-basin means (ecCodes grib_filter)
R/03_aggregate.R        shapefile -> units, cell-to-unit area weights
R/04_store.R            SQLite schema, store/read runs (UTC, native time step)
R/05_tables.R           hourly disaggregation, calendar-day tables (any time zone)
R/06_pipeline.R         run_pipeline(): download -> parse -> store
scripts/first_run.R     end-to-end test, run section by section
gis/maas_rijn_bekkens.shp   (put your shapefile here)
```

Each file defines functions only (no Shiny); the app will call them.

## Design decisions

- Times in the database are UTC (epoch seconds).
- Values are stored in the **native** interval (1 h to +48, 3 h to +72, 6 h to +120)
  with `interval_h`; hourly disaggregation (uniform within each interval) happens
  when displaying, in `to_hourly()`, so any display time zone works.
- Units overlap by design (entire basins Maas/Rijn contain the sub-basins), so the
  cell weights are many-to-many. Each unit's weights sum to 1.
- Model resolution is about 100 km2 per cell; see `weights_summary()` (`n_eff`).

## Setup

System packages (Ubuntu):

    sudo apt install -y libeccodes-tools libharfbuzz-dev libfribidi-dev \
      libfreetype6-dev libpng-dev libtiff-dev libjpeg-dev libgdal-dev libgeos-dev \
      libproj-dev libudunits2-dev libcurl4-openssl-dev libssl-dev libxml2-dev libsqlite3-dev

R packages (inside the renv project):

    renv::install(c("tidyverse", "sf", "terra", "shiny", "DBI", "RSQLite", "httr2",
                    "xml2", "rvest", "R.utils", "lubridate", "leaflet", "DT", "furrr"))

Add to `.gitignore`: `data/`, `*.grib2`, `*.grib2.bz2`, `*.sqlite`

## Run order

1. `source("load_all.R")`
2. Work through `scripts/first_run.R`.
