# ensemble-explorer

Download, parse, map and tabulate ensemble precipitation forecasts (first product:
DWD ICON-EU-EPS) for the Meuse and Rhine basins. R (dplyr, tidyr, purrr), SQLite, Shiny.

## Layout

```
load_all.R              sources R/*.R in order
R/00_sources.R          config: products, paths
R/01_download.R         latest complete run, download + decompress, grid
R/02_parse.R            GRIB -> sub-basin means (ecCodes grib_filter)
R/03_aggregate.R        shapefile -> units, cell-to-unit area weights
R/04_store.R            SQLite schema, store/read runs (UTC, native time step)
R/05_tables.R           hourly disaggregation, tables I (basin precipitation), II (quantiles), III (events)
R/06_pipeline.R         run_pipeline(): download -> parse -> store
R/07_map.R              basin-averaged map values, colour classes, simplified polygons
app/app.R               Shiny app: stored runs, server check, background fetch, tables I-III
scripts/ingest.R        non-interactive ingest (for cron / systemd)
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

    sudo apt install -y libeccodes-tools libpng-dev libgdal-dev libgeos-dev \
      libproj-dev libudunits2-dev libcurl4-openssl-dev libssl-dev libxml2-dev libsqlite3-dev

R packages (inside the renv project): `renv::restore()`. The direct dependencies are

    dplyr tidyr purrr stringr tibble lubridate sf DBI RSQLite rvest R.utils furrr
    shiny DT leaflet htmltools callr

`.renvignore` keeps the one-off setup scripts (`R/00_*.r`, `scripts/first_run.R`)
out of `renv.lock`; they also need `usethis` and `ggplot2`.

Add to `.gitignore`: `data/`, `*.grib2`, `*.grib2.bz2`, `*.sqlite`

## Run order

1. `source("load_all.R")`
2. Work through `scripts/first_run.R`.

## App

    shiny::runApp("app")

"Fetch latest run" starts the ingest in a separate R process (callr), writes its
progress to a status file and shows it in the sidebar. Everything runs locally;
the app only reads the SQLite database, so it can later be deployed without ecCodes.

## Scheduling the ingest (laptop, Ubuntu)

`scripts/ingest.R` fetches, parses and stores the latest complete run, and exits
within seconds if that run is already stored. Check hourly with cron (`crontab -e`):

    17 * * * * cd /home/jan/Projecten/ensemble-explorer && flock -n /tmp/ensemble-explorer.lock Rscript scripts/ingest.R >> data/ingest.log 2>&1

`flock -n` skips a start while a previous ingest is still running (a full ingest
takes about 15 minutes). Cron does not catch up when the laptop was off or asleep;
the next hourly check does. The app can stay open meanwhile (WAL mode); press
"Check DWD server"/reselect the run to see the new one.

## Deploying to Hugging Face

`huggingface/` holds a Dockerfile and a Space card for a (private) Hugging Face
Docker Space. The Space clones this GitHub repo while building.

1. GitHub: create a fine-grained personal access token with read-only
   "Contents" access to this repository only.
2. Hugging Face: New Space, SDK "Docker" (blank), visibility private.
3. Space settings, "Variables and secrets": add the secret `GITHUB_TOKEN`.
4. Space "Files": upload `huggingface/Dockerfile` and `huggingface/README.md`
   to the root of the Space (replacing its README). The build starts by itself;
   the first one takes a while.
5. Optional: Space settings, "Persistent storage". When `/data` is present the
   database is kept there (`ENSEMBLE_DATA_DIR`), so stored runs survive restarts.

To deploy new code: push to GitHub, then Space settings, "Factory rebuild".
