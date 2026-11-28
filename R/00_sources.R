# 00_sources.R ---------------------------------------------------------------
# Configuration. One entry per ensemble product, plus the project paths.
# To add another product later (e.g. ECMWF ENS), add an entry here and the
# product-specific discovery/download code in 01_download.R.

sources <- list(
  icon_eu_eps = list(
    id         = "icon-eu-eps",
    label      = "DWD ICON-EU-EPS",
    base_url   = "https://opendata.dwd.de/weather/nwp/icon-eu-eps/grib/",
    run_hours  = c("00", "06", "12", "18"),
    n_files    = 65,      # lead times per run: 1 h to +48, 3 h to +72, 6 h to +120
    n_members  = 40,      # perturbationNumber 1..40, no control run
    ncells     = 342428,  # native icosahedral grid
    cumulative = TRUE     # tot_prec is accumulated since the start of the run
  )
)

# Project root: set by the app via options(ensemble.root = ...); otherwise the
# current working directory (so run scripts from the project root).
root <- getOption("ensemble.root", default = normalizePath(getwd()))

# Data folder: <root>/data, unless the environment variable ENSEMBLE_DATA_DIR
# points elsewhere (e.g. a persistent disk in a container).
data_dir <- Sys.getenv("ENSEMBLE_DATA_DIR", unset = file.path(root, "data"))

paths <- list(
  raw    = file.path(data_dir, "raw"),
  grid   = file.path(data_dir, "grid"),
  db     = file.path(data_dir, "ensemble_explorer.sqlite"),
  basins = file.path(root, "gis/maas_rijn_bekkens.shp")
)
