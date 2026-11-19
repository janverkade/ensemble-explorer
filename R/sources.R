sources <- list(
  icon_eu_eps = list(
    id         = "icon-eu-eps",
    label      = "DWD ICON-EU-EPS",
    base_url   = "https://opendata.dwd.de/weather/nwp/icon-eu-eps/grib/",
    run_hours  = c("00", "06", "12", "18"),
    n_files    = 65,   # observed for the 00 run; verify for the others
    n_members  = 40,   # perturbationNumber 1..40, no control
    ncells     = 342428,
    cumulative = TRUE  # tot_prec accumulated since run start
  )
)