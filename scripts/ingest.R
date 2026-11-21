# scripts/ingest.R -------------------------------------------------------------
# Non-interactive ingest: fetch, parse and store the latest complete run.
# If that run is already in the database it returns within seconds, so it is
# safe to start as often as you like (see README, "Scheduling").

args   <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grep("^--file=", args)])
root   <- normalizePath(file.path(dirname(script), ".."))
options(ensemble.root = root)
setwd(root)

stamp <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")
stamp("ingest start")

ok <- tryCatch({
  source(file.path(root, "load_all.R"))
  library(DBI)
  src  <- sources$icon_eu_eps
  con  <- db_connect()
  on.exit(dbDisconnect(con), add = TRUE)
  grid <- get_grid(src)
  w    <- build_cell_weights(grid, load_basins())
  run_pipeline(src, con, w, workers = 2)
  TRUE
}, error = function(e) {
  stamp("ERROR:", conditionMessage(e))
  FALSE
})

stamp(if (ok) "ingest done" else "ingest FAILED")
quit(status = if (ok) 0 else 1)
