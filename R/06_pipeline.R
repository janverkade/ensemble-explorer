# 06_pipeline.R --------------------------------------------------------------
# Latest complete run -> download -> parse -> store. Skips runs already stored.
#   progress:  optional function(i, n, filename) for the download step
#   keep_raw:  FALSE deletes the GRIB files after a successful store
# Returns the run (one-row tibble), invisibly.

run_pipeline <- function(src, con, weights, workers = 2,
                         progress = NULL, keep_raw = FALSE) {
  run <- latest_complete_run(src)
  if (nrow(run) == 0) stop("No complete run found on the server")
  if (run_is_stored(con, src$id, run$init)) {
    message("Run ", format(run$init, "%Y-%m-%d %H UTC"), " already stored")
    return(invisible(run))
  }
  files <- download_run(src, run, progress = progress)
  p <- parse_run(src, files, weights, run$init, workers = workers)
  store_run(con, p)
  if (!keep_raw) unlink(files)
  message("Stored run ", format(run$init, "%Y-%m-%d %H UTC"), ": ", nrow(p), " rows")
  invisible(run)
}
