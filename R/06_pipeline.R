# 06_pipeline.R --------------------------------------------------------------
# Latest complete run -> download -> parse -> store. Skips runs already stored.
#   progress:  optional function(i, n, filename) called during the download
#   status:    optional function(phase) called with "download", "parse",
#              "store" and "done" (used by the app to show what is happening)
#   keep_raw:  FALSE deletes the GRIB files after a successful store
# Prints the time spent per phase. Returns the run (one-row tibble), invisibly.

run_pipeline <- function(src, con, weights, workers = 2,
                         progress = NULL, status = NULL, keep_raw = FALSE) {
  say <- function(x) if (!is.null(status)) status(x)

  run <- latest_complete_run(src)
  if (nrow(run) == 0) stop("No complete run found on the server")
  label <- format(run$init, "%Y-%m-%d %H UTC")
  if (run_is_stored(con, src$id, run$init)) {
    message("Run ", label, " already stored")
    say("done (already stored)")
    return(invisible(run))
  }

  say("download")
  t1 <- Sys.time()
  files <- download_run(src, run, progress = progress)
  t2 <- Sys.time()

  say("parse (several minutes)")
  p <- parse_run(src, files, weights, run$init, workers = workers)
  t3 <- Sys.time()

  say("store")
  store_run(con, p)
  t4 <- Sys.time()

  if (!keep_raw) unlink(files)
  message(sprintf("Stored run %s: %d rows. Download %.0f s, parse %.0f s, store %.0f s",
                  label, nrow(p),
                  as.numeric(difftime(t2, t1, units = "secs")),
                  as.numeric(difftime(t3, t2, units = "secs")),
                  as.numeric(difftime(t4, t3, units = "secs"))))
  say("done")
  invisible(run)
}
