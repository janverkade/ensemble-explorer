# 04_store.R -----------------------------------------------------------------
# SQLite storage. All times are UTC, stored as epoch seconds. Values are kept
# in the NATIVE time step (1/3/6 h); interval_h is stored with every value.
# Disaggregating to hours is done when displaying (see 05_tables.R).

library(DBI)
library(RSQLite)
library(dplyr)
library(lubridate)

db_connect <- function(path = paths$db) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- dbConnect(SQLite(), path)
  dbExecute(con, "PRAGMA journal_mode = WAL")
  dbExecute(con, "PRAGMA busy_timeout = 60000")   # wait for other processes (app, scheduled ingest)
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS runs (
      source TEXT NOT NULL, run_time INTEGER NOT NULL, parsed_at INTEGER NOT NULL,
      n_members INTEGER, n_leads INTEGER,
      PRIMARY KEY (source, run_time))")
  dbExecute(con, "
    CREATE TABLE IF NOT EXISTS precip (
      source TEXT NOT NULL, run_time INTEGER NOT NULL, member INTEGER NOT NULL,
      valid_time INTEGER NOT NULL, subbasin_id TEXT NOT NULL,
      interval_h INTEGER NOT NULL, precip_mm REAL NOT NULL,
      PRIMARY KEY (source, run_time, member, subbasin_id, valid_time)
    ) WITHOUT ROWID")
  con
}

# p: output of parse_run() (one source, one run). Replaces the run if present.
store_run <- function(con, p) {
  stopifnot(n_distinct(p$source) == 1, n_distinct(p$run_time) == 1)
  src <- p$source[1]
  rt  <- as.numeric(p$run_time[1])
  p <- p |>
    mutate(run_time = as.numeric(run_time), valid_time = as.numeric(valid_time))
  dbWithTransaction(con, {
    dbExecute(con, "DELETE FROM precip WHERE source = ? AND run_time = ?",
              params = list(src, rt))
    dbExecute(con, "DELETE FROM runs WHERE source = ? AND run_time = ?",
              params = list(src, rt))
    dbAppendTable(con, "precip", p)
    dbAppendTable(con, "runs", tibble(
      source = src, run_time = rt, parsed_at = as.numeric(Sys.time()),
      n_members = n_distinct(p$member), n_leads = n_distinct(p$valid_time)))
  })
  invisible(nrow(p))
}

run_is_stored <- function(con, src_id, init) {
  dbGetQuery(con, "SELECT COUNT(*) AS n FROM runs WHERE source = ? AND run_time = ?",
             params = list(src_id, as.numeric(init)))$n > 0
}

# Runs available in the database, newest first
list_runs <- function(con) {
  dbGetQuery(con, "SELECT * FROM runs ORDER BY run_time DESC") |>
    as_tibble() |>
    mutate(run_time  = as_datetime(run_time, tz = "UTC"),
           parsed_at = as_datetime(parsed_at, tz = "UTC"))
}

read_run <- function(con, src_id, init) {
  dbGetQuery(con, "SELECT * FROM precip WHERE source = ? AND run_time = ?",
             params = list(src_id, as.numeric(init))) |>
    as_tibble() |>
    mutate(run_time   = as_datetime(run_time, tz = "UTC"),
           valid_time = as_datetime(valid_time, tz = "UTC"))
}
