# 01_download.R --------------------------------------------------------------
# Find the latest complete run on the DWD server, download and decompress it,
# and fetch the grid (cell-centre coordinates) once.
# Needs dump_values() from 02_parse.R at call time (get_grid only).

library(dplyr)
library(purrr)
library(stringr)
library(lubridate)
library(rvest)

list_dir <- function(url) {
  read_html(url) |>
    html_elements("a") |>
    html_attr("href") |>
    discard(~ .x %in% c("../", ""))
}

# init time (UTC) from a DWD file name
parse_init <- function(fname) {
  str_extract(fname, "(?<=_)\\d{10}(?=_)") |>
    ymd_h(tz = "UTC")
}

# Latest run (of the four daily runs) that has all expected lead times
latest_complete_run <- function(src) {
  map(src$run_hours, \(h) {
    fl <- list_dir(paste0(src$base_url, h, "/tot_prec/"))
    tibble(hour = h, n = length(fl), init = parse_init(fl[1]), files = list(fl))
  }) |>
    list_rbind() |>
    filter(n >= src$n_files) |>
    slice_max(init, n = 1, with_ties = FALSE)
}

# Download + decompress all files of a run. Skips files already on disk.
# progress: optional function(i, n, filename), e.g. for a Shiny progress bar.
# Returns the paths of the decompressed GRIB files, ordered by lead time.
download_run <- function(src, run, dest = paths$raw, progress = NULL) {
  old <- options(timeout = 600); on.exit(options(old), add = TRUE)
  files <- run$files[[1]]
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(files)) {
    f  <- files[i]
    bz <- file.path(dest, f)
    gr <- sub("\\.bz2$", "", bz)
    if (!file.exists(gr)) {
      download.file(paste0(src$base_url, run$hour, "/tot_prec/", f),
                    bz, mode = "wb", quiet = TRUE)
      R.utils::bunzip2(bz, overwrite = TRUE, remove = TRUE)
    }
    if (!is.null(progress)) progress(i, length(files), f)
  }
  file.path(dest, sub("\\.bz2$", "", files))
}

# Grid: cell-centre lon/lat, downloaded once and cached as
# data/grid/<source>_grid.rds. Row i is cell i of every GRIB message.
get_grid <- function(src, dest = paths$grid) {
  cache <- file.path(dest, paste0(src$id, "_grid.rds"))
  if (file.exists(cache)) return(readRDS(cache))
  old <- options(timeout = 600); on.exit(options(old), add = TRUE)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  run <- latest_complete_run(src)
  tag <- format(run$init, "%Y%m%d%H")
  get_one <- \(v) {
    f  <- sprintf("%s_europe_icosahedral_time-invariant_%s_%s.grib2.bz2", src$id, tag, v)
    bz <- file.path(dest, f)
    download.file(sprintf("%s%s/%s/%s", src$base_url, run$hour, v, f),
                  bz, mode = "wb", quiet = TRUE)
    R.utils::bunzip2(bz, overwrite = TRUE, remove = TRUE)
    dump_values(sub("\\.bz2$", "", bz))
  }
  grid <- tibble(cell_id = seq_len(src$ncells),
                 lon = get_one("clon"), lat = get_one("clat"))
  stopifnot(nrow(grid) == src$ncells)
  saveRDS(grid, cache)
  grid
}
