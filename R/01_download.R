library(tidyverse)
library(rvest)

list_dir <- function(url) {
  read_html(url) |> html_elements("a") |> html_attr("href") |>
    discard(~ .x %in% c("../", ""))
}

# init time (UTC) from a DWD file name
parse_init <- function(fname) {
  str_extract(fname, "(?<=_)\\d{10}(?=_)") |>
    ymd_h(tz = "UTC")
}

# latest run that is complete, i.e. has all expected lead times
latest_complete_run <- function(src) {
  map(src$run_hours, \(h) {
    files <- list_dir(paste0(src$base_url, h, "/tot_prec/"))
    tibble(hour = h, files = list(files), n = length(files),
           init = parse_init(files[1]))
  }) |>
    list_rbind() |>
    filter(n >= src$n_files) |>
    slice_max(init, n = 1, with_ties = FALSE)
}

download_run <- function(src, run, dest = "data/raw", progress = NULL) {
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

# grid: downloaded once, cached
get_grid <- function(src, dest = "data/grid") {
  cache <- file.path(dest, paste0(src$id, "_grid.rds"))
  if (file.exists(cache)) return(readRDS(cache))
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  run <- latest_complete_run(src)
  tag <- format(run$init, "%Y%m%d%H")
  get_one <- \(v) {
    f  <- sprintf("%s_europe_icosahedral_time-invariant_%s_%s.grib2.bz2", src$id, tag, v)
    bz <- file.path(dest, f)
    download.file(sprintf("%s%s/%s/%s", src$base_url, run$hour, v, f), bz, mode = "wb", quiet = TRUE)
    R.utils::bunzip2(bz, overwrite = TRUE, remove = TRUE)
    dump_values(sub("\\.bz2$", "", bz))
  }
  grid <- tibble(cell_id = seq_len(src$ncells), lon = get_one("clon"), lat = get_one("clat"))
  stopifnot(nrow(grid) == src$ncells)
  saveRDS(grid, cache)
  grid
}
