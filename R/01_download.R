# 01_download.R --------------------------------------------------------------
# Find the latest complete run on the DWD server, download it, and fetch the
# grid (cell-centre coordinates) once.
# Needs dump_values() from 02_parse.R at call time (get_grid only).
#
# Server layout (DWD open data "v1", since late 2026):
#   <base_url><PARAM>/r/<run time, e.g. 2026-12-05T06:00>/e/<member 01..40>/s/PT<lead>H00M.grib2
# One uncompressed file per member and lead time. Each file still carries its
# perturbationNumber, so download_run() joins the 40 member files of one lead
# time into one multi-member GRIB file, the form that parse_run() reads.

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

# Run folder name ("2026-12-05T06%3A00/", as linked) -> init time (UTC)
parse_init <- function(dir) {
  URLdecode(sub("/$", "", dir)) |> ymd_hm(tz = "UTC")
}

# Lead time in hours from a file name such as "PT075H00M.grib2"
parse_lead <- function(fname) {
  as.integer(str_extract(fname, "(?<=^PT)\\d{3}(?=H)"))
}

run_url    <- function(src, run, param = src$param) {
  paste0(src$base_url, param, "/r/", run$dir, "e/")
}
member_dir <- function(m) sprintf("%02d/s/", m)

# Latest run that has all lead times for all members. Runs are checked from
# newest to oldest; returns a one-row tibble(init, dir, files), or zero rows.
latest_complete_run <- function(src) {
  dirs <- list_dir(paste0(src$base_url, src$param, "/r/"))
  dirs <- dirs[order(parse_init(dirs), decreasing = TRUE)]
  for (d in dirs) {
    run <- tibble(init = parse_init(d), dir = d)
    fl  <- map(seq_len(src$n_members), \(m)
               tryCatch(list_dir(paste0(run_url(src, run), member_dir(m))),
                        error = \(e) character()))
    n <- lengths(fl)
    if (all(n >= src$n_files)) {
      files <- reduce(fl, intersect)
      if (length(files) >= src$n_files) return(mutate(run, files = list(files)))
    }
  }
  tibble(init = as.POSIXct(character(), tz = "UTC"), dir = character(),
         files = list())
}

# Download all files of a run and join the members of each lead time into one
# file <dest>/<source>_<YYYYMMDDHH>_<lead>_tot_prec.grib2. Skips lead times
# already on disk.
# progress: optional function(i, n, filename), e.g. for a Shiny progress bar.
# Returns the paths of the joined GRIB files, ordered by lead time.
download_run <- function(src, run, dest = paths$raw, progress = NULL) {
  old <- options(timeout = 600); on.exit(options(old), add = TRUE)
  files <- run$files[[1]]
  files <- files[order(parse_lead(files))]
  tag   <- format(run$init, "%Y%m%d%H")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(dest, sprintf("%s_%s_%03d_tot_prec.grib2",
                                 src$id, tag, parse_lead(files)))
  members <- seq_len(src$n_members)
  on.exit(unlink(list.files(dest, "^tmp_|\\.part$", full.names = TRUE)), add = TRUE)
  for (i in seq_along(files)) {
    if (!file.exists(out[i])) {
      urls <- paste0(run_url(src, run), member_dir(members), files[i])
      tmp  <- file.path(dest, sprintf("tmp_%02d_%s", members, files[i]))
      # all members of this lead time in parallel; retry once on failure
      for (attempt in 1:2) {
        st <- suppressWarnings(tryCatch(
          download.file(urls, tmp, method = "libcurl", mode = "wb", quiet = TRUE),
          error = \(e) 1L))
        if (st == 0 && all(file.exists(tmp)) && all(file.size(tmp) > 0)) break
        if (attempt == 2) stop("Download failed for lead time ", files[i])
      }
      part <- paste0(out[i], ".part")
      file.copy(tmp[1], part, overwrite = TRUE)
      if (!all(file.append(part, tmp[-1]))) stop("Could not join ", files[i])
      file.rename(part, out[i])
      unlink(tmp)
    }
    if (!is.null(progress)) progress(i, length(files), files[i])
  }
  out
}

# Grid: cell-centre lon/lat, downloaded once and cached as
# data/grid/<source>_grid.rds. Row i is cell i of every GRIB message.
# CLAT/CLON are published with every run and member; take member 01.
get_grid <- function(src, dest = paths$grid) {
  cache <- file.path(dest, paste0(src$id, "_grid.rds"))
  if (file.exists(cache)) return(readRDS(cache))
  old <- options(timeout = 600); on.exit(options(old), add = TRUE)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  run <- latest_complete_run(src)
  if (nrow(run) == 0) stop("No complete run found on the server")
  get_one <- \(v) {
    f <- file.path(dest, sprintf("%s_%s.grib2", src$id, tolower(v)))
    on.exit(unlink(f))
    download.file(paste0(run_url(src, run, v), member_dir(1), "PT000H00M.grib2"),
                  f, mode = "wb", quiet = TRUE)
    dump_values(f)
  }
  grid <- tibble(cell_id = seq_len(src$ncells),
                 lon = get_one("CLON"), lat = get_one("CLAT"))
  stopifnot(nrow(grid) == src$ncells)
  saveRDS(grid, cache)
  grid
}
