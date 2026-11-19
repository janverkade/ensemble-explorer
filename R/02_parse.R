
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