# scripts/first_run.R --------------------------------------------------------
# First end-to-end test. Run from the project root, section by section.
# Expected: 40 members x 64 intervals x 29 units = 74,240 rows per run.

source("load_all.R")
library(DBI)

src <- sources$icon_eu_eps

# --- 1. Grid (downloaded once, cached) -------------------------------------
grid <- get_grid(src)
stopifnot(nrow(grid) == src$ncells)

# --- 2. Units and cell weights (built once, cached; takes a few minutes) ---
basins <- load_basins()
units  <- load_units()
w      <- build_cell_weights(grid, basins)

weights_summary(w, units) |> print(n = 29)   # sum_w must be 1 everywhere

# --- 3. What is on the server? ----------------------------------------------
run <- latest_complete_run(src)
run |> select(init, dir)

# --- 4. Download, parse, store the latest run (about 3-5 minutes) ---------
con <- db_connect()
system.time(run_pipeline(src, con, w, workers = 2))

list_runs(con)
dbGetQuery(con, "SELECT COUNT(*) AS n FROM precip")   # expect 104400 per run (90 intervals x 40 members x 29 units)

# --- 5. Read it back and test the tables -----------------------------------
p <- read_run(con, src$id, run$init)

check_day_totals(p, m = 1)                  # max_abs_err ~ 0 in both time zones

daily <- table_calendar_day(p, m = 1, tz = "Europe/Amsterdam")
table_I(daily, units, "Maas") |> table_I_wide() |> print(width = Inf)
table_I(daily, units, "Rijn") |> table_I_wide() |> print(width = Inf)

# UTC days must never be flagged as prorated:
table_calendar_day(p, m = 1, tz = "UTC") |> summarise(any_prorated = any(prorated))

dbDisconnect(con)

# --- 6. Tables II and III (one unit, all members) ---------------------------
con <- db_connect()
p   <- read_run(con, src$id, run$init)
dm  <- table_members_day(p, unit_id = "15", tz = "Europe/Amsterdam")   # "15" = Rijn
table_II(dm)$data |> select(-starts_with("v_")) |> print(width = Inf, n = 25)
table_III(dm) |> print(width = Inf)

# The mean is linear: the Total mean must equal the sum of the daily means.
ml <- members_long(dm, day_header_tbl(dm))
mm <- ml |> summarise(m = mean(x), .by = col)
c(sum_of_day_means = sum(mm$m[mm$col != "Total"]), total_mean = mm$m[mm$col == "Total"])
dbDisconnect(con)
