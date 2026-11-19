install.packages(c("tidyverse", "sf", "terra", "shiny", "DBI", "RSQLite", "httr2", "xml2", "rvest", "R.utils", "lubridate", "leaflet", "DT"))
usethis::use_git()
usethis::use_git_ignore(c("data/", "*.grib2", "*.grib2.bz2", "*.sqlite"))
usethis::use_github()   # needs a GitHub PAT: usethis::create_github_token()
