
rm(list = objects())
library(sf)
library(ggplot2)
library(dplyr)

gpkg <- "~/tmp/syllabus-maas-rijn-statische-kaartlagen.gpkg"

rhine_basin <- read_sf(gpkg, layer = 'rhine_basin') %>% mutate(name = 'Rijn') %>% select(name) %>% mutate(basin = 'Rijn')
rhine_subbasins <- read_sf(gpkg, layer = "rhine_subbasins") %>% filter(ID != 'dummy') %>% select(name) %>% mutate(basin = 'Rijn')
meuse_basin <- read_sf(gpkg, layer = 'meuse_basin') %>% mutate(name = 'Maas') %>% select(name) %>% mutate(basin = 'Maas')
meuse_subbasins <- read_sf(gpkg, layer = "meuse_subbasins") %>% filter(name != 'dummy') %>% select(name) %>% mutate(basin = 'Maas')

subbasins <- rbind(meuse_basin,meuse_subbasins, rhine_basin,rhine_subbasins) |> mutate(id = factor(row_number())) |> select(id, name, basin)
ggplot() +
  geom_sf(data = subbasins, aes(fill = basin), alpha = 0.5) +
  labs(title = "Meuse-Rhine", fill = "subbasin") +
  theme_minimal()

st_write(subbasins, "gis/maas_rijn_bekkens.shp", delete_layer=T)
