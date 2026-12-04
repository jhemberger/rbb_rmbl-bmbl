## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: packages

library(terra)
library(sf)
# library(qgisprocess)
# qgis_configure()
library(rgbif)
library(RcppRoll)
library(janitor)
library(foreach)
library(tidyverse)


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-plant-data

# Bumble bee plants
# Distilled by year and bumble bee species from 1973-2022
bmbl.plant.df2 <- read_csv(
  "../data/plant-data/bee-flwr-buffet-longterm-rmbl-2024-09-17.csv",
) %>%
  clean_names() %>%
  mutate(
    plant_species = str_replace(
      plant_species,
      pattern = "[:punct:]",
      replace = " "
    )
  )

bmbl.plant.df <- read_csv(
  "../data/plant-data/bee-flwr-buffet-longterm-rmbl-2025-10-29.csv"
) %>%
  clean_names() %>%
  mutate(
    plant_species = str_replace(
      plant_species,
      pattern = "[:punct:]",
      replace = " "
    )
  )

# Pull flower weights
flw.wts.df <- bmbl.plant.df %>%
  mutate(bee_plant = paste(species, plant_species, sep = "_")) %>%
  distinct(bee_plant, .keep_all = TRUE) %>%
  select(species, flw_metric, plant_species, flwr_pref)

# Distilled by year, site, bumble bee species from 2015-2023
flw.df <- read_csv("../data/plant-data/flw.data.bbnh.csv") %>%
  janitor::clean_names() %>%
  summarise(
    flwr_count = sum(flw_count_sum_week),
    .by = c(site, year, plant_species, site_code)
  ) %>%
  mutate(plant_species = str_replace(plant_species, "[.]", " ")) %>%
  full_join(flw.wts.df, by = "plant_species") %>%
  mutate(flwr_count_weight = flwr_count * flwr_pref)


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-bee-data

bee.data.raw <- read_csv("https://osf.io/hmgfe/download") #through 2023; updated 2024
# 47,305 records

bee.data <- bee.data.raw %>%
  dplyr::mutate(
    species = stringr::str_replace(species, "rufocinctus.dark", "rufocinctus"),
    species = stringr::str_replace(species, "rufocinctus.orange", "rufocinctus")
  ) %>%
  dplyr::filter(
    caste %in% c("q", "w", "m", "old.q"),
    behaviour %in%
      c("frg", "frg+ns", "ns", "ft", "rob.prim", "rob.sec", "rob.base"),
    species %in%
      c(
        "appositus",
        "bifarius",
        "californicus",
        "flavifrons",
        "nevadensis",
        "mixtus",
        "occidentalis",
        "rufocinctus",
        "insularis"
      ),
    site.code %in% c("AW", "CC", "FP", "GS", "RH", "SP")
  ) %>%
  dplyr::mutate(caste = stringr::str_replace(caste, "old.q", "q")) %>%
  dplyr::select(site:resource.coll) %>%
  as_tibble()
# 38,054 records 2015-2023

# source(url("https://osf.io/dqhea/download"))
# 50,669 records (bee.data.raw)
# 39,223 records 2015-2024 (bee.data)

# Just workers
bee.data.w.df <- bee.data %>%
  filter(caste == "w") %>%
  select(site, site.code, year, genus, species, no.bees) %>%
  mutate(bombus_species = paste(genus, species)) %>%
  summarise(bee_abundance = n(), .by = c(site, year, bombus_species))

# Just insularis queens (i.e., workers)
bee.data.w.insul.df <- bee.data %>%
  filter(caste == "q") %>%
  select(site, site.code, year, genus, species, no.bees) %>%
  mutate(bombus_species = paste(genus, species)) %>%
  filter(bombus_species == "Bombus insularis") %>%
  summarise(bee_abundance = n(), .by = c(site, year, bombus_species))

# Pull plant species visited by each species caste
bycaste.plants.list <- bee.data %>%
  mutate(
    plant.species = str_replace(
      plant.species,
      pattern = "[:punct:]",
      replace = " "
    )
  ) %>%
  group_by(species, caste) %>%
  distinct(plant.species) %>%
  group_by(caste)

bycaste.plants.list <- bycaste.plants.list %>%
  group_split() %>%
  purrr::set_names(interaction(group_keys(bycaste.plants.list)))


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-env-data

# Anoms from Hemberger and Williams 2024
temp.anoms.df <- read_csv("../data/climate-data/temp-anoms_50k.csv") %>%
  filter(hex.index == 3793)

snow.df <- read_csv("../data/climate-data/barr-snowmelt-date.csv")
snow2.df <- read_csv("../data/climate-data/snow.csv") %>%
  mutate(snowmelt_date = mdy(snowmelt_date), snowmelt_doy = yday(snowmelt_date))
snowwater.df <- read_csv("../data/climate-data/snow-water.csv") %>%
  mutate(snow_percent_water = parse_number(snow_percent_water))

climatena.files <- list.files(
  "../data/climate-data/climateNA-projections/",
  pattern = "\\.csv$",
  full.names = TRUE
)
climatena.df <- read_csv(climatena.files, id = "file_source") %>%
  clean_names() %>%
  mutate(ssp = str_extract(file_source, "(?<=_)ssp\\d+(?=_)"))

# snow.ratio.df <- read_csv("../data/climate-data/snow-ratio_boulder-all.csv") %>%
#   clean_names() %>%
#   mutate(low_temp_c = ((low_temp_f - 32) * 5 / 9))

snow.ratio.mn.df <- read_csv(
  "../data/climate-data/snow-ratio_boulder-mean.csv"
) %>%
  clean_names() %>%
  mutate(low_temp_c = ((low_temp_f - 32) * 5 / 9))

## RMBL data
# remotes::install_github("mikejohnson51/AOI") # suggested!
# remotes::install_github("mikejohnson51/climateR")
# library(AOI)
# library(climateR)
#
# aoi_get(x = rmbl.sf)
# hist.tmax <- getGridMET(aoi_get(x = rmbl.sf),
#                         varname = "tmmx",
#                         startDate = "1940-01-01",
#                         endDate = "2022-09-30")
#
# hist.tmax <- hist.tmax %>%
#   mutate(tmax = tmmx - 273.15)

# Crested Butte weather station data
rmbl.tmax.df <- read_csv(
  "../data/climate-data/CB-weather-data-1975-2022.csv"
) %>%
  clean_names() %>%
  mutate(
    date = mdy(date),
    date = ymd(date),
    month = month(date),
    year = year(date)
  )

rmbl.anoms.df <- rmbl.tmax.df %>%
  filter(month %in% c(6, 7, 8)) %>%
  summarise(tmax = mean(tmax, na.rm = TRUE), .by = "year") %>%
  bind_cols(
    norm = rmbl.tmax.df %>%
      # group_by(hex.index) %>%
      filter(month %in% c(6, 7, 8)) %>%
      filter(between(year, 1960, 2000)) %>%
      summarise(norm = mean(tmax, na.rm = TRUE))
  ) %>%
  mutate(
    # norm = mean(mean_smmr_tmax, na.rm = TRUE),
    anom = tmax - norm,
    lag2 = roll_mean(anom, n = 2, align = "right", fill = NA),
    lag3 = roll_mean(anom, n = 3, align = "right", fill = NA),
    lag5 = roll_mean(anom, n = 5, align = "right", fill = NA),
    lag10 = roll_mean(anom, n = 10, align = "right", fill = NA)
  )


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-spat-data
# North America sf
na.sf <- st_read("../data/spatial_data/na.gpkg")

# NA Ecoregions
na.eco.sf <- st_read("../data/spatial_data/na_eco.gpkg")

# RMBL
rmbl.sf <- tibble(lat = 38.958971, long = -106.987301) %>%
  st_as_sf(coords = c("long", "lat"), crs = 4326) %>%
  st_transform(crs = st_crs(na.eco.sf))


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-tmax-rasters

# WorldClim historical average maximum temperature from 1970-2000
tmax.stack <- rast(c(
  # "../data/spatial_data/wc2_1_30s_tmax/wc2.1_30s_tmax_05_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmax/wc2.1_30s_tmax_06_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmax/wc2.1_30s_tmax_07_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmax/wc2.1_30s_tmax_08_na_comp.tif"
  # "../data/spatial_data/wc2_1_30s_tmax/wc2.1_30s_tmax_09_na_comp.tif"
))

hist.tmax.raster <- terra::app(tmax.stack, fun = mean)
plot(hist.tmax.raster)


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-tmn-rasters

# WorldClim historical average temperature from 1970-2000
tmn.stack <- rast(c(
  # "../data/spatial_data/wc2_1_30s_tavg/wc2.1_30s_tavg_05_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tavg/wc2.1_30s_tavg_06_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tavg/wc2.1_30s_tavg_07_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tavg/wc2.1_30s_tavg_08_na_comp.tif"
  # "../data/spatial_data/wc2_1_30s_tavg/wc2.1_30s_tavg_09_na_comp.tif"
))

hist.tmn.raster <- terra::app(tmn.stack, fun = mean)
crs(hist.tmn.raster) <- crs(hist.tmax.raster)
plot(hist.tmn.raster)


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: load-tmin-rasters

# WorldClim historical average temperature from 1970-2000
tmin.stack <- rast(c(
  # "../data/spatial_data/wc2_1_30s_tmin/wc2.1_30s_tmin_05_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmin/wc2.1_30s_tmin_06_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmin/wc2.1_30s_tmin_07_na_comp.tif",
  "../data/spatial_data/wc2_1_30s_tmin/wc2.1_30s_tmin_08_na_comp.tif"
  # "../data/spatial_data/wc2_1_30s_tmin/wc2.1_30s_tmin_09_na_comp.tif"
))

hist.tmin.raster <- terra::app(tmin.stack, fun = mean)
crs(hist.tmin.raster) <- crs(hist.tmax.raster)
plot(hist.tmin.raster)


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: gbif-process

# flw.spp.df <- flw.df %>%
#   distinct(plant_species)

# # Pull occurrence records to calculate STI
# plant.species.df <- flw.spp.df %>%
#   distinct(name = plant_species) %>%
#   mutate(kingdom = "Plantae") %>%
#   name_backbone_checklist()

# # This will take ~3 hours to prep for download
# gbif.down <- occ_download(pred_in("speciesKey", plant.species.df$usageKey),
#                           pred("hasGeospatialIssue", FALSE),
#                           pred("hasCoordinate", TRUE),
#                           pred("occurrenceStatus","PRESENT"),
#                           pred("continent", "NORTH_AMERICA"),
#                           # pred_not(pred_in("basisOfRecord",c("FOSSIL_SPECIMEN","LIVING_SPECIMEN"))),
#                           format = "SIMPLE_CSV")

# # d <- occ_download(pred("hasGeospatialIssue", FALSE),
# #                    pred("hasCoordinate", TRUE),
# #                    pred("occurrenceStatus","PRESENT"),
# #                    pred("continent", "NORTH_AMERICA"),
# #                    pred("speciesKey", plant.species.df$speciesKey[1]),
# #                    format = "SIMPLE_CSV")

# gbif.occ.df <- occ_download_get(gbif.down[1]) %>%
#     occ_download_import()

# write_csv(gbif.occ.df,
#           "../data/gbif-plant-occr.csv")

gbif.occ.df <- read_csv("../data/plant-data/gbif-plant-occr.csv")


## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
#| label: test-plot-gbif

gbif.occ.sf <- gbif.occ.df %>%
  select(
    family,
    genus,
    species,
    verbatimScientificName,
    decimalLatitude,
    decimalLongitude,
    eventDate,
    month,
    year,
    taxonKey
  ) %>%
  st_as_sf(coords = c("decimalLongitude", "decimalLatitude"))

st_crs(gbif.occ.sf) <- 4326

# Filter occurrence records to only include those in the same Ecological Region
# as RMBL (NW Forested Mountains)
gbif.occ.nwfm.sf <- gbif.occ.sf %>%
  st_transform(crs = st_crs(na.eco.sf)) %>%
  st_filter(
    na.eco.sf %>%
      filter(NA_L1NAME == "NORTHWESTERN FORESTED MOUNTAINS")
  ) %>%
  st_transform(crs = st_crs(hist.tmax.raster))

plot(hist.tmax.raster)
plot(gbif.occ.nwfm.sf$geometry, add = TRUE)

plot(hist.tmn.raster)
plot(gbif.occ.nwfm.sf$geometry, add = TRUE)

plot(hist.tmin.raster)
plot(gbif.occ.nwfm.sf$geometry, add = TRUE)

