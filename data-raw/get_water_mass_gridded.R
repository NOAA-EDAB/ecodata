library(dplyr)
library(stringr)
library(tidyr)
library(terra)
library(ncdf4)

raw.dir <- here::here("data-raw")
stability_file <- "water_mass_stability_2026.nc"
composite_file <- "water_mass_monthly_composites_2026.nc"

get_water_mass_gridded <- function(save_clean = F) {
  stability_gridded <- terra::rast(
    file.path(raw.dir, stability_file),
    subds = 'water_mass'
  ) |>
    terra::as.data.frame(xy = T) |>
    dplyr::rename(Longitude = 'x', Latitude = 'y', Value = 'water_mass') |>
    dplyr::mutate(
      Time = as.Date('2026-01-01'),
      EPU = 'ALL',
      Var = 'Water mass stability',
      Units = 'percent of time in dominant water mass',
      Value = as.character(Value)
    ) |>
    dplyr::select(Time, EPU, Latitude, Longitude, Var, Value)

  #Get water mass names
  composite.rast <- terra::rast(file.path(raw.dir, composite_file))

  ## make class key
  class.string <- terra::meta(composite.rast$water_mass_1, layers = T)[[1]] |>
    grep(pattern = 'Cluster 0:', value = T) |>
    sub(pattern = "^.*?(?=Cluster \\d+:)", replacement = "", perl = TRUE)
  class.key <- tibble::tibble(raw = class.string) |>
    tidyr::separate_longer_delim(raw, delim = ", ") |>
    tidyr::separate_wider_regex(
      raw,
      patterns = c("Cluster ", ID = "\\d+", ": ", Value = ".*")
    ) |>
    dplyr::mutate(ID = as.integer(ID))

  composite_gridded <- terra::as.data.frame(
    composite.rast,
    xy = T,
    time = T,
    wide = F
  ) |>
    dplyr::left_join(class.key, by = c('values' = 'ID')) |>
    dplyr::rename(Time = 'time', Longitude = 'x', Latitude = 'y') |>
    dplyr::mutate(
      Var = 'Dominant water mass',
      Time = as.Date(Time),
      EPU = 'ALL',
      Units = ''
    ) |>
    dplyr::select(Time, EPU, Latitude, Longitude, Var, Value)

  water_mass_gridded <- stability_gridded |>
    dplyr::bind_rows(composite_gridded) |>
    filter(!is.na(Value)) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(water_mass_gridded, overwrite = T)
  } else {
    return(water_mass_gridded)
  }
}
get_water_mass_gridded(save_clean = T)
