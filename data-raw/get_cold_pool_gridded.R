library(dplyr)
library(stringr)
library(tidyr)

raw.dir <- here::here("data-raw")
cold_pool_gridded_file <- "cold_pool_annual_extent_1959_2026.csv"

get_cold_pool_gridded <- function(save_clean = F) {
  cold_pool_gridded <- read.csv(file.path(raw.dir, cold_pool_gridded_file)) |>
    dplyr::rename(
      Time = 'year',
      Value = 'avg_bottom_t',
      Longitude = 'x',
      Latitude = 'y'
    ) |>
    dplyr::mutate(
      Var = 'Cold Pool Avg Bottom Temp',
      Units = 'Degree C',
      EPU = 'ALL'
    ) |>
    dplyr::select(Time, EPU, Var, Longitude, Latitude, Value, Units) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(cold_pool_gridded, overwrite = T)
  } else {
    return(cold_pool_gridded)
  }
}
get_cold_pool_gridded(save_clean = T)
