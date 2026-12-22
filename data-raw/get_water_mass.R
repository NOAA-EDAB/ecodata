#processes water mass dataset

library(dplyr)
library(stringr)
library(tidyr)

raw.dir <- here::here("data-raw")
spatial_coverage_file <- 'water_mass_timeseries_spatial_coverage_extractedEPU.csv'
temporal_coverage_file <- 'water_mass_timeseries_temporal_coverage_extractedEPU.csv'


get_water_mass <- function(save_clean = F) {
  spatial_coverage <- read.csv(file.path(raw.dir, spatial_coverage_file))
  temporal_coverage <- read.csv(file.path(raw.dir, temporal_coverage_file))

  #format spatial coverage
  spatial_coverage_formatted <- spatial_coverage |>
    dplyr::rename(Time = 'time', EPU = 'subarea') |>
    tidyr::pivot_longer(
      cols = Sargasso.Sea:Offshore.Shelf,
      names_to = 'Var_Group',
      values_to = 'Value'
    ) |>
    dplyr::mutate(
      Var_Group = gsub('\\.', '_', Var_Group),
      Var = 'Monthly Percent Coverage',
      Time = as.Date(Time),
      Units = 'percent area'
    ) |>
    dplyr::select(Time, EPU, Var, Var_Group, Value, Units)

  #format temporal coverage
  temporal_coverage_formatted <- temporal_coverage |>
    dplyr::rename(EPU = 'subarea') |>
    dplyr::mutate(Time = as.Date(paste0(year, '-01-01'))) |>
    tidyr::pivot_longer(
      cols = mean_pct_dominant:std_num_masses_pixel,
      names_to = 'Var',
      values_to = 'Value'
    ) |>
    dplyr::filter(Var != 'num_water_masses') |>
    dplyr::mutate(
      Var = dplyr::case_when(
        Var == 'mean_pct_dominant' ~ 'Mean Percent Dominant Water Mass',
        Var ==
          'std_pct_dominant' ~ 'Standard Deviation Percent Dominant Water Mass',
        Var ==
          'mean_num_masses_pixel' ~ 'Mean Number of Water Masses per Pixel',
        Var ==
          'std_num_masses_pixel' ~ 'Standard Deviation Number of Water Masses per Pixel'
      ),
      Units = dplyr::case_when(
        Var == 'Mean Percent Dominant Water Mass' ~ 'percent area',
        Var ==
          'Standard Deviation Percent Dominant Water Mass' ~ 'percent area',
        Var == 'Mean Number of Water Masses per Pixel' ~ 'count',
        Var == 'Standard Deviation Number of Water Masses per Pixel' ~ 'count'
      ),
      Var_Group = NA
    ) |>
    dplyr::select(Time, EPU, Var, Var_Group, Value, Units)

  water_mass <- spatial_coverage_formatted |>
    dplyr::bind_rows(temporal_coverage_formatted)

  if (save_clean) {
    usethis::use_data(water_mass, overwrite = T)
  } else {
    return(water_mass)
  }
}
get_water_mass(save_clean = T)
