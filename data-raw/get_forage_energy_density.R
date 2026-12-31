raw.dir <- here::here("data-raw")
energy_density_csv <- "Figs2_3_4_2027SOE_EPU_bubble_line_plot_data_Warren - Joseph Warren - NOAA Affiliate.csv"

get_energy_density <- function(save_clean = F) {
  energy_density <-
    read.csv(file.path(raw.dir, energy_density_csv)) |>
    dplyr::group_by(SPECIES, SEASON, EPU) |>
    tidyr::complete(Time = min(Time):max(Time)) |>
    tidyr::pivot_longer(cols = c(mean_ED:Mean_catch_per_tow)) |>
    dplyr::rename(
      Var = 'name',
      Var_Species = 'SPECIES',
      Var_Season = 'SEASON',
      Value = 'value'
    ) |>
    dplyr::mutate(
      # Var = gsub(pattern = '_', ' ', Var),
      # Var = stringr::str_replace(Var, "^([a-zA-Z])", stringr::str_to_upper),
      Units = dplyr::case_when(
        Var %in% c('mean_ED', 'sd_ED') ~ 'kJ/g wet weight',
        Var == 'count_ED' ~ 'count',
        Var == 'Total_catch' ~ 'metric tons',
        Var == 'Total_effort' ~ 'number of tows',
        Var == 'Mean_catch_per_tow' ~ 'kg/tow'
      )
    ) |>
    dplyr::select(Time, EPU, Var, Var_Species, Var_Season, Value, Units)

  if (save_clean) {
    usethis::use_data(energy_density, overwrite = T)
  } else {
    return(energy_density)
  }
}
get_energy_density(save_clean = T)
