library(dplyr)
library(stringr)
library(tidyr)

raw.dir <- here::here("data-raw")
extreme_events_file <- "ALL_Runs_EPU_Annual_ActiveCarryover_1993_2026.csv"

get_extreme_events <- function(save_clean = F) {
  extreme_events <- read.csv(file.path(raw.dir, extreme_events_file)) |>
    dplyr::mutate(EPU = ifelse(EPU == 'GoM', 'GOM', EPU)) |>
    dplyr::rename(Time = 'Year') |>
    tidyr::unite('Var_Group', c('Depth', 'Type'), sep = '_') |>
    dplyr::select(
      -New_Spell_Starts,
      -has_activity,
      -is_new_start,
      -Active_Events
    ) |>
    tidyr::pivot_longer(
      cols = Annual_Mean_Intensity:Cumulative_Intensity_Active,
      names_to = 'Var',
      values_to = 'Value'
    ) |>
    dplyr::mutate(
      Units = dplyr::case_when(
        grepl('Intensity', Var) ~ 'degree-days (degrees C x days)',
        grepl('Area_Fraction', Var) ~ 'proportion of area',
        grepl('Duration', Var) ~ 'days'
      )
    ) |>
    dplyr::select(Time, EPU, Var, Var_Group, Value, Units) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(extreme_events, overwrite = T)
  } else {
    return(extreme_events)
  }
}
get_extreme_events(save_clean = T)
