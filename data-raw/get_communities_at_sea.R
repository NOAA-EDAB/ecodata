#gathers and formats communities at sea indicators
library(dplyr)
library(tidyr)

raw_dir <- here::here("data-raw")
fisher_days_ma_file <- 'St. Martin - Communities at Sea - Count and Fisherdays - Mid-Atlantic - Kevin St. Martin.csv'
fisher_days_ne_file <- 'St. Martin - Communities at Sea - Count and Fisherdays - New England - Kevin St. Martin.csv'
diversity_ma_file <- 'St. Martin - Communities at Sea - Diversity - Mid-Atlantic - Kevin St. Martin.csv'
diversity_ne_file <- 'St. Martin - Communities at Sea - Diversity - New England - Kevin St. Martin.csv'
port_activity_ma_file <- 'St. Martin - Communities at Sea - Port Activity Change - Mid-Atlantic - Kevin St. Martin.csv'
port_activity_ne_file <- 'St. Martin - Communities at Sea - Port Activity Change - New England - Kevin St. Martin.csv'
port_count_ma_file <- 'St. Martin - Communities at Sea - Port Count - Mid-Atlantic - Kevin St. Martin.csv'
port_count_ne_file <- 'St. Martin - Communities at Sea - Port Count - New England - Kevin St. Martin.csv'

get_communities_at_sea <- function(save_clean = F) {
  fisher_days_ma <- read.csv(file.path(raw_dir, fisher_days_ma_file))
  fisher_days_ne <- read.csv(file.path(raw_dir, fisher_days_ne_file))

  diversity_ma <- read.csv(file.path(raw_dir, diversity_ma_file))
  diversity_ne <- read.csv(file.path(raw_dir, diversity_ne_file))

  port_activity_ma <- read.csv(file.path(raw_dir, port_activity_ma_file))
  port_activity_ne <- read.csv(file.path(raw_dir, port_activity_ne_file))

  port_count_ma <- read.csv(file.path(raw_dir, port_count_ma_file)) |>
    dplyr::mutate(EPU = 'MAB')
  port_count_ne <- read.csv(file.path(raw_dir, port_count_ne_file)) |>
    dplyr::mutate(EPU = 'NE')

  #format fisher_days
  fisher_days_state <- fisher_days_ma |>
    dplyr::bind_rows(fisher_days_ne) |>
    dplyr::rename(
      State = 'com_state',
      Var_Group = 'geargroup',
      Time = 'year'
    ) |>
    dplyr::select(
      Time,
      State,
      Var_Group,
      n_communities,
      mean_fisherdays,
      sd_fisherdays,
      total_fisherdays,
      se_fisherdays
    ) |>
    tidyr::pivot_longer(
      names_to = 'Var',
      values_to = 'Value',
      cols = c(
        n_communities,
        mean_fisherdays,
        sd_fisherdays,
        total_fisherdays,
        se_fisherdays
      )
    ) |>
    dplyr::mutate(
      State = toupper(State),
      EPU = dplyr::case_when(
        State %in% c('ME', 'MA', 'CT', 'RI', 'NH', 'VT') ~ 'NE',
        State %in% c('MD', 'NC', 'NJ', 'NY', 'VA') ~ 'MAB',
        TRUE ~ NA
      ),
      Units = dplyr::case_when(
        grepl('fisherdays', Var) ~ 'days',
        grepl('n_', Var) ~ 'count',
        TRUE ~ NA
      )
    )
  fisher_days_region <- fisher_days_state |>
    dplyr::filter(Var_Group != 'all') |>
    dplyr::group_by(Time, EPU, Var, Var_Group, Units) |>
    dplyr::summarise(
      Value = dplyr::case_when(
        dplyr::first(Var) == 'n_communities' ~ sum(Value, na.rm = TRUE),
        dplyr::first(Var) == 'mean_fisherdays' ~ sum(Value, na.rm = TRUE),
        dplyr::first(Var) == 'sd_fisherdays' ~ mean(Value, na.rm = TRUE),
        dplyr::first(Var) == 'total_fisherdays' ~ sum(Value, na.rm = TRUE),
        dplyr::first(Var) == 'se_fisherdays' ~ sqrt(sum(Value^2, na.rm = TRUE))
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(State = 'all')

  fisher_days <- dplyr::bind_rows(fisher_days_region, fisher_days_state) |>
    dplyr::select(Time, EPU, State, Var, Var_Group, Value, Units)

  #format diversity
  diversity_combined <- diversity_ma |>
    dplyr::bind_rows(diversity_ne) |>
    dplyr::rename(State = 'com_state', Time = 'year') |>
    dplyr::mutate(
      State = toupper(State),
      EPU = dplyr::case_when(
        State %in% c('ME', 'MA', 'CT', 'RI', 'NH', 'VT') ~ 'NE',
        State %in% c('MD', 'NC', 'NJ', 'NY', 'VA') ~ 'MAB',
        TRUE ~ NA
      ),
      Var = paste0('diversity_', measure)
    )

  diversity_region <- diversity_combined |>
    dplyr::group_by(Time, EPU, Var) |>
    dplyr::summarise(Value = mean(diversity, na.rm = T)) |>
    mutate(State = 'all')

  diversity_state <- diversity_combined |>
    dplyr::group_by(Time, EPU, State, Var) |>
    dplyr::summarise(Value = mean(diversity, na.rm = T))

  diversity <- diversity_region |>
    dplyr::bind_rows(diversity_state) |>
    dplyr::mutate(Var_Group = NA, Units = 'shannon diversity')

  #format port count
  port_count <- port_count_ma |>
    dplyr::bind_rows(port_count_ne) |>
    dplyr::rename(
      Time = 'year',
      Value = 'active_ports',
      Var_Group = 'geargroup'
    ) |>
    dplyr::mutate(
      Var = 'active_ports',
      State = 'all',
      Units = 'count'
    )

  #format port activity
  port_activity_combined <- port_activity_ma |>
    dplyr::bind_rows(port_activity_ne) |>
    dplyr::rename(Var_Group = 'geargroup', State = 'com_state') |>
    dplyr::mutate(
      State = toupper(State),
      EPU = dplyr::case_when(
        State %in% c('ME', 'MA', 'CT', 'RI', 'NH', 'VT') ~ 'NE',
        State %in% c('MD', 'NC', 'NJ', 'NY', 'VA') ~ 'MAB',
        TRUE ~ NA
      )
    )

  port_activity_region <- port_activity_combined |>
    dplyr::group_by(EPU, Var_Group) |>
    dplyr::mutate(n_coms = dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::group_by(EPU, Var_Group, status, n_coms) |>
    dplyr::summarise(n_status = dplyr::n()) |>
    dplyr::mutate(
      port_activity_prop = n_status / n_coms,
      port_activity_count = n_status,
      State = 'all',
      Time = as.numeric(format(Sys.Date(), '%Y'))
    ) |>
    dplyr::rename(Var_Answer = 'status') |>
    tidyr::pivot_longer(
      names_to = 'Var',
      values_to = 'Value',
      cols = c('port_activity_prop', 'port_activity_count')
    ) |>
    dplyr::select(Time, EPU, State, Var, Var_Group, Var_Answer, Value)

  port_activity_state <- port_activity_combined |>
    dplyr::group_by(EPU, State, Var_Group) |>
    dplyr::mutate(n_coms = dplyr::n()) |>
    dplyr::ungroup() |>
    dplyr::group_by(EPU, State, Var_Group, status, n_coms) |>
    dplyr::summarise(n_status = dplyr::n()) |>
    dplyr::mutate(
      port_activity_prop = n_status / n_coms,
      port_activity_count = n_status,
      Time = as.numeric(format(Sys.Date(), '%Y'))
    ) |>
    dplyr::rename(Var_Answer = 'status') |>
    tidyr::pivot_longer(
      names_to = 'Var',
      values_to = 'Value',
      cols = c('port_activity_prop', 'port_activity_count')
    ) |>
    dplyr::select(Time, EPU, State, Var, Var_Group, Var_Answer, Value)

  port_activity <- port_activity_region |>
    dplyr::bind_rows(port_activity_state) |>
    dplyr::mutate(
      Units = dplyr::case_when(
        grepl('_prop', Var) ~ 'proportion',
        grepl('_count', Var) ~ 'count'
      )
    )

  #Format all together

  communities_at_sea <- fisher_days |>
    dplyr::bind_rows(diversity) |>
    dplyr::bind_rows(port_count) |>
    dplyr::bind_rows(port_activity) |>
    dplyr::select(Time, EPU, State, Var, Var_Group, Var_Answer, Value, Units)

  if (save_clean) {
    usethis::use_data(communities_at_sea, overwrite = T)
  } else {
    return(condition)
  }
}
get_communities_at_sea(save_clean = T)
