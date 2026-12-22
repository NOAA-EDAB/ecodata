#workflow to create phyto_bloom metrics

# Define input path
raw.dir <- here::here("data-raw")
phyto_bloom_file <- "D7-OCCCI-PHYTOBLOOMS-EVENTS-NES_EPU_NOESTUARIES-EXTRACTED_DATA.csv"

get_phyto_bloom <- function(save_clean = F) {
  # Read in original Crew Survey data file
  phyto_bloom_raw <- read.csv(
    file.path(raw.dir, phyto_bloom_file),
    header = T,
    skip = 57
  ) |>
    dplyr::rename(Time = 'Year', EPU = 'subarea', Var_Season = 'Season')

  phyto_bloom_stats <- phyto_bloom_raw |>
    dplyr::select(
      Time,
      EPU,
      Var_Season,
      Start_DOY,
      Peak_DOY,
      End_DOY,
      Duration_Days,
      Max_CHL,
      Integrated_CHL
    ) |>
    tidyr::pivot_longer(
      Start_DOY:Integrated_CHL,
      names_to = 'Var',
      values_to = 'Value'
    ) |>
    dplyr::group_by(Time, EPU, Var_Season, Var) |>
    dplyr::summarise(
      Value = if (all(is.na(Value))) {
        NA_real_
      } else {
        dplyr::case_match(
          dplyr::first(Var),
          "Start_DOY" ~ min(Value, na.rm = T),
          "End_DOY" ~ max(Value, na.rm = T),
          "Max_CHL" ~ max(Value, na.rm = T),
          "Duration_Days" ~ sum(Value, na.rm = T),
          "Peak_DOY" ~ mean(Value, na.rm = T),
          .default = mean(Value, na.rm = T)
        )
      },
      .groups = 'drop'
    ) |>
    dplyr::mutate(
      Units = dplyr::case_when(
        grepl("DOY", Var) ~ 'day of year',
        grepl("Duration", Var) ~ 'days',
        grepl('CHL', Var) ~ 'mg/m^3'
      )
    )

  phyto_bloom_count <- phyto_bloom_raw |>
    dplyr::group_by(Time, EPU, Var_Season) |>
    dplyr::summarise(Value = dplyr::n(), .groups = 'drop') |>
    dplyr::mutate(Var = 'Bloom_Count', Units = 'number of blooms')

  phyto_bloom <- phyto_bloom_stats |>
    dplyr::bind_rows(phyto_bloom_count) |>
    tidyr::complete(
      Time = tidyr::full_seq(Time, 1),
      EPU,
      Var_Season,
      tidyr::nesting(Var, Units)
    ) |>
    dplyr::mutate(
      Value = dplyr::case_when(
        is.na(Value) & (Var %in% c('Duration_Days', 'Bloom_Count')) ~ 0,
        TRUE ~ Value
      )
    )

  if (save_clean) {
    usethis::use_data(phyto_bloom, overwrite = T)
  } else {
    return(phyto_bloom)
  }
}
get_phyto_bloom(save_clean = T)
