# Wind Port Revenue and Social Indicators

raw.dir <- here::here("data-raw")

#### Angela Silva
wind_port_csv <- "ecodata_wind_port_2026-11-24 - Abigail Tyrell - NOAA Federal.csv"

get_wind_port_ts <- function(save_clean = F) {
  # import data
  wind_port_ts <- read.csv(file.path(raw.dir, wind_port_csv)) |>
    tibble::as_tibble() |>
    dplyr::rename(Time = YEAR, City_State = PORT_STATE) |>
    dplyr::mutate(
      EPU = dplyr::case_when(
        region == "MidAtlantic" ~ "MAB",
        region == "NewEngland" ~ "NE"
      )
    ) |>
    dplyr::rename(
      Var_opp = opp_region,
      Var_demo = Demographics,
      Var_gent = Gent,
      Var_lease = lease_status,
      Value = percent
    ) |>
    dplyr::select(
      Time,
      EPU,
      City_State,
      Var_opp,
      Var_demo,
      Var_gent,
      Var_lease,
      Value
    )

  if (save_clean) {
    usethis::use_data(wind_port_ts, overwrite = T)
  } else {
    return(wind_port_ts)
  }
}
get_wind_port_ts(save_clean = T)
