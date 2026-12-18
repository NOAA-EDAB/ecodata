# Wind Port Revenue and Social Indicators

raw.dir <- here::here("data-raw")

#### Angela Silva
wind_port_csv <- "ecodata_wind_port_2026-11-24 - Abigail Tyrell - NOAA Federal.csv"

get_wind_port <- function(save_clean = F) {
  # import data
  wind_port <- read.csv(file.path(raw.dir, wind_port_csv)) |>
    tibble::as_tibble() |>
    dplyr::rename(Time = YEAR, Var = PORT_STATE) |>
    dplyr::mutate(
      EPU = dplyr::case_when(
        region == "MidAtlantic" ~ "MAB",
        region == "NewEngland" ~ "NE"
      ),
      Units = "proportion of fishing revenue from lease areas",
      Demographics = dplyr::case_when(Demographics == 1 ~ TRUE, TRUE ~ FALSE),
      Gent = dplyr::case_when(Gent == 1 ~ TRUE, TRUE ~ FALSE),
    ) |>
    dplyr::rename(
      Var_Opp = opp_region,
      Var_Demo = Demographics,
      Var_Gent = Gent,
      Var_Lease = lease_status,
      Value = percent
    ) |>
    dplyr::select(
      Time,
      EPU,
      Var,
      Var_Opp,
      Var_Demo,
      Var_Gent,
      Var_Lease,
      Value,
      Units
    )

  if (save_clean) {
    usethis::use_data(wind_port, overwrite = T)
  } else {
    return(wind_port)
  }
}
get_wind_port(save_clean = T)
