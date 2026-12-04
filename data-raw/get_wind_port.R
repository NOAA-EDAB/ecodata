# Wind Port Revenue and Social Indicators

library(tidyverse)
library(readxl)
library(stringr)
library(readr)

raw.dir <- here::here("data-raw")

#### Angela Silva
wind_port_csv <- "old_format_all_data_2026-11-24 - Abigail Tyrell - NOAA Federal.csv"

get_wind_port <- function(save_clean = F) {
  # import data
  wind_port <- read.csv(file.path(raw.dir, wind_port_csv)) |>
    tidyr::separate_wider_delim(
      PORT_STATE,
      delim = ", ",
      names = c("City", "State")
    ) |>
    dplyr::mutate(
      perc_MAX = perc_MAX * 100,
      perc_MIN = perc_MIN * 100,
      perc_AVG = perc_AVG * 100,
      total_rev = 100 - perc_MIN - perc_MAX
    ) |>
    dplyr::rename(Gentrification = Gent, MaxVal = WEA_MAX) |>
    dplyr::mutate(
      EPU = dplyr::case_when(
        region == "MidAtlantic" ~ "MAB",
        region == "NewEngland" ~ "NE"
      )
    ) |>
    dplyr::select(
      State,
      City,
      EPU,
      perc_MIN,
      perc_AVG,
      perc_MAX,
      Demographics,
      Gentrification,
      MaxVal,
      lease_status
    ) |>
    dplyr::mutate(
      lease_status = dplyr::recode(
        lease_status,
        "Active leases" = "Leases, construction in progress or complete",
        "Non-active leases" = "Leases, construction not in progress"
      )
    ) |>
    tidyr::pivot_longer(
      cols = c(
        "perc_MIN",
        "perc_MAX",
        "perc_AVG",
        "Gentrification",
        "MaxVal",
        "Demographics"
      ),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite(col = "Var", Var, lease_status, sep = "-") |>
    dplyr::arrange(State)

  wind_port <- distinct(wind_port)

  if (save_clean) {
    usethis::use_data(wind_port, overwrite = T)
  } else {
    return(wind_port)
  }
}
get_wind_port(save_clean = T)
