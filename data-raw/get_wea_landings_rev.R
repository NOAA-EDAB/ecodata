## Landings and Revenue in wind lease areas

library(tidyverse)
library(readxl)
library(stringr)
library(readr)

raw.dir <- here::here("data-raw")

## Doug Christel
wind_rev_xlsx <- "ecodata_wea_landings_rev_2026-10-28 - Abigail Tyrell - NOAA Federal.csv"

get_wea_landings_rev <- function(save_clean = F) {
  # import data
  wea_landings_rev <- read.csv(file.path(raw.dir, wind_rev_xlsx)) |>
    tidyr::pivot_longer(
      cols = c("perc_landings_max", "perc_revenue_max"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      Var = dplyr::recode(
        Var,
        "perc_landings_max" = "perc landings max",
        "perc_revenue_max" = "perc revenue max"
      )
    ) |>
    dplyr::mutate(
      Species = dplyr::recode(
        NEFMC.and.MAFMC.Managed.Species,
        "ATLANTIC HERRING" = "Atlantic Herring",
        "ATLANTIC MACKEREL" = "Atlantic Mackerel",
        "OCEAN QUAHOG" = "Ocean Quahog",
        "LONGFIN SQUID" = "Longfin Squid",
        "LITTLE SKATE" = "Little Skate",
        "SURFCLAM" = "Atlantic Surfclam",
        "SEA SCALLOP" = "Atlantic Sea Scallop",
        "BIG WINTER SKATE" = "Winter Skate",
        "SILVER HAKE" = "Silver Hake",
        "MONKFISH" = "Monkfish",
        "SCUP" = "Scup",
        "DOGFISH SPINY" = "Spiny Dogfish",
        "SUMMER FLOUNDER" = "Summer Flounder",
        "YELLOWTAIL FLOUNDER" = "Yellowtail Flounder",
        "BUTTERFISH" = "Butterfish",
        "RED HAKE" = "Red Hake",
        "BLACK SEA BASS" = "Black Sea Bass",
        "WINTER FLOUNDER" = "Winter Flounder",
        "ILLEX SQUID" = "Illex Squid",
        "COD*" = "Atlantic Cod"
      )
    ) |>
    tidyr::unite(col = "Var", Species, Var, sep = "_") |>
    dplyr::mutate(Time = c("2025")) |>
    dplyr::rename("Jurisdiction" = Council) |>
    dplyr::select(Time, Jurisdiction, Var, Value, Units)

  if (save_clean) {
    usethis::use_data(wea_landings_rev, overwrite = T)
  } else {
    return(wea_landings_rev)
  }
}
get_wea_landings_rev(save_clean = T)
