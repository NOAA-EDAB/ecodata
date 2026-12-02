# Zooplankton energy submitted by Jerome Pinti

#Get raw
raw.dir <- here::here("data-raw") #input raw


get_zooplankton_energy <- function(save_clean = F) {
  zooplankton_energy <- read.csv(file.path(
    raw.dir,
    "Pinti_GOM-ZCEI - Jerome Pinti.csv"
  )) |>
    dplyr::mutate(Time = lubridate::my(paste(month, year, sep = "-"))) |>
    dplyr::select(-X, -month, -year) |>
    tidyr::pivot_longer(
      cols = c("n_tows", "mean_energy", "sd_energy"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      Units = dplyr::case_when(
        Var == "n_tows" ~ "count",
        Var == "mean_energy" ~ "monthly J per 100 m3",
        Var == "sd_energy" ~ "monthly J per 100 m3"
      ),
      EPU = "GOM"
    )

  if (save_clean) {
    usethis::use_data(zooplankton_energy, overwrite = T)
  } else {
    return(zooplankton_energy)
  }
}
get_zooplankton_energy(save_clean = T)
