## Annual Bottom Temp
## Seasonal values from duPontavice gridded model

library(dplyr)
library(tidyr)

raw.dir <- here::here("data-raw")
bt_input <- "GLORYS_bottom_temp_model_anom_1959_2026.csv"
btannual_input <- "GLORYS_bottom_temp_model_annual_1959_2026.csv"
#bottom_temp_mom6_csv <- "BT_m6_gl_2024_soe.csv - Laura Gruenburg - NOAA Federal.csv"

get_bottom_temp_model_anom <- function(save_clean = F) {
  bottom_temp_model_anom <- read.csv(file.path(raw.dir, bt_input)) |>
    dplyr::mutate(
      Var = gsub(
        "Fall_Bottom Temp Anomaly",
        "Bottom Temp Anomaly_Fall",
        Var
      ),
      Var = gsub(
        "Spring_Bottom Temp Anomaly",
        "Bottom Temp Anomaly_Spring",
        Var
      ),
      Var = gsub(
        "Summer_Bottom Temp Anomaly",
        "Bottom Temp Anomaly_Summer",
        Var
      ),
      Var = gsub(
        "Winter_Bottom Temp Anomaly",
        "Bottom Temp Anomaly_Winter",
        Var
      )
    ) |>
    tidyr::unite(col = "Var", Var, Source, sep = "_")

  bottom_temp_model_anom_annual <- read.csv(file.path(
    raw.dir,
    btannual_input
  )) |>
    dplyr::mutate(
      Var = gsub("Annual_Bottom Temp", "Bottom Temp_Annual", Var)
    ) |>
    tidyr::unite(col = "Var", Var, Source, sep = "_")

  bottom_temp_model_anom <- rbind(
    bottom_temp_model_anom,
    bottom_temp_model_anom_annual
  ) |>
    dplyr::arrange(Time, EPU, Var) |>
    dplyr::select(Time, EPU, Var, Value, Units) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(bottom_temp_model_anom, overwrite = T)
  } else {
    return(bottom_temp_model_anom)
  }
}
get_bottom_temp_model_anom(save_clean = T)
