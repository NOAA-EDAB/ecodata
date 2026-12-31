## Highly Migratory Species (HMS) Recreational Effort

### Documentation https://noaa-edab.github.io/tech-doc/hmsreceff.html

library(dplyr)
library(tidyr)

raw.dir <- here::here("data-raw")
hms_rec_effort_xlsx <- "SOE_2027_rec HMS effort_Raza - Aiman Raza - NOAA Affiliate.xlsx"

get_hms_rec_effort <- function(save_clean = F) {
  hms_rec_effort <- readxl::read_excel(file.path(
    raw.dir,
    hms_rec_effort_xlsx
  )) |>
    tidyr::pivot_longer(
      cols = c("Mid-Atlantic", "New England"),
      names_to = "Region",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      Time = Year,
      Var = "HMS Recreational Effort",
      EPU = dplyr::if_else(Region == "Mid-Atlantic", "MA", "NE"),
      Units = "Vessel Trips (# of trips)"
    ) |>
    dplyr::select(Time, Var, Value, EPU, Units) |>
    dplyr::arrange(EPU, Time)
  
  if (save_clean) {
    usethis::use_data(hms_rec_effort, overwrite = T)
  } else {
    return(hms_rec_effort)
  }
}
get_hms_rec_effort(save_clean = T)