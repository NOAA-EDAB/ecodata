#### Cetacean Acoustic Presence Indicator

library(dplyr)
library(tidyr)

# Set directory
raw.dir <- here::here("data-raw")

# Define input files
# cetacean_acoustic_csv <- "VanHoeck_cetacean_acoustic_presence_all_sp_dataframe - Rebecca Vanhoeck - NOAA Federal.csv"
cetacean_acoustic_csv <- "CetaceanPAMData4plot.csv"

get_cetacean_acoustic <- function(save_clean = F) {
  cetacean_acoustic <- read.csv(file.path(raw.dir, cetacean_acoustic_csv)) |>
    dplyr::select(-X, -sound_source_name) |>
    dplyr::rename(
      Time = date,
      EPU = region,
      Var = sound_source_code,
      Value = presence
    ) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(cetacean_acoustic, overwrite = T)
  } else {
    return(cetacean_acoustic)
  }
}
get_cetacean_acoustic(save_clean = T)
