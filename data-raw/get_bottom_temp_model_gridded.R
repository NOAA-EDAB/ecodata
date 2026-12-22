## Annual Bottom Temp Gridded
## Seasonal values from duPontavice gridded model

library(dplyr)
library(tidyr)

btsg_csv <- "GLORYS_bottom_temp_model_gridded_1993_2026.csv"

get_bottom_temp_model_gridded <- function(save_clean = F) {
  bottom_temp_model_gridded <- read.csv(file.path(raw.dir, btsg_csv))

  bottom_temp_model_gridded <- tibble::as_tibble(bottom_temp_model_gridded)

  if (save_clean) {
    usethis::use_data(bottom_temp_model_gridded, overwrite = T)
  } else {
    return(bottom_temp_model_gridded)
  }
}
get_bottom_temp_model_gridded(save_clean = T)
