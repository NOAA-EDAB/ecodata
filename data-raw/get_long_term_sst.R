#process ERSST long-term SST data

library(dplyr)
library(tidyr)

raw.dir <- here::here("data-raw")

get_long_term_sst <- function(save_clean = F) {
  long_term_sst <- read.csv(file.path(raw.dir, "annual_ersst.csv")) %>%
    dplyr::rename(Time = year, Value = mean) %>%
    dplyr::mutate(Var = "long-term sst", EPU = "All", Units = "degreesC") %>%
    tibble::as_tibble() |>
    # As of December 2026, ERSST v5 (the source data for this indicator) is missing October 1902 data.
    # The data mutation below patches the dataset with the last complete 1902 value.
    # If ERSST restores the October 1902 data or a valid reason for its removal is discovered, the code
    # below should be removed.
    dplyr::mutate(Value = ifelse(Time == 1902, 10.9, Value))

  if (save_clean) {
    usethis::use_data(long_term_sst, overwrite = T)
  } else {
    return(long_term_sst)
  }
}
get_long_term_sst(save_clean = T)
