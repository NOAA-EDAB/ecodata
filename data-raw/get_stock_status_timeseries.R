# Process Bennet indicator; price and volume indicators
raw.dir <- here::here('data-raw')
stock_status_timeseries_input <- "stock_status_timeseries.rds"

get_stock_status_timeseries <- function(save_clean = F) {
  stock_status_timeseries <- readRDS(file.path(
    raw.dir,
    stock_status_timeseries_input
  )) |>
    dplyr::mutate(Units = "ratio")

  if (save_clean) {
    usethis::use_data(stock_status_timeseries, overwrite = T)
  } else {
    return(stock_status_timeseries)
  }
}
get_stock_status_timeseries(save_clean = T)
