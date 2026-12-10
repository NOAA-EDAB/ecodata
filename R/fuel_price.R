#' Diesel Fuel Prices
#'
#' Data include diesel fuel prices based on Legacy No. 2 Diesel (1986-2006) and Ultra-Low Sulfur Diesel (2006-present).
#' The two data sources for diesel fuel prices (Legacy and Sulfur) do not overlap in time and are considered as one time-series for this indicator.
#'
#' @format 485 rows and 5 columns.
#'
#' \itemize{
#'     \item Time: Year, month, and day of average diesel price (always 1st day of month).
#'     \item Var: Average monthly diesel fuel prices. Years 1986-2006 are based on Legacy No. 2 Diesel, and years 2006-present are based on Ultra-Low Sulfur Diesel.
#'     \item Value: Value of variable.
#'     \item Units: Units of variable in $USD.
#'     \item EPU: Shelfwide indicator
#'
#' }
#'
#' @details Methods used to calculate data are available at .
"fuel_price"
