#' GOM Zooplankton Energy Content
#'
#' These data are a time series of zooplankton energy content in the Gulf of Maine.
#'
#' @format These data contain 1488 rows and 5 columns.
#'
#' \itemize{
#'     \item Var: Specifies the variable: n_tows (number of tows), mean_energy (mean energy content), and sd_energy (standard deviation of energy measurement)
#'     \item Value: Value of variable \code{Var}.
#'     \item Units: Units of variable \code{Var}.
#'     \item Time: Time step of \code{Var}. Times are monthly; disregard day value.
#'     \item EPU: Ecological Production Unit (EPU) where sampling occurred (GOM only).
#' }
#'
#' @details Methods used to calculate this indicator are available at \url{https://noaa-edab.github.io/tech-doc/}.
#'
"zooplankton_energy"
