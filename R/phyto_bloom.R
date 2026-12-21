#' Phytoplankton Bloom Metrics
#'
#' Data on phytoplankton bloom metrics using OCCCI
#'
#'
#' @format 1743 rows and 6 columns.
#'
#' \itemize{
#'     \item Time: Year
#'     \item Var: Blooms metrics (Start_DOY, Peak_DOY, End_DOY, Duration_days, Num_peaks, Max_CHL, or Integrated_CHL)
#'     \item Var_Season: Season that metrics is calculate over
#'     \item Value: Value of variable.
#'     \item Units: variable units
#'     \item EPU: subarea used
#'
#' }
#'
#' @details More information available at \url{https://noaa-edab.github.io/tech-doc/phyto-bloom.html}
"phyto_bloom"
