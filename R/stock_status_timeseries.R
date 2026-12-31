#' Managed species stock status
#'
#' Stock status over time for MAFMC and NEFMC managed species in New England and the Mid-Atlantic.
#'
#' @format 3872 rows and 7 columns
#'
#' \itemize{
#'     \item Var_Stock: Stock identifier.
#'     \item Var_Group: Which time series, either "kobe_plot_timeseries" (F/Fmsy and B/Bmsy as reported in all past stock assessments) or "present_perception" (time series of F/Fmsy and B/Bmsy from most recent assessment on StockSmart)
#'     \item Jurisdiction: Management body (MAFMC, NEFMC, or Both).
#'     \item Time: Year
#'     \item Var: Either \code{F.Fmsy}, representing the ratio of fishery mortality to fishery mortality
#'     at maximum sustainable yield (or proxy), or \code{B.Bmsy}, defined as the ratio of estimated stock biomass to
#'     estimated biomass at maximum sustainable yield (or proxy).
#'     \item Value: Value of variable \code{Var}.
#'     \item Units: Units of variable \code{Var}.
#' }
#'
#' @details
#' More information about this data set may be found at \url{https://noaa-edab.github.io/tech-doc}.
#'
"stock_status_timeseries"
