#' Community Port Landings and Revenue from Wind Energy Areas (WEAs)
#'
#' Data include important fishing communities and the percent landing and revenue from wind energy areas.
#' Data also include social vulnerability scores for the fishing communities.
#'
#' @format Data set contains 1973 rows and 8 columns
#'
#' \itemize{
#'     \item Time: Year
#'     \item EPU: Ecological Production Unit (EPU) where fishing community is located.
#'     \item Var: City and state where the fishing community is located.
#'     \item Var_Opp: Whether the fishing community derives more than 50% of its revenue and landings within the Var_lease area from species managed by the opposite region's council
#'     \item Var_Demo: Demographics status, based on census data
#'     \item Var_Gent: Gentrification status, based on census data
#'     \item Var_Lease: The group of leases
#'     \item Value: Proportion of fishing community revenue from lease area
#'     \item Units: Units
#' }
#'
#' @details
#' More information including processing and indicator derivation steps are available at
#' \url{https://noaa-edab.github.io/tech-doc/wea-fishing-port-landings.html}.
"wind_port"
