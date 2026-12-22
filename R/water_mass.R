#' Modeled water masses
#'
#' Data include spatial coverage and stability of water masses based on modeled water mass classification
#'
#' @format 8964 rows and 6 columns.
#'
#' \itemize{
#'     \item Value: Value of variable \code{Var}.
#'     \item Units: Units of variable \code{Var}.
#'     \item Time: First day of month or year
#'     \item EPU: Ecological Production Unit (EPU)
#'     \item Var: water mass metrics: perecent coverage by water mass, percent of EPU in dominant water mass, and mean number of water masses in EPU
#'     \item Var_Group: water mass name for percent coverage
#' }
#'
#' @details Methods used to calculate data are available at \url{https://noaa-edab.github.io/tech-doc/water_mass.html}.
"water_mass"
