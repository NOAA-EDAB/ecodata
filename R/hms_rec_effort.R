#' Highly Migratory Species (HMS) Recreational Effort
#'
#' Annual number of recreational vessel trips for Highly Migratory Species in the
#' Mid-Atlantic and New England regions, 2010 - 2025.
#'
#' @format 32 rows and 5 columns.
#'
#' \itemize{
#'     \item Time: Year.
#'     \item Var: Variable name (HMS Recreational Effort).
#'     \item Value: Value of variable \code{Var}.
#'     \item EPU: Region where effort occurred (MA = Mid-Atlantic, NE = New England).
#'     \item Units: Units of variable \code{Var}.
#' }
#'
#' @details Data were provided by the Highly Migratory Species group. Effort is
#' measured in vessel trips, so values are not directly comparable to
#' Recreational Effort in \code{recdat}. More information
#' available at \url{https://noaa-edab.github.io/tech-doc/hmsreceff.html}.
"hms_rec_effort"