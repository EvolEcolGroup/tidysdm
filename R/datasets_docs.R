#' Coordinates of presences for Iberian emerald lizard
#'
#' Coordinates for presences of *Lacerta schreiberi*. The variables are as
#' follows:
#'
#' @format A `tibble` with 1,268 rows and 3 variables:
#' \describe{
#'   \item{ID}{ids from GBIF}
#'   \item{latitude}{latitudes in degrees}
#'   \item{longitude}{longitudes in degrees}
#' }
"lacerta"

#' Coordinates of radiocarbon dates for horses
#'
#' Coordinates for presences of horses from 22k to 8k YBP.
#'
#' @format A `tibble` with 788 rows and 3 variables:
#' \describe{
#'   \item{latitude}{latitudes in degrees}
#'   \item{longitude}{longitudes in degrees}
#'   \item{time_bp}{time in years before present, as negative numbers (e.g.
#'     -14000 for 14,000 years ago), as in `pastclim`}
#' }
"horses"

#' A simple ensemble for the lacerta data
#'
#' Ensemble SDM for *Lacerta schreiberi*, as generated in the vignette.
#'
#' @format A [`simple_ensemble`] object
"lacerta_ensemble"

#' A repeat ensemble for the lacerta data
#'
#' Ensemble SDM for *Lacerta schreiberi*, as generated in the vignette.
#'
#' @format A [`repeat_ensemble`] object
"lacerta_rep_ens"

#' Coordinates of presences for lacertidae in the Iberian peninsula
#'
#' Coordinates for presences of lacertidae, used as background for the
#' [`lacerta`] dataset. The variables are as follows:
#'
#' @format A `tibble` with 34,677 rows and 3 variables:
#' \describe{
#'   \item{ID}{ids from GBIF}
#'   \item{latitude}{latitudes in degrees}
#'   \item{longitude}{longitudes in degrees}
#' }
"lacertidae_background"
