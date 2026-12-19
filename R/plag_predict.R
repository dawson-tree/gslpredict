#' Predict the GSL elevation change in a given year using the PLag model
#'
#' Predict the change in mean elevation in the Great Salt Lake for a given
#' calendar year from the previous year using the PLag (precipitation lag) model
#' developed by Gillies et al. (2011). This model uses the previous year's GSL
#' elevation change and yearly mean GSL watershed precipitation with various
#' lags to make its predictions. All data is dynamically pulled when the
#' function is ran.
#'
#' @param year Year to predict GSL elevation change for.
#'
#' @return Predicted elevation change in feet.
#'
#' @references
#' Gillies, R. R., Chung, O.-Y., Wang, S.-Y., & Kokoszka, P. (2011).
#' Incorporation of pacific SSTs in a time series model toward a longer-term
#' forecast for the Great Salt Lake Elevation. *Journal of Hydrometeorology*,
#' 12(3), 474–-480.
#' \doi{10.1175/2010jhm1352.1}
#'
#' @export
plag_predict <- function(year) {

  # Get a year's GSL change
  gsl_change_t1 <- get_gsl_change_cal(year-1)

  # Get a year's prcp
  prcp_t8 <- get_prcp_cal(year-8)
  prcp_t11 <- get_prcp_cal(year-11)
  prcp_t17 <- get_prcp_cal(year-17)
  prcp_t42 <- get_prcp_cal(year-42)

  # Calculate the predicted GSL change
  plag_calculate(gsl_change_t1,
                 prcp_t8,
                 prcp_t11,
                 prcp_t17,
                 prcp_t42)

}

