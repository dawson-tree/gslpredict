#' Predict the GSL elevation change in a given year using the PCLag model
#'
#' Predict the change in mean elevation in the Great Salt Lake for a given
#' calendar year from the previous year using the PCLag (principal component
#' lag) model developed by Gillies et al. (2011). This model uses the previous
#' year's GSL elevation change and principal components (constructed using
#' yearly mean GSL watershed precipitation and yearly mean sea surface
#' temperature) with various lags to make its predictions. All data is
#' dynamically pulled when the function is ran.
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
pclag_predict <- function(year) {
  # Earliest year you can use is 1943? (1946 would be better)

  # Get a year's GSL change
  gsl_change_t1 <- get_gsl_change_cal(year-1)

  # Get a year's prcp
  prcp_t8 <- get_prcp_cal(year-8)
  prcp_t17 <- get_prcp_cal(year-17)
  prcp_t18 <- get_prcp_cal(year-18)
  prcp_t42 <- get_prcp_cal(year-42)

  # Get a year's sst_change
  sst_change_t8 <- get_sst_water(year-8)
  sst_change_t17 <- get_sst_water(year-17)
  sst_change_t18 <- get_sst_water(year-18)
  sst_change_t42 <- get_sst_water(year-42)

  # Get principal components
  pc1_t8 <- pc1_calculate(sst_change_t8, prcp_t8)
  pc1_t17 <- pc1_calculate(sst_change_t17, prcp_t17)
  pc1_t42 <- pc1_calculate(sst_change_t42, prcp_t42)
  pc2_t18 <- pc2_calculate(sst_change_t18, prcp_t18)

  pclag_calculate(gsl_change_t1,
                  pc1_t8,
                  pc1_t17,
                  pc1_t42,
                  pc2_t18)
}
