#' Predict the GSL elevation change in a given year using the current
#' best-performing model for one-year forecasts
#'
#' Predict the change in mean elevation in the Great Salt Lake for a given
#' water year (Aug-July) from the previous year using an AR1 MA1 ARMA model that
#' also incorporates yearly mean GSL watershed precipitation with a one-year
#' lag. Data is only dynamically pulled if needed.
#'
#' @param year Water year (Aug-July) to predict GSL elevation change for,
#' specified using the second calendar year in the water year.
#'
#' @return Predicted elevation change in feet.
#'
#' @importFrom forecast Arima forecast
#'
#' @export
best_model_predict <- function(year) {

  # Load data
  prcp_t1_updated <- load_prcp_t1_updated()
  gsl_change_target_updated <- load_gsl_change_target_updated()

  # If somebody enters the year 2026, the lengths need to be 125 for it to work


  if (length(prcp_t1_updated) < year - 1900) {
    prcp_yrs_needed <- year - 1900 - length(prcp_t1_updated)
    prcp_t1_updated <- update_prcp_t1_updated(prcp_t1_updated,
                                              year,
                                              prcp_yrs_needed)
  }


  if (length(gsl_change_target_updated) < year - 1901) {
    gsl_yrs_needed <- year - 1901 - length(gsl_change_target_updated)
    gsl_change_target_updated <- update_gsl_change_target_updated(
      gsl_change_target_updated, year, gsl_yrs_needed
    )
  }


  pred_prcp_n <- year - 1900

  pred_gsl_n <- year - 1901

  prcp_t1_ids <- 1:(pred_prcp_n - 1)

  best_model_updated <- forecast::Arima(gsl_change_target_updated[1:pred_gsl_n],
                                        model = best_model,
                                        xreg = prcp_t1_updated[prcp_t1_ids,,
                                                               drop = FALSE])

  pred_forecast <- forecast::forecast(best_model_updated, h = 1,
                                      xreg = prcp_t1_updated[pred_prcp_n,,
                                                             drop = FALSE])

  pred <- as.numeric(pred_forecast$mean)
  pred

}
