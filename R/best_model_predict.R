#' @importFrom forecast Arima forecast
#'
#' @export
best_model_predict <- function(year) {

  # Load data
  prcp_t1_updated <- load_prcp_t1_updated()
  gsl_change_target_updated <- load_gsl_change_target_updated()

  # If somebody enters the year 2026, the lengths need to be 125 for it to work
  prcp_yrs_needed <- year - 1900 - length(prcp_t1_updated)

  if (prcp_yrs_needed > 0) {
    prcp_t1_updated <- update_prcp_t1_updated(prcp_t1_updated,
                                              year,
                                              prcp_yrs_needed)
  }

  gsl_yrs_needed <- year - 1901 - length(prcp_t1_updated)

  if (gsl_yrs_needed > 0) {
    gsl_change_target_updated <- update_gsl_change_target_updated(
      gsl_change_target_updated, year, gsl_yrs_needed
      )
  }

  n_rows <- nrow(prcp_t1_updated)

  updated_gsl_n <- length(gsl_change_target_updated) -
    length(gsl_change_target_original)
  prcp_t1_ids <- (n_rows - updated_gsl_n):(n_rows - 1)

  best_model_updated <- forecast::Arima(tail(gsl_change_target_updated,
                                             updated_gsl_n),
                                        model = best_model,
                                        xreg = prcp_t1_updated[prcp_t1_ids,,
                                                               drop = FALSE])

  pred_forecast <- forecast::forecast(best_model_updated, h = 1,
                                      xreg = prcp_t1_updated[n_rows,,
                                                             drop = FALSE])

  pred <- as.numeric(pred_forecast$mean)
  pred

}
