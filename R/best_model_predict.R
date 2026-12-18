
best_model_predict <- function(year) {

  # Load data


  # If somebody enters the year 2026, the lengths need to be 125 for it to work
  prcp_yrs_needed <- year - 1900 - length(prcp_t1_updated)

  if (prcp_yrs_needed > 0) {
    prcp_t1_updated_temp <- prcp_t1_updated
    # prcp isn't long enough
    for (i in seq_len(prcp_yrs_needed)) {
      new_prcp <- get_prcp_water(year - i)
      names(new_prcp,
            paste0(year - i - 2, "/", year - i - 1)
            )
      prcp_t1_updated_temp <- c(prcp_t1_updated_temp, new_prcp)
    }
    prcp_t1_updated <- prcp_t1_updated_temp
    usethis::use_data(prcp_t1_updated, overwrite = TRUE)
  }

  gsl_yrs_needed <- year - 1901 - length(prcp_t1_updated)

  if (gsl_yrs_needed > 0) {
    gsl_change_target_updated_temp <- gsl_change_target_updated
    # gsl isn't long enough
    for (i in seq_len(gsl_yrs_needed)) {
      new_gsl_change <- get_gsl_change_water(year - i)
      gsl_change_target_updated_temp <- c(gsl_change_target_updated_temp,
                                          new_gsl_change)
    }
    gsl_change_target_updated <- gsl_change_target_updated_temp
    usethis::use_data(gsl_change_target_updated, overwrite = TRUE)
  }

  # prcp_t1 <- as.matrix(prcp_historic_water[-c(124, 125, 126)][-length(prcp_historic_water)])
  # gsl_change_target <- gsl_change_historic_water[-c(125, 126)][-1]
  n_rows <- nrow(prcp_t1_updated)


  best_model_updated <- Arima(tail(gsl_change_target_updated, 2), # aqui,
                              model = best_model,
                              xreg = prcp_t1_updated[, ncol - :ncol(mat), drop = FALSE])
  all_fitted <- fitted(validation_filter)
  pred <- tail(all_fitted, 1)
  pred

}




# spec_df <- data.frame(prcp_t1 = lagged_data("prcp_water", 1),
#                       prcp_t7 = lagged_data("prcp_water", 7),
#                       prcp_t18 = lagged_data("prcp_water", 18),
#                       prcp_t28 = lagged_data("prcp_water", 28),
#                       prcp_t35 = lagged_data("prcp_water", 35),
#                       gsl_change_target = lagged_data("gsl_change_water", 0))
#
# data <- data_split(spec_df)
#
# ######## Spectral Coherence-Based ARIMA Model
#
# arima_model <- Arima(spec_data$train_y,
#                     order = c(1, 0, 1),
#                     xreg = data$train_x)
# validation_filter <- Arima(data$full_y,
#                            model = arima_model,
#                            xreg = data$full_x)
# all_fitted <- fitted(validation_filter)
# test_pred_y <- tail(all_fitted, length(data$test_y))
# test_pred_y
# test_rmse <- rmse(spec_data$test_y,
#                   test_pred_y)
# test_rmse
#
# plot_test(spec_arima,
#           spec_data,
#           title = "Actual vs Predicted GSL Elevation Change by Year - Spectral Coherence-Based ARIMA Model")
#
# spec_forecast <- forecast_arima(spec_arima,
#                                 spec_data)
#
# forecast_rmse <- forecast_rmse(spec_forecast)
# forecast_rmse
