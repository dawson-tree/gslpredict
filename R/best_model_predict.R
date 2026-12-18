
#' best_model_predict <- function(year) {
#'
#'   # Get a year's GSL change
#'   gsl_change_t1 <- get_gsl_change(year-1)
#'
#'   # Get a year's prcp
#'   prcp_t8 <- get_prcp(year-8)
#'   prcp_t17 <- get_prcp(year-17)
#'   prcp_t18 <- get_prcp(year-18)
#'   prcp_t42 <- get_prcp(year-42)
#'
#'   # Get a year's sst_change
#'   sst_change_t8 <- get_sst_change(year-8)
#'   sst_change_t17 <- get_sst_change(year-17)
#'   sst_change_t18 <- get_sst_change(year-18)
#'   sst_change_t42 <- get_sst_change(year-42)
#'
#'   # Get principal components
#'   pc1_t8 <- pc1_calculate(sst_change_t8, prcp_t8)
#'   pc1_t17 <- pc1_calculate(sst_change_t17, prcp_t17)
#'   pc1_t42 <- pc1_calculate(sst_change_t42, prcp_t42)
#'   pc2_t18 <- pc2_calculate(sst_change_t18, prcp_t18)
#'
#'   pclag_calculate(gsl_change_t1,
#'                   pc1_t8,
#'                   pc1_t17,
#'                   pc1_t42,
#'                   pc2_t18)
#' }
#'
#'
#'
#'
#' spec_df <- data.frame(prcp_t1 = lagged_data("prcp_water", 1),
#'                       prcp_t7 = lagged_data("prcp_water", 7),
#'                       prcp_t18 = lagged_data("prcp_water", 18),
#'                       prcp_t28 = lagged_data("prcp_water", 28),
#'                       prcp_t35 = lagged_data("prcp_water", 35),
#'                       gsl_change_target = lagged_data("gsl_change_water", 0))
#'
#' spec_data <- data_split(spec_df)
#'
#' ######## Spectral Coherence-Based ARIMA Model
#'
#' spec_arima <- Arima(spec_data$train_y,
#'                     order = c(1, 0, 1),
#'                     xreg = spec_data$train_x)
#' summary(spec_arima)
#' train_rmse <- accuracy(spec_arima)[,'RMSE']
#' train_rmse
#'
#' test_pred_y <- predict_arima(spec_arima, spec_data)
#' test_rmse <- rmse(spec_data$test_y,
#'                   test_pred_y)
#' test_rmse
#'
#' plot_test(spec_arima,
#'           spec_data,
#'           title = "Actual vs Predicted GSL Elevation Change by Year - Spectral Coherence-Based ARIMA Model")
#'
#' spec_forecast <- forecast_arima(spec_arima,
#'                                 spec_data)
#'
#' forecast_rmse <- forecast_rmse(spec_forecast)
#' forecast_rmse
