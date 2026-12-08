######### Data

spec_df <- data.frame(prcp_t9 = lagged_data("prcp", 9),
                      prcp_t27 = lagged_data("prcp", 27),
                      prcp_t36 = lagged_data("prcp", 36),
                      sst_t9 = lagged_data("sst", 9),
                      sst_t30 = lagged_data("sst", 30),
                      sst_t35 = lagged_data("sst", 35),
                      sst_t43 = lagged_data("sst", 43),
                      gsl_change_target = lagged_data("gsl_change", 0))

spec_data <- data_split(spec_df)

######## Model

spec_arima <- Arima(spec_data$train_y,
                    order = c(2, 0, 2),
                    xreg = spec_data$train_x)
summary(spec_arima)

plot_test(spec_arima,
          spec_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Spectral Coherence-Based ARIMA Model")

spec_forecast <- forecast_arima(spec_arima,
                                spec_data)

forecast_rmse(spec_forecast)
