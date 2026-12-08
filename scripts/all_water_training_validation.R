library(forecast)
devtools::load_all(".")


########### PLag Data

plag_df <- data.frame(gsl_change_t1 = lagged_data("gsl_change_water", 1),
                      prcp_t8 = lagged_data("prcp_water", 8),
                      prcp_t11 = lagged_data("prcp_water", 11),
                      prcp_t17 = lagged_data("prcp_water", 17),
                      prcp_t42 = lagged_data("prcp_water", 42),
                      gsl_change_target = lagged_data("gsl_change_water", 0))

plag_data <- data_split(plag_df)


########### PLag Model

in_sample_pred <- plag_calculate(plag_data$train_x[,'gsl_change_t1'],
                                 plag_data$train_x[,'prcp_t8'],
                                 plag_data$train_x[,'prcp_t11'],
                                 plag_data$train_x[,'prcp_t17'],
                                 plag_data$train_x[,'prcp_t42'])

train_rmse <- sqrt(mean((plag_data$train_y - in_sample_pred)^2))
train_rmse

plag_pred <- plag_calculate(plag_data$test_x[,'gsl_change_t1'],
                            plag_data$test_x[,'prcp_t8'],
                            plag_data$test_x[,'prcp_t11'],
                            plag_data$test_x[,'prcp_t17'],
                            plag_data$test_x[,'prcp_t42'])

test_rmse <- sqrt(mean((plag_data$test_y - plag_pred)^2))
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, plag_data$test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - PLag Model")
lines(test_years, plag_pred, lty = 2, add = TRUE)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted using PLag (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))


plag_forecast_rmse <- lapply(1:11, function(start_i) {
  end_i <- start_i + 7

  gsl_change_t1_pred <- plag_data$test_x[,'gsl_change_t1'][start_i]
  forecast_8 <- vector(mode = "numeric", length = 8)
  for (i in 1:8) {
    forecast_8[i] <- plag_calculate(gsl_change_t1_pred,
                                    plag_data$test_x[,'prcp_t8'][i],
                                    plag_data$test_x[,'prcp_t11'][i],
                                    plag_data$test_x[,'prcp_t17'][i],
                                    plag_data$test_x[,'prcp_t42'][i])
    gsl_change_t1_current <- forecast_8[i]
  }

  sqrt(mean((plag_data$test_y[start_i:end_i] - forecast_8)^2))
}) |>
  unlist() |>
  mean()
plag_forecast_rmse


########### PCLag Data

pc1_t8 <- pc1_calculate(lagged_data("sst_water", 8), lagged_data("prcp_water", 8))
pc1_t17 <- pc1_calculate(lagged_data("sst_water", 17), lagged_data("prcp_water", 17))
pc1_t42 <- pc1_calculate(lagged_data("sst_water", 42), lagged_data("prcp_water", 42))
pc2_t18 <- pc2_calculate(lagged_data("sst_water", 18), lagged_data("prcp_water", 18))

pclag_df <- data.frame(gsl_change_t1 = lagged_data("gsl_change_water", 1),
                       pc1_t8 = pc1_calculate(lagged_data("sst_water", 8),
                                              lagged_data("prcp_water", 8)),
                       pc1_t17 = pc1_calculate(lagged_data("sst_water", 17),
                                               lagged_data("prcp_water", 17)),
                       pc1_t42 = pc1_calculate(lagged_data("sst_water", 42),
                                               lagged_data("prcp_water", 42)),
                       pc2_t18 = pc2_calculate(lagged_data("sst_water", 18),
                                               lagged_data("prcp_water", 18)),
                       gsl_change_target = lagged_data("gsl_change_water", 0))

pclag_data <- data_split(pclag_df)


############# PCLag Model

in_sample_pred <- pclag_calculate(pclag_data$train_x[,'gsl_change_t1'],
                                  pclag_data$train_x[,'pc1_t8'],
                                  pclag_data$train_x[,'pc1_t17'],
                                  pclag_data$train_x[,'pc1_t42'],
                                  pclag_data$train_x[,'pc2_t18'])

train_rmse <- sqrt(mean((pclag_data$train_y - in_sample_pred)^2))
train_rmse

pclag_pred <- pclag_calculate(pclag_data$test_x[,'gsl_change_t1'],
                              pclag_data$test_x[,'pc1_t8'],
                              pclag_data$test_x[,'pc1_t17'],
                              pclag_data$test_x[,'pc1_t42'],
                              pclag_data$test_x[,'pc2_t18'])

test_rmse <- sqrt(mean((pclag_data$test_y - pclag_pred)^2))
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, pclag_data$test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - PCLag Model")
lines(test_years, pclag_pred, lty = 2, add = TRUE)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted using PCLag (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

pclag_forecast_rmse <- lapply(1:11, function(start_i) {
  end_i <- start_i + 7

  gsl_change_t1_pred <- pclag_data$test_x[,'gsl_change_t1'][start_i]
  forecast_8 <- vector(mode = "numeric", length = 8)
  for (i in 1:8) {
    forecast_8[i] <- pclag_calculate(gsl_change_t1_pred,
                                     pclag_data$test_x[,'pc1_t8'][i],
                                     pclag_data$test_x[,'pc1_t17'][i],
                                     pclag_data$test_x[,'pc1_t42'][i],
                                     pclag_data$test_x[,'pc2_t18'][i])
    gsl_change_t1_current <- forecast_8[i]
  }

  sqrt(mean((pclag_data$test_y[start_i:end_i] - forecast_8)^2))
}) |>
  unlist() |>
  mean()
pclag_forecast_rmse
