library(forecast)
devtools::load_all(".")

rmse_df <- data.frame(train_rmse = vector("numeric", length = 19L),
                      test_rmse = vector("numeric", length = 19L),
                      forecast_rmse = vector("numeric", length = 19L))
test_pred_mat <- matrix(NA, nrow = 16, ncol = 18)

########### PLag Data

model_no <- 1
row.names(rmse_df)[model_no] <- "PLag"

plag_df <- data.frame(gsl_change_t1 = lagged_data("gsl_change_cal", 1),
                      prcp_t8 = lagged_data("prcp_cal", 8),
                      prcp_t11 = lagged_data("prcp_cal", 11),
                      prcp_t17 = lagged_data("prcp_cal", 17),
                      prcp_t42 = lagged_data("prcp_cal", 42),
                      gsl_change_target = lagged_data("gsl_change_cal", 0))

plag_data <- data_split(plag_df)


########### PLag Model

in_sample_pred <- plag_calculate(plag_data$train_x[,'gsl_change_t1'],
                                 plag_data$train_x[,'prcp_t8'],
                                 plag_data$train_x[,'prcp_t11'],
                                 plag_data$train_x[,'prcp_t17'],
                                 plag_data$train_x[,'prcp_t42'])

train_rmse <- sqrt(mean((plag_data$train_y - in_sample_pred)^2))
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

plag_pred <- plag_calculate(plag_data$test_x[,'gsl_change_t1'],
                            plag_data$test_x[,'prcp_t8'],
                            plag_data$test_x[,'prcp_t11'],
                            plag_data$test_x[,'prcp_t17'],
                            plag_data$test_x[,'prcp_t42'])
test_pred_mat[model_no, ] <- plag_pred
test_rmse <- sqrt(mean((plag_data$test_y - plag_pred)^2))
rmse_df$test_rmse[model_no] <- test_rmse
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


forecast_rmse <- lapply(1:11, function(start_i) {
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
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse

########### PCLag Data

model_no <- 2
row.names(rmse_df)[model_no] <- "PCLag"

# pc1_t8 <- pc1_calculate(lagged_data("sst_water", 8), lagged_data("prcp_cal", 8))
# pc1_t17 <- pc1_calculate(lagged_data("sst_water", 17), lagged_data("prcp_cal", 17))
# pc1_t42 <- pc1_calculate(lagged_data("sst_water", 42), lagged_data("prcp_cal", 42))
# pc2_t18 <- pc2_calculate(lagged_data("sst_water", 18), lagged_data("prcp_cal", 18))

pclag_df <- data.frame(gsl_change_t1 = lagged_data("gsl_change_cal", 1),
                       pc1_t8 = pc1_calculate(lagged_data("sst_water", 8),
                                              lagged_data("prcp_cal", 8)),
                       pc1_t17 = pc1_calculate(lagged_data("sst_water", 17),
                                               lagged_data("prcp_cal", 17)),
                       pc1_t42 = pc1_calculate(lagged_data("sst_water", 42),
                                               lagged_data("prcp_cal", 42)),
                       pc2_t18 = pc2_calculate(lagged_data("sst_water", 18),
                                               lagged_data("prcp_cal", 18)),
                       gsl_change_target = lagged_data("gsl_change_cal", 0))

pclag_data <- data_split(pclag_df)


############# PCLag Model

in_sample_pred <- pclag_calculate(pclag_data$train_x[,'gsl_change_t1'],
                                  pclag_data$train_x[,'pc1_t8'],
                                  pclag_data$train_x[,'pc1_t17'],
                                  pclag_data$train_x[,'pc1_t42'],
                                  pclag_data$train_x[,'pc2_t18'])

train_rmse <- sqrt(mean((pclag_data$train_y - in_sample_pred)^2))
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

pclag_pred <- pclag_calculate(pclag_data$test_x[,'gsl_change_t1'],
                              pclag_data$test_x[,'pc1_t8'],
                              pclag_data$test_x[,'pc1_t17'],
                              pclag_data$test_x[,'pc1_t42'],
                              pclag_data$test_x[,'pc2_t18'])

test_pred_mat[model_no, ] <- pclag_pred
test_rmse <- sqrt(mean((pclag_data$test_y - pclag_pred)^2))
rmse_df$test_rmse[model_no] <- test_rmse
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

forecast_rmse <- lapply(1:11, function(start_i) {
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
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


########### PCLag Arima Data

model_no <- 3
row.names(rmse_df)[model_no] <- "PCLag AR1"

pclag_arima_df <- data.frame(pc1_t8 = pc1_calculate(lagged_data("sst_water", 8),
                                                    lagged_data("prcp_cal", 8)),
                             pc1_t17 = pc1_calculate(lagged_data("sst_water", 17),
                                                     lagged_data("prcp_cal", 17)),
                             pc1_t42 = pc1_calculate(lagged_data("sst_water", 42),
                                                     lagged_data("prcp_cal", 42)),
                             pc2_t18 = pc2_calculate(lagged_data("sst_water", 18),
                                                     lagged_data("prcp_cal", 18)),
                             gsl_change_target = lagged_data("gsl_change_cal", 0))

pclag_arima_data <- data_split(pclag_arima_df)

########### PCLag Arima Model

pclag_arima <- Arima(pclag_arima_data$train_y,
                     order = c(1, 0, 0),
                     xreg = pclag_arima_data$train_x)
train_rmse <- accuracy(pclag_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(pclag_arima, pclag_arima_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(pclag_arima_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(pclag_arima,
          pclag_arima_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - PC ARIMA Model")

pclag_arima_forecast <- forecast_arima(pclag_arima,
                                       pclag_arima_data)

forecast_rmse <- forecast_rmse(pclag_arima_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse

######### ARIMA Only Data

full_y <- lagged_data("gsl_change_cal", 0)
train_y <- full_y[1:65]
test_y <- full_y[66:83]

######## Arima Only Model (AR1)

model_no <- 4
row.names(rmse_df)[model_no] <- "AR1 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 0))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######## Arima Only Model (AR1 MA1)

model_no <- 5
row.names(rmse_df)[model_no] <- "AR1 MA1 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 1))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######## Arima Only Model (AR1 MA2)

model_no <- 6
row.names(rmse_df)[model_no] <- "AR1 MA2 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 2))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######## Arima Only Model (AR1 MA13)

model_no <- 7
row.names(rmse_df)[model_no] <- "AR1 MA13 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 13))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######## Arima Only Model (AR1 MA7)

model_no <- 8
row.names(rmse_df)[model_no] <- "AR1 MA7 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 7))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######## Arima Only Model (AR1 MA7)

model_no <- 9
row.names(rmse_df)[model_no] <- "AR1 MA20 Only"

arima_only_arima <- Arima(train_y,
                          order = c(1, 0, 20))
summary(arima_only_arima)
train_rmse <- accuracy(arima_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse


validation_filter <- Arima(full_y,
                           model = arima_only_arima)
all_fitted <- fitted(validation_filter)
test_pred_y <- tail(all_fitted, length(test_y))
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

test_years <- seq(from = 2008, length.out = 18)

plot(test_years, test_y, type = "l", ylim = c(-5.25, 4.25),
     xlab = "Year",
     ylab = "GSL Elevation Change",
     main = "Actual vs Predicted GSL Elevation Change by Year - ARIMA Only Model")
lines(test_years, test_pred_y, lty = 2)
legend("bottomleft",
       legend = c("Actual", paste0("Predicted (RMSE: ",
                                   round(test_rmse, 3),
                                   ")")),
       lty = c(1, 2))

n_years <- 8

arima_only_forecast <- lapply(1:11, function(start_i) {
  end_i <- start_i + n_years - 1

  current_train_y <- c(train_y, test_y[seq_len(start_i - 1)])

  # Refit the model to the expanded data USING THE FROZEN COEFFICIENTS from spec_arima
  current_model <- Arima(current_train_y,
                         model = arima_only_arima)

  # Forecast the n_years-step window ahead using the correct test xreg slice
  forecast_n <- forecast(current_model, h = n_years)
  predicted <- as.numeric(forecast_n$mean)

  data.frame(
    forecast = start_i,
    test_year = (start_i:end_i) + 2007,
    forecast_idx = 1:n_years,
    actual = test_y[start_i:end_i],
    predicted = predicted,
    error = test_y[start_i:end_i] - predicted,
    abs_error = abs(test_y[start_i:end_i] - predicted)
  )
})

forecast_rmse <- forecast_rmse(arima_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Spectral Coherence-Based ARIMA Data

model_no <- 10
row.names(rmse_df)[model_no] <- "Spectral Coherence AR1 MA1"

spec_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                      prcp_t27 = lagged_data("prcp_cal", 27),
                      prcp_t37 = lagged_data("prcp_cal", 37),
                      sst_t9 = lagged_data("sst_water", 9),
                      sst_t30 = lagged_data("sst_water", 30),
                      sst_t35 = lagged_data("sst_water", 35),
                      sst_t43 = lagged_data("sst_water", 43),
                      gsl_change_target = lagged_data("gsl_change_cal", 0))

spec_data <- data_split(spec_df)

######## Spectral Coherence-Based ARIMA Model

spec_arima <- Arima(spec_data$train_y,
                    order = c(1, 0, 1),
                    xreg = spec_data$train_x)
summary(spec_arima)
train_rmse <- accuracy(spec_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(spec_arima, spec_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(spec_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(spec_arima,
          spec_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Spectral Coherence-Based ARIMA Model")

spec_forecast <- forecast_arima(spec_arima,
                                spec_data)

forecast_rmse <- forecast_rmse(spec_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Spectral Coherence-Based ARIMA Data - Precipitation Only

model_no <- 11
row.names(rmse_df)[model_no] <- "Spectral Coherence AR1 MA1 - Prcp Only"

spec_prcp_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                           prcp_t27 = lagged_data("prcp_cal", 27),
                           prcp_t37 = lagged_data("prcp_cal", 37),
                           gsl_change_target = lagged_data("gsl_change_cal", 0))

spec_prcp_data <- data_split(spec_prcp_df)

######## Spectral Coherence-Based ARIMA Model  - Precipitation Only

spec_prcp_arima <- Arima(spec_prcp_data$train_y,
                         order = c(1, 0, 1),
                         xreg = spec_prcp_data$train_x)
summary(spec_prcp_arima)
train_rmse <- accuracy(spec_prcp_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(spec_prcp_arima, spec_prcp_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(spec_prcp_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(spec_prcp_arima,
          spec_prcp_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Spectral Coherence-Based ARIMA Model")

spec_prcp_forecast <- forecast_arima(spec_prcp_arima,
                                     spec_prcp_data)

forecast_rmse <- forecast_rmse(spec_prcp_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


########### New PC Arima Data

model_no <- 12
row.names(rmse_df)[model_no] <- " New Spectral Coherence PCs AR1 MA1"

new_pc_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                        prcp_t36 = lagged_data("prcp_cal", 36),
                        sst_t9 = lagged_data("sst_water", 9),
                        sst_t36 = lagged_data("sst_water", 36),
                        gsl_change_target = lagged_data("gsl_change_cal", 0))

new_pc_data <- data_split(new_pc_df)

new_pc_df2 <- data.frame(prcp = c(new_pc_data$train_x[,'prcp_t9'],
                                  new_pc_data$train_x[,'prcp_t36']),
                         sst = c(new_pc_data$train_x[,'sst_t9'],
                                 new_pc_data$train_x[,'sst_t36']))

pca_9_36 <- prcomp(new_pc_df2, center = TRUE, scale. = TRUE)

# summary(pca_9_36)
# pca_9_36$rotation

new_pc_df_std <- data.frame(prcp_t9 = new_pc_data$full_x[,'prcp_t9']*
                              pca_9_36$center[1] - pca_9_36$center[1],
                            prcp_t36 = new_pc_data$full_x[,'prcp_t36']*
                              pca_9_36$center[1] - pca_9_36$center[1],
                            sst_t9 = new_pc_data$full_x[,'sst_t9']*
                              pca_9_36$center[2] - pca_9_36$center[2],
                            sst_t36 = new_pc_data$full_x[,'sst_t36']*
                              pca_9_36$center[2] - pca_9_36$center[2])

new_pc_df_pcs <- data.frame(pc1_t9 =
                              pca_9_36$rotation[1,1]*new_pc_df_std$prcp_t9 +
                              pca_9_36$rotation[1,2]*new_pc_df_std$sst_t9,
                            pc1_t36 =
                              pca_9_36$rotation[1,1]*new_pc_df_std$prcp_t36 +
                              pca_9_36$rotation[1,2]*new_pc_df_std$sst_t36,
                            pc2_t9 =
                              pca_9_36$rotation[2,1]*new_pc_df_std$prcp_t9 +
                              pca_9_36$rotation[2,2]*new_pc_df_std$sst_t9,
                            pc2_t36 =
                              pca_9_36$rotation[2,1]*new_pc_df_std$prcp_t36 +
                              pca_9_36$rotation[2,2]*new_pc_df_std$sst_t36,
                            gsl_change_target = lagged_data("gsl_change_cal", 0))

new_pc_data <- data_split(new_pc_df_pcs)

########### New PC Arima Model

new_pc_arima <- Arima(new_pc_data$train_y,
                      order = c(1, 0, 1),
                      xreg = new_pc_data$train_x)
summary(new_pc_arima)
train_rmse <- accuracy(new_pc_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(new_pc_arima, new_pc_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(new_pc_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(new_pc_arima,
          new_pc_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - PC ARIMA Model")

new_pc_forecast <- forecast_arima(new_pc_arima,
                                  new_pc_data)

forecast_rmse <- forecast_rmse(new_pc_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Nine-Year Cycle ARIMA Data

model_no <- 13
row.names(rmse_df)[model_no] <- "Nine-Year Cycle AR1 MA1"

nine_cycle_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                            prcp_t18 = lagged_data("prcp_cal", 18),
                            prcp_t27 = lagged_data("prcp_cal", 27),
                            prcp_t36 = lagged_data("prcp_cal", 36),
                            sst_t9 = lagged_data("sst_water", 9),
                            sst_t18 = lagged_data("sst_water", 18),
                            sst_t27 = lagged_data("sst_water", 27),
                            sst_t36 = lagged_data("sst_water", 36),
                            gsl_change_target = lagged_data("gsl_change_cal", 0))

nine_cycle_data <- data_split(nine_cycle_df)

######## Nine-Year Cycle ARIMA Model

nine_cycle_arima <- Arima(nine_cycle_data$train_y,
                          order = c(1, 0, 1),
                          xreg = nine_cycle_data$train_x)
summary(nine_cycle_arima)
train_rmse <- accuracy(nine_cycle_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(nine_cycle_arima, nine_cycle_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(nine_cycle_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(nine_cycle_arima,
          nine_cycle_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Nine-Year Cyle ARIMA Model")

nine_cycle_forecast <- forecast_arima(nine_cycle_arima,
                                      nine_cycle_data)

forecast_rmse <- forecast_rmse(nine_cycle_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Nine-Year Cycle ARIMA Data - Precipitation Only

model_no <- 14
row.names(rmse_df)[model_no] <- "Nine-Year Cycle AR1 MA1 - Prcp Only"

nine_cycle_prcp_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                                 prcp_t18 = lagged_data("prcp_cal", 18),
                                 prcp_t27 = lagged_data("prcp_cal", 27),
                                 prcp_t36 = lagged_data("prcp_cal", 36),
                                 gsl_change_target = lagged_data("gsl_change_cal",
                                                                 0))

nine_cycle_prcp_data <- data_split(nine_cycle_prcp_df)

######## Nine-Year Cycle ARIMA Model - Precipitation Only

nine_cycle_prcp_arima <- Arima(nine_cycle_prcp_data$train_y,
                               order = c(1, 0, 1),
                               xreg = nine_cycle_prcp_data$train_x)
summary(nine_cycle_prcp_arima)
train_rmse <- accuracy(nine_cycle_prcp_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(nine_cycle_prcp_arima, nine_cycle_prcp_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(nine_cycle_prcp_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse


plot_test(nine_cycle_prcp_arima,
          nine_cycle_prcp_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Nine-Year Cyle ARIMA Model")

nine_cycle_prcp_forecast <- forecast_arima(nine_cycle_prcp_arima,
                                           nine_cycle_prcp_data)

forecast_rmse <- forecast_rmse(nine_cycle_prcp_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Nine-Year Only ARIMA Data

model_no <- 15
row.names(rmse_df)[model_no] <- "Nine-Year Only AR1 MA1"

nine_only_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                           sst_t9 = lagged_data("sst_water", 9),
                           gsl_change_target = lagged_data("gsl_change_cal", 0))

nine_only_data <- data_split(nine_only_df)

######## Nine-Year Only ARIMA Model

nine_only_arima <- Arima(nine_only_data$train_y,
                         order = c(1, 0, 1),
                         xreg = nine_only_data$train_x)
summary(nine_only_arima)
train_rmse <- accuracy(nine_only_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(nine_only_arima, nine_only_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(nine_only_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(nine_only_arima,
          nine_only_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Nine-Year Cyle ARIMA Model")

nine_only_forecast <- forecast_arima(nine_only_arima,
                                     nine_only_data)

forecast_rmse <- forecast_rmse(nine_only_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse


######### Nine-Year Cycle ARIMA Data - Precipitation Only

model_no <- 16
row.names(rmse_df)[model_no] <- "Nine-Year Only AR1 MA1 - Prcp Only"

nine_only_prcp_df <- data.frame(prcp_t9 = lagged_data("prcp_cal", 9),
                                gsl_change_target = lagged_data("gsl_change_cal",
                                                                0))

nine_only_prcp_data <- data_split(nine_only_prcp_df)

######## Nine-Year Cycle ARIMA Model - Precipitation Only

nine_only_prcp_arima <- Arima(nine_only_prcp_data$train_y,
                              order = c(1, 0, 1),
                              xreg = nine_only_prcp_data$train_x)
summary(nine_only_prcp_arima)
train_rmse <- accuracy(nine_only_prcp_arima)[,'RMSE']
rmse_df$train_rmse[model_no] <- train_rmse
train_rmse

test_pred_y <- predict_arima(nine_only_prcp_arima, nine_only_prcp_data)
test_pred_mat[model_no, ] <- test_pred_y
test_rmse <- rmse(nine_only_prcp_data$test_y,
                  test_pred_y)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

plot_test(nine_only_prcp_arima,
          nine_only_prcp_data,
          title = "Actual vs Predicted GSL Elevation Change by Year - Nine-Year Cyle ARIMA Model")

nine_only_prcp_forecast <- forecast_arima(nine_only_prcp_arima,
                                          nine_only_prcp_data)

forecast_rmse <- forecast_rmse(nine_only_prcp_forecast)
rmse_df$forecast_rmse[model_no] <- forecast_rmse
forecast_rmse

#

# rmse_df <- rmse_df[1:16,]
row.names(test_pred_mat) <- row.names(rmse_df[1:16,])

test_y <- full_y[66:83]

model_no <- 17
row.names(rmse_df)[model_no] <- "Naive Ensemble - All Models"
all_ensemble <- apply(test_pred_mat, MARGIN = 2, FUN = median)
test_rmse <- rmse(test_y,
                  all_ensemble)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

model_no <- 18
row.names(rmse_df)[model_no] <- "Naive Ensemble - Selected Models"
select_ensemble <- apply(test_pred_mat[-c(2,7,8,9),], MARGIN = 2, FUN = median)
test_rmse <- rmse(test_y,
                  select_ensemble)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

model_no <- 19
row.names(rmse_df)[model_no] <- "Naive Ensemble - Different Structures"
diff_ensemble <- apply(test_pred_mat[4:9,], MARGIN = 2, FUN = median)
test_rmse <- rmse(test_y,
                  diff_ensemble)
rmse_df$test_rmse[model_no] <- test_rmse
test_rmse

write.csv(rmse_df,
          "C:/Users/A02324772/Box/UCC/Data/rmse_df_paper_2.csv",
          row.names = TRUE)


