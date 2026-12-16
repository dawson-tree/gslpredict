

train_gsl_change <- gsl_change_historic_water[
  1:which(names(gsl_change_historic_water) == "2005/2006-2006/2007")
]

train_prcp <- prcp_historic_water[
  1:which(names(gsl_change_historic_water) == "2005/2006-2006/2007")
]

train_sst <- sst_historic_water[
  1:which(names(gsl_change_historic_water) == "2005/2006-2006/2007")
]

test_gsl_change = lagged_data("gsl_change_water", 0)[66:83]



gsl_prcp_spec <- spectrum(cbind(train_gsl_change, train_prcp),
                          plot = FALSE, spans = c(5,5))
plot(gsl_prcp_spec$coh, type = "l", main = "Precipitation Spectral Coherence")
abline(v = seq(from = 0, to = 54, by = 2), col = "lightgray", lty = "dashed")

# 5,5: 10, 23, 28, 35

gsl_sst_spec <- spectrum(cbind(train_gsl_change, train_sst),
                         plot = FALSE, spans = c(5,5))
plot(gsl_sst_spec$coh, type = "l", main = "SST Spectral Coherence")
abline(v = seq(from = 0, to = 64, by = 2), col = "lightgray", lty = "dashed")

# 5,5: 9, 30, 35, 42



# ARIMA Diagnostics

library(tseries)

my_ts <- ts(train_gsl_change)

adf_result <- adf.test(my_ts)
print(adf_result)


layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE))

plot(my_ts, type = "l", col = "darkblue", lwd = 1.5,
     main = "1. Time Series Plot", ylab = "Value", xlab = "Time")
acf(my_ts, main = "2. ACF Plot (Determines q)")
pacf(my_ts, main = "3. PACF Plot (Determines p)")


library(tseries)

# 1. KPSS Test (Null hypothesis: data IS stationary)
# Look for p-value > 0.05 to confirm stationarity
kpss.test(ts_data)

# 2. ADF Test (Null hypothesis: data is NOT stationary)
# Look for p-value < 0.05 to confirm stationarity
adf.test(ts_data)
