
train_gsl_change <- gsl_change_historic_water[
  1:length(sst_historic_water)
]

train_prcp <- prcp_historic_water[
  1:length(sst_historic_water)
]

train_sst <- sst_historic_water[
  1:length(sst_historic_water)
]


# ARIMA Diagnostics

library(tseries)

my_ts <- ts(train_gsl_change)

adf_result <- adf.test(my_ts)
print(adf_result)


layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE))

plot(my_ts, type = "l", col = "darkblue", lwd = 1.5,
     main = "1. Time Series Plot", ylab = "Value", xlab = "Time")
acf(my_ts, main = "2. ACF Plot (Determines q)", lag.max = 26)
pacf(my_ts, main = "3. PACF Plot (Determines p)", lag.max = 26)

##################3

par(mfrow=c(1,1))

prcp_cor_list <- lapply(seq_len(50), function(i) {

  cor_gsl_change <- train_gsl_change[(1+i):length(train_gsl_change)]
  cor_prcp <- train_prcp[1:length(cor_gsl_change)]

  cor(cor_gsl_change, cor_prcp)
}) |>
  unlist()

plot(abs(prcp_cor_list), type = "l")
abline(v = seq(from = 0, to = 50, by = 2), col = "lightgray", lty = "dashed")

# Old: 1, 7, 18, 28, 35
# New: 1, 8, 18, 41
