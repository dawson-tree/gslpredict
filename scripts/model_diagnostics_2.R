

train_gsl_change <- gsl_change_historic_cal[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]

train_prcp <- prcp_historic_cal[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]

train_sst <- sst_historic_water[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]

test_gsl_change = lagged_data("gsl_change_cal", 0)[66:83]



gsl_prcp_spec <- spectrum(cbind(train_gsl_change, train_prcp),
                          plot = FALSE, spans = c(5,5))
plot(gsl_prcp_spec$coh, type = "l", main = "Precipitation Spectral Coherence",
     xaxt = "n")
axis(side = 1, at = 1:54, labels = round(1/gsl_prcp_spec$freq, 2))
abline(v = seq(from = 0, to = 54, by = 2), col = "lightgray", lty = "dashed")

1/gsl_prcp_spec$freq
t(gsl_prcp_spec$phase)

# 5,5: 9, 27, 37
# Years: 12, 4, 3, 2

gsl_sst_spec <- spectrum(cbind(train_gsl_change, train_sst),
                         plot = FALSE, spans = c(5,5))
plot(gsl_sst_spec$coh, type = "l", main = "Precipitation SST Coherence",
     xaxt = "n")
axis(side = 1, at = 1:54, labels = round(1/gsl_prcp_spec$freq, 2))
abline(v = seq(from = 0, to = 54, by = 2), col = "lightgray", lty = "dashed")

1/gsl_sst_spec$freq

# 5,5: 9, 30, 35, 43
# Years: 12, 3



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


f_100 <- Arima(train_gsl_change, order = c(1, 0, 0))
f_101 <- Arima(train_gsl_change, order = c(1, 0, 1))
f_102 <- Arima(train_gsl_change, order = c(1, 0, 2))
f_107 <- Arima(train_gsl_change, order = c(1, 0, 7))
f_1013 <- Arima(train_gsl_change, order = c(1, 0, 13))
f_1020 <- Arima(train_gsl_change, order = c(1, 0, 20))


summary(f_100)
summary(f_101) # move forward with this, but keep the others in mind
summary(f_102)
summary(f_107)
summary(f_1013)
summary(f_1020)


checkresiduals(f_100)
checkresiduals(f_101)
checkresiduals(f_102)
checkresiduals(f_107)
checkresiduals(f_1013)
checkresiduals(f_1020)





# New workflow: Correlation stuff

train_gsl_change <- gsl_change_historic_cal[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]

train_prcp <- prcp_historic_cal[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]

train_sst <- sst_historic_water[
  1:which(names(gsl_change_historic_cal) == "2006-2007")
]


prcp_cor_list <- lapply(seq_len(50), function(i) {

  cor_gsl_change <- train_gsl_change[(1+i):length(train_gsl_change)]
  cor_prcp <- train_prcp[1:length(cor_gsl_change)]

  cor(cor_gsl_change, cor_prcp)
}) |>
  unlist()

plot(abs(prcp_cor_list), type = "l")
abline(v = seq(from = 0, to = 50, by = 2), col = "lightgray", lty = "dashed")

# 1, 7, 18, 28, 35


sst_cor_list <- lapply(seq_len(50), function(i) {

  cor_gsl_change <- train_gsl_change[(1+i):length(train_gsl_change)]
  cor_sst <- train_sst[1:length(cor_gsl_change)]

  cor(cor_gsl_change, cor_sst)
}) |>
  unlist()

plot(abs(sst_cor_list), type = "l")
abline(v = seq(from = 0, to = 50, by = 2), col = "lightgray", lty = "dashed")

# 3, 9, 17, 35, (43, 48)


# Harmonic stuff
