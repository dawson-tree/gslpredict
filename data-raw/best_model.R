library(gslpredict)
library(forecast)

prcp_t1 <- as.matrix(prcp_historic_water[-c(124, 125, 126)][-length(prcp_historic_water)])
gsl_change_target <- gsl_change_historic_water[-c(125, 126)][-1]

best_model <- Arima(gsl_change_target,
                    order = c(1, 0, 1),
                    xreg = prcp_t1)

# summary(best_model)

usethis::use_data(best_model, overwrite = TRUE)
