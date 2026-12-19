# prcp_t1_original <- as.matrix(prcp_historic_water[-length(prcp_historic_water)])
prcp_t1_original <- as.matrix(prcp_historic_water)

usethis::use_data(prcp_t1_original, overwrite = TRUE)
