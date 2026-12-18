prcp_t1_updated <- as.matrix(prcp_historic_water[-c(124, 125, 126)][-length(prcp_historic_water)])

usethis::use_data(prcp_t1_updated, overwrite = TRUE)
