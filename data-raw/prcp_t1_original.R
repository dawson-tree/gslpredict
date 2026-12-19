prcp_t1_original <- as.matrix(prcp_historic_water)

# For testing purposes
# prcp_t1_original <- as.matrix(prcp_historic_water)[
#   seq_len(length(prcp_historic_water) - 3), , drop = FALSE
#   ]

usethis::use_data(prcp_t1_original, overwrite = TRUE)
