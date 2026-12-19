gsl_change_target_original <- gsl_change_historic_water[-1]

# For testing purposes
# gsl_change_target_original <- head(gsl_change_historic_water[-1], -3)

usethis::use_data(gsl_change_target_original, overwrite = TRUE)
