library(future)
library(future.apply)
library(parallelly)
library(gslpredict)

n_cores <- availableCores()
prcp_year1s <- 1899:2024
prcp_year2s <- prcp_year1s + 1

# Set up parallel processing
plan(multisession, workers = n_cores - 2)

# Process each year in parallel
clean_prcp <- future_lapply(prcp_year1s, function(year1) {

  result <- tryCatch({
    year2 <- year1 + 1
    get_clean_prcp_water(year1, year2) # Fix this
  }, error = function(e) {
    message(paste("Error in year", year1, "->", e$message))
    return(NA)
  })

  return(result)
})

# Convert list to vector if appropriate
clean_prcp <- unlist(clean_prcp)

# Save results
saveRDS(
  clean_prcp,
  file = "C:/Users/A02324772/Desktop/UCC Data/saved_clean_prcp_cal.rds"
)

saveRDS(
  clean_prcp,
  file = "C:/Users/A02324772/Box/UCC/saved_clean_prcp_cal.rds"
)

# Shut down parallel workers
plan(sequential)

# Second round to clean up NAs

plan(multisession, workers = n_cores - 2)

clean_prcp_full <- future_lapply(1:126, function(i) {
  year1 <- i + 1898
  if (is.na(clean_prcp[[i]])) {
    result <- tryCatch({
      year2 <- year1 + 1
      get_clean_prcp_water(year1, year2)
    }, error = function(e) {
      message(paste("Error in year", year1, "->", e$message))
      return(NA)
    })
  } else {
    result <- clean_prcp[[i]]
  }

  return(result)
})

clean_prcp_full <- unlist(clean_prcp_full)

saveRDS(
  clean_prcp_full,
  file = "C:/Users/A02324772/Box/UCC/saved_clean_prcp_full_cal.rds"
)

plan(sequential)

clean_prcp_historic_water <- clean_prcp_full

names(clean_prcp_historic_water) <- paste0(as.character(prcp_year1s),
                                           "/",
                                           as.character(prcp_year2s))

usethis::use_data(clean_prcp_historic_water, overwrite = TRUE)
