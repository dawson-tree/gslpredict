library(future)
library(future.apply)
library(parallelly)
library(gslpredict)

n_cores <- availableCores()
prcp_years <- 1900:2025

# Set up parallel processing
plan(multisession, workers = n_cores - 2)

# Process each year in parallel
clean_prcp <- future_lapply(prcp_years, function(year) {

  result <- tryCatch({
    get_prcp_water(year)
  }, error = function(e) {
    message(paste("Error in year", year, "->", e$message))
    return(NA)
  })

  return(result)
})

# Convert list to vector if appropriate
clean_prcp <- unlist(clean_prcp)

# Save results
saveRDS(
  clean_prcp,
  file = "C:/Users/A02324772/Desktop/UCC Data/saved_prcp_water.rds"
)

saveRDS(
  clean_prcp,
  file = "C:/Users/A02324772/Box/UCC/saved_prcp_water.rds"
)

# Shut down parallel workers
plan(sequential)

# Second round to clean up NAs

plan(multisession, workers = n_cores - 2)

clean_prcp_full <- future_lapply(1:126, function(i) {
  year <- i + 1899
  if (is.na(clean_prcp[[i]])) {
    result <- tryCatch({
      get_prcp_water(year)
    }, error = function(e) {
      message(paste("Error in year", year, "->", e$message))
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
  file = "C:/Users/A02324772/Box/UCC/saved_prcp_water_full.rds"
)

plan(sequential)

prcp_historic_water <- clean_prcp_full

beg_prcp_years <- prcp_years - 1
names(prcp_historic_water) <- paste0(as.character(beg_prcp_years),
                                     "/",
                                     as.character(prcp_years))


usethis::use_data(prcp_historic_water, overwrite = TRUE)

# Extra
# diff <- prcp_historic_water - clean_prcp_historic_water
# format(summary(diff), scientific = FALSE)
