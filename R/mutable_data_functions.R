
update_prcp_t1_updated <- function(prcp_t1_updated, yrs_needed) {
  # 1. Run whatever code fetches/updates the data (e.g., from NOAA, API, etc.)
  # prcp_t1_updated_temp <- prcp_t1_updated
  for (i in seq_len(yrs_needed)) {
    new_prcp <- get_prcp_water(year - i)
    names(new_prcp,
          paste0(year - i - 2, "/", year - i - 1)
    )
    prcp_t1_updated <- c(prcp_t1_updated, new_prcp)
  }

  # 2. Get the OS-specific persistent directory for your package
  cache_dir <- tools::R_user_dir("gsl_predict", which = "data")

  # 3. Create the folder if it doesn't exist yet
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }

  # 4. Save the updated data as an .rds file
  saveRDS(prcp_t1_updated,
          file = file.path(cache_dir, "prcp_t1_updated.rds"))
  message("Local precipitation data successfully updated.")

  invisible(prcp_t1_updated)
}



load_prcp_t1_updated <- function() {
  local_file <- file.path(
    tools::R_user_dir("gsl_predict", which = "data"),
    "prcp_t1_updated.rds"
  )

  # If the user has run update_my_data(), load their saved version
  if (file.exists(local_file)) {
    return(readRDS(local_file))
  }

  # Otherwise, fall back to the default dataset bundled in your package
  return(gslpredict::prcp_t1_updated) # original or something like that
}
