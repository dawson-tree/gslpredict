
update_prcp_t1_updated <- function(prcp_t1_updated, year, yrs_needed) {
  # Update data
  for (i in rev(seq_len(yrs_needed))) {
    new_prcp <- get_prcp_water(year - i)
    prcp_t1_updated <- rbind(prcp_t1_updated,
                             new_prcp)
    rownames(prcp_t1_updated)[length(prcp_t1_updated)] <- paste0(
      year - i - 1, "/", year - i)
  }

  # Get the local package directory
  cache_dir <- tools::R_user_dir("gsl_predict", which = "data")

  # Create new folder if needed
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }

  # Save the updated data
  saveRDS(prcp_t1_updated,
          file = file.path(cache_dir, "prcp_t1_updated.rds"))
  message("Local precipitation data successfully updated.")

  prcp_t1_updated
}



load_prcp_t1_updated <- function() {
  local_file <- file.path(
    tools::R_user_dir("gsl_predict", which = "data"),
    "prcp_t1_updated.rds"
  )

  # Load the local version of the data
  if (file.exists(local_file)) {
    return(readRDS(local_file))
  }

  # Fall back to original
  return(gslpredict::prcp_t1_original)
}



update_gsl_change_target_updated <- function(gsl_change_target_updated,
                                             year, yrs_needed) {
  # Update data

  for (i in rev(seq_len(yrs_needed))) {
    new_gsl_change <- get_gsl_change_water(year - i)
    gsl_change_target_updated <- c(gsl_change_target_updated,
                                   new_gsl_change)
    names(gsl_change_target_updated)[
      length(gsl_change_target_updated)
      ] <- paste0(year - i - 2, "/", year - i - 1, "-",
                  year - i - 1, "/", year - i)
  }

  # Get the local package directory
  cache_dir <- tools::R_user_dir("gsl_predict", which = "data")

  # Create new folder if needed
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }

  # Save the updated data
  saveRDS(gsl_change_target_updated,
          file = file.path(cache_dir, "gsl_change_target_updated.rds"))
  message("Local GSL elevation data successfully updated.")

  gsl_change_target_updated
}



load_gsl_change_target_updated <- function() {
  local_file <- file.path(
    tools::R_user_dir("gsl_predict", which = "data"),
    "gsl_change_target_updated.rds"
  )

  # Load the local version of the data
  if (file.exists(local_file)) {
    return(readRDS(local_file))
  }

  # Fall back to original
  return(gslpredict::gsl_change_target_original)
}

