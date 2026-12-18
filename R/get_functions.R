# Gets the GSL change for one year
#' @importFrom dataRetrieval read_waterdata_daily
#'
#' @export
get_gsl_change_cal <- function(cal_year) {
  start_year <- as.character(cal_year-1)
  end_year <- as.character(cal_year)

  gsl_elev <- dataRetrieval::read_waterdata_daily(
        monitoring_location_id = "USGS-10010000",
        time = c(paste0(start_year, "-01-01"),
                 paste0(end_year, "-12-31"))
  )

  if (nrow(gsl_elev) > 0) {
    gsl_change <- process_gsl_change_cal(gsl_elev)
    return(gsl_change)
  }

  stop(paste0("Unable to pull the GSL elevation change for the calendar year ",
              cal_year))

}

# water_year is the second year in the second set of years

#' @importFrom dataRetrieval read_waterdata_daily
#'
#' @export
get_gsl_change_water <- function(water_year) {

  start_year <- as.character(water_year-2)
  end_year <- as.character(water_year)

  gsl_elev <- dataRetrieval::read_waterdata_daily(
    monitoring_location_id = "USGS-10010000",
    time = c(paste0(start_year, "-08-01"),
             paste0(end_year, "-07-31"))
  )

  if (nrow(gsl_elev) > 0) {
    gsl_change <- process_gsl_change_water(gsl_elev)
    return(gsl_change)
  }

  stop(paste0("Unable to pull the GSL elevation change for the water year ",
              water_year))

}


# library(ncdf4)
#' @importFrom ncdf4 nc_open ncvar_get nc_close
get_sst_water <- function(water_year, max_retries = 5, wait_time = 2) {

  time_start <- (water_year - 1856)*12 - 4

  attempt <- 1

  while (attempt <= max_retries) {

    sst <- tryCatch(
      {
        nc <- ncdf4::nc_open(
          paste0("https://psl.noaa.gov/thredds/dodsC/Datasets/",
                                    "kaplan_sst/sst.mean.anom.nc"))
        on.exit(ncdf4::nc_close(nc))

        ncdf4::ncvar_get(nc,
                         "sst",
                         start = c(33, 18, time_start),
                         count = c(10, 2, 12))

      },
      error = function(e) {
        message(sprintf("Attempt %d failed: %s", attempt, e$message))
        return(NULL)
      }
    )

    if (!is.null(sst)) {
      sst_year_mean <- process_sst(sst)
      return(sst_year_mean)
    }

    if (attempt < max_retries) {
      Sys.sleep(wait_seconds * attempt)
    }

    attempt <- attempt + 1
  }

  stop(paste0(max_retries, "/", max_retries,
              " attempts failed, unable to pull the sea surface temperature ",
              "for the calendar year ",
              water_year))

}


# library(ncdf4)
#' @importFrom ncdf4 nc_open ncvar_get nc_close
get_sst_cal <- function(cal_year, max_retries = 5, wait_time = 2) {

  time_start <- (cal_year - 1856)*12 + 1

  attempt <- 1

  while (attempt <= max_retries) {

    sst <- tryCatch(
      {
        nc <- ncdf4::nc_open(
          paste0("https://psl.noaa.gov/thredds/dodsC/Datasets/",
                 "kaplan_sst/sst.mean.anom.nc"))
        on.exit(ncdf4::nc_close(nc))

        ncdf4::ncvar_get(nc,
                         "sst",
                         start = c(33, 18, time_start),
                         count = c(10, 2, 12))

      },
      error = function(e) {
        message(sprintf("Attempt %d failed: %s", attempt, e$message))
        return(NULL)
      }
    )

    if (!is.null(sst)) {
      sst_year_mean <- process_sst(sst)
      return(sst_year_mean)
    }

    if (attempt < max_retries) {
      Sys.sleep(wait_seconds * attempt)
    }

    attempt <- attempt + 1
  }

  stop(paste0(max_retries, "/", max_retries,
              " attempts failed, unable to pull the sea surface temperature ",
              "for the calendar year ",
              cal_year))

}





#' @export
get_prcp_cal <- function(cal_year) {

  year_record <- get_prcp_year_record(cal_year)
  stations <- get_stations()
  process_prcp_cal(year_record, stations)

}


#' @export
get_prcp_water <- function(water_year) {

  year1 <- water_year - 1
  year2 <- water_year

  year1_record <- get_prcp_year_record(year1)
  year2_record <- get_prcp_year_record(year2)
  stations <- get_stations()
  process_prcp_water(year1_record,
                     year2_record,
                     stations)

}


#' @importFrom data.table fread
get_prcp_year_record <- function(year, max_retries = 5, wait_time = 2) {

  old_opts <- options(timeout = 1000)
  on.exit(options(old_opts))

  url <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_year/",
                year,
                ".csv.gz")

  attempt <- 1

  while (attempt <= max_retries) {

    year_record <- tryCatch(
      {
        data.table::fread(url, data.table = FALSE)
      },
      error = function(e) {
        message(sprintf("Attempt %d to pull precipitation data failed: %s",
                        attempt, e$message))
        return(NULL)
      }
      )
      if (!is.null(year_record)) {
        return(year_record)
      }

    if (attempt < max_retries) {
      Sys.sleep(wait_seconds * attempt)
    }

      attempt <- attempt + 1
    }

  stop(paste0(max_retries, "/", max_retries,
              " attempts failed, unable to pull the precipitation for ",
              "the year ",
              year))

}


#' @importFrom readnoaa noaa_stations
#' @importFrom sf st_bbox st_transform
get_stations <- function(max_retries = 5, wait_time = 2) {

  gsl_bbox <- sf::st_bbox(gsl_watershed) |>
    sf::st_transform(crs = 4326)
  gsl_bbox <- gsl_bbox[c(2,1,4,3)]

  attempt <- 1

  while (attempt <= max_retries) {

    stations <- tryCatch(
      {
        readnoaa::noaa_stations(bbox = gsl_bbox, limit = 10000L)
      },
      error = function(e) {
        message(sprintf("Attempt %d to pull station data failed: %s",
                        attempt, e$message))
        return(NULL)
      }
    )

    if (!is.null(stations)) {
      return(stations)
    }

    if (attempt < max_retries) {
      Sys.sleep(wait_seconds * attempt)
    }

    attempt <- attempt + 1
  }

  stop(paste0(max_retries, "/", max_retries,
              " attempts failed, unable to pull GSL watershed stations"))

}

