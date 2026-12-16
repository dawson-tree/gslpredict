# Gets the GSL change for one year
# library(dataRetrieval)
# library(dplyr)

#' @importFrom dataRetrieval read_waterdata_daily
#' @importFrom dplyr group_by summarize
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

  years <- as.numeric(start_year):as.numeric(end_year)
  gsl_elev$year <- format(gsl_elev$time, "%Y")

  year_means <- gsl_elev |>
    dplyr::group_by(year) |>
    dplyr::summarize(
      elev_mean = mean(value, na.rm = TRUE)
    )

  # Change from the previous year in annual elevation mean for the south arm of
  # the Great Salt Lake (Station USGS-10010000)

  year_means$elev_mean[2] - year_means$elev_mean[1]

}

# water_year is the second year in the second set of years

#' @importFrom dataRetrieval read_waterdata_daily
#' @importFrom dplyr group_by summarize
#'
#' @export
get_gsl_change_water <- function(water_year) {

  start_year <- as.character(water_year-2)
  mid_year <- as.character(water_year-1)
  end_year <- as.character(water_year)

  gsl_elev <- dataRetrieval::read_waterdata_daily(
    monitoring_location_id = "USGS-10010000",
    time = c(paste0(start_year, "-08-01"),
             paste0(end_year, "-07-31"))
  )

  gsl_elev$year_mo <- format(gsl_elev$time, "%Y%m")
  gsl_elev$year <- format(gsl_elev$time, "%Y") |>
    as.numeric()
  gsl_elev$month <- format(gsl_elev$time, "%m") |>
    as.numeric()


  gsl_elev$water_year <- ifelse(gsl_elev$month > 7,
                                paste0(as.character(gsl_elev$year),
                                       "/",
                                       as.character(gsl_elev$year + 1)),
                                paste0(as.character(gsl_elev$year - 1),
                                       "/",
                                       as.character(gsl_elev$year))
  )

  gsl_elev_year_means <- gsl_elev |>
    dplyr::group_by(water_year) |>
    summarize(
      elev_mean = mean(value, na.rm = TRUE)
    )

  # Change from the previous water year in annual elevation mean for the south
  # arm of the Great Salt Lake (Station USGS-10010000)

  gsl_elev_year_means$elev_mean[2] - gsl_elev_year_means$elev_mean[1]

}


# library(ncdf4)
#' @importFrom ncdf4 nc_open ncvar_get nc_close
get_sst_water <- function(water_year) {

  time_start <- (water_year - 1856)*12 - 4

  nc <- ncdf4::nc_open(paste0("https://psl.noaa.gov/thredds/dodsC/Datasets/",
                              "kaplan_sst/sst.mean.anom.nc"))

  sst <- ncdf4::ncvar_get(nc,
                          "sst",
                          start = c(33, 18, time_start),
                          count = c(10, 2, 12))
  ncdf4::nc_close(nc)

  sst_geo_mean <- apply(sst, MARGIN = 3, FUN = mean)

  sst_year_mean <- mean(sst_geo_mean)

  sst_year_mean

}


# library(ncdf4)
#' @importFrom ncdf4 nc_open ncvar_get nc_close
get_sst_cal <- function(cal_year) {

  time_start <- (cal_year - 1856)*12 + 1

  nc <- ncdf4::nc_open(paste0("https://psl.noaa.gov/thredds/dodsC/Datasets/",
                              "kaplan_sst/sst.mean.anom.nc"))

  sst <- ncdf4::ncvar_get(nc,
                          "sst",
                          start = c(33, 18, time_start),
                          count = c(10, 2, 12))
  ncdf4::nc_close(nc)

  sst_geo_mean <- apply(sst, MARGIN = 3, FUN = mean)

  sst_year_mean <- mean(sst_geo_mean)

  sst_year_mean

}




#' @importFrom readnoaa noaa_stations
#' @importFrom sf st_bbox st_transform st_as_sf st_join st_intersects
#' @importFrom dplyr group_by summarize n
#' @importFrom data.table fread
#'
#' @export
get_prcp_cal <- function(cal_year) {

  url <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_year/",
                cal_year,
                ".csv.gz")

  old_opts <- options(timeout = 1000)
  on.exit(options(old_opts))
  year_record <- data.table::fread(url,
                                   data.table = FALSE)


  year_prcp <- year_record[year_record$V3 == "PRCP",]

  # Quality flag filter
  year_prcp <- year_prcp[year_prcp$V6 == "",]

  # Not multi-day measurement filter
  year_prcp <- year_prcp[year_prcp$V5 != "A",]

  gsl_bbox <- sf::st_bbox(gsl_watershed) |>
    sf::st_transform(crs = 4326)
  gsl_bbox <- gsl_bbox[c(2,1,4,3)]

  stations <- readnoaa::noaa_stations(bbox = gsl_bbox, limit = 10000L)
  stations_sf <- sf::st_as_sf(stations,
                              coords = c("longitude", "latitude"),
                              crs = 4326)
  gsl_stations <- sf::st_join(stations_sf,
                              gsl_watershed,
                              join = sf::st_intersects,
                              left = FALSE)
  gsl_station_ids <- gsl_stations$station

  gsl_year_prcp <- year_prcp[year_prcp$V1 %in% gsl_station_ids,]

  gsl_year_prcp$year <- gsl_year_prcp$V2 |>
    as.character() |>
    substr(start = 1, stop = 4)

  gsl_year_prcp$month <- gsl_year_prcp$V2 |>
    as.character() |>
    substr(start = 5, stop = 6)

  prcp_month_means <- gsl_year_prcp |>
    dplyr::group_by(V1, year, month) |>
    dplyr::summarize(
      prcp_month_mean = mean(V4, na.rm = TRUE),
      prcp_month_n = dplyr::n()
    )

  # Only include months with at least 90% non-missing days
  prcp_month_means$cutoff <- apply(prcp_month_means, MARGIN = 1, function(data) {
    (0.9 * month_n_days(data['month'],
                        data['year'])) |>
      ceiling()
  })

  prcp_month_means <- prcp_month_means[
    prcp_month_means$prcp_month_n >= prcp_month_means$cutoff,
  ]

  prcp_year_means <- prcp_month_means |>
    dplyr::group_by(V1, year) |>
    dplyr::summarize(
      prcp_year_mean = mean(prcp_month_mean, na.rm = TRUE),
      prcp_year_n = dplyr::n()
    )

  # Only include stations with valid data for every month of the year
  prcp_year_means <- prcp_year_means[prcp_year_means$prcp_year_n == 12,]

  # Find the mean and convert it from mm to inches
  mean(prcp_year_means$prcp_year_mean)/25.4

}


#' @importFrom readnoaa noaa_stations
#' @importFrom sf st_bbox st_transform st_as_sf st_join st_intersects
#' @importFrom dplyr group_by summarize n
#' @importFrom data.table fread
#'
#' @export
get_prcp_water <- function(water_year) {
  year1 <- water_year - 1
  year2 <- water_year

  url1 <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_year/",
                 year1,
                 ".csv.gz")
  url2 <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_year/",
                 year2,
                 ".csv.gz")

  old_opts <- options(timeout = 1000)
  on.exit(options(old_opts))
  year1_record <- data.table::fread(url1,
                                    data.table = FALSE)
  year2_record <- data.table::fread(url2,
                                    data.table = FALSE)

  year1_prcp <- year1_record[year1_record$V3 == "PRCP",]
  year2_prcp <- year2_record[year2_record$V3 == "PRCP",]
  prcp <- rbind(year1_prcp, year2_prcp)

  # Quality flag filter
  prcp <- prcp[prcp$V6 == "",]

  # Not multi-day measurement filter
  prcp <- prcp[prcp$V5 != "A",]

  gsl_bbox <- sf::st_bbox(gsl_watershed) |>
    sf::st_transform(crs = 4326)
  gsl_bbox <- gsl_bbox[c(2,1,4,3)]

  stations <- readnoaa::noaa_stations(bbox = gsl_bbox, limit = 10000L)
  stations_sf <- sf::st_as_sf(stations,
                              coords = c("longitude", "latitude"),
                              crs = 4326)
  gsl_stations <- sf::st_join(stations_sf,
                              gsl_watershed,
                              join = sf::st_intersects,
                              left = FALSE)
  gsl_station_ids <- gsl_stations$station

  gsl_prcp <- prcp[prcp$V1 %in% gsl_station_ids,]

  gsl_prcp$year <- gsl_prcp$V2 |>
    as.character() |>
    substr(start = 1, stop = 4)

  gsl_prcp$month <- gsl_prcp$V2 |>
    as.character() |>
    substr(start = 5, stop = 6)

  gsl_prcp$water_year <- ifelse(as.numeric(gsl_prcp$month) > 7,
                                paste0(gsl_prcp$year,
                                       "/",
                                       as.character(
                                         as.numeric(gsl_prcp$year) + 1)),
                                paste0(as.character(
                                  as.numeric(gsl_prcp$year) - 1),
                                  "/",
                                  gsl_prcp$year)
  )


  prcp_month_means <- gsl_prcp |>
    dplyr::group_by(V1, water_year, year, month,) |>
    dplyr::summarize(
      prcp_month_mean = mean(V4, na.rm = TRUE),
      prcp_month_n = dplyr::n()
    )

  # Only include months with at least 90% non-missing days
  prcp_month_means$cutoff <- apply(prcp_month_means, MARGIN = 1, function(data) {
    (0.9 * month_n_days(data['month'],
                        data['year'])) |>
      ceiling()
  })

  prcp_month_means <- prcp_month_means[
    prcp_month_means$prcp_month_n >= prcp_month_means$cutoff,
  ]

  prcp_year_means <- prcp_month_means |>
    dplyr::group_by(V1, water_year) |>
    dplyr::summarize(
      prcp_year_mean = mean(prcp_month_mean, na.rm = TRUE),
      prcp_year_n = dplyr::n()
    )

  # Only include stations with valid data for every month of the year
  prcp_year_means <- prcp_year_means[prcp_year_means$prcp_year_n == 12,]

  # Find the mean and convert it from mm to inches
  mean(prcp_year_means$prcp_year_mean)/25.4

}
