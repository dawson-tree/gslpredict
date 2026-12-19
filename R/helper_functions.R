month_n_days <- function(month, year) {
  first_day_string <- paste0(year, "-", month, "-01")
  first_day <- as.Date(format(as.Date(first_day_string), "%Y-%m-01"))

  # Find the 1st day of the following month
  next_month <- seq(first_day, length = 2, by = "1 month")[2]

  # Subtract the two dates to get the difference in days
  as.integer(next_month - first_day)
}

unused <- function() {
  R.utils::gunzip
}
