
# gslpredict

<!-- badges: start -->
<!-- badges: end -->

The 'gslpredict' package predicts GSL (Great Salt Lake) elevation change using various models including the PLag and PCLag models developed by Gillies et. al (2011) and a new ARMA model that incorporates lagged precipitation. Past GSL elevation data, GSL watershed precipitation data, and sea surface temperature data are all incorporated in one or more of these models.

## Installation

You can install the development version of gslpredict from [GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("dawson-tree/gslpredict")
```

## Use

The three different models can be used as follows.

The PLag model pulls all the data it uses dynamically and predicts the calendar year GSL elevation change for the year given using the previous year's GSL elevation change and yearly mean GSL watershed precipitation with various lags.

``` r
library(gslpredict)
plag_predict(2026)
```

The PCLag model also pulls all the data it uses dynamically and predicts the calendar year GSL elevation change for the year given using the the previous year's GSL elevation change and principal components (constructed using yearly mean GSL watershed precipitation and yearly mean sea surface temperature) with various lags.

``` r
pclag_predict(2026)
```

The new ARIMA model uses data stored in the 'gslpredict' package and only pulls data dynamically when needed. Data that has been previously pulled dynamically is stored on the local machine. This model predicts the change in mean elevation in the Great Salt Lake for a given water year (Aug-July) from the previous year using an ARMA model (AR1 MA1). This model also incorporates yearly mean GSL watershed precipitation with a one-year lag.

``` r
new_model_predict(2026)
```
