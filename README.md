
<!-- README.md is generated from README.Rmd. Please edit that file -->

# climr R package

### Written by Keefe Murphy

<!-- badges: start -->

<!-- badges: end -->

## Description

**climr** is an R package which downloads the latest climate data from
NASA at monthly, quarterly, and yearly intervals, performs basic
modelling of said data, and creates nice plots of temperature anomalies
over time. Three functions are provided:

1.  `load_climr()`: for loading in the data at different intervals in a
    tidy format,

2.  a `fit()` method: for fitting statistical models (linear regression,
    LOESS, or smoothing splines) to said data,

3.  and a `plot()` method for producing nice visualisations based on
    `ggplot2`.

Typically, these functions are applied sequentially. A demonstration of
the typical workflow of the `climr` package follows below.

## Installation

You can install the development version of `climr` from
[GitHub](https://github.com/) with:

``` r
# install.packages("remotes")
remotes::install_github("Keefe-Murphy/climr", build_vignettes=TRUE)
```

## Example

This is a basic example which shows you how to fit a smoothing spline to
monthly southern hemisphere climate data:

``` r
library(climr)

model <- fit(load_climr(type = "SH"), 
             data_type = "monthly", 
             fit_type = "smooth.spline")
#> Call:
#> stats::smooth.spline(x = x$x, y = x$temp)
#> 
#> Smoothing Parameter  spar= 0.1091197  lambda= 1.153021e-08 (15 iterations)
#> Equivalent Degrees of Freedom (Df): 149.5607
#> Penalized Criterion (RSS): 15.96786
#> GCV: 0.01082146
```

Note that the data are dynamically obtained from NASA, hence the need
for `load_climr()` to access the very latest data.

Subsequently, a nice `ggplot` plot can be created.

``` r
p <- plot(model)
```

<img src="man/figures/README-example2-1.png" alt="" width="100%" />

A more thorough introduction is provided in the `climr` vignette.
