
<!-- README.md is generated from README.Rmd. Please edit that file -->

# epishiny <a href="https://epicentre-msf.github.io/epishiny/"><img src="man/figures/logo.png" align="right" height="138" alt="epishiny website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

**Please note this package is in an early stage of development and the
API may still change.**

**Upgrading from an earlier development version?** Version 0.1.0
contains breaking changes to the filter and place modules (for example
`date_var` is now `date_vars`, `choro_pal` has moved to `place_ui()`,
and module outputs are passed without `reactive()` wrapping). See the
[changelog](https://epicentre-msf.github.io/epishiny/news/index.html)
for a full list with migration examples.

## Motivation

Interactive web-based data visualisations and dashboards are an
increasingly common method of monitoring infectious disease outbreaks.
Whilst R is now a commonly used tool for analysis and data visualisation
in epidemiology, epidemiologists will often lack the knowledge required
to be able to produce interactive dashboards directly from within their
R workflows, resulting in external proprietary software being used
instead.

`epishiny` aims to bridge this gap by providing simple functions that
produce engaging, feature-rich interactive visualisations and dashboards
from epidemiological data using R’s [`shiny`](https://shiny.posit.co/)
web-framework.

## Installation

You can install epishiny from GitHub with either the
[pak](https://pak.r-lib.org/) or [remotes](https://remotes.r-lib.org/)
package:

``` r
# install.packages("pak")
pak::pak("epicentre-msf/epishiny", dependencies = TRUE)

# install.packages("remotes")
remotes::install_github("epicentre-msf/epishiny", dependencies = TRUE)
```

## Demo Dashboard

Launch a demo dashboard to see what `epishiny` can do:

``` r
library(epishiny)
launch_demo_dashboard("ebola")
```

<img src="man/figures/dashboard.png" alt="" width="100%" />

The code for the example dashboards can be found in
[inst/examples/](https://github.com/epicentre-msf/epishiny/tree/main/inst/examples/)
of the package repository.

## Learn More

See the articles below on the package website to get started using
`epishiny` with your data:

- [Getting
  started](https://epicentre-msf.github.io/epishiny/articles/epishiny.html) -
  Build fully-featured dashboards in just a few lines of code with
  `epi_dashboard()` and explore individual modules
- Use cases:
  - [Linelist
    data](https://epicentre-msf.github.io/epishiny/articles/linelist_data.html)
  - [Aggregated
    data](https://epicentre-msf.github.io/epishiny/articles/aggregated_data.html)

## Contributions

Contributions are welcome. See the [contributing
article](https://epicentre-msf.github.io/epishiny/articles/contributing.html)
on the package website for details on how to contribute to `epishiny`.
