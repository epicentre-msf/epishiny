# Filter module

Filter linelist data using a sidebar with shiny inputs.

## Usage

``` r
filter_ui(
  id,
  date_vars = NULL,
  group_vars = NULL,
  title = tags$span(bsicons::bs_icon("filter"), "Filters"),
  date_filters_lab = "Date filter",
  date_switch_lab = "Filter by date?",
  date_intervals = c(Day = "day", Week = "week", Month = "month"),
  date_interval_default = NULL,
  date_from_lab = "From",
  date_to_lab = "To",
  group_filters_lab = "Group filters",
  filter_btn_lab = "update",
  filter_btn_tooltip = "Click here to apply filters and update the graphics",
  reset_btn_lab = "Reset",
  bg = "#fff",
  wrapper = function(...) bslib::sidebar(..., id = id, bg = bg)
)

filter_server(
  id,
  df,
  date_vars = NULL,
  group_vars = NULL,
  time_filter = shiny::reactiveVal(),
  place_filter = shiny::reactiveVal(),
  reset = shiny::reactiveVal(),
  date_intervals = c(Day = "day", Week = "week", Month = "month"),
  date_interval_default = NULL,
  show_counts = TRUE
)
```

## Arguments

- id:

  Module id. Must be the same in both the UI and server function to link
  the two.

- date_vars:

  named character vector of date variables in the data frame to be
  filtered on. Names are used as labels, values as column names. The
  user filters on one of them at a time; when the date filter is on,
  rows where that date is missing are excluded.

- group_vars:

  named character vector of categorical variables for the data grouping
  input. Names are used as variable labels.

- title:

  The title of the sidebar.

- date_filters_lab:

  The label for the date filter accordion panel.

- date_switch_lab:

  The label for the switch that turns date filtering on and off. Date
  filtering is off until the user turns it on.

- date_intervals:

  The date intervals the user can pick a range in: any of `"day"`,
  `"week"`, `"month"`, `"quarter"` and `"year"`, in the order they
  should appear. Names are used as button labels (unnamed values are
  capitalised, e.g. `"Year"`). Day ranges are picked from a calendar;
  the others from lists of the weeks, months, quarters or years in the
  data. With a single interval, the interval buttons are hidden. Pass
  the same `date_intervals` and `date_interval_default` to `filter_ui()`
  and `filter_server()`.

- date_interval_default:

  The date interval selected when the app starts and after a reset: one
  of `date_intervals`. Defaults to `"week"` if it is offered, otherwise
  the first interval.

- date_from_lab, date_to_lab:

  Labels for the start and end of the ranges picked from lists.

- group_filters_lab:

  The label for the group filters accordion panel.

- filter_btn_lab:

  The label for the filter data button.

- filter_btn_tooltip:

  The tooltip for the filter data button.

- reset_btn_lab:

  The label for the reset button, which resets all filters (including
  map and epicurve click filters, if `filter_reset` is passed to those
  modules). Set to `NULL` to hide the button.

- bg:

  The background color of the sidebar.

- wrapper:

  A function that wraps the sidebar UI elements. Defaults to
  [bslib::sidebar](https://rstudio.github.io/bslib/reference/sidebar.html).
  Change if you don't want the filter UI to be a sidebar.

- df:

  Data frame or tibble of patient level or aggregated data. Can be
  either a shiny reactive or static dataset.

- time_filter:

  supply the output of
  [`time_server()`](https://epicentre-msf.github.io/epishiny/reference/time.md)
  here to add its filter information to the filter sidebar

- place_filter:

  supply the output of
  [`place_server()`](https://epicentre-msf.github.io/epishiny/reference/place.md)
  here to add its filter information to the filter sidebar

- reset:

  A [`shiny::reactive()`](https://rdrr.io/pkg/shiny/man/reactive.html)
  or
  [`shiny::reactiveVal()`](https://rdrr.io/pkg/shiny/man/reactiveVal.html)
  used as an external trigger to reset all filter inputs to their
  initial values, clear the displayed filter info, and return the
  unfiltered dataset, in the same way as the built-in reset button. The
  reset fires whenever the reactive emits a new non-`NULL` value (e.g.
  `reactive(input$my_button)`). Use it to reset the filters from
  elsewhere in your app.

- show_counts:

  Show, next to each group filter option, the number of rows that have
  it, e.g. "Male (47)". Counts follow the date filter and the other
  group filters. Default `TRUE`.

## Value

A UI `wrapper` with date filters, group filters, and action buttons.

`filter_server()` returns a plain list (not a reactive) of three
reactives:

- `df`: the filtered data.

- `filter_info`: HTML text describing the filters applied, or `NULL`.

- `filter_reset`: a counter that increases each time the filters are
  reset (by the reset button or `reset`). Pass it to
  [`time_server()`](https://epicentre-msf.github.io/epishiny/reference/time.md)
  and
  [`place_server()`](https://epicentre-msf.github.io/epishiny/reference/place.md)
  so their click filters are cleared too.

Access them as `app_data$df` etc. (not `app_data()$df`) and pass them,
without calling them, to the `df`, `filter_info` and `filter_reset`
arguments of the time, place and person modules.

## Details

The date filter is off until the user switches it on. They then pick one
of `date_vars` and a range of epiweeks, months or days. While it is on,
rows where that date is missing are excluded. Group filters are linked:
each lists only the values left after the date filter and the other
group filters, with the number of rows for each (see `show_counts`).

## Examples

``` r
library(shiny)
library(bslib)
#> 
#> Attaching package: ‘bslib’
#> The following object is masked from ‘package:utils’:
#> 
#>     page
library(epishiny)

# example package data
data("df_ll_ebola") # linelist
data("sf_sle") # sf geo boundaries for Sierra Leone admin 3 & 4

# setup geo data for admin 3 and admin 4 using the
# geo_layer function to be passed to the place module
# if population variable is provided, attack rates
# will be shown on the map as a choropleth
geo_data <- list(
  geo_layer(
    layer_name = "Admin 3", # name of the boundary level
    sf = sf_sle$adm3, # sf object with boundary polygons
    name_var = "adm3_name", # column with place names
    pop_var = "adm3_pop", # column with population data (optional)
    join_by = c("pcode" = "adm3_pcode") # geo to data join vars: LHS = sf, RHS = data
  ),
  geo_layer(
    layer_name = "Admin 4",
    sf = sf_sle$adm4,
    name_var = "adm4_name",
    join_by = c("pcode" = "adm4_pcode")
  )
)

# define date variables in data as named list to be used in app
date_vars <- c(
  "Date of onset" = "date_of_onset",
  "Date of hospitalisation" = "date_of_hospitalisation",
  "Date of infection" = "date_of_infection",
  "Date of outcome" = "date_of_outcome"
)

# define categorical grouping variables
# in data as named list to be used in app
group_vars <- c(
  "Hospital" = "hospital",
  "Gender" = "gender",
  "Outcome" = "outcome"
)

# user interface
ui <- page_sidebar(
  title = "epishiny",
  # sidebar
  sidebar = filter_ui(
    "filter",
    date_vars = date_vars,
    group_vars = group_vars
  ),
  # main content
  layout_columns(
    col_widths = c(12, 7, 5),
    place_ui(
      id = "map",
      geo_data = geo_data,
      group_vars = group_vars
    ),
    time_ui(
      id = "curve",
      title = "Time",
      date_vars = date_vars,
      group_vars = group_vars,
      ratio_line_lab = "Show CFR line?"
    ),
    person_ui(id = "age_sex")
  )
)

# app server
server <- function(input, output, session) {
  # filter module: returns a list of reactives (df, filter_info, filter_reset).
  # pass them on as-is, without calling them or wrapping in reactive()
  app_data <- filter_server(
    id = "filter",
    df = df_ll_ebola,
    date_vars = date_vars,
    group_vars = group_vars,
    time_filter = bar_click, # show click filters in the sidebar
    place_filter = map_click
  )
  # place module: returns the region clicked on the map
  map_click <- place_server(
    id = "map",
    df = app_data$df,
    geo_data = geo_data,
    group_vars = group_vars,
    time_filter = bar_click, # filter map by clicked epicurve bar
    filter_info = app_data$filter_info,
    filter_reset = app_data$filter_reset # clear map click when filters are reset
  )
  # time module: returns the period clicked on the epicurve
  bar_click <- time_server(
    id = "curve",
    df = app_data$df,
    date_vars = date_vars,
    group_vars = group_vars,
    show_ratio = TRUE,
    ratio_var = "outcome",
    ratio_lab = "CFR",
    ratio_numer = "Death",
    ratio_denom = c("Death", "Recover"),
    place_filter = map_click, # filter epicurve by clicked map region
    filter_info = app_data$filter_info,
    filter_reset = app_data$filter_reset # clear bar click when filters are reset
  )
  person_server(
    id = "age_sex",
    df = app_data$df,
    age_var = "age",
    sex_var = "gender",
    male_level = "m",
    female_level = "f",
    time_filter = bar_click,
    place_filter = map_click,
    filter_info = app_data$filter_info
  )
}

# launch app
if (interactive()) {
  shinyApp(ui, server)
}
```
