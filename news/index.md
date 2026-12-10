# Changelog

## epishiny 0.1.0

This is the first release of epishiny. It replaces the development
version (`0.0.0.9000`) and contains a number of **breaking changes**.
They are listed first below, each with the code you need to change.

epishiny is still experimental: the API may change in future releases,
but breaking changes will always be listed in this file with migration
guidance.

### Breaking changes

#### Filter module (`filter_ui()` / `filter_server()`)

- **`date_var` is now `date_vars`.** The filter module can now filter on
  several date variables. Pass a named character vector. The names are
  used as labels in the UI.

  ``` r

  # Before
  filter_ui("filter", group_vars = group_vars)
  filter_server("filter", df = df, date_var = "date_onset", group_vars = group_vars)

  # Now
  filter_ui("filter", date_vars = c("Onset date" = "date_onset"), group_vars = group_vars)
  filter_server("filter", df = df, date_vars = c("Onset date" = "date_onset"), group_vars = group_vars)
  ```

  Note that
  [`filter_ui()`](https://epicentre-msf.github.io/epishiny/reference/filter.md)
  previously had no date argument. You must now pass `date_vars` to the
  UI function as well as to the server function.

- **`date_vars` is now the second argument of
  [`filter_ui()`](https://epicentre-msf.github.io/epishiny/reference/filter.md)**,
  before `group_vars`. A call such as `filter_ui("filter", group_vars)`,
  which passes `group_vars` by position, now sends it to `date_vars`
  instead. Always name the argument:
  `filter_ui("filter", group_vars = group_vars)`.

- **`group_vars` is now optional** in both functions (default `NULL`),
  but at least one of `date_vars` or `group_vars` must be supplied.
  Otherwise the functions throw an error.

- **`filter_ui(period_lab)` has been removed.** The date range input is
  now labelled with the name of each date variable in `date_vars`.
  Remove `period_lab` from your calls. Leaving it in now gives an
  “unused argument” error.

- **[`filter_server()`](https://epicentre-msf.github.io/epishiny/reference/filter.md)
  now returns a plain list instead of a reactive.** The list contains
  three reactives: `df`, `filter_info` and `filter_reset`. Remove the
  `()` after the module output, and stop wrapping its elements in
  [`reactive()`](https://rdrr.io/pkg/shiny/man/reactive.html):

  ``` r

  app_data <- filter_server(...)

  # Before
  time_server(..., df = reactive(app_data()$df), filter_info = reactive(app_data()$filter_info))

  # Now
  time_server(..., df = app_data$df, filter_info = app_data$filter_info)
  ```

- **New date filter.** The date range input has been replaced by a
  single “Date filter” panel. A switch turns date filtering on (it is
  off when the app starts). The user then picks a date variable from
  `date_vars`, which is filtered one at a time, and a range by epiweek,
  month or day: weeks and months are chosen from lists of those in the
  data, days from a calendar. Dates can no longer be typed.

  - **Missing dates are now excluded** while the date filter is on. The
    “include missing dates” checkbox, `filter_ui(missing_dates_lab)` and
    the quick-select buttons (last 30 days, last 3 months, year to date)
    have been removed. Remove `missing_dates_lab` from your calls.
  - New
    [`filter_ui()`](https://epicentre-msf.github.io/epishiny/reference/filter.md)
    arguments `date_switch_lab`, `date_intervals`,
    `date_interval_default`, `date_from_lab` and `date_to_lab`.
    `date_intervals` chooses the intervals offered, from `"day"`,
    `"week"`, `"month"`, `"quarter"` and `"year"` (default: day, week
    and month), for example
    `date_intervals = c(Week = "week", Month = "month", Year = "year")`.
    Pass the same `date_intervals` and `date_interval_default` to
    [`filter_server()`](https://epicentre-msf.github.io/epishiny/reference/filter.md).
  - `filter_ui(date_filters_lab)` now defaults to `"Date filter"`.

- **Module input IDs have changed.** If you refer to the module’s inputs
  directly (shinytest2 tests, bookmarking, custom JavaScript), update
  the IDs. The date filter inputs are `filter-dt_enabled` (switch),
  `filter-dt_var` (date variable), `filter-dt_grain` (`"day"`, `"week"`
  or `"month"`), `filter-dt_week_from`/`filter-dt_week_to` and
  `filter-dt_month_from`/`filter-dt_month_to` (and likewise
  `filter-dt_<interval>_from`/`_to` for quarters and years: ISO start
  dates of the periods) and `filter-dt_exact` (day range). The sidebar
  is now created with `id = id` rather than `ns("sb")`, and the group
  filters live under `filter-group-filters-<variable>`.

#### Time, place and person modules: passing click filters and filter info

- Pass the outputs of
  [`time_server()`](https://epicentre-msf.github.io/epishiny/reference/time.md),
  [`place_server()`](https://epicentre-msf.github.io/epishiny/reference/place.md)
  and
  [`filter_server()`](https://epicentre-msf.github.io/epishiny/reference/filter.md)
  **directly**, without wrapping them in
  [`reactive()`](https://rdrr.io/pkg/shiny/man/reactive.html) or calling
  them:

  ``` r

  bar_click <- time_server(...)
  map_click <- place_server(...)

  # Before
  place_server(..., time_filter = reactive(bar_click()), filter_info = reactive(app_data()$filter_info))

  # Now
  place_server(..., time_filter = bar_click, filter_info = app_data$filter_info)
  ```

#### Time module (`time_ui()`)

- **New `group_var_default` argument, inserted as the 5th argument**,
  before `title`. Calls that passed `title` (or any later argument) by
  position must now name it:
  `time_ui("time", date_vars, title = "Epicurve")`.
- **New `date_interval_default` argument**, inserted after
  `date_intervals`. The default (“week” if available, otherwise the
  first interval) is the same as before, so this only matters for
  positional calls.
- **Chart options are now shown in a collapsible sidebar by default**
  (`use_sidebar = TRUE`), instead of a popover. Set
  `use_sidebar = FALSE` to get the old popover back.

#### Place module (`place_ui()` / `place_server()`)

- **Default basemap changed from CartoDB Positron to Esri World Gray
  Canvas.** CARTO tiles now need an API key, so they are no longer the
  default. The new `place_server(base_maps)` argument controls which
  basemaps are offered. The first one is shown by default:

  ``` r

  # default
  place_server(..., base_maps = c("Esri.WorldGrayCanvas", "OpenStreetMap", "OpenStreetMap.HOT"))

  # use CARTO tiles as before: set CARTO_API_KEY first (e.g. in .Renviron)
  # see https://carto.com/basemaps/apikey/
  place_server(..., base_maps = c("CartoDB.Positron", "OpenStreetMap"))
  ```

  Any provider in
  [`leaflet::providers`](https://rstudio.github.io/leaflet/reference/providers.html)
  can be used. The CARTO styles supported are `"CartoDB.Positron"`,
  `"CartoDB.DarkMatter"` and `"CartoDB.Voyager"`. Without a
  `CARTO_API_KEY`, CARTO tiles show a watermark and a warning is issued
  once per session.

- **Basemap names in the layers control have changed.** They are now the
  provider names (for example `"Esri.WorldGrayCanvas"`) instead of
  `"Light"`, `"OSM"` and `"OSM HOT"`. The “Boundaries” overlay toggle
  has been removed from the layers control.

- **`place_server(choro_lab)` is now `choro_lab_rate`.** It is now
  combined with the indicator name to label the rate legend:

  ``` r

  # Before
  place_server(..., choro_lab = "Rate /100 000")
  # Now
  place_server(..., choro_lab_rate = "Rate /100 000")
  ```

- **`place_server(choro_pal)` has been removed.** The palette can now be
  chosen in the map options. Set the initial palette with the new
  `place_ui(choro_pal_default)` argument. **The default has changed from
  `"OrRd"` to `"Reds"`.** Only palette *names* are accepted (ColorBrewer
  or viridis, see the palette input). Custom vectors of colours are no
  longer supported.

  ``` r

  # Before
  place_server(..., choro_pal = "OrRd")
  # Now
  place_ui(..., choro_pal_default = "OrRd")
  ```

- **New arguments in the middle of the argument list:**
  `place_ui(choro_pal_default)` comes before `full_screen`, and
  `place_server(base_maps)` comes before `export_width`. Name your
  arguments if you passed these positionally.

- **Map options are now shown in a collapsible sidebar by default**
  (`use_sidebar = TRUE`) and are grouped into “Choropleth layer” and
  “Symbols layer” panels. Set `use_sidebar = FALSE` to get the popover
  back.

- When `count_vars` contains more than one variable, the choropleth
  layer now has its own “Indicator” and “Display” inputs, separate from
  the symbols layer. The choropleth no longer always follows the symbols
  layer’s count variable.

#### Person module (`person_ui()`)

- The default `opts_btn_lab` changed from `"options"` to `"Options"`.

#### Package requirements

- epishiny now requires **R \>= 4.1.0** (previously 2.10).
- `mapsf` is no longer a dependency. `htmltools` and `classInt` have
  been added to Imports.

### New features

- **[`epi_dashboard()`](https://epicentre-msf.github.io/epishiny/reference/epi_dashboard.md)**
  builds a complete dashboard (filter sidebar plus any of the time,
  place and person modules) in one call. Extra arguments in `...` are
  passed to every module function that accepts them.

- **Filter reset.** The filter sidebar now has a **Reset** button
  (labelled with `filter_ui(reset_btn_lab)`; set it to `NULL` to hide
  the button). It resets all filter inputs and returns the full dataset.
  To clear map and epicurve click filters at the same time, pass
  `app_data$filter_reset` to the `filter_reset` argument of
  [`time_server()`](https://epicentre-msf.github.io/epishiny/reference/time.md)
  and
  [`place_server()`](https://epicentre-msf.github.io/epishiny/reference/place.md).
  [`epi_dashboard()`](https://epicentre-msf.github.io/epishiny/reference/epi_dashboard.md)
  and the demo dashboards do this for you.

  ``` r

  app_data <- filter_server("filter", df, date_vars, group_vars)
  bar_click <- time_server("time", app_data$df, date_vars, filter_reset = app_data$filter_reset)
  map_click <- place_server("map", app_data$df, geo_data, filter_reset = app_data$filter_reset)
  ```

  To reset the filters from somewhere else in your app, pass a trigger
  to the new `filter_server(reset)` argument, for example
  `reset = reactive(input$my_button)`. `filter_reset` is a counter that
  goes up by one with each reset, whether it came from the button or
  from `reset`.

- **`time_ui(group_var_default)`** sets the grouping variable selected
  when the app starts. **`time_ui(date_interval_default)`** sets the
  date interval selected when the app starts.

- **Sidebar layout for options.**
  [`time_ui()`](https://epicentre-msf.github.io/epishiny/reference/time.md),
  [`place_ui()`](https://epicentre-msf.github.io/epishiny/reference/place.md)
  and
  [`person_ui()`](https://epicentre-msf.github.io/epishiny/reference/person.md)
  gain `use_sidebar`, `sidebar_title` and `sidebar_width` arguments.

- **Several date variables in the filter module.** The user picks which
  one to filter on, by day, epiweek, month, quarter or year (see
  Breaking changes above).

- **Group filters depend on each other.** The choices offered in each
  group filter are limited to values found in the data left after the
  other filters, adapted from the `datamods` package.

- **Group filter options show their counts**, e.g. “Male (47)”: the
  number of rows with that value in the data left after the date filter
  and the other group filters. Turn them off with
  `filter_server(show_counts = FALSE)`.

- **`filter_ui(wrapper)`** lets you place the filter UI somewhere other
  than a
  [`bslib::sidebar()`](https://rstudio.github.io/bslib/reference/sidebar.html).

- **Interactive age breaks** in the person module. With a numeric
  `age_var`, users can edit the age breaks in the options menu (new
  [`person_ui()`](https://epicentre-msf.github.io/epishiny/reference/person.md)
  arguments `age_breaks_lab`, `age_breaks_help` and
  `age_breaks_apply_lab`). `person_server(age_breaks)` sets the initial
  breaks.

- **Choropleth options in the place module:** palette (with a reverse
  option), method for computing class breaks, and number of breaks. The
  choropleth switch is disabled when the selected layer has no polygon
  geometries.

- New example datasets `df_ll_measles` (simulated measles linelist,
  Chad) and `sf_tcd` (Chad Mandoul region boundaries), plus a measles
  demo dashboard: `launch_demo_dashboard("measles")`.

### Minor improvements and bug fixes

- The default label for row counts in linelist data is now “Patients”
  instead of “N” (used in axis titles, legends, tooltips and missing
  data notes). Set `options(epishiny.count.label = "N")` to get the old
  label back, or any other label such as “Cases”.
- Date filters now work with date-time (`POSIXct`) columns. Previously
  the date range was compared with date-times incorrectly, so rows were
  not filtered. Bar-click filters in the place and person modules also
  work with date-time columns now.
- Clicking an epicurve bar no longer crashes the time module for
  intervals such as `"quarter"` or `"2 weeks"`. The highlight band on
  the clicked bar is now the full width of the interval (it was too
  narrow for months and years).
  [`time_ui()`](https://epicentre-msf.github.io/epishiny/reference/time.md)
  now gives a clear error if `date_intervals` contains an interval that
  can’t be used.
- The person module chart now appears once data arrives if the data was
  empty when the app started. Previously it stayed on “No data to
  display”.
- [`epi_dashboard()`](https://epicentre-msf.github.io/epishiny/reference/epi_dashboard.md)
  now clears the map and epicurve click filters when the filters are
  reset.
- Replaced
  [`dplyr::case_match()`](https://dplyr.tidyverse.org/reference/case_match.html),
  which is deprecated in dplyr 1.2.0.
- Highcharter axis label fonts are larger by default.
- Map tooltips now show the name, count, population and attack rate.
- With aggregated data, `get_geo_counts()` now computes all count
  variables, and the attack rate for each, in one pass.
- Clearer error messages and more input checks throughout the package.
- Added a testthat test suite and GitHub Actions workflows for
  `R CMD check` and test coverage.
