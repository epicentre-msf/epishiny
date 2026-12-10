# ==============================================================================
# TEST: FILTER MODULE SERVER FUNCTION
# Tests reactive behavior of filter_server() using shiny::testServer()
# ==============================================================================

# Test basic module initialization -----------------------------------------

test_that("filter_server initializes with single date variable", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      # Module should initialize
      expect_true(TRUE)

      # Should return a list with reactive functions
      returned <- session$getReturned()
      expect_type(returned, "list")
      expect_true("df" %in% names(returned))
      expect_true("filter_info" %in% names(returned))
      expect_true("filter_reset" %in% names(returned))

      # Each should be a reactive function
      expect_true(shiny::is.reactive(returned$df))
      expect_true(shiny::is.reactive(returned$filter_info))
    }
  )
})

test_that("filter_server initializes with multiple date variables", {
  df_test <- make_test_linelist(100)
  df_test$date_onset <- df_test$date - sample(1:5, 100, replace = TRUE)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Report Date" = "date", "Onset Date" = "date_onset"),
      group_vars = NULL
    ),
    {
      expect_true(TRUE)
    }
  )
})

test_that("filter_server initializes with group variables", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = c("Region" = "region", "Outcome" = "outcome")
    ),
    {
      expect_true(TRUE)
    }
  )
})

# Test date filtering --------------------------------------------------------
# The date filter is a switch (dt_enabled), a date variable (dt_var), an
# interval (dt_grain) and the From/To controls of that interval. make_test_linelist()
# has one row a day from Mon 2024-01-01 to 2024-04-09.

test_that("date filter is off by default: all rows returned", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      # a range is set but the switch is off
      session$setInputs(dt_grain = "day", dt_exact = as.Date(c("2024-01-01", "2024-01-10")))
      session$setInputs(go = 1)
      expect_equal(nrow(session$getReturned()$df()), 100)
    }
  )
})

test_that("day range filters to the dates picked", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "day",
        dt_exact = as.Date(c("2024-01-05", "2024-01-14"))
      )
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()

      expect_equal(nrow(df_filtered), 10)
      expect_equal(range(df_filtered$date), as.Date(c("2024-01-05", "2024-01-14")))
    }
  )
})

test_that("day range with the same start and end keeps that day", {
  df_test <- make_test_linelist(100)
  one_day <- df_test$date[50]

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(one_day, one_day))
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()
      expect_equal(nrow(df_filtered), 1)
      expect_equal(df_filtered$date, one_day)
    }
  )
})

test_that("week range runs from the first week's start to the last week's end", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      # weeks starting Mon 8 Jan and Mon 15 Jan: 8 to 21 Jan
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "week",
        dt_week_from = "2024-01-08",
        dt_week_to = "2024-01-15"
      )
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()

      expect_equal(nrow(df_filtered), 14)
      expect_equal(range(df_filtered$date), as.Date(c("2024-01-08", "2024-01-21")))
    }
  )
})

test_that("month range runs to the end of the last month", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "month",
        dt_month_from = "2024-02-01",
        dt_month_to = "2024-02-01"
      )
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()

      # 2024 is a leap year
      expect_equal(nrow(df_filtered), 29)
      expect_equal(range(df_filtered$date), as.Date(c("2024-02-01", "2024-02-29")))
    }
  )
})

test_that("a From after the To is treated as the reverse range", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "month",
        dt_month_from = "2024-02-01",
        dt_month_to = "2024-01-01"
      )
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()
      expect_equal(range(df_filtered$date), as.Date(c("2024-01-01", "2024-02-29")))
    }
  )
})

test_that("only the controls of the selected interval apply", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "day",
        dt_exact = as.Date(c("2024-01-01", "2024-01-03")),
        dt_month_from = "2024-02-01",
        dt_month_to = "2024-02-01"
      )
      session$setInputs(go = 1)
      expect_equal(nrow(session$getReturned()$df()), 3)

      session$setInputs(dt_grain = "month")
      session$setInputs(go = 2)
      expect_equal(nrow(session$getReturned()$df()), 29)
    }
  )
})

test_that("empty interval controls leave the data unfiltered", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = c("Date" = "date")),
    {
      # switched on, but the calendar range was cleared
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = NULL)
      session$setInputs(go = 1)
      expect_equal(nrow(session$getReturned()$df()), 100)
      expect_null(session$getReturned()$filter_info())
    }
  )
})

test_that("with several date variables, the selected one is filtered", {
  df_test <- make_test_linelist(100)
  df_test$date_onset <- df_test$date - 10

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Report" = "date", "Onset" = "date_onset")
    ),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "day",
        dt_exact = as.Date(c("2024-01-01", "2024-01-10"))
      )
      # no variable picked yet: the first one is used
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()
      expect_equal(range(df_filtered$date), as.Date(c("2024-01-01", "2024-01-10")))

      session$setInputs(dt_var = "date_onset")
      session$setInputs(go = 2)
      df_filtered <- session$getReturned()$df()
      expect_equal(range(df_filtered$date_onset), as.Date(c("2024-01-01", "2024-01-10")))
      expect_equal(range(df_filtered$date), as.Date(c("2024-01-11", "2024-01-20")))
    }
  )
})

test_that("unnamed date_vars are accepted", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(id = "filter", df = df_test, date_vars = "date"),
    {
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = as.Date(c("2024-01-01", "2024-01-02")))
      session$setInputs(go = 1)
      expect_equal(nrow(session$getReturned()$df()), 2)
      expect_match(session$getReturned()$filter_info(), "date: 01/Jan/24 - 02/Jan/24", fixed = TRUE)
    }
  )
})

# Test group filtering integration -----------------------------------------
# Note: Detailed group filtering logic is tested in test-select-group-server.R
# These tests verify that filter_server properly integrates with select_group_server

test_that("filter_server integrates with group filtering", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = c("Region" = "region")
    ),
    {
      # Group filtering is handled by the select_group submodule
      # Inputs are namespaced as "group-filters-{varname}"
      session$setInputs(`group-filters-region` = "Region1")

      # Click filter button
      session$setInputs(go = 1)

      # Get filtered data
      returned_list <- session$getReturned()
      df_filtered <- returned_list$df()

      # Should be filtered by group
      expect_true(all(df_filtered$region == "Region1"))
      expect_lt(nrow(df_filtered), 100)
    }
  )
})

# Test combined date and group filtering ----------------------------------

test_that("combined date and group filters work together", {
  df_test <- make_test_linelist(100)
  date_range <- range(df_test$date)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = c("Region" = "region")
    ),
    {
      # Set both filters (group filter uses namespaced input)
      session$setInputs(
        dt_enabled = TRUE, dt_grain = "day", dt_exact = c(date_range[1], date_range[1] + 10),
        `group-filters-region` = "Region1"
      )

      # Click filter button
      session$setInputs(go = 1)

      # Get filtered data
      returned_list <- session$getReturned()
      df_filtered <- returned_list$df()

      # Should satisfy both conditions
      expect_true(all(df_filtered$date >= date_range[1] & df_filtered$date <= date_range[1] + 10))
      expect_true(all(df_filtered$region == "Region1"))
      expect_lt(nrow(df_filtered), 100)
    }
  )
})

# Test filter reset functionality ------------------------------------------
# Note: Reset functionality is currently commented out in filter_server
# This test is kept for when/if reset functionality is re-enabled

test_that("built-in reset button clears all filters and emits filter_reset", {
  df_test <- make_test_linelist(100)
  date_range <- range(df_test$date)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = c("Region" = "region")
    ),
    {
      returned_list <- session$getReturned()
      expect_null(returned_list$filter_reset())

      # Set filters and apply
      session$setInputs(
        dt_enabled = TRUE, dt_grain = "day", dt_exact = c(date_range[1], date_range[1] + 10),
        `group-filters-region` = "Region1"
      )
      session$setInputs(go = 1)
      expect_lt(nrow(returned_list$df()), 100)
      expect_false(is.null(returned_list$filter_info()))

      # Click reset button
      session$setInputs(reset = 1)
      expect_equal(nrow(returned_list$df()), 100)
      expect_null(returned_list$filter_info())
      expect_equal(returned_list$filter_reset(), 1)

      # a second reset emits a new value so connected modules react again
      session$setInputs(reset = 2)
      expect_equal(returned_list$filter_reset(), 2)
    }
  )
})

test_that("external reset trigger resets filters and emits filter_reset", {
  df_test <- make_test_linelist(100)
  date_range <- range(df_test$date)
  trigger <- shiny::reactiveVal(NULL)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      reset = trigger
    ),
    {
      returned_list <- session$getReturned()
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(date_range[1], date_range[1] + 10))
      session$setInputs(go = 1)
      expect_lt(nrow(returned_list$df()), 100)

      trigger("reset")
      session$flushReact()
      expect_equal(nrow(returned_list$df()), 100)
      expect_equal(returned_list$filter_reset(), 1)

      # built-in button and external trigger share one counter
      session$setInputs(reset = 1)
      expect_equal(returned_list$filter_reset(), 2)
    }
  )
})

test_that("date filter works with date-time (POSIXct) columns", {
  df_test <- make_test_linelist(100)
  df_test$date <- as.POSIXct(paste(df_test$date, "14:30:00"), tz = "UTC")
  start <- as.Date("2024-01-05")
  end <- as.Date("2024-01-14")

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date")
    ),
    {
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(start, end))
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()

      # all 10 days in range kept, including the afternoon of the end date
      expect_equal(nrow(df_filtered), 10)
      expect_true(all(as.Date(df_filtered$date) >= start))
      expect_true(all(as.Date(df_filtered$date) <= end))
    }
  )
})

test_that("data_date_range returns calendar dates for Date and POSIXct", {
  d <- as.Date(c("2024-01-01", NA, "2024-02-01"))
  expect_equal(data_date_range(d), as.Date(c("2024-01-01", "2024-02-01")))
  dt <- as.POSIXct(c("2024-01-01 23:00", "2024-02-01 08:00"), tz = "UTC")
  rng <- data_date_range(dt)
  expect_s3_class(rng, "Date")
  # subtracting days works in days, not seconds
  expect_equal(rng[2] - 29, as.Date("2024-01-03"))
})

test_that("date filter UI has the switch, variable, interval and range inputs", {
  ui <- as.character(htmltools::renderTags(
    filter_ui("filter", date_vars = c("Report" = "date", "Onset" = "date_onset"), wrapper = htmltools::tagList)
  )$html)
  for (id in c("dt_enabled", "dt_var", "dt_grain", "dt_week_from", "dt_week_to", "dt_month_from", "dt_month_to", "dt_exact")) {
    expect_match(ui, paste0("filter-", id), fixed = TRUE)
  }
  expect_no_match(ui, "include_na", fixed = TRUE)
  expect_match(ui, "Onset", fixed = TRUE)
})

test_that("date variable picker is hidden with a single date variable", {
  render <- function(date_vars) {
    as.character(htmltools::renderTags(
      filter_ui("filter", date_vars = date_vars, wrapper = htmltools::tagList)
    )$html)
  }
  # the picker input is still rendered (bound), inside a d-none wrapper
  one <- render(c("Date" = "date"))
  expect_match(one, "filter-dt_var", fixed = TRUE)
  expect_match(one, "d-none", fixed = TRUE)
  expect_no_match(render(c("Report" = "date", "Onset" = "date_onset")), "d-none", fixed = TRUE)
})

test_that("filter_ui checks date_interval_default", {
  expect_error(filter_ui("filter", date_vars = "date", date_interval_default = "year"))
  ui <- as.character(htmltools::renderTags(
    filter_ui("filter", date_vars = "date", date_interval_default = "month", wrapper = htmltools::tagList)
  )$html)
  expect_match(ui, 'value="month"[^>]*checked', perl = TRUE)
})

test_that("check_filter_intervals validates and labels intervals", {
  # default: week if offered, otherwise the first
  expect_equal(check_filter_intervals(c("day", "week"))$default, "week")
  expect_equal(check_filter_intervals(c("year", "month"))$default, "year")

  # unnamed values are capitalised, names are kept
  out <- check_filter_intervals(c(Jour = "day", "quarter"), "quarter")
  expect_equal(out$intervals, c(Jour = "day", Quarter = "quarter"))
  expect_equal(out$default, "quarter")

  expect_error(check_filter_intervals(c("week", "2 weeks")), "Unsupported")
  expect_error(check_filter_intervals(character(0)))
  expect_error(check_filter_intervals(c("week", "week")), "duplicates")
  expect_error(check_filter_intervals(c("day", "month"), "week"), "must be one of")
  expect_error(
    filter_server("filter", df = data.frame(date = Sys.Date()), date_vars = "date", date_intervals = "fortnight"),
    "Unsupported"
  )
})

test_that("filter_ui builds controls for the chosen intervals only", {
  ui <- as.character(htmltools::renderTags(
    filter_ui(
      "filter",
      date_vars = "date",
      date_intervals = c("Week" = "week", "Year" = "year"),
      wrapper = htmltools::tagList
    )
  )$html)
  expect_match(ui, "filter-dt_week_from", fixed = TRUE)
  expect_match(ui, "filter-dt_year_to", fixed = TRUE)
  expect_no_match(ui, "filter-dt_month_from", fixed = TRUE)
  expect_no_match(ui, "filter-dt_exact", fixed = TRUE)
  expect_match(ui, ">\\s*Year\\s*<")
})

test_that("interval buttons are hidden when only one interval is offered", {
  render <- function(intervals) {
    as.character(htmltools::renderTags(
      filter_ui(
        "filter",
        date_vars = c("Report" = "date", "Onset" = "date_onset"),
        date_intervals = intervals,
        wrapper = htmltools::tagList
      )
    )$html)
  }
  expect_match(render("month"), "d-none", fixed = TRUE)
  expect_no_match(render(c("month", "year")), "d-none", fixed = TRUE)
})

test_that("quarter and year ranges run to the end of the last period", {
  df_test <- make_test_linelist(400)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      date_intervals = c("quarter", "year")
    ),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "quarter",
        dt_quarter_from = "2024-04-01",
        dt_quarter_to = "2024-04-01"
      )
      session$setInputs(go = 1)
      df_filtered <- session$getReturned()$df()
      expect_equal(range(df_filtered$date), as.Date(c("2024-04-01", "2024-06-30")))
      expect_match(session$getReturned()$filter_info(), "Date: 2024-Q2", fixed = TRUE)

      session$setInputs(dt_grain = "year", dt_year_from = "2025-01-01", dt_year_to = "2025-01-01")
      session$setInputs(go = 2)
      df_filtered <- session$getReturned()$df()
      # the data run to 2025-02-03 (400 days from 2024-01-01)
      expect_equal(range(df_filtered$date), as.Date(c("2025-01-01", "2025-02-03")))
      expect_match(session$getReturned()$filter_info(), "Date: 2025", fixed = TRUE)

      # an interval that is not offered falls back to the default (quarter)
      session$setInputs(dt_grain = "month")
      session$setInputs(go = 3)
      expect_match(session$getReturned()$filter_info(), "Date: 2024-Q2", fixed = TRUE)
    }
  )
})

test_that("period_start, period_end and period_label agree for every interval", {
  d <- as.Date(c("2024-02-29", "2024-12-31"))
  expect_equal(period_end(d, "month"), as.Date(c("2024-02-29", "2024-12-31")))
  expect_equal(period_start(d, "quarter"), as.Date(c("2024-01-01", "2024-10-01")))
  expect_equal(period_end(d, "quarter"), as.Date(c("2024-03-31", "2024-12-31")))
  expect_equal(period_end(d, "year"), as.Date(c("2024-12-31", "2024-12-31")))
  expect_equal(period_end(as.Date("2024-01-03"), "week", week_start = 1), as.Date("2024-01-07"))
  expect_equal(period_label(d, "quarter"), c("2024-Q1", "2024-Q4"))
  expect_equal(period_label(d, "year"), c("2024", "2024"))
  expect_equal(period_label(d, "day"), c("29/Feb/24", "31/Dec/24"))
})

# Test filter info text generation -----------------------------------------

test_that("filter_info shows date range for single date", {
  df_test <- make_test_linelist(100)
  date_range <- range(df_test$date)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      # Set date filter
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(date_range[1], date_range[1] + 10))

      # Click filter button
      session$setInputs(go = 1)

      # Get filter info
      returned_list <- session$getReturned()
      fi <- returned_list$filter_info()

      # Should contain filter info
      expect_type(fi, "character")
      expect_match(fi, "Filters applied")
      expect_match(fi, "Date: 01/Jan/24 - 11/Jan/24", fixed = TRUE)
    }
  )
})

test_that("filter_info describes the range in the interval it was picked in", {
  df_test <- make_test_linelist(100)
  df_test$date_onset <- df_test$date

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Report" = "date", "Onset" = "date_onset")
    ),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_var = "date_onset",
        dt_grain = "week",
        dt_week_from = "2024-01-08",
        dt_week_to = "2024-01-15"
      )
      session$setInputs(go = 1)
      expect_match(session$getReturned()$filter_info(), "Onset: 2024-W2 - 2024-W3", fixed = TRUE)

      session$setInputs(dt_grain = "month", dt_month_from = "2024-02-01", dt_month_to = "2024-02-01")
      session$setInputs(go = 2)
      expect_match(session$getReturned()$filter_info(), "Onset: Feb 2024", fixed = TRUE)

      # switched off: no date filter info
      session$setInputs(dt_enabled = FALSE)
      session$setInputs(go = 3)
      expect_null(session$getReturned()$filter_info())
    }
  )
})

test_that("date_period_choices lists every week and month in the range", {
  ch <- date_period_choices(as.Date(c("2026-06-24", "2026-08-02")), week_start = 1)

  expect_equal(
    unname(ch$week),
    c("2026-06-22", "2026-06-29", "2026-07-06", "2026-07-13", "2026-07-20", "2026-07-27")
  )
  expect_equal(names(ch$week)[1], "2026-W26 (Jun 22-28)")
  expect_equal(names(ch$week)[2], "2026-W27 (Jun 29 - Jul 05)")
  expect_equal(ch$month, c("Jun 2026" = "2026-06-01", "Jul 2026" = "2026-07-01", "Aug 2026" = "2026-08-01"))

  # weeks starting on Sunday
  ch_sun <- date_period_choices(as.Date(c("2026-06-24", "2026-06-30")), week_start = 7)
  expect_equal(unname(ch_sun$week), c("2026-06-21", "2026-06-28"))

  # quarters and years; day has no list (it uses a calendar)
  ch_qy <- date_period_choices(as.Date(c("2025-11-20", "2026-02-03")), c("day", "quarter", "year"))
  expect_named(ch_qy, c("quarter", "year"))
  expect_equal(ch_qy$quarter, c("2025-Q4" = "2025-10-01", "2026-Q1" = "2026-01-01"))
  expect_equal(ch_qy$year, c("2025" = "2025-01-01", "2026" = "2026-01-01"))
})

test_that("format_date_range collapses a single period", {
  expect_equal(format_date_range(as.Date(c("2024-02-01", "2024-02-29")), "month"), "Feb 2024")
  expect_equal(format_date_range(as.Date(c("2024-01-01", "2024-03-31")), "month"), "Jan 2024 - Mar 2024")
  expect_equal(format_date_range(as.Date(c("2024-01-05", "2024-01-05")), "day"), "05/Jan/24")
})

test_that("filter_info is NULL when no filters applied", {
  df_test <- make_test_linelist(100)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      # Don't set any filters, just click go
      session$setInputs(go = 1)

      # Get filter info
      returned_list <- session$getReturned()
      fi <- returned_list$filter_info()

      # Should be NULL or empty
      expect_true(is.null(fi) || length(fi) == 0 || fi == "")
    }
  )
})

# Test edge cases ----------------------------------------------------------

test_that("filter_server handles empty data", {
  # Create empty data frame with proper structure
  df_empty <- data.frame(
    date = as.Date(character(0)),
    region = character(0),
    stringsAsFactors = FALSE
  )

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_empty,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      session$setInputs(go = 1)

      # Should not error
      returned_list <- session$getReturned()
      df <- returned_list$df()
      expect_s3_class(df, "data.frame")
      expect_equal(nrow(df), 0)
    }
  )
})

test_that("filter_server handles all dates filtered out", {
  df_test <- make_test_linelist(100)
  future_date <- max(df_test$date) + 100

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      # Set date range that excludes all data
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(future_date, future_date + 10))

      # Click filter button
      session$setInputs(go = 1)

      # Get filtered data
      returned_list <- session$getReturned()
      df_filtered <- returned_list$df()

      # Should return empty data frame
      expect_equal(nrow(df_filtered), 0)
    }
  )
})

test_that("filter_server handles NA dates correctly", {
  df_test <- make_test_linelist(100)
  df_test$date[1:10] <- NA
  date_range <- range(df_test$date, na.rm = TRUE)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = NULL
    ),
    {
      # Set date filter
      session$setInputs(dt_enabled = TRUE, dt_grain = "day", dt_exact = c(date_range[1], date_range[1] + 10))

      # Click filter button
      session$setInputs(go = 1)

      # Get filtered data
      returned_list <- session$getReturned()
      df_filtered <- returned_list$df()

      # NA dates should be excluded
      expect_false(any(is.na(df_filtered$date)))

      # even over the full range, while the filter is on
      session$setInputs(dt_exact = date_range)
      session$setInputs(go = 2)
      expect_equal(nrow(returned_list$df()), 90)

      # switched off, they are back
      session$setInputs(dt_enabled = FALSE)
      session$setInputs(go = 3)
      expect_equal(sum(is.na(returned_list$df()$date)), 10)
    }
  )
})

# Test group filter option counts ------------------------------------------

test_that("vs_choices_counts labels each option with its row count", {
  ch <- vs_choices_counts(c("b", "a", "b", "b"))
  expect_s3_class(ch, "vs_choices")
  expect_equal(ch$choices$value, c("a", "b"))
  expect_equal(
    ch$choices$label,
    c("a <span class='vs-count'>(1)</span>", "b <span class='vs-count'>(3)</span>")
  )
})

test_that("vs_choices_counts keeps factor level order and formats large counts", {
  f <- factor(rep(c("z", "a"), c(1500, 2)), levels = c("z", "a"))
  ch <- vs_choices_counts(f)
  expect_equal(ch$choices$value, c("z", "a"))
  expect_match(ch$choices$label[1], "(1 500)", fixed = TRUE)
})

test_that("vs_choices_counts gives no choices for no rows", {
  # used to crash the session: a zero-length column made one empty label
  ch <- vs_choices_counts(character(0))
  expect_length(ch$choices$value, 0)
  expect_length(ch$choices$label, 0)
})

test_that("vs_choices_counts escapes HTML in option values", {
  ch <- vs_choices_counts(c("<b>x</b>", "a & b"))
  expect_equal(ch$choices$value, c("<b>x</b>", "a & b"))
  expect_match(ch$choices$label[1], "&lt;b&gt;x&lt;/b&gt;", fixed = TRUE)
  expect_match(ch$choices$label[2], "a &amp; b", fixed = TRUE)
})

test_that("vs_choices_counts without counts returns the plain sorted values", {
  expect_equal(vs_choices_counts(c("b", "a", "b"), show_counts = FALSE), c("a", "b"))
})

test_that("filter_server converts NA in group variables to factor levels", {
  df_test <- make_test_linelist(100)
  df_test$region[1:10] <- NA

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      group_vars = c("Region" = "region")
    ),
    {
      # Click filter button to trigger data processing
      session$setInputs(go = 1)

      # Get filtered data
      returned_list <- session$getReturned()
      df_filtered <- returned_list$df()

      # NA values should be converted to "(Missing)" factor level
      missing_label <- getOption("epishiny.na.label", "(Missing)")
      expect_true(missing_label %in% levels(df_filtered$region))
      expect_equal(sum(df_filtered$region == missing_label), 10)
    }
  )
})

test_that("sidebar filter info shows an epicurve bar click alongside a week range", {
  df_test <- make_test_linelist(100)
  bar_click <- shiny::reactiveVal(NULL)

  testServer(
    filter_server,
    args = list(
      id = "filter",
      df = df_test,
      date_vars = c("Date" = "date"),
      time_filter = bar_click
    ),
    {
      session$setInputs(
        dt_enabled = TRUE,
        dt_grain = "week",
        dt_week_from = "2024-01-08",
        dt_week_to = "2024-01-29"
      )
      session$setInputs(go = 1)
      expect_no_match(output$filter_info$html, "Period:", fixed = TRUE)

      bar_click(list(lab = "2024-W3"))
      session$flushReact()
      html <- as.character(output$filter_info$html)
      expect_match(html, "Date: 2024-W2 - 2024-W5", fixed = TRUE)
      expect_match(html, "Period: 2024-W3", fixed = TRUE)
    }
  )
})
