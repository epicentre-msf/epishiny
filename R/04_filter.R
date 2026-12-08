#' Filter module
#'
#' Filter linelist data using a sidebar with shiny inputs.
#'
#' The date filter is off until the user switches it on. They then pick one of
#' `date_vars` and a range of epiweeks, months or days. While it is on, rows where
#' that date is missing are excluded. Group filters are linked: each lists only the
#' values left after the date filter and the other group filters, with the number
#' of rows for each (see `show_counts`).
#'
#' @rdname filter
#'
#' @param id Module id. Must be the same in both the UI and server function to link the two.
#' @param date_vars named character vector of date variables for filtering. Names are used as variable labels in the UI.
#' @param group_vars named character vector of categorical variables for the data grouping input. Names are used as variable labels.
#' @param title The title of the sidebar.
#' @param date_filters_lab The label for the date filter accordion panel.
#' @param date_switch_lab The label for the switch that turns date filtering on and off.
#'   Date filtering is off until the user turns it on.
#' @param date_intervals The date intervals the user can pick a range in: any of `"day"`,
#'   `"week"`, `"month"`, `"quarter"` and `"year"`, in the order they should appear. Names are
#'   used as button labels (unnamed values are capitalised, e.g. `"Year"`). Day ranges are
#'   picked from a calendar; the others from lists of the weeks, months, quarters or years in
#'   the data. With a single interval, the interval buttons are hidden. Pass the same
#'   `date_intervals` and `date_interval_default` to `filter_ui()` and `filter_server()`.
#' @param date_interval_default The date interval selected when the app starts and after a reset:
#'   one of `date_intervals`. Defaults to `"week"` if it is offered, otherwise the first interval.
#' @param date_from_lab,date_to_lab Labels for the start and end of the ranges picked from lists.
#' @param group_filters_lab The label for the group filters accordion panel.
#' @param filter_btn_lab The label for the filter data button.
#' @param filter_btn_tooltip The tooltip for the filter data button.
#' @param reset_btn_lab The label for the reset button, which resets all filters (including map and
#'   epicurve click filters, if `filter_reset` is passed to those modules). Set to `NULL` to hide the button.
#' @param bg The background color of the sidebar.
#' @param wrapper A function that wraps the sidebar UI elements. Defaults to [bslib::sidebar].
#'   Change if you don't want the filter UI to be a sidebar.
#'
#' @return A UI `wrapper` with date filters, group filters, and action buttons.
#'
#' @import shiny
#' @export
#' @example inst/examples/docs/app.R
filter_ui <- function(
  id,
  date_vars = NULL,
  group_vars = NULL,
  title = tags$span(bsicons::bs_icon("filter"), "Filters"),
  date_filters_lab = "Date filter",
  date_switch_lab = "Filter by date?",
  date_intervals = c("Day" = "day", "Week" = "week", "Month" = "month"),
  date_interval_default = NULL,
  date_from_lab = "From",
  date_to_lab = "To",
  group_filters_lab = "Group filters",
  filter_btn_lab = "update",
  filter_btn_tooltip = "Click here to apply filters and update the graphics",
  reset_btn_lab = "Reset",
  bg = "#fff",
  wrapper = \(...) bslib::sidebar(..., id = id, bg = bg)
) {
  ns <- NS(id)

  if (is.null(date_vars) && is.null(group_vars)) {
    cli::cli_abort("At least one of date_vars or group_vars must be provided to use the filter module.")
  }

  # Ensure date_vars has names (use values as names if missing)
  if (!is.null(date_vars) && !rlang::is_named(date_vars)) {
    date_vars <- rlang::set_names(date_vars)
  }

  intervals <- check_filter_intervals(date_intervals, date_interval_default)

  date_accordion <- if (length(date_vars)) {
    bslib::accordion_panel(
      title = date_filters_lab,
      date_filter_panel(
        ns,
        date_vars,
        switch_lab = date_switch_lab,
        intervals = intervals$intervals,
        interval_default = intervals$default,
        from_lab = date_from_lab,
        to_lab = date_to_lab
      )
    )
  } else {
    NULL
  }

  group_accordion <- if (length(group_vars)) {
    bslib::accordion_panel(
      title = group_filters_lab,
      select_group_ui(
        id = ns("group-filters"),
        params = group_vars_to_params(group_vars),
        vs_args = list(showValueAsTags = FALSE, search = TRUE, disableSelectAll = TRUE), # , updateOn = "close"
        inline = FALSE
        # btn_reset_label = NULL
      )
    )
  } else {
    NULL
  }

  panels <- list(date_accordion, group_accordion) |> purrr::compact()

  wrapper(
    div(
      class = "d-flex justify-content-between align-items-center",
      tags$h5(title),
      bslib::input_task_button(
        id = ns("go"),
        label = filter_btn_lab,
        icon = icon("refresh"),
        label_busy = "processing",
        class = "btn-sm",
        type = "link"
      ) |>
        bslib::tooltip(
          filter_btn_tooltip,
          id = ns("tt-filter"),
          placement = "bottom"
        ),
      if (!is.null(reset_btn_lab)) {
        # plain button with the same classes as the task button above
        # (btn btn-link btn-sm) so both share size and styling
        tags$button(
          id = ns("reset"),
          type = "button",
          class = "btn btn-link btn-sm action-button",
          icon("rotate-left"),
          reset_btn_lab
        )
      }
    ),
    bslib::accordion(
      open = length(panels) == 1,
      multiple = FALSE,
      !!!panels
    ),
    uiOutput(ns("filter_info"))
  )
}


#' @param df Data frame or tibble of patient level or aggregated data. Can be either a shiny reactive or static dataset.
#' @param date_vars named character vector of date variables in the data frame to be filtered on.
#'   Names are used as labels, values as column names. The user filters on one of them at a time;
#'   when the date filter is on, rows where that date is missing are excluded.
#' @param show_counts Show, next to each group filter option, the number of rows that have it,
#'   e.g. "Male (47)". Counts follow the date filter and the other group filters. Default `TRUE`.
#' @param time_filter supply the output of [time_server()] here to add
#'  its filter information to the filter sidebar
#' @param place_filter supply the output of [place_server()] here to add
#'  its filter information to the filter sidebar
#' @param reset A [shiny::reactive()] or [shiny::reactiveVal()] used as an external
#'  trigger to reset all filter inputs to their initial values, clear the displayed
#'  filter info, and return the unfiltered dataset, in the same way as the built-in reset
#'  button. The reset fires whenever the reactive emits a new non-`NULL` value
#'  (e.g. `reactive(input$my_button)`). Use it to reset the filters from elsewhere in your app.
#'
#' @return `filter_server()` returns a plain list (not a reactive) of three reactives:
#'   * `df`: the filtered data.
#'   * `filter_info`: HTML text describing the filters applied, or `NULL`.
#'   * `filter_reset`: a counter that increases each time the filters are reset (by the
#'     reset button or `reset`). Pass it to [time_server()] and [place_server()] so their
#'     click filters are cleared too.
#'
#'   Access them as `app_data$df` etc. (not `app_data()$df`) and pass them, without calling them,
#'   to the `df`, `filter_info` and `filter_reset` arguments of the time, place and person modules.
#'
#'
#' @rdname filter
#' @export
filter_server <- function(
  id,
  df,
  date_vars = NULL,
  group_vars = NULL,
  time_filter = shiny::reactiveVal(),
  place_filter = shiny::reactiveVal(),
  reset = shiny::reactiveVal(),
  date_intervals = c("Day" = "day", "Week" = "week", "Month" = "month"),
  date_interval_default = NULL,
  show_counts = TRUE
) {
  intervals <- check_filter_intervals(date_intervals, date_interval_default)
  date_intervals <- intervals$intervals
  date_interval_default <- intervals$default
  if (!is.null(date_vars) && !rlang::is_named(date_vars)) {
    date_vars <- rlang::set_names(date_vars)
  }

  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns

      if (is.null(date_vars) && is.null(group_vars)) {
        cli::cli_abort("At least one of date_vars or group_vars must be provided to use the filter module.")
      }

      # ==========================================================================
      # DATA
      # ==========================================================================

      rv <- reactiveValues(
        df = NULL,
        filter_info = NULL,
        filter_reset = NULL
      )

      # a reset can come from the built-in reset button or the external `reset`
      # trigger. both increment a counter, so each reset is a new value
      reset_trigger <- reactiveVal(NULL)
      fire_reset <- function() reset_trigger((reset_trigger() %||% 0) + 1)
      observe(fire_reset()) |>
        shiny::bindEvent(reset(), ignoreInit = TRUE, ignoreNULL = TRUE)
      observe(fire_reset()) |>
        shiny::bindEvent(input$reset, ignoreInit = TRUE, ignoreNULL = TRUE)

      df_mod <- reactive({
        df_out <- force_reactive(df)
        # Only mutate group vars if they exist
        if (length(group_vars)) {
          df_out <- df_out |>
            dplyr::mutate(
              dplyr::across(
                unname(group_vars),
                \(x) forcats::fct_na_value_to_level(x, level = getOption("epishiny.na.label", "(Missing)"))
              )
            )
        }
        df_out
      })

      observe({
        rv$df <- df_mod()
      })

      # ==========================================================================
      # DATE FILTER INPUTS
      # ==========================================================================

      # The date variable being filtered on: the first one until the user picks
      # another (the picker is hidden when there is only one)
      date_var <- reactive({
        var <- input$dt_var
        if (isTruthy(var) && var %in% date_vars) var else unname(date_vars)[1]
      })

      # The selected date interval (day, week or month)
      date_grain <- reactive({
        grain <- input$dt_grain
        if (isTruthy(grain) && grain %in% date_intervals) grain else date_interval_default
      })

      # Fill the From/To choices from the data, whenever the date variable or
      # the data change (including once at startup)
      if (length(date_vars)) {
        observe({
          populate_date_choices(session, df_mod()[[date_var()]], date_intervals)
        }) |>
          shiny::bindEvent(date_var(), df_mod())
      }

      # The selected range as c(from, to) Dates, or NULL while the controls of
      # the selected interval are empty (choices not yet sent, or the calendar
      # range cleared). Week and month ranges run to the end of the last period.
      resolved_range <- reactive({
        grain <- date_grain()
        rng <- if (grain == "day") {
          input$dt_exact
        } else {
          c(input[[paste0("dt_", grain, "_from")]], input[[paste0("dt_", grain, "_to")]])
        }
        if (length(rng) != 2 || !all(nzchar(as.character(rng)))) {
          return(NULL)
        }
        rng <- as.Date(rng)
        if (anyNA(rng)) {
          return(NULL)
        }
        # a From after the To is a selection slip, not an empty range
        rng <- sort(rng)
        c(rng[1], period_end(rng[2], grain))
      })

      # The range to filter on: NULL unless the date filter is switched on
      active_range <- reactive({
        if (length(date_vars) && isTRUE(input$dt_enabled)) resolved_range() else NULL
      })

      # ==========================================================================
      # FILTER DATA
      # ==========================================================================

      # Date filtering: one date variable at a time; rows where it is missing
      # are excluded while the filter is on
      df_date_filtered <- reactive({
        df_out <- df_mod()
        rng <- active_range()
        if (!is.null(rng)) {
          # compare on calendar dates so Date and date-time (POSIXct) columns both work
          col_dates <- lubridate::as_date(df_out[[date_var()]])
          df_out <- df_out |>
            dplyr::filter(!is.na(col_dates) & col_dates >= rng[1] & col_dates <= rng[2])
        }
        df_out
      })

      # Group filtering (only if group_vars provided)
      # Choose input based on whether date filtering is available
      df_group_filtered <- if (length(group_vars)) {
        select_group_server(
          id = "group-filters",
          data_r = df_date_filtered,
          vars_r = unname(group_vars),
          reset_external = reset_trigger,
          show_counts = show_counts
        )
      } else {
        # No group filtering, return date-filtered data
        df_date_filtered
      }

      # Update the reactive value when filter button is clicked
      observe({
        rv$df <- df_group_filtered()
      }) |>
        bindEvent(input$go, ignoreNULL = TRUE, ignoreInit = TRUE)

      # ==========================================================================
      # FILTER INFORMATION TEXT OUTPUT
      # ==========================================================================
      observe({
        # Generate filter info for the date filter. Shown whenever the filter is
        # on, even over the full range, since it still excludes missing dates
        date_filters <- NULL
        rng <- active_range()
        if (!is.null(rng)) {
          var_lab <- names(date_vars)[match(date_var(), date_vars)]
          date_filters <- glue::glue("{var_lab}: {format_date_range(rng, date_grain())}")
        }

        # Generate filter info for group filters
        group_filters <- NULL
        if (length(group_vars)) {
          group_inputs <- attr(df_group_filtered(), "inputs")
          group_filters <- purrr::map2(
            unname(group_vars),
            names(group_vars),
            ~ {
              if (length(group_inputs[[.x]])) {
                glue::glue("{.y}: {glue::glue_collapse(group_inputs[[.x]], sep = ', ')}")
              }
            }
          ) |>
            purrr::compact() |>
            purrr::list_simplify()
        }

        # Build final filter info string
        if (!is.null(date_filters) || !is.null(group_filters)) {
          fi_out <- "<b>Filters applied</b>"
          if (!is.null(date_filters)) {
            fi_out <- glue::glue("{fi_out}</br>{glue::glue_collapse(date_filters, sep = '</br>')}")
          }
          if (!is.null(group_filters)) {
            fi_out <- glue::glue("{fi_out}</br>{glue::glue_collapse(group_filters, sep = '</br>')}")
          }
          rv$filter_info <- fi_out
        } else {
          rv$filter_info <- NULL
        }
      }) |>
        shiny::bindEvent(input$go, ignoreNULL = FALSE, ignoreInit = TRUE)

      output$filter_info <- renderUI({
        fi <- rv$filter_info
        tf <- time_filter()
        pf <- place_filter()
        fi <- format_filter_info(fi, tf, pf)
        shiny::helpText(shiny::HTML(fi))
      })

      # ==========================================================================
      # RESET (built-in button or external trigger)
      # ==========================================================================
      observe({
        # Switch the date filter off and put its controls back to their
        # starting values: first date variable, default interval, full range
        if (length(date_vars)) {
          first_var <- unname(date_vars)[1]
          bslib::update_switch(id = "dt_enabled", value = FALSE, session = session)
          shiny::updateSelectInput(session, "dt_var", selected = first_var)
          shinyWidgets::updateRadioGroupButtons(session, "dt_grain", selected = date_interval_default)
          populate_date_choices(session, df_mod()[[first_var]], date_intervals)
        }

        # group filter resets are handled internally in the select_group_server
        # function via the reset_external trigger

        rv$filter_info <- NULL
        rv$df <- df_mod()
        # Propagate to connected modules so click filters are cleared too
        rv$filter_reset <- reset_trigger()
      }) |>
        shiny::bindEvent(reset_trigger(), ignoreInit = TRUE, ignoreNULL = TRUE)

      # return data to main app ===========================
      list(
        df = shiny::reactive(rv$df),
        filter_info = shiny::reactive(rv$filter_info),
        filter_reset = shiny::reactive(rv$filter_reset)
      )
    }
  )
}

# =============================================================================
# FILTER MODULE HELPER FUNCTIONS
# =============================================================================

#' @title Select Group Input Module
#'
#' @description Group of mutually dependent select menus for filtering `data.frame`'s columns (like in Excel).
#'
#' @details
#' This is an adaptation of the select_group module from the 'datamods' package. Full credit to the original authors.
#'
#' @param id Module's id.
#' @param params A list of parameters passed to each [shinyWidgets::virtualSelectInput()],
#'  you can use :
#'   * `inputId`: mandatory, must correspond to variable name.
#'   * `label`: Display label for the control.
#'   * `placeholder`: Text to show when no options selected.
#' @param label Character, global label on top of all labels.
#' @param btn_reset_label Character, reset button label. If `NULL` no button is added.
#' @param inline If `TRUE` (the default),
#'  select menus are horizontally positioned, otherwise vertically.
#' @param vs_args Arguments passed to all [shinyWidgets::virtualSelectInput()] created.
#'
#' @return A [shiny::reactive()] function containing data filtered with an attribute `inputs` containing a named list of selected inputs.
#'
#' @noRd
#'
#' @importFrom utils modifyList
#' @importFrom htmltools tagList tags css
#' @importFrom shiny NS actionLink icon singleton
#' @importFrom shinyWidgets virtualSelectInput
select_group_ui <- function(
  id,
  params,
  label = NULL,
  btn_reset_label = "Reset group filters",
  inline = TRUE,
  vs_args = list()
) {
  ns <- NS(id)

  button_reset <- if (!is.null(btn_reset_label)) {
    actionLink(
      inputId = ns("reset_all"),
      label = btn_reset_label,
      icon = shiny::icon("x"),
      class = "link-danger fs-6"
    )
  }
  label_tag <- if (!is.null(label)) tags$b(label, class = "select-group-label")

  sel_tag <- lapply(
    X = seq_along(params),
    FUN = function(x) {
      input <- params[[x]]
      vs_args <- modifyList(
        x = vs_args,
        val = list(
          inputId = ns(input$inputId),
          label = input$label,
          placeholder = input$placeholder,
          choices = input$selected,
          selected = input$selected,
          multiple = ifelse(is.null(input$multiple), TRUE, input$multiple),
          width = "100%"
        ),
        keep.null = TRUE
      )
      if (is.null(vs_args$showValueAsTags)) {
        vs_args$showValueAsTags <- TRUE
      }
      if (is.null(vs_args$zIndex)) {
        vs_args$zIndex <- 10
      }
      if (is.null(vs_args$disableSelectAll)) {
        vs_args$disableSelectAll <- TRUE
      }
      # option labels can carry an HTML count (see vs_choices_counts()):
      # render it in tooltips, shown only for truncated options
      if (is.null(vs_args$tooltipAllowHtml)) {
        vs_args$tooltipAllowHtml <- TRUE
      }
      if (is.null(vs_args$tooltipEllipsisOnly)) {
        vs_args$tooltipEllipsisOnly <- TRUE
      }
      tags$div(
        class = "select-group-item",
        id = ns(paste0("container-", input$inputId)),
        do.call(shinyWidgets::virtualSelectInput, vs_args)
      )
    }
  )

  if (isTRUE(inline)) {
    sel_tag <- tags$div(
      class = "select-group-container",
      style = htmltools::css(
        display = "grid",
        gridTemplateColumns = sprintf("repeat(%s, 1fr)", length(params)),
        gridColumnGap = "5px"
      ),
      sel_tag
    )
  }

  tags$div(
    class = "select-group",
    label_tag,
    sel_tag,
    tags$div(class = "d-flex justify-content-end", button_reset)
  )
}


#' @param data_r Either a [data.frame()] or a [shiny::reactive()]
#'  function returning a `data.frame` (do not use parentheses).
#' @param vars_r character, columns to use to create filters,
#'  must correspond to variables listed in `params`. Can be a
#'  [shiny::reactive()] function, but values must be included in the initial ones (in `params`).
#' @param selected_r [shiny::reactive()] function returning a named list with selected values to set.
#' @param reset_external optional reactive trigger to reset filter values
#' @param show_counts show the number of rows for each option in its label
#'
#' @noRd
#' @importFrom shiny observeEvent observe reactiveValues reactive is.reactive isolate isTruthy
#' @importFrom shinyWidgets updateVirtualSelect
#' @importFrom rlang %||%
select_group_server <- function(
  id,
  data_r,
  vars_r,
  selected_r = reactive(list()),
  reset_external = shiny::reactiveVal(),
  show_counts = TRUE
) {
  moduleServer(
    id = id,
    module = function(input, output, session) {
      # Namespace
      ns <- session$ns
      shinyjs::hide(selector = paste0("#", ns("reset_all")))

      # data <- as.data.frame(data)
      rv <- reactiveValues(data = NULL, vars = NULL)
      observe({
        if (is.reactive(data_r)) {
          rv$data <- data_r()
        } else {
          rv$data <- as.data.frame(data_r)
        }
        if (is.reactive(vars_r)) {
          rv$vars <- vars_r()
        } else {
          rv$vars <- vars_r
        }
        for (var in names(rv$data)) {
          if (var %in% rv$vars) {
            shinyjs::show(id = paste0("container-", var))
          } else {
            shinyjs::hide(id = paste0("container-", var))
          }
        }
      })

      observe({
        selected <- selected_r()
        if (!is.list(selected)) {
          selected <- list()
        }
        lapply(
          X = rv$vars,
          FUN = function(x) {
            vals <- vs_choices_counts(rv$data[[x]], show_counts)
            shinyWidgets::updateVirtualSelect(
              session = session,
              inputId = x,
              choices = vals,
              selected = selected[[x]] %||% isolate(input[[x]])
            )
          }
        )
      })

      observe({
        req(rv$data, rv$vars)

        # Check if any inputs have initial selections
        has_selections <- any(sapply(rv$vars, function(x) {
          val <- input[[x]]
          !is.null(val) && length(val) > 0
        }))

        if (has_selections) {
          data <- rv$data
          vars <- rv$vars

          # Update choices for each input based on OTHER selections
          lapply(
            X = vars,
            FUN = function(x) {
              # Get all vars except current one
              ovars <- vars[vars != x]

              # Filter data based on OTHER selections only
              indicator <- lapply(
                X = ovars,
                FUN = function(ovar) {
                  val <- input[[ovar]]
                  if (is.null(val) || length(val) == 0) {
                    rep(TRUE, nrow(data))
                  } else {
                    data[[ovar]] %inT% val
                  }
                }
              )
              indicator <- Reduce(f = `&`, x = indicator)
              filtered_data <- data[indicator, ]

              # Update with available choices and current selection
              shinyWidgets::updateVirtualSelect(
                session = session,
                inputId = x,
                choices = vs_choices_counts(filtered_data[[x]], show_counts),
                selected = input[[x]]
              )
            }
          )

          # Show reset button if any data is filtered
          indicator_all <- lapply(
            X = vars,
            FUN = function(x) {
              data[[x]] %inT% input[[x]]
            }
          )
          indicator_all <- Reduce(f = `&`, x = indicator_all)

          if (!all(indicator_all)) {
            shinyjs::show(selector = paste0("#", ns("reset_all")))
          }
        }
      }) |>
        bindEvent(rv$data, rv$vars, once = TRUE)

      observeEvent(input$reset_all, {
        lapply(
          X = rv$vars,
          FUN = function(x) {
            vals <- vs_choices_counts(rv$data[[x]], show_counts)
            shinyWidgets::updateVirtualSelect(
              session = session,
              inputId = x,
              choices = vals
            )
          }
        )
      })

      observeEvent(reset_external(), {
        lapply(
          X = rv$vars,
          FUN = function(x) {
            vals <- vs_choices_counts(rv$data[[x]], show_counts)
            shinyWidgets::updateVirtualSelect(
              session = session,
              inputId = x,
              choices = vals
            )
          }
        )
      })

      observe({
        vars <- rv$vars
        lapply(
          X = vars,
          FUN = function(x) {
            ovars <- vars[vars != x]

            observeEvent(
              input[[x]],
              {
                data <- rv$data

                indicator <- lapply(
                  X = vars,
                  FUN = function(x) {
                    data[[x]] %inT% input[[x]]
                  }
                )
                indicator <- Reduce(f = `&`, x = indicator)
                data <- data[indicator, ]

                if (all(indicator)) {
                  shinyjs::hide(selector = paste0("#", ns("reset_all")))
                } else {
                  shinyjs::show(selector = paste0("#", ns("reset_all")))
                }

                for (i in ovars) {
                  if (!isTruthy(input[[i]])) {
                    shinyWidgets::updateVirtualSelect(
                      session = session,
                      inputId = i,
                      choices = vs_choices_counts(data[[i]], show_counts)
                    )
                  }
                }

                if (!isTruthy(input[[x]])) {
                  shinyWidgets::updateVirtualSelect(
                    session = session,
                    inputId = x,
                    choices = vs_choices_counts(data[[x]], show_counts)
                  )
                }
              },
              ignoreNULL = FALSE,
              ignoreInit = TRUE
            )
          }
        )
      })

      return(reactive({
        data <- rv$data
        vars <- rv$vars
        indicator <- lapply(
          X = vars,
          FUN = function(x) {
            data[[x]] %inT% input[[x]]
          }
        )
        indicator <- Reduce(f = `&`, x = indicator)
        data <- data[indicator, ]
        attr(data, "inputs") <- lapply(
          X = stats::setNames(vars, vars),
          FUN = function(x) input[[x]]
        )
        return(data)
      }))
    }
  )
}

`%inT%` <- function(x, table) {
  if (!is.null(table) && !"" %in% table) {
    x %in% table
  } else {
    rep_len(TRUE, length(x))
  }
}

#' @noRd
group_vars_to_params <- function(group_vars, selected = "", placeholder = "All") {
  if (!rlang::is_named(group_vars)) {
    group_vars <- rlang::set_names(group_vars)
  }
  out <- purrr::pmap(
    list(unname(group_vars), names(group_vars), selected),
    \(id, label, selected) {
      list(
        inputId = id,
        label = label,
        selected = if (selected == "") NULL else selected,
        placeholder = placeholder
      )
    }
  )
  unname(out)
}

#' Range of a Date or date-time vector as calendar dates
#'
#' Date-time (POSIXct) columns are converted to dates in their own time zone,
#' so that date arithmetic (e.g. `+ 6`) counts days rather than seconds and
#' comparisons with the date filter inputs are like-for-like.
#' @noRd
data_date_range <- function(x) {
  range(lubridate::as_date(x), na.rm = TRUE)
}

#' Date intervals the date filter supports
#'
#' Each can be floored and ended with lubridate, and labelled as a list choice.
#' Free-form intervals such as "2 weeks" have no natural list of periods.
#' @noRd
date_filter_intervals <- c("day", "week", "month", "quarter", "year")

#' Check and tidy the date filter's interval arguments
#'
#' @return list with `intervals` (named character vector, names used as
#'   button labels) and `default` (one of them)
#' @noRd
check_filter_intervals <- function(date_intervals, date_interval_default = NULL) {
  if (!is.character(date_intervals) || !length(date_intervals) || anyNA(date_intervals)) {
    cli::cli_abort("{.arg date_intervals} must be a character vector of at least one interval.")
  }
  bad <- setdiff(date_intervals, date_filter_intervals)
  if (length(bad)) {
    cli::cli_abort(c(
      "Unsupported value{?s} in {.arg date_intervals}: {.val {bad}}.",
      "i" = "Use any of {.val {date_filter_intervals}}."
    ))
  }
  if (anyDuplicated(date_intervals)) {
    cli::cli_abort("{.arg date_intervals} must not contain duplicates.")
  }
  # unnamed (or partly named) values are labelled with their capitalised value
  labs <- names(date_intervals) %||% rep("", length(date_intervals))
  unlabelled <- is.na(labs) | labs == ""
  labs[unlabelled] <- paste0(
    toupper(substr(date_intervals[unlabelled], 1, 1)),
    substring(date_intervals[unlabelled], 2)
  )
  names(date_intervals) <- labs

  if (is.null(date_interval_default)) {
    date_interval_default <- if ("week" %in% date_intervals) "week" else unname(date_intervals[1])
  }
  if (!rlang::is_string(date_interval_default) || !date_interval_default %in% date_intervals) {
    cli::cli_abort(
      "{.arg date_interval_default} must be one of {.arg date_intervals}: {.val {unname(date_intervals)}}."
    )
  }
  list(intervals = date_intervals, default = date_interval_default)
}

#' Start of the period containing each date
#' @noRd
period_start <- function(x, grain, week_start = getOption("epishiny.week.start", 1)) {
  if (grain == "day") {
    return(x)
  }
  lubridate::floor_date(x, unit = grain, week_start = week_start)
}

#' Last day of the period containing each date
#' @noRd
period_end <- function(x, grain, week_start = getOption("epishiny.week.start", 1)) {
  if (grain == "day") {
    return(x)
  }
  start <- period_start(x, grain, week_start)
  # first day of the next period, minus one day
  step <- if (grain == "quarter") lubridate::period(3, "month") else lubridate::period(1, grain)
  lubridate::add_with_rollback(start, step) - 1
}

#' Label of the period containing each date, in English whatever the server
#' locale: "2026-W26", "Jun 2026", "2026-Q2", "2026" or "22/Jun/26"
#' @noRd
period_label <- function(x, grain, week_start = getOption("epishiny.week.start", 1)) {
  switch(
    grain,
    week = format_week(x, week_start),
    month = format_month(x),
    quarter = paste0(lubridate::year(x), "-Q", lubridate::quarter(x)),
    year = as.character(lubridate::year(x)),
    paste0(sprintf("%02d", lubridate::mday(x)), "/", month.abb[lubridate::month(x)], "/", format(x, "%y"))
  )
}

#' Date filter panel UI
#'
#' A "filter by date?" switch and, while it is on, a date variable picker
#' (hidden when there is only one), the interval buttons (hidden when there is
#' only one) and the From/To controls of the selected interval. Days are picked
#' from a read-only calendar; other intervals from lists filled from the data
#' by `populate_date_choices()`, so no date can be typed.
#' @param intervals named character vector, as returned by `check_filter_intervals()`
#' @noRd
date_filter_panel <- function(
  ns,
  date_vars,
  switch_lab = "Filter by date?",
  intervals = c("Day" = "day", "Week" = "week", "Month" = "month"),
  interval_default = "week",
  from_lab = "From",
  to_lab = "To"
) {
  var_select <- selectInput(
    ns("dt_var"),
    label = NULL,
    choices = date_vars,
    selectize = FALSE,
    width = "100%"
  )
  # a single date variable needs no picker, but the input stays bound
  if (length(date_vars) == 1) {
    var_select <- div(class = "d-none", var_select)
  }

  grain_buttons <- shinyWidgets::radioGroupButtons(
    inputId = ns("dt_grain"),
    label = NULL,
    choices = intervals,
    selected = interval_default,
    size = "sm",
    justified = TRUE
  )
  # likewise for a single interval
  if (length(intervals) == 1) {
    grain_buttons <- div(class = "d-none", grain_buttons)
  }

  period_selects <- function(grain) {
    shiny::conditionalPanel(
      condition = sprintf("input['dt_grain'] == '%s'", grain),
      ns = ns,
      selectInput(
        ns(paste0("dt_", grain, "_from")),
        label = from_lab,
        choices = NULL,
        selectize = FALSE,
        width = "100%"
      ),
      selectInput(
        ns(paste0("dt_", grain, "_to")),
        label = to_lab,
        choices = NULL,
        selectize = FALSE,
        width = "100%"
      )
    )
  }

  day_calendar <- if ("day" %in% intervals) {
    shiny::conditionalPanel(
      condition = "input['dt_grain'] == 'day'",
      ns = ns,
      # readonly: dates come from the calendar only. The clear button empties
      # the range, which leaves the data unfiltered. update_on = "close" so a
      # half-picked range (one end only) is never sent.
      shinyWidgets::airDatepickerInput(
        inputId = ns("dt_exact"),
        label = NULL,
        range = TRUE,
        separator = " - ",
        dateFormat = "dd/MM/yyyy",
        placeholder = "Select date range",
        firstDay = getOption("epishiny.week.start", 1),
        readonly = TRUE,
        autoClose = TRUE,
        clearButton = TRUE,
        update_on = "close",
        addon = "none",
        width = "100%"
      )
    )
  }

  tagList(
    bslib::input_switch(
      id = ns("dt_enabled"),
      label = switch_lab,
      value = FALSE
    ),
    shiny::conditionalPanel(
      condition = "input['dt_enabled']",
      ns = ns,
      var_select,
      grain_buttons,
      lapply(setdiff(unname(intervals), "day"), period_selects),
      day_calendar
    )
  )
}

#' List choices for each interval, spanning a date range
#'
#' Every period from the one containing `rng[1]` to the one containing
#' `rng[2]`, empty ones included (a range may start or end in a quiet week).
#' Values are the ISO start date of each period. Labels use `period_label()`;
#' week labels add the dates covered, e.g. "2026-W26 (Jun 22-28)".
#' @param rng length-2 Date vector
#' @param grains intervals to build choices for ("day" is skipped: it uses a calendar)
#' @return named list of named character vectors, one per interval
#' @noRd
date_period_choices <- function(
  rng,
  grains = c("week", "month"),
  week_start = getOption("epishiny.week.start", 1)
) {
  grains <- setdiff(grains, "day")
  out <- lapply(grains, function(grain) {
    starts <- seq(
      period_start(rng[1], grain, week_start),
      period_start(rng[2], grain, week_start),
      by = grain
    )
    labs <- period_label(starts, grain, week_start)
    if (grain == "week") {
      labs <- paste0(labs, " (", week_span(starts), ")")
    }
    stats::setNames(as.character(starts), labs)
  })
  stats::setNames(out, grains)
}

#' Dates covered by weeks starting on `starts`, e.g. "Jun 22-28" or
#' "Jun 29 - Jul 05" (no year: the week label carries it)
#' @noRd
week_span <- function(starts) {
  ends <- starts + 6
  # month.abb rather than %b: English abbreviations whatever the server locale
  mon_from <- month.abb[lubridate::month(starts)]
  mon_to <- month.abb[lubridate::month(ends)]
  day_from <- sprintf("%02d", lubridate::mday(starts))
  day_to <- sprintf("%02d", lubridate::mday(ends))
  ifelse(
    mon_from == mon_to,
    paste0(mon_from, " ", day_from, "-", day_to),
    paste0(mon_from, " ", day_from, " - ", mon_to, " ", day_to)
  )
}

#' Fill the date filter's From/To choices from a date column
#'
#' Selects the whole range: first period in From, last in To.
#' Does nothing when the column has no dates.
#' @noRd
populate_date_choices <- function(
  session,
  vec,
  grains = c("day", "week", "month"),
  week_start = getOption("epishiny.week.start", 1)
) {
  if (!length(vec) || all(is.na(vec))) {
    return(invisible(NULL))
  }
  rng <- data_date_range(vec)
  choices <- date_period_choices(rng, grains, week_start)
  for (grain in names(choices)) {
    ch <- choices[[grain]]
    shiny::updateSelectInput(session, paste0("dt_", grain, "_from"), choices = ch, selected = ch[[1]])
    shiny::updateSelectInput(session, paste0("dt_", grain, "_to"), choices = ch, selected = ch[[length(ch)]])
  }
  if ("day" %in% grains) {
    shinyWidgets::updateAirDateInput(
      session,
      "dt_exact",
      value = rng,
      options = list(minDate = rng[1], maxDate = rng[2])
    )
  }
  invisible(NULL)
}

#' Describe a date filter range for the filter info text
#'
#' In the units of the interval it was picked in, e.g. "2026-W2 - 2026-W5".
#' @noRd
format_date_range <- function(rng, grain = "day", week_start = getOption("epishiny.week.start", 1)) {
  labs <- period_label(rng, grain, week_start)
  if (identical(labs[1], labs[2])) labs[1] else paste(labs[1], "-", labs[2])
}

#' Month label, e.g. "Jun 2026", in English whatever the server locale
#' @noRd
format_month <- function(x) {
  paste(month.abb[lubridate::month(x)], lubridate::year(x))
}

#' Group filter choices, with the number of rows for each option
#'
#' Options in the same order as `sort(unique(col))`. With `show_counts`, each
#' label carries its count, e.g. "Male (47)", in a span styled by the
#' `.vs-count` CSS rule; the value stays the plain option, so selections and
#' the filter info are unchanged.
#' @noRd
vs_choices_counts <- function(col, show_counts = TRUE) {
  vals <- sort(unique(col))
  if (!isTRUE(show_counts)) {
    return(vals)
  }
  # no rows (e.g. a date range over a quiet week) means no choices. paste0()
  # would otherwise turn the zero-length input into one empty label.
  if (length(vals) == 0) {
    return(shinyWidgets::prepare_choices(
      data.frame(value = character(0), label = character(0)),
      label = label,
      value = value
    ))
  }
  counts <- as.integer(table(col)[as.character(vals)])
  labels <- paste0(
    htmltools::htmlEscape(as.character(vals)),
    " <span class='vs-count'>(",
    scales::number(counts, accuracy = 1),
    ")</span>"
  )
  df <- data.frame(value = as.character(vals), label = labels)
  shinyWidgets::prepare_choices(df, label = label, value = value)
}

# columns named in shinyWidgets::prepare_choices() calls above
utils::globalVariables(c("label", "value"))
