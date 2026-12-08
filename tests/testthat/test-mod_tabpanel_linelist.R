test_that("comparison output waits for the case linelist and summary", {
  case_data <- shiny::reactiveVal(NULL)
  summary_data <- shiny::reactiveVal(NULL)
  server <- mod_tabpanel_linelist_server
  environment(server) <- list2env(
    list(
      build_signal_and_comparison_linelist = function(...) case_data(),
      build_comparison_summary = function(...) summary_data()
    ),
    parent = environment(server)
  )

  shiny::testServer(server, args = list(
    filtered_data = function() data.frame(case_id = 1L),
    errors_detected = function() FALSE,
    number_of_time_units_input_valid = function() TRUE,
    no_algorithm_possible = function() FALSE,
    signals_padded = function() {
      data.frame(
        alarms = TRUE,
        category = NA_character_,
        time_unit = "weekly",
        year = 2024L,
        week = 1L,
        score = 2,
        cases = 1L
      )
    },
    pathogen_vars = function() NULL
  ), {
    session$setInputs(show_signals_padded_rows_selected = 1L)
    expect_error(comparisons_table(), class = "shiny.silent.error")

    case_data(list(cases = data.frame(age = 24), cases_comparison = data.frame(age = 35)))
    session$flushReact()
    expect_error(output$comparisons_tbl, class = "shiny.silent.error")

    summary_data(data.frame(
      measure = "Median age",
      cases.in.selected.signals = "24",
      rest.of.cases = "35"
    ))
    session$flushReact()
    expect_false(is.null(output$comparisons_tbl))
  })
})
