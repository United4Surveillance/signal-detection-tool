test_that("comparison output waits for the case linelist and summary", {
  # The first case provides history for EARS. Only the two January weeks are evaluated.
  linelist <- preprocess_data(data.frame(
    case_id = 1:3,
    date_report = as.Date(c("2023-04-03", "2024-01-03", "2024-01-10")),
    country = "Germany",
    country_id = "DE",
    pathogen = "Pertussis",
    age = c(42L, 24L, 35L)
  ))
  signals <- get_signals(linelist, method = "ears", number_of_time_units = 2L)
  scored_signals <- get_scores(signals, scorers = list(
    seasonal = score_seasonal,
    recurrence = score_recurrence,
    strength = score_strength,
    specificity = score_specificity_alarm
  ))
  padded_signals <- pad_signals(scored_signals)

  cases_ready <- shiny::reactiveVal(FALSE)
  summary_ready <- shiny::reactiveVal(FALSE)
  server <- mod_tabpanel_linelist_server
  environment(server) <- list2env(
    list(
      build_signal_and_comparison_linelist = function(...) {
        if (cases_ready()) build_signal_and_comparison_linelist(...)
      },
      build_comparison_summary = function(...) {
        if (summary_ready()) build_comparison_summary(...)
      }
    ),
    parent = environment(server)
  )

  shiny::testServer(server, args = list(
    filtered_data = function() linelist,
    errors_detected = function() FALSE,
    number_of_time_units_input_valid = function() TRUE,
    method = function() "ears",
    no_algorithm_possible = function() FALSE,
    intervention_date = function() NULL,
    signals_padded = function() padded_signals,
    pathogen_vars = function() "Pertussis",
    signals_agg = function() aggregate_signals(scored_signals, 2L, "weekly"),
    signal_period = function() "W1-2 2024"
  ), {
    expect_false(is.null(output$show_signals_padded))
    session$setInputs(show_signals_padded_rows_selected = 1L)
    expect_error(comparisons_table(), class = "shiny.silent.error")

    cases_ready(TRUE)
    session$flushReact()
    expect_equal(cases_linelist()$cases$case_id, 2L)
    expect_equal(cases_linelist()$cases_comparison$case_id, 3L)
    expect_error(output$comparisons_tbl, class = "shiny.silent.error")

    summary_ready(TRUE)
    session$flushReact()
    expect_equal(comparisons_table(), tibble::tibble(
      measure = c("Q1 age", "Median age", "Q3 age"),
      cases.in.selected.signals = rep("24", 3),
      rest.of.cases = rep("35", 3)
    ))
    expect_false(is.null(output$comparisons_tbl))
  })
})
