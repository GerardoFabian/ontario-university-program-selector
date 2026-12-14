# ============================================================
# Ontario Undergraduate Decision Support Application - Server
# ============================================================
# Purpose: Preference scoring, interactive visualizations, tables,
# selected-option details, and session-based shortlist management.
# ============================================================

server <- function(input, output, session) {

  # ------------------------------------------------------------
  # 1. Fields of study: preferences and budget
  # ------------------------------------------------------------

  # Scores use every individual field, before applying the budget.
  all_field_scores <- reactive({
    req(input$field_horizon, !is.null(input$field_priority))
    income_column <- income_columns[[input$field_horizon]]
    fields |>
      mutate(
        selected_income = .data[[income_column]],
        income_score = normalize_metric(selected_income),
        affordability_score = normalize_metric(annual_tuition, lower_is_better = TRUE),
        fit_score = weighted_score(income_score, affordability_score,
                                   input$field_priority / 100)
      ) |>
      arrange(desc(fit_score), field_of_study)
  })

  visible_fields <- reactive({
    req(!is.null(input$field_budget))
    all_field_scores() |>
      filter((!is.na(annual_tuition) & annual_tuition <= input$field_budget) |
               (is.na(annual_tuition) & input$field_budget >= budget_max))
  })

  output$field_weights <- renderText({
    req(!is.null(input$field_priority))
    paste0(100 - input$field_priority, "% tuition · ", input$field_priority, "% earnings")
  })

  observeEvent(input$reset_fields, {
    updateSliderInput(session, "field_budget", value = budget_max)
    updateRadioButtons(session, "field_horizon", selected = "5")
    updateSliderInput(session, "field_priority", value = 50)
  })

  output$field_summary <- renderText({
    data <- visible_fields()
    plotted <- sum(!is.na(data$annual_tuition) & !is.na(data$selected_income))
    benchmark <- field_benchmark[[income_columns[[input$field_horizon]]]]
    paste0(nrow(data), " of ", nrow(fields), " fields shown · ",
           plotted, " with both chart measures · Ontario earnings benchmark (",
           input$field_horizon, " years): ",
           money_label(benchmark), ".")
  })

  # ------------------------------------------------------------
  # 2. Fields of study: chart, table and selected details
  # ------------------------------------------------------------

  output$field_scatter <- renderPlotly({
    data <- visible_fields() |>
      filter(!is.na(annual_tuition), !is.na(selected_income))
    validate(need(nrow(data) > 0,
                  "No fields with both tuition and earnings match this budget. See the table or adjust the budget."))

    benchmark <- field_benchmark[[income_columns[[input$field_horizon]]]]
    full_data <- all_field_scores() |>
      filter(!is.na(annual_tuition), !is.na(selected_income))
    # Keep axes comparable as the budget changes. The benchmark is included.
    x_range <- padded_range(full_data$annual_tuition, minimum_padding = 250)
    y_range <- padded_range(c(full_data$selected_income, benchmark), minimum_padding = 1000)
    x_range[1] <- max(0, x_range[1])
    y_range[1] <- max(0, y_range[1])

    data <- data |>
      mutate(hover = paste0(
        "<b>", escape_text(field_of_study), "</b>",
        "<br>Annual tuition: ", money_label(annual_tuition),
        "<br>Median earnings: ", money_label(selected_income),
        "<br>Fit: ", score_label(fit_score),
        "<br>", escape_text(earnings_note)
      ))

    chart <- plot_ly(data, x = ~annual_tuition, y = ~selected_income,
                     type = "scatter", mode = "markers", text = ~hover,
                     hoverinfo = "text", showlegend = FALSE,
                     marker = list(color = "#215B78", size = 11, opacity = 0.85,
                                   line = list(color = "white", width = 1)))
    shapes <- list()
    annotations <- list()
    if (is.finite(benchmark)) {
      shapes <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                          yref = "y", y0 = benchmark, y1 = benchmark,
                          line = list(color = "#64748B", dash = "dash", width = 1.5)))
      annotations <- list(list(x = 1, xref = "paper", xanchor = "right",
                               y = benchmark, yref = "y", yanchor = "bottom",
                               text = paste("Ontario benchmark", money_label(benchmark)),
                               showarrow = FALSE, font = list(size = 11, color = "#43596A"),
                               bgcolor = "rgba(255,255,255,0.85)"))
    }
    chart |>
      plotly::layout(
        xaxis = list(title = "Annual tuition (CAD)", tickprefix = "$", tickformat = ",.0f",
                     range = x_range, zeroline = FALSE),
        yaxis = list(title = paste0("Median earnings, ", input$field_horizon, " years after graduation (CAD)"),
                     tickprefix = "$", tickformat = ",.0f", range = y_range, zeroline = FALSE),
        shapes = shapes, annotations = annotations, hovermode = "closest",
        margin = list(l = 82, r = 25, t = 25, b = 65),
        font = list(size = 12, color = "#203342"),
        paper_bgcolor = "white", plot_bgcolor = "white"
      ) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
  })

  field_table_data <- reactive({
    visible_fields() |>
      transmute(`Field of study` = field_of_study, `Annual tuition` = annual_tuition,
                `Median earnings` = selected_income, `Fit (0–100)` = fit_score,
                `Earnings category` = earnings_note)
  })

  output$field_table <- renderDT({
    comparison_table(field_table_data(),
      list(`Annual tuition` = "money", `Median earnings` = "money", `Fit (0–100)` = "score"),
      selectable = TRUE)
  }, server = FALSE)

  # The selected row index refers to the original data sent to DT, even
  # when the user sorts or searches the table in the browser.
  selected_field <- reactive({
    data <- visible_fields()
    index <- input$field_table_rows_selected
    if (length(index) != 1L || is.na(index) || index < 1L || index > nrow(data)) {
      return(data[0, ])
    }
    data[index, , drop = FALSE]
  })

  # Clear old row selections when the comparison data changes.
  observeEvent(visible_fields(), {
    DT::selectRows(DT::dataTableProxy("field_table", session = session), NULL)
  }, ignoreInit = TRUE)

  output$field_details <- renderUI({
    data <- selected_field()
    if (!nrow(data)) return(note("Select a field in the table to see additional details."))
    tags$div(class = "app-details",
      strong(data$field_of_study),
      p(paste("Estimated four-year tuition:", money_label(data$estimated_four_year_tuition))),
      p(paste("Median earnings after 2 / 5 / 10 years:",
              paste(money_label(c(data$median_employment_income_2yr,
                                   data$median_employment_income_5yr,
                                   data$median_employment_income_10yr)), collapse = " / "))),
      p(paste("Graduate count for earnings category:", number_label(data$graduate_count))),
      note(data$earnings_note, ". Counts may repeat across fields; do not add them. Four-year tuition is illustrative.")
    )
  })

  # ------------------------------------------------------------
  # 3. Universities: preference scores
  # ------------------------------------------------------------

  university_scores <- reactive({
    req(input$university_year, input$university_rank_scope,
        !is.null(input$university_priority))
    employment_column <- employment_columns[[input$university_year]]
    rank_column <- rank_columns[[input$university_rank_scope]]
    universities |>
      mutate(
        selected_employment = .data[[employment_column]],
        selected_rank = .data[[rank_column]],
        employment_score = normalize_metric(selected_employment),
        rank_score = normalize_metric(selected_rank, lower_is_better = TRUE),
        fit_score = weighted_score(employment_score, rank_score,
                                   input$university_priority / 100)
      ) |>
      arrange(desc(fit_score), university)
  })

  output$university_weights <- renderText({
    req(!is.null(input$university_priority))
    paste0(100 - input$university_priority, "% ranking · ",
           input$university_priority, "% employment")
  })

  observeEvent(input$reset_universities, {
    updateSelectInput(session, "university_year", selected = "2020")
    updateSelectInput(session, "university_rank_scope", selected = "Ontario")
    updateSliderInput(session, "university_priority", value = 50)
  })

  output$university_summary <- renderText({
    data <- university_scores()
    benchmark <- province_benchmark[[employment_columns[[input$university_year]]]]
    available <- sum(!is.na(data$selected_employment))
    above <- if (is.finite(benchmark)) sum(data$selected_employment > benchmark, na.rm = TRUE) else NA_integer_
    paste0(available, " of ", nrow(data), " universities with employment data · Ontario benchmark: ",
           percent_label(benchmark),
           " · Ranking scope: ", input$university_rank_scope,
           if (!is.na(above)) paste0(" · ", above, " above the benchmark.") else ".")
  })

  # ------------------------------------------------------------
  # 4. Universities: chart, table and selected details
  # ------------------------------------------------------------

  output$university_employment <- renderPlotly({
    data <- university_scores() |>
      filter(!is.na(selected_employment)) |>
      arrange(selected_employment, desc(university))
    validate(need(nrow(data) > 0,
                  "Employment rates are unavailable for this year. Try the other year or see the table."))
    benchmark <- province_benchmark[[employment_columns[[input$university_year]]]]
    x_range <- padded_range(c(data$selected_employment, benchmark), minimum_padding = 0.01)
    x_range <- c(max(0, x_range[1]), min(1, x_range[2]))
    data <- data |>
      mutate(hover = paste0(
        "<b>", escape_text(university), "</b>",
        "<br>Employment: ", percent_label(selected_employment),
        "<br>", input$university_rank_scope, " rank: ", number_label(selected_rank),
        "<br>Fit: ", score_label(fit_score)
      ))
    shapes <- list()
    annotations <- list()
    if (is.finite(benchmark)) {
      shapes <- list(list(type = "line", xref = "x", x0 = benchmark, x1 = benchmark,
                          yref = "paper", y0 = 0, y1 = 1,
                          line = list(color = "#64748B", dash = "dash", width = 1.5)))
      annotations <- list(list(x = benchmark, xref = "x", y = 1, yref = "paper",
                               yanchor = "bottom", text = paste("Ontario", percent_label(benchmark)),
                               showarrow = FALSE, font = list(size = 11, color = "#43596A")))
    }
    plot_ly(data, x = ~selected_employment, y = ~university,
            type = "scatter", mode = "markers", text = ~hover,
            hoverinfo = "text", showlegend = FALSE,
            marker = list(color = "#215B78", size = 10,
                          line = list(color = "white", width = 1))) |>
      plotly::layout(
        xaxis = list(title = paste0("Graduate employment rate (", input$university_year, " data label)"),
                     tickformat = ".1%", range = x_range, zeroline = FALSE),
        yaxis = list(title = "", categoryorder = "array", categoryarray = data$university,
                     automargin = TRUE, tickfont = list(size = 11)),
        shapes = shapes, annotations = annotations, hovermode = "closest",
        margin = list(l = 180, r = 30, t = 40, b = 65),
        font = list(size = 12, color = "#203342"),
        paper_bgcolor = "white", plot_bgcolor = "white"
      ) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
  })

  university_table_data <- reactive({
    university_scores() |>
      transmute(University = university, `Employment rate` = selected_employment,
                Rank = selected_rank, `Fit (0–100)` = fit_score,
                `Est. acceptance rate` = acceptance_rate, Enrollment = enrollment)
  })

  output$university_table <- renderDT({
    comparison_table(university_table_data(),
      list(`Employment rate` = "percent", Rank = "integer", `Fit (0–100)` = "score",
           `Est. acceptance rate` = "percent", Enrollment = "integer"),
      selectable = TRUE)
  }, server = FALSE)

  selected_university <- reactive({
    data <- university_scores()
    index <- input$university_table_rows_selected
    if (length(index) != 1L || is.na(index) || index < 1L || index > nrow(data)) {
      return(data[0, ])
    }
    data[index, , drop = FALSE]
  })

  observeEvent(university_scores(), {
    DT::selectRows(DT::dataTableProxy("university_table", session = session), NULL)
  }, ignoreInit = TRUE)

  output$university_details <- renderUI({
    data <- selected_university()
    if (!nrow(data)) return(note("Select a university in the table to see additional details."))
    tags$div(class = "app-details",
      strong(data$university),
      p(paste("Employment rate (2019 / 2020):",
              paste(percent_label(c(data$employment_rate_2019, data$employment_rate_2020)), collapse = " / "))),
      p(paste("Rank (Ontario / Canada / North America):",
              paste(number_label(c(data$ontario_rank, data$canada_rank, data$north_america_rank)), collapse = " / "))),
      note(paste("Ranking snapshot:", number_label(data$ranking_year), ". Rank 1 is highest."))
    )
  })

  # ------------------------------------------------------------
  # 5. Shortlist management
  # ------------------------------------------------------------

  # The selectize inputs hold session-specific state. Additions use a union
  # so existing selections survive changes to filters and navigation.
  add_fields <- function(names_to_add) {
    if (!length(names_to_add)) {
      showNotification("Select a field or adjust your filters first.", type = "warning")
      return(invisible(NULL))
    }
    chosen <- union(input$short_fields, names_to_add)
    updateSelectizeInput(session, "short_fields", selected = chosen)
    showNotification("Field shortlist updated.", type = "message")
  }
  add_universities <- function(names_to_add) {
    if (!length(names_to_add)) {
      showNotification("Select a university or choose a year with available scores.", type = "warning")
      return(invisible(NULL))
    }
    chosen <- union(input$short_universities, names_to_add)
    updateSelectizeInput(session, "short_universities", selected = chosen)
    showNotification("University shortlist updated.", type = "message")
  }

  observeEvent(input$add_field, add_fields(selected_field()$field_of_study))
  observeEvent(input$add_university, add_universities(selected_university()$university))
  observeEvent(input$add_top_fields, {
    top_fields <- visible_fields() |> filter(!is.na(fit_score)) |> head(3)
    add_fields(top_fields$field_of_study)
  })
  observeEvent(input$add_top_universities, {
    top_universities <- university_scores() |> filter(!is.na(fit_score)) |> head(3)
    add_universities(top_universities$university)
  })
  observeEvent(input$open_field_shortlist, nav_select("main_nav", "shortlist", session = session))
  observeEvent(input$open_university_shortlist, nav_select("main_nav", "shortlist", session = session))
  observeEvent(input$clear_shortlist, {
    updateSelectizeInput(session, "short_fields", selected = character(0))
    updateSelectizeInput(session, "short_universities", selected = character(0))
  })

  output$field_shortlist_count <- renderText({
    paste(length(input$short_fields), "field(s) saved in your shortlist.")
  })
  output$university_shortlist_count <- renderText({
    paste(length(input$short_universities), "university option(s) saved in your shortlist.")
  })

  # ------------------------------------------------------------
  # 6. Shortlist comparisons and CSV exports
  # ------------------------------------------------------------

  shortlisted_fields <- reactive({
    fields |> filter(field_of_study %in% input$short_fields)
  })
  shortlisted_universities <- reactive({
    university_scores() |> filter(university %in% input$short_universities) |> arrange(university)
  })

  short_field_data <- reactive({
    shortlisted_fields() |>
      transmute(`Field of study` = field_of_study,
                `Annual tuition` = annual_tuition,
                `Est. 4-year tuition` = estimated_four_year_tuition,
                `Earnings: 2 years` = median_employment_income_2yr,
                `Earnings: 5 years` = median_employment_income_5yr,
                `Earnings: 10 years` = median_employment_income_10yr,
                `Earnings category` = earnings_note)
  })

  output$short_field_table <- renderDT({
    data <- short_field_data()
    validate(need(nrow(data) > 0, "Choose fields in the sidebar or add them from Compare fields of study."))
    comparison_table(data, list(`Annual tuition` = "money", `Est. 4-year tuition` = "money",
      `Earnings: 2 years` = "money", `Earnings: 5 years` = "money", `Earnings: 10 years` = "money"))
  }, server = FALSE)

  output$short_university_context <- renderText({
    req(input$university_year, input$university_rank_scope)
    paste0("Employment: ", input$university_year, " data label · ",
           input$university_rank_scope, " ranking (change in Compare universities).")
  })

  short_university_data <- reactive({
    shortlisted_universities() |>
      transmute(University = university, `Employment rate` = selected_employment,
                Rank = selected_rank, `Est. acceptance rate` = acceptance_rate,
                Enrollment = enrollment)
  })

  output$short_university_table <- renderDT({
    data <- short_university_data()
    validate(need(nrow(data) > 0, "Choose universities in the sidebar or add them from Compare universities."))
    comparison_table(data, list(`Employment rate` = "percent", Rank = "integer",
      `Est. acceptance rate` = "percent", Enrollment = "integer"))
  }, server = FALSE)

  # Downloads preserve the original numeric values and identify their scope.
  # They stay separate to avoid implying university-specific field outcomes.
  output$download_fields <- downloadHandler(
    filename = function() "ontario_field_shortlist.csv",
    content = function(file) {
      shortlisted_fields() |>
        transmute(field_of_study, annual_tuition, estimated_four_year_tuition,
                  median_employment_income_2yr, median_employment_income_5yr,
                  median_employment_income_10yr, earnings_field, earnings_note,
                  tuition_academic_year = tuition_year_label,
                  earnings_graduation_cohort = cohort_label,
                  scope = "Ontario-wide field averages; not university-specific",
                  tuition_note = "Four-year estimate assumes unchanged tuition; excludes living costs and additional fees") |>
        write_csv(file, na = "")
    }
  )
  output$download_universities <- downloadHandler(
    filename = function() "ontario_university_shortlist.csv",
    content = function(file) {
      shortlisted_universities() |>
        transmute(university, employment_rate_2019, employment_rate_2020,
                  ontario_rank, canada_rank, north_america_rank, ranking_year,
                  acceptance_rate, enrollment,
                  scope = "Historical university-wide outcomes; not program-specific",
                  rate_units = "Proportion (0–1)") |>
        write_csv(file, na = "")
    }
  )
}
