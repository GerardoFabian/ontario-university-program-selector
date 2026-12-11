# ------------------------------------------------------------------------------
# app.R  -  Where should I apply? Ontario undergrad programs and universities
#
# Folder layout:
#   app.R
#   data/joined_tuition_earnings_ontario_canadian.csv   (from your cleaning notebook)
#   data/ontario_universities_clean.csv
#
# Run:  shiny::runApp("shiny_app")      (or open app.R and click "Run App")
# Packages: shiny, bslib, dplyr, readr, plotly, DT
# ------------------------------------------------------------------------------



library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(plotly)
library(DT)

# ---- 1. Load and prepare the data --------------------------------------------
programs_raw <- read_csv("~/6200_data/joined_tuition_earnings_ontario_canadian.csv", show_col_types = FALSE)
schools      <- read_csv("~/6200_data/ontario_universities_clean.csv", show_col_types = FALSE)

short_names <- c(
  "Visual and performing arts, and communications technologies" = "Visual & performing arts",
  "Social and behavioural sciences, and legal studies"          = "Social sciences & legal studies",
  "Business, management and public administration"              = "Business & management",
  "Physical and life sciences and technologies"                 = "Physical & life sciences",
  "Mathematics, computer and information sciences"              = "Math & computer science",
  "Agriculture, natural resources and conservation"             = "Agriculture & natural resources",
  "Other health, parks, recreation and fitness"                 = "Other health & recreation",
  "Personal, protective and transportation services"            = "Personal & protective services"
)

# "All fields" row is kept as a benchmark and is not ranked
benchmark <- programs_raw |> filter(tuition_field == "Total, field of study")

programs <- programs_raw |>
  filter(tuition_field != "Total, field of study") |>
  mutate(program = coalesce(unname(short_names[tuition_field]), tuition_field),
         # Engineering/Architecture and Nursing/Other health share ONE earnings row
         shared_earnings = duplicated(field) | duplicated(field, fromLast = TRUE),
         label = if_else(shared_earnings, paste0(program, " †"), program))

# ---- 2. Small helpers ----------------------------------------------------------
# Scale to 0-1 across what is on screen (1 = highest value)
scale01 <- function(x) {
  if (all(is.na(x))) return(rep(NA_real_, length(x)))
  r <- range(x, na.rm = TRUE)
  if (r[1] == r[2]) return(rep(0.5, length(x)))
  (x - r[1]) / (r[2] - r[1])
}
money <- function(x) ifelse(is.na(x), "n/a", paste0("$", formatC(round(x), format = "d", big.mark = ",")))

# ---- 3. User interface -----------------------------------------------------------
ui <- page_navbar(
  title = "Where should I apply? Ontario undergrad programs",
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  # ---- Tab 1: programs ----
  nav_panel("1. Compare programs",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        radioButtons("p_horizon", "Wages measured",
                     choices = c("2 years after graduating" = 2, "5 years after" = 5, "10 years after" = 10),
                     selected = 5),
        strong("What matters to me"),
        sliderInput("p_w_wage",    "High graduate wages", min = 0, max = 10, value = 6, step = 1),
        sliderInput("p_w_tuition", "Low tuition",         min = 0, max = 10, value = 4, step = 1),
        sliderInput("p_max_tuition", "Max annual tuition ($)", min = 6000, max = 14000,
                    value = 14000, step = 500, pre = "$", sep = ","),
        checkboxInput("p_hide_small", "Hide fields with fewer than 500 graduates", FALSE)
      ),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Best fit for my priorities"), plotlyOutput("p_bars", height = "380px")),
        card(card_header("Wages vs tuition"),           plotlyOutput("p_scatter", height = "380px"))
      ),
      card(DTOutput("p_table"))
    )
  ),

  # ---- Tab 2: universities ----
  nav_panel("2. Compare universities",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("s_year", "Employment rate year",
                    choices = c("2020" = "2020", "2019" = "2019"), selected = "2020"),
        selectInput("s_rank", "Ranking to use",
                    choices = c("Ontario rank" = "ontario_rank", "Canada rank" = "canada_rank",
                                "North America rank" = "north_america_rank")),
        strong("What matters to me"),
        sliderInput("s_w_emp",  "High employment rate", min = 0, max = 10, value = 5, step = 1),
        sliderInput("s_w_rank", "High ranking",         min = 0, max = 10, value = 5, step = 1),
        sliderInput("s_min_accept", "Acceptance rate at least (%)", min = 0, max = 100, value = 0, step = 5),
        checkboxInput("s_unknown", "Keep schools with unknown acceptance rate", TRUE)
      ),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Best fit for my priorities"), plotlyOutput("s_bars", height = "520px")),
        card(card_header("Employment rate vs ranking"), plotlyOutput("s_scatter", height = "520px"))
      ),
      card(DTOutput("s_table"))
    )
  ),

  # ---- Tab 3: shortlist ----
  nav_panel("3. My shortlist",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        selectInput("k_field", "Program (field of study)",
                    choices = setNames(programs$tuition_field, programs$program)),
        selectizeInput("k_schools", "Universities I'm considering",
                       choices = sort(schools$university), multiple = TRUE,
                       selected = c("University of Toronto", "University of Waterloo", "McMaster University"))
      ),
      uiOutput("k_boxes"),
      uiOutput("k_note"),
      card(card_header("The universities I picked"), DTOutput("k_table"))
    )
  ),

  # ---- Tab 4: about ----
  nav_panel("About the data", card(uiOutput("about")))
)

# ---- 4. Server ----------------------------------------------------------------------
server <- function(input, output, session) {

  # ===== Tab 1: programs =====
  prog_scored <- reactive({
    h <- input$p_horizon
    d <- programs |>
      mutate(wage = .data[[paste0("inc", h)]]) |>
      filter(tuition <= input$p_max_tuition)
    if (input$p_hide_small) d <- filter(d, n >= 500)
    validate(need(nrow(d) > 0, "No programs match these filters."))

    w_w <- input$p_w_wage
    w_t <- input$p_w_tuition
    d |>
      mutate(s_wage    = scale01(wage),
             s_tuition = 1 - scale01(tuition),            # cheaper = better
             score     = if (w_w + w_t == 0) NA_real_ else
                           100 * (w_w * s_wage + w_t * s_tuition) / (w_w + w_t),
             wage_per_tuition = wage / tuition) |>
      arrange(desc(score))
  })

  output$p_bars <- renderPlotly({
    d <- prog_scored() |> mutate(label = factor(label, levels = rev(label)))
    plot_ly(d, x = ~score, y = ~label, type = "bar", orientation = "h",
            marker = list(color = "#1f6f8b"), hoverinfo = "text",
            hovertext = ~paste0(program, "<br>Fit score: ", round(score),
                                "<br>Median wage: ", money(wage),
                                "<br>Annual tuition: ", money(tuition))) |>
      layout(xaxis = list(title = "Fit score (0-100)", range = c(0, 100)),
             yaxis = list(title = ""), margin = list(l = 200))
  })

  output$p_scatter <- renderPlotly({
    d  <- prog_scored()
    bw <- benchmark[[paste0("inc", input$p_horizon)]]
    plot_ly(d, x = ~tuition, y = ~wage, type = "scatter", mode = "markers",
            marker = list(size = 15, color = ~score, showscale = TRUE,
                          colorscale = list(c(0, "#d9e6f2"), c(1, "#0b3c5d")),
                          colorbar = list(title = "Fit")),
            hoverinfo = "text",
            hovertext = ~paste0(program, "<br>Median wage: ", money(wage),
                                "<br>Annual tuition: ", money(tuition),
                                "<br>Fit score: ", round(score))) |>
      layout(xaxis = list(title = "Annual tuition ($)"),
             yaxis = list(title = paste0("Median wage ", input$p_horizon, " yrs after graduating ($)")),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                                yref = "y", y0 = bw, y1 = bw, line = list(dash = "dot", color = "#888888"))),
             annotations = list(list(x = 1, xref = "paper", y = bw, yref = "y",
                                     text = paste0("All fields: ", money(bw)),
                                     showarrow = FALSE, xanchor = "right", yanchor = "bottom")))
  })

  output$p_table <- renderDT({
    d <- prog_scored() |>
      transmute(Program = label,
                `Fit score` = round(score),
                `Median wage` = wage,
                `Annual tuition` = tuition,
                `4-yr tuition` = tuition_4yr,
                `Wage / annual tuition` = round(wage_per_tuition, 1),
                `Graduates (2014 class)` = n)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20, order = list())) |>
      formatCurrency(c("Median wage", "Annual tuition", "4-yr tuition"), currency = "$", digits = 0)
  })

  # ===== Tab 2: universities =====
  school_scored <- reactive({
    d <- schools |>
      mutate(emp      = .data[[paste0("employment_rate_", input$s_year)]],
             rank_val = .data[[input$s_rank]])

    known <- !is.na(d$acceptance_rate)
    keep  <- (!known & input$s_unknown) | (known & d$acceptance_rate >= input$s_min_accept / 100)
    d <- d[keep, ]
    validate(need(nrow(d) > 0, "No universities match these filters."))

    w_e <- input$s_w_emp
    w_r <- input$s_w_rank
    d |>
      mutate(s_emp  = scale01(emp),
             s_rank = 1 - scale01(rank_val),               # rank 1 = best
             score  = if_else(is.na(s_emp) | is.na(s_rank) | (w_e + w_r == 0), NA_real_,
                              100 * (w_e * s_emp + w_r * s_rank) / (w_e + w_r))) |>
      arrange(desc(score))
  })

  output$s_bars <- renderPlotly({
    d <- school_scored() |> filter(!is.na(score)) |> mutate(university = factor(university, levels = rev(university)))
    validate(need(nrow(d) > 0, "Not enough data for these filters."))
    plot_ly(d, x = ~score, y = ~university, type = "bar", orientation = "h",
            marker = list(color = "#1f6f8b"), hoverinfo = "text",
            hovertext = ~paste0(university, "<br>Fit score: ", round(score),
                                "<br>Employment rate: ", round(100 * emp, 1), "%",
                                "<br>Rank: ", rank_val)) |>
      layout(xaxis = list(title = "Fit score (0-100)", range = c(0, 100)),
             yaxis = list(title = "", tickfont = list(size = 10)), margin = list(l = 200))
  })

  output$s_scatter <- renderPlotly({
    d <- school_scored() |> filter(!is.na(emp), !is.na(rank_val))
    validate(need(nrow(d) > 0, "Not enough data for these filters."))
    plot_ly(d, x = ~100 * emp, y = ~rank_val, type = "scatter", mode = "markers",
            marker = list(size = 13, color = "#1f6f8b", opacity = 0.8), hoverinfo = "text",
            hovertext = ~paste0(university, "<br>Employment rate: ", round(100 * emp, 1), "%",
                                "<br>Rank: ", rank_val)) |>
      layout(xaxis = list(title = paste0("Employment rate ", input$s_year, " (%)")),
             yaxis = list(title = names(which(c("Ontario rank" = "ontario_rank", "Canada rank" = "canada_rank",
                                                "North America rank" = "north_america_rank") == input$s_rank)),
                          autorange = "reversed"))      # best rank at the top
  })

  output$s_table <- renderDT({
    d <- school_scored() |>
      transmute(University = university,
                `Fit score` = round(score),
                `Employment rate (%)` = round(100 * emp, 1),
                `Ontario rank` = ontario_rank,
                `Canada rank` = canada_rank,
                `North America rank` = north_america_rank,
                `Acceptance rate (%)` = round(100 * acceptance_rate),
                Enrollment = enrollment)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 25, order = list()))
  })

  # ===== Tab 3: shortlist =====
  k_prog <- reactive(programs |> filter(tuition_field == input$k_field))

  output$k_boxes <- renderUI({
    p <- k_prog()
    layout_columns(col_widths = c(3, 3, 2, 2, 2),
      value_box("Annual tuition", money(p$tuition)),
      value_box("4-year tuition", money(p$tuition_4yr)),
      value_box("Wage, 2 yrs after", money(p$inc2)),
      value_box("Wage, 5 yrs after", money(p$inc5)),
      value_box("Wage, 10 yrs after", money(p$inc10)))
  })

  output$k_note <- renderUI({
    p <- k_prog()
    others <- programs |> filter(field == p$field, tuition_field != p$tuition_field) |> pull(program)
    tagList(
      p(class = "text-muted small",
        "Tuition and wages are Ontario-wide figures for this field of study. They are the same for every university below.",
        if (length(others) > 0)
          paste0(" Wages for this field are shared with ", paste(others, collapse = ", "),
                 " in Statistics Canada's data.")))
  })

  output$k_table <- renderDT({
    validate(need(length(input$k_schools) > 0, "Pick at least one university."))
    d <- schools |>
      filter(university %in% input$k_schools) |>
      arrange(ontario_rank) |>
      transmute(University = university,
                `Ontario rank` = ontario_rank,
                `Canada rank` = canada_rank,
                `Employment rate 2020 (%)` = round(100 * employment_rate_2020, 1),
                `Acceptance rate (%)` = round(100 * acceptance_rate),
                Enrollment = enrollment)
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 25, order = list()))
  })

  # ===== Tab 4: about =====
  output$about <- renderUI({
    tagList(
      h5("Programs (tabs 1 and 3)"),
      tags$ul(
        tags$li("Who: Canadian undergraduate students in Ontario."),
        tags$li("Tuition: average annual undergraduate tuition in Ontario, 2025/26 (Statistics Canada table 37-10-0003-01), before grants and tax credits."),
        tags$li("Wages: median employment income of the 2014 graduating class, 2, 5 and 10 years later, in 2024 dollars (table 37-10-0287-01)."),
        tags$li("The † fields (Engineering and Architecture; Nursing and Other health) share one wage figure in the source data, so their wages and graduate counts are identical. Do not add those graduate counts together."),
        tags$li("Law, Medicine, Dentistry, Pharmacy, Veterinary Medicine and Optometry are professional degrees and are not included."),
        tags$li("Fit scores are relative to the programs currently shown: 100 is the best on screen and 0 the weakest, using your sliders as weights.")
      ),
      h5("Universities (tabs 2 and 3)"),
      tags$ul(
        tags$li("Employment rate (2019 and 2020), rankings, acceptance rate and enrollment come from ontario_universities_clean.csv. Add the original source and the exact definition of the employment rate here."),
        tags$li("Acceptance rate and enrollment are missing for some schools; they are shown as NA."),
        tags$li("Fit scores use employment rate and the ranking you choose; a lower rank number (1 = best) scores higher.")
      ),
      h5("Limits"),
      tags$ul(
        tags$li("Wages and tuition are by field of study across Ontario. Employment rates and rankings are by university overall. The two datasets cannot be linked, so there is no wage or employment figure for a specific program at a specific school."),
        tags$li("The wage data covers the 2014 graduating class, so it describes the past more than today's job market.")
      )
    )
  })
}

shinyApp(ui, server)
