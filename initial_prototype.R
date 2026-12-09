# ============================================================
# Ontario University Explorer - Initial Shiny Prototype
# Run from the RStudio project root:
# shiny::runApp("initial_prototype.R")
# ============================================================

# 1. Dataset paths (change these if the files move)
program_path <- "data/processed/joined_tuition_earnings_ontario_canadian.csv"
university_path <- "data/processed/ontario_universities_clean.csv"

# Install once if needed:
# install.packages(c("shiny", "tidyverse"))
library(shiny)
library(tidyverse)

# ------------------------------------------------------------
# 2. Load and prepare data
# ------------------------------------------------------------

program_data <- read_csv(program_path, show_col_types = FALSE)
university_data <- read_csv(university_path, show_col_types = FALSE)

# Check that the columns used by the prototype exist.
stopifnot(
  all(c("tuition_field", "field", "tuition", "tuition_4yr",
        "inc2", "inc5", "inc10") %in% names(program_data)),
  all(c("university", "employment_rate_2019", "employment_rate_2020",
        "ontario_rank", "canada_rank", "north_america_rank",
        "acceptance_rate", "enrollment", "ranking_year") %in%
        names(university_data))
)

# Convert numbers stored as text (e.g. "$7,500") to numeric values.
# Preserve numeric values and treat unavailable data as NA.
clean_number <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  parse_number(as.character(x), na = c("", "NA", "N/A", "x", "X", "-", "--", "---"))
}

# Store rates as proportions, e.g. 95% becomes 0.95.
clean_rate <- function(x) {
  value <- clean_number(x)
  has_percent <- str_detect(as.character(x), fixed("%"))
  if_else(coalesce(has_percent, FALSE) | value > 1, value / 100, value)
}

program_data <- program_data |>
  mutate(
    field = str_squish(as.character(field)),
    tuition_field = str_squish(as.character(tuition_field)),
    across(c(tuition, tuition_4yr, inc2, inc5, inc10), clean_number)
  ) |>
  filter(!is.na(field), field != "") |>
  distinct(field, tuition_field, tuition, tuition_4yr, inc2, inc5, inc10) |>
  group_by(field) |>
  # If a field occurs under multiple tuition categories, show both names.
  mutate(program = if_else(n() > 1, paste0(field, " (", tuition_field, ")"), field)) |>
  ungroup()

university_data <- university_data |>
  mutate(
    university = str_squish(as.character(university)),
    across(c(employment_rate_2019, employment_rate_2020, acceptance_rate),
           clean_rate),
    across(c(ontario_rank, canada_rank, north_america_rank, enrollment),
           clean_number)
  ) |>
  filter(!is.na(university), university != "")

# Avoid silently plotting several conflicting rows as a single category.
if (anyDuplicated(program_data$program)) {
  stop("Repeated program labels remain. Check the field/tuition_field combinations.")
}
if (anyDuplicated(university_data$university)) {
  stop("The university dataset must have one row per university.")
}

# Display the ranking edition(s) actually present in the file.
rank_years <- sort(unique(na.omit(university_data$ranking_year)))
rank_caption <- if (length(rank_years) > 0) {
  paste("Ranking year:", paste(rank_years, collapse = ", "))
} else {
  "Ranking year unavailable"
}

# Format plot axes.
format_money <- scales::label_dollar(prefix = "$", accuracy = 1)
format_rate <- scales::label_percent(accuracy = 1)
format_number <- scales::label_comma(accuracy = 1)

# ------------------------------------------------------------
# 3. User interface
# ------------------------------------------------------------

ui <- navbarPage(
  title = "Ontario University Explorer",

  # TAB 1: Explore Ontario-wide program outcomes
  tabPanel(
    "Programs",
    fluidPage(
      h3("Select program"),
      selectizeInput(
        "selected_programs", label = NULL,
        choices = sort(unique(program_data$program)),
        selected = NULL, multiple = TRUE,
        options = list(placeholder = "All programs - select to compare")
      ),
      radioButtons(
        "program_metric", "What would you like to compare?",
        choices = c("Tuition fees" = "tuition",
                    "Expected income (2, 5, 10 years)" = "income"),
        selected = "tuition", inline = TRUE
      ),
      conditionalPanel(
        condition = "input.program_metric == 'tuition'",
        radioButtons(
          "tuition_period", "Tuition period",
          choices = c("One year" = "tuition", "Four years" = "tuition_4yr"),
          selected = "tuition", inline = TRUE
        )
      ),
      hr(),
      plotOutput("program_plot", height = "auto"),
      textOutput("program_missing"),
      tags$small("Program results are Ontario-wide, not specific to individual universities. Employment by program is not available in the current dataset.")
    )
  ),

  # TAB 2: Explore university-level information
  tabPanel(
    "Universities",
    fluidPage(
      h3("Select school"),
      selectizeInput(
        "selected_universities", label = NULL,
        choices = sort(unique(university_data$university)),
        selected = NULL, multiple = TRUE,
        options = list(placeholder = "All universities - select to compare")
      ),
      radioButtons(
        "university_metric", "What would you like to compare?",
        choices = c("Employment rate" = "employment",
                    "School ranking" = "ranking",
                    "Acceptance rate" = "acceptance_rate",
                    "Enrollment" = "enrollment"),
        selected = "employment", inline = TRUE
      ),
      conditionalPanel(
        condition = "input.university_metric == 'ranking'",
        radioButtons(
          "ranking_region", "Ranking region",
          choices = c("Ontario" = "ontario_rank", "Canada" = "canada_rank",
                      "North America" = "north_america_rank"),
          selected = "ontario_rank", inline = TRUE
        )
      ),
      hr(),
      plotOutput("university_plot", height = "auto"),
      textOutput("university_missing"),
      tags$small("Employment rates refer to two years after graduation for the 2019 and 2020 graduating cohorts. Rankings are institution-level. Acceptance and enrollment may refer to different reporting years.")
    )
  )
)

# ------------------------------------------------------------
# 4. Reusable plotting function
# ------------------------------------------------------------

# Each metric is prepared with the same three columns:
# category (program/university), series (year/metric), value.
# A dot plot works for money, percentages, ranks and enrollment.
comparison_plot <- function(data, title, axis_label, formatter,
                            caption = NULL, limits = NULL, rank = FALSE) {
  show_legend <- n_distinct(data$series) > 1
  data <- data |> filter(is.finite(value))
  validate(need(nrow(data) > 0, "No data available for this selection."))

  # Sort categories alphabetically, or by rank (best at the top).
  category_order <- if (rank) {
    data |> arrange(value, category) |> pull(category) |> unique()
  } else {
    sort(unique(data$category))
  }
  data <- data |>
    mutate(category = factor(category, levels = rev(category_order)))

  ggplot(data, aes(x = category, y = value, colour = series, group = series)) +
    geom_point(size = 3, position = position_dodge(width = 0.6)) +
    coord_flip() +
    scale_y_continuous(labels = formatter, limits = limits) +
    labs(title = title, x = NULL, y = axis_label, colour = NULL,
         caption = caption) +
    theme_minimal(base_size = 12) +
    theme(legend.position = if (show_legend) "bottom" else "none",
          panel.grid.major.y = element_blank(),
          plot.caption = element_text(hjust = 0))
}

# ------------------------------------------------------------
# 5. Server logic
# ------------------------------------------------------------

server <- function(input, output, session) {

  # -------------------- Program tab --------------------------

  # Empty selection means show all programs.
  filtered_programs <- reactive({
    if (length(input$selected_programs) == 0) return(program_data)
    program_data |> filter(program %in% input$selected_programs)
  })

  # Prepare the selected metric for plotting.
  program_plot_data <- reactive({
    data <- filtered_programs()

    if (input$program_metric == "tuition") {
      data |> transmute(category = program, series = "Tuition",
                        value = .data[[input$tuition_period]])
    } else {
      data |>
        select(category = program, inc2, inc5, inc10) |>
        pivot_longer(-category, names_to = "series", values_to = "value") |>
        mutate(series = factor(series, levels = c("inc2", "inc5", "inc10"),
                               labels = c("2 years", "5 years", "10 years")))
    }
  })

  output$program_plot <- renderPlot({
    data <- program_plot_data()

    if (input$program_metric == "tuition") {
      title <- if (input$tuition_period == "tuition") {
        "Annual tuition by program"
      } else {
        "Four-year tuition by program"
      }
      comparison_plot(data, title, "Tuition (CAD)", format_money)
    } else {
      comparison_plot(data, "Graduate income by program", "Income (CAD)",
                      format_money, caption = "Years after graduation")
    }
  }, height = function() max(350, 34 * nrow(filtered_programs()) + 120))

  output$program_missing <- renderText({
    n_missing <- sum(!is.finite(program_plot_data()$value))
    if (n_missing > 0) paste(n_missing, "unavailable value(s) omitted from the plot.") else ""
  })

  # -------------------- University tab -----------------------

  # Empty selection means show all universities.
  filtered_universities <- reactive({
    if (length(input$selected_universities) == 0) return(university_data)
    university_data |> filter(university %in% input$selected_universities)
  })

  university_plot_data <- reactive({
    data <- filtered_universities()

    if (input$university_metric == "employment") {
      data |>
        select(category = university, employment_rate_2019, employment_rate_2020) |>
        pivot_longer(-category, names_to = "series", values_to = "value") |>
        mutate(series = recode(series, employment_rate_2019 = "2019",
                               employment_rate_2020 = "2020"))
    } else {
      metric <- if (input$university_metric == "ranking") {
        input$ranking_region
      } else {
        input$university_metric
      }
      data |> transmute(category = university, series = metric, value = .data[[metric]])
    }
  })

  output$university_plot <- renderPlot({
    data <- university_plot_data()

    switch(
      input$university_metric,
      employment = comparison_plot(
        data, "Graduate employment by university", "Employment rate",
        format_rate, limits = c(0, 1), caption = "Two years after graduation"
      ),
      ranking = {
        region <- switch(input$ranking_region, ontario_rank = "Ontario",
                         canada_rank = "Canada", north_america_rank = "North America")
        comparison_plot(data, paste(region, "university ranking"), "Rank (1 = best)",
                        format_number, caption = rank_caption, rank = TRUE)
      },
      acceptance_rate = comparison_plot(
        data, "University acceptance rates", "Acceptance rate", format_rate,
        limits = c(0, 1), caption = "Reported or estimated rates; not program-specific"
      ),
      enrollment = comparison_plot(
        data, "University enrollment", "Reported enrollment", format_number
      )
    )
  }, height = function() max(350, 34 * nrow(filtered_universities()) + 120))

  output$university_missing <- renderText({
    n_missing <- sum(!is.finite(university_plot_data()$value))
    if (n_missing > 0) paste(n_missing, "unavailable value(s) omitted from the plot.") else ""
  })
}

# ------------------------------------------------------------
# 6. Launch application
# ------------------------------------------------------------

shinyApp(ui = ui, server = server)
