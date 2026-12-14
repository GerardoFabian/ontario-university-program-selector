# ============================================================
# Ontario Undergraduate Decision Support Application
# DATA*6200 - Group 7
# ============================================================
# Purpose: Load and validate processed data, define shared helpers,
# and launch the Shiny application. Run from the project root.
# Sources: Statistics Canada, Ontario University Graduate Survey,
# and EduRank (see the About the data tab).
# ============================================================

# ------------------------------------------------------------
# 1. Load packages and define paths
# ------------------------------------------------------------

library(shiny)
library(bslib)
library(dplyr)
library(readr)
library(plotly)
library(DT)
library(scales)

processed_data_dir <- "data/processed"

fields_path <- file.path(processed_data_dir,
                         "joined_tuition_earnings_ontario_canadian.csv")
universities_path <- file.path(processed_data_dir,
                               "ontario_universities_clean.csv")
benchmark_path <- file.path(processed_data_dir,
                            "ontario_employment_benchmark.csv")

# ------------------------------------------------------------
# 2. Load and validate data
# ------------------------------------------------------------

income_columns <- setNames(
  paste0("median_employment_income_", c(2, 5, 10), "yr"),
  c("2", "5", "10")
)
employment_columns <- setNames(paste0("employment_rate_", 2019:2020),
                                as.character(2019:2020))
rank_columns <- c("Ontario" = "ontario_rank", "Canada" = "canada_rank",
                  "North America" = "north_america_rank")

# Explicit column types also work when an entire numeric column is missing.
read_processed <- function(path, text_columns, numeric_columns) {
  if (!file.exists(path)) {
    stop("Missing processed file: ", path, ". Run the cleaning scripts first.",
         call. = FALSE)
  }
  column_spec <- do.call(readr::cols, c(
    list(.default = readr::col_guess()),
    setNames(rep(list(readr::col_character()), length(text_columns)), text_columns),
    setNames(rep(list(readr::col_double()), length(numeric_columns)), numeric_columns)
  ))
  data <- readr::read_csv(path, col_types = column_spec,
                          na = c("", "NA"), show_col_types = FALSE)
  missing_columns <- setdiff(c(text_columns, numeric_columns), names(data))
  if (length(missing_columns)) {
    stop(path, " is missing columns: ", paste(missing_columns, collapse = ", "),
         call. = FALSE)
  }
  if (!nrow(data) || nrow(readr::problems(data))) {
    stop(path, " is empty or contains parsing errors. Check the cleaning output.",
         call. = FALSE)
  }
  for (column in numeric_columns) {
    if (any(!is.na(data[[column]]) & !is.finite(data[[column]]))) {
      stop(path, " contains non-finite values in ", column, call. = FALSE)
    }
  }
  data
}

fields_raw <- read_processed(
  fields_path, c("field_of_study", "earnings_field"),
  c("annual_tuition", "estimated_four_year_tuition", "graduate_count",
    unname(income_columns))
)
universities <- read_processed(
  universities_path, "university",
  c(unname(rank_columns), "ranking_year", "acceptance_rate", "enrollment",
    unname(employment_columns))
)
province_raw <- read_processed(benchmark_path, "province",
                                unname(employment_columns))

validate_key <- function(data, column) {
  key <- data[[column]]
  if (anyNA(key) || any(!nzchar(trimws(key))) || anyDuplicated(key)) {
    stop("Missing or duplicate identifiers in ", column, call. = FALSE)
  }
}
validate_range <- function(data, columns, lower = 0, upper = Inf) {
  for (column in columns) {
    values <- data[[column]]
    if (any(values < lower | values > upper, na.rm = TRUE)) {
      stop("Unexpected values in ", column, call. = FALSE)
    }
  }
}

validate_key(fields_raw, "field_of_study")
validate_key(universities, "university")
validate_key(province_raw, "province")
validate_range(fields_raw, c("annual_tuition", "estimated_four_year_tuition",
                             "graduate_count", unname(income_columns)))
validate_range(universities, c("acceptance_rate", unname(employment_columns)), 0, 1)
validate_range(province_raw, unname(employment_columns), 0, 1)
validate_range(universities, c(unname(rank_columns), "enrollment"), 1)

# ------------------------------------------------------------
# 3. Prepare shared data and input choices
# ------------------------------------------------------------

field_benchmark <- fields_raw |> filter(field_of_study == "All fields of study")
province_benchmark <- province_raw |> filter(province == "Ontario")
fields <- fields_raw |> filter(field_of_study != "All fields of study")

if (nrow(field_benchmark) != 1L || nrow(province_benchmark) != 1L || !nrow(fields)) {
  stop("Expected one benchmark row per dataset and at least one individual field.",
       call. = FALSE)
}
if (!any(is.finite(fields$annual_tuition))) {
  stop("No usable annual tuition values. Check the tuition cleaning output.",
       call. = FALSE)
}

# Only nonmissing earnings categories can be shared. A broader category
# remains visible even if the other field is excluded by the budget filter.
fields <- fields |>
  group_by(earnings_field) |>
  mutate(shared_earnings = !is.na(earnings_field) & n() > 1L) |>
  ungroup() |>
  mutate(earnings_note = case_when(
           is.na(earnings_field) ~ "No matching earnings category",
           shared_earnings ~ paste("Shared category:", earnings_field),
           earnings_field != field_of_study ~ paste("Matched category:", earnings_field),
           TRUE ~ "Matching field category"
         )) |>
  arrange(field_of_study)
universities <- universities |> arrange(university)

budget_step <- 500
budget_min <- max(0, floor(min(fields$annual_tuition, na.rm = TRUE) / budget_step) * budget_step - budget_step)
budget_max <- max(budget_min + budget_step,
                  ceiling(max(fields$annual_tuition, na.rm = TRUE) / budget_step) * budget_step)
field_choices <- setNames(fields$field_of_study, fields$field_of_study)
university_choices <- universities$university
ranking_year_label <- if (all(is.na(universities$ranking_year))) {
  "year unavailable"
} else {
  paste(sort(unique(na.omit(universities$ranking_year))), collapse = ", ")
}

# The joined export does not include the cohort or tuition year. These labels
# follow the current cleaning script. Confirm against original CSV headers.
tuition_year_label <- "2026–2027"
cohort_label <- "2014"
# The current published StatCan table uses 2024 constant dollars. Confirm
# that the local raw download uses that same vintage before submission.
income_dollars_label <- "2024 CAD (constant dollars)"

# ------------------------------------------------------------
# 4. Shared scoring and presentation helpers
# ------------------------------------------------------------

# Scale against the full, unfiltered comparison population. Missing values
# stay missing; a constant observed metric contributes a neutral 0.5.
normalize_metric <- function(values, reference = values, lower_is_better = FALSE) {
  result <- rep(NA_real_, length(values))
  observed <- reference[is.finite(reference)]
  valid <- is.finite(values)
  if (!length(observed)) return(result)
  bounds <- range(observed)
  if (bounds[1] == bounds[2]) {
    result[valid] <- 0.5
  } else {
    result[valid] <- (values[valid] - bounds[1]) / diff(bounds)
  }
  if (lower_is_better) result <- 1 - result
  result
}

# Zero-weight metrics are deliberately ignored, including missing values.
weighted_score <- function(first, second, first_weight) {
  if (first_weight == 0) return(100 * second)
  if (first_weight == 1) return(100 * first)
  100 * (first_weight * first + (1 - first_weight) * second)
}

money_label <- function(x) ifelse(is.na(x), "Unavailable", scales::dollar(x, accuracy = 1))
percent_label <- function(x) ifelse(is.na(x), "Unavailable", scales::percent(x, accuracy = 0.1))
score_label <- function(x) ifelse(is.na(x), "Unavailable", sprintf("%.1f / 100", x))
number_label <- function(x) ifelse(is.na(x), "Unavailable", scales::comma(x, accuracy = 1))
escape_text <- function(x) as.character(htmltools::htmlEscape(x))

# Numeric columns remain numeric in DT. Formatting is display-only, so
# sorting uses original precision rather than formatted currency strings.
numeric_renderer <- function(kind) {
  settings <- switch(kind,
    money = "{style:'currency',currency:'CAD',currencyDisplay:'narrowSymbol',maximumFractionDigits:0}",
    percent = "{style:'percent',minimumFractionDigits:1,maximumFractionDigits:1}",
    score = "{minimumFractionDigits:1,maximumFractionDigits:1}",
    integer = "{maximumFractionDigits:0}"
  )
  DT::JS(paste0("function(data,type,row,meta){",
    "if(data===null || data==='' || !Number.isFinite(Number(data))){",
    "return (type==='display'||type==='filter')?'Unavailable':null;}",
    "if(type==='display'||type==='filter'){return new Intl.NumberFormat('en-CA',",
    settings, ").format(Number(data));} return Number(data);}"))
}
comparison_table <- function(data, formats = list(), 
                             selectable = FALSE, page_length = 8,
                             scroll_height = NULL) {
  
  definitions <- lapply(names(formats), function(column) {
    list(
      targets = match(column, names(data)) - 1L,
      render = numeric_renderer(formats[[column]])
    )
  })
  
  table_options <- list(
    pageLength = page_length,
    lengthChange = FALSE,
    searching = TRUE,
    ordering = TRUE,
    order = list(),
    autoWidth = FALSE,
    scrollX = TRUE,
    columnDefs = definitions,
    language = list(
      search = "Find:",
      emptyTable = "No options to show"
    )
  )
  
  # Enable vertical scrolling when a maximum height is provided.
  if (!is.null(scroll_height)) {
    table_options$scrollY <- scroll_height
    table_options$scrollCollapse <- TRUE
    table_options$paging <- FALSE
    table_options$info <- FALSE
  }
  
  DT::datatable(
    data,
    rownames = FALSE,
    escape = TRUE,
    selection = if (selectable) "single" else "none",
    class = "stripe hover compact",
    options = table_options
  )
}

# Fixed chart ranges provide a consistent frame when filters change.
padded_range <- function(values, fraction = 0.08, minimum_padding = 1) {
  values <- values[is.finite(values)]
  if (!length(values)) return(c(0, 1))
  bounds <- range(values)
  padding <- max(diff(bounds) * fraction, minimum_padding)
  bounds + c(-padding, padding)
}

# ------------------------------------------------------------
# 5. Launch the application
# ------------------------------------------------------------

source("app_ui.R", local = TRUE)
source("app_server.R", local = TRUE)

shinyApp(ui = ui, server = server)
