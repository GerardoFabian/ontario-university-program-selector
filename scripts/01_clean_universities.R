# ============================================================
# Ontario University Data Preparation
# ============================================================
# Purpose:
# Combine graduate employment rates with university rankings,
# acceptance rates, and enrollment information.
#
# Sources:
# Ontario University Graduate Survey 2022-23
# https://data.ontario.ca/dataset/ontario-university-graduate-survey
#
# EduRank - Ontario University Rankings 2026
# https://edurank.org/geo/ontario/
# ============================================================


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

# install.packages(c("tidyverse", "readxl", "rvest"))

library(tidyverse)
library(readxl)
library(rvest)


# ------------------------------------------------------------
# 2. Define file paths
# ------------------------------------------------------------

excel_path <- "ontario_university_graduate_survey_en.xlsx"

ranking_path <- "edurank_ontario.html"

output_path <- "ontario_universities_clean.csv"


# ------------------------------------------------------------
# 3. Helper function to clean percentages
# ------------------------------------------------------------

# Converts percentages to numeric proportions.
# Examples:
# "97.1%" -> 0.971
# "0.971" -> 0.971
# "97.1"  -> 0.971
# NA      -> NA

clean_percentage <- function(x) {
  
  value <- parse_number(as.character(x))
  
  if_else(
    str_detect(as.character(x), "%") | value > 1,
    value / 100,
    value
  )
}


# ------------------------------------------------------------
# 4. Read graduate employment data
# ------------------------------------------------------------

# The range contains:
# Row 29: Column headers
# Rows 30-50: The 21 Ontario universities
#
# Row 51 (Province) is intentionally excluded.
#
# Missing and suppressed values are converted to NA.

employment_raw <- read_excel(
  path = excel_path,
  sheet = "Summary (2010-2020)",
  range = "A29:L50",
  col_types = "text",
  na = c("", "x", "X", "-", "--", "---")
)


# Keep only institution names and the two relevant years.

employment_data <- employment_raw |>
  transmute(
    institution = str_squish(Institution),
    employment_rate_2019 = clean_percentage(`2019`),
    employment_rate_2020 = clean_percentage(`2020`)
  )


# Preview the employment data.

print(employment_data, n = Inf)


# ------------------------------------------------------------
# 5. Standardize university names
# ------------------------------------------------------------

# The Excel file uses abbreviated institution names.
# Create a lookup table containing their full names.
#
# These standardized names will be used as the join key
# and can also be reused 

university_lookup <- tribble(
  ~institution,           ~university,
  "Algoma",               "Algoma University",
  "Brock",                "Brock University",
  "Carleton",             "Carleton University",
  "Guelph",               "University of Guelph",
  "Hearst",               "University of Hearst",
  "Lakehead",             "Lakehead University",
  "Laurentian",           "Laurentian University",
  "McMaster",             "McMaster University",
  "Nipissing",            "Nipissing University",
  "OCADU",                "OCAD University",
  "Ottawa",               "University of Ottawa",
  "Queens",               "Queen's University",
  "Toronto Metropolitan", "Toronto Metropolitan University",
  "Toronto",              "University of Toronto",
  "Trent",                "Trent University",
  "Ontario Tech",         "Ontario Tech University",
  "Waterloo",             "University of Waterloo",
  "Western",              "Western University",
  "Wilfrid Laurier",      "Wilfrid Laurier University",
  "Windsor",              "University of Windsor",
  "York",                 "York University"
)


# Replace abbreviated names with standardized names.

employment_data <- employment_data |>
  left_join(university_lookup, by = "institution") |>
  select(
    university,
    employment_rate_2019,
    employment_rate_2020
  )


# Ensure all 21 institutions were successfully standardized.

stopifnot(
  nrow(employment_data) == 21,
  !anyNA(employment_data$university),
  !anyDuplicated(employment_data$university)
)


# ------------------------------------------------------------
# 6. Read the EduRank HTML page
# ------------------------------------------------------------

# Read the locally saved webpage.

ranking_page <- read_html(ranking_path)


# University names and Ontario rankings are displayed
# in heading elements, for example:
# "8. University of Guelph"

university_headings <- ranking_page |>
  html_elements("h2")


# Keep only headings beginning with a numerical ranking.

university_headings <- university_headings[
  str_detect(
    html_text2(university_headings),
    "^\\s*\\d+\\.\\s*"
  )
]


# Check that the expected university headings were found.

length(university_headings)


# ------------------------------------------------------------
# 7. Extract information for each university
# ------------------------------------------------------------

# Each university has its own section on the webpage.
# This function extracts the information from one section.
#
# Regular expressions identify rankings and statistics
# based on their labels rather than their position.
#
# Missing statistics are automatically returned as NA.

extract_university <- function(heading) {
  
  # Extract the heading containing the rank and name.
  
  heading_text <- heading |>
    html_text2() |>
    str_squish()
  
  
  # Locate the surrounding university information.
  
  university_card <- heading |>
    html_element(
      xpath = paste0(
        "ancestor::*[contains(., 'Canada') ",
        "and contains(., 'North America')][1]"
      )
    )
  
  card_text <- university_card |>
    html_text2() |>
    str_squish()
  
  
  # Extract the Ontario rank and university name.
  
  heading_parts <- str_match(
    heading_text,
    "^(\\d+)\\.\\s*(.+)$"
  )
  
  
  # Extract Canadian rank.
  
  canada_rank <- str_match(
    card_text,
    "#\\s*([0-9,]+)\\s*in\\s*Canada"
  )[, 2]
  
  
  # Extract North American rank.
  
  north_america_rank <- str_match(
    card_text,
    "#\\s*([0-9,]+)\\s*in\\s*North America"
  )[, 2]
  
  
  # Extract acceptance rate, if available.
  
  acceptance_rate <- str_match(
    card_text,
    "Acceptance Rate\\s*([0-9.]+)\\s*%"
  )[, 2]
  
  
  # Extract enrollment, if available.
  
  enrollment <- str_match(
    card_text,
    "Enrollment\\s*([0-9,]+)"
  )[, 2]
  
  
  # Return a single row for the university.
  
  tibble(
    university = heading_parts[, 3],
    ontario_rank = as.integer(heading_parts[, 2]),
    canada_rank = as.integer(parse_number(canada_rank)),
    north_america_rank = as.integer(
      parse_number(north_america_rank)
    ),
    acceptance_rate = as.numeric(acceptance_rate) / 100,
    enrollment = as.integer(parse_number(enrollment))
  )
}


# Apply the function to every university on the webpage
# and combine the results into one dataset.

ranking_data <- map_dfr(
  university_headings,
  extract_university
)


# Preview the extracted rankings.

print(ranking_data, n = Inf)


# Validate the extraction.
# The March 2026 Ontario ranking contains 24 universities.

stopifnot(
  nrow(ranking_data) == 24,
  !anyNA(ranking_data$ontario_rank),
  !anyNA(ranking_data$canada_rank),
  !anyNA(ranking_data$north_america_rank),
  !anyDuplicated(ranking_data$ontario_rank)
)


# ------------------------------------------------------------
# 8. Standardize EduRank university names
# ------------------------------------------------------------

# EduRank still uses some older university names.
# Update them to match the employment dataset.

ranking_data <- ranking_data |>
  mutate(
    university = recode(
      university,
      "Ryerson University" = "Toronto Metropolitan University",
      "University of Western Ontario" = "Western University"
    ),
    ranking_year = 2026L
  )


# Check for duplicate university names.

stopifnot(!anyDuplicated(ranking_data$university))


# ------------------------------------------------------------
# 9. Check university name matching
# ------------------------------------------------------------

# Identify universities from the employment dataset
# that do not have a corresponding ranking.

unmatched_universities <- employment_data |>
  anti_join(ranking_data, by = "university")

print(unmatched_universities)


# Stop if any universities were not matched.
# This prevents accidentally exporting incomplete rankings.

if (nrow(unmatched_universities) > 0) {
  stop("Some university names did not match. Check the lookup table.")
}


# ------------------------------------------------------------
# 10. Join employment and ranking data
# ------------------------------------------------------------

# Use a left join to preserve the original 21 universities
# from the employment dataset.
#
# Additional universities listed on EduRank are excluded.

university_data <- employment_data |>
  left_join(
    ranking_data,
    by = "university",
    relationship = "one-to-one"
  ) |>
  arrange(university)


# ------------------------------------------------------------
# 11. Validate the final dataset
# ------------------------------------------------------------

# Confirm that all universities are present and ranked.

stopifnot(
  nrow(university_data) == 21,
  !anyDuplicated(university_data$university),
  !anyNA(university_data$ontario_rank),
  !anyNA(university_data$canada_rank),
  !anyNA(university_data$north_america_rank)
)


# Count missing values for every column.

missing_summary <- university_data |>
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  )

print(missing_summary, n = Inf)


# Inspect the final dataset.

glimpse(university_data)

View(university_data)


# ------------------------------------------------------------
# 12. Export the clean dataset
# ------------------------------------------------------------

write_csv(
  university_data,
  output_path,
  na = ""
)

message("Clean university dataset successfully exported.")