# ============================================================
# Ontario Program Tuition and Graduate Earnings Data Preparation
# ============================================================
# Purpose:
# Prepare undergraduate tuition and graduate employment income
# data for Ontario and combine them by field of study.
#
# The resulting datasets provide information about tuition
# costs and median employment income 2, 5, and 10 years after
# graduation.
#
# Sources:
# Statistics Canada - Table 37-10-0287-01
# Graduate characteristics and median employment income
# https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3710028701
#
# Statistics Canada - Table 37-10-0003-01
# Canadian undergraduate tuition fees by field of study
# https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3710000301
# ============================================================


# Important data limitations:
# Tuition and earnings are provincial field-of-study statistics,
# not university-specific measurements.
#
# Multiple tuition fields may share the same earnings category.
# Graduate counts must not be summed across the combined dataset.
#
# Fields without matching earnings information are retained
# with missing earnings values.
#
# The "All fields of study" category is an overall benchmark,
# not an individual field of study.


# ------------------------------------------------------------
# 1. Load packages
# ------------------------------------------------------------

# install.packages("tidyverse")

library(tidyverse)


# ------------------------------------------------------------
# 2. Define file paths
# ------------------------------------------------------------

raw_data_dir <- "data/raw"
processed_data_dir <- "data/processed"

earnings_path <- file.path(
  raw_data_dir,
  "canadian_students_ontario_2_5_10.csv"
)

tuition_path <- file.path(
  raw_data_dir,
  "tution_fees_canadian_students.csv"
)

earnings_output_path <- file.path(
  processed_data_dir,
  "clean_earnings_ontario_canadian.csv"
)

tuition_output_path <- file.path(
  processed_data_dir,
  "clean_tuition_ontario.csv"
)

crosswalk_output_path <- file.path(
  processed_data_dir,
  "crosswalk_tuition_to_earnings.csv"
)

joined_output_path <- file.path(
  processed_data_dir,
  "joined_tuition_earnings_ontario_canadian.csv"
)

# Create the processed data directory if it does not exist.

dir.create(
  processed_data_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Years selected for the combined dataset.

selected_graduation_year <- 2014L
selected_academic_year <- 2026L


# ------------------------------------------------------------
# 3. Helper function to standardize field names
# ------------------------------------------------------------

# Remove trailing footnote numbers and unnecessary spaces.
# Replace the aggregate category with a more readable name.
#
# Keep the original meaning of each field of study.

clean_field_name <- function(x) {
  
  x |>
    str_remove("\\s*\\d+$") |>
    str_squish() |>
    recode(
      "Total, field of study" = "All fields of study"
    )
}


# ------------------------------------------------------------
# 4. Read graduate earnings data
# ------------------------------------------------------------

# The downloaded CSV contains multiple headers, qualification
# groups, and metadata rather than a single rectangular table.
#
# Read the file line by line to isolate the undergraduate
# degree section.

earnings_lines <- readLines(
  earnings_path,
  encoding = "UTF-8"
)

# Locate the beginning of the undergraduate degree section.

undergraduate_start <- grep(
  '^"?Undergraduate degree',
  earnings_lines
)[1]

stopifnot(!is.na(undergraduate_start))

# Locate the next qualification group.
# Field-of-study rows begin with a comma, while qualification
# groups begin with a letter.

next_qualification_start <- which(
  grepl('^"?[A-Za-z]', earnings_lines) &
    seq_along(earnings_lines) > undergraduate_start
)[1]

stopifnot(!is.na(next_qualification_start))

# Extract only the undergraduate degree section.

earnings_block <- earnings_lines[
  undergraduate_start:(next_qualification_start - 1)
]

# Read the extracted section as a table.
# The CSV contains six columns representing one graduation cohort.

earnings_raw <- read_csv(
  I(paste(earnings_block, collapse = "\n")),
  col_names = FALSE,
  col_types = cols(.default = "c")
)

# Validate the expected number of columns.

stopifnot(ncol(earnings_raw) == 6)



# ------------------------------------------------------------
# 5. Clean graduate earnings data
# ------------------------------------------------------------

# The downloaded dataset contains one graduation cohort,
# with graduate counts and median employment income
# 2, 5, and 10 years after graduation.

names(earnings_raw) <- c(
  "qualification",
  "earnings_field",
  "graduate_count",
  "median_employment_income_2yr",
  "median_employment_income_5yr",
  "median_employment_income_10yr"
)

# Graduation cohort represented in the downloaded CSV.
# Confirm this year against the original file headers.

earnings_graduation_year <- 2014L

# Standardize qualification and field names.
# Convert numeric values stored as text into numbers.
# Missing and suppressed values are converted to NA.

earnings_data <- earnings_raw |>
  mutate(
    qualification = "Undergraduate degree",
    earnings_field = clean_field_name(earnings_field),
    graduation_year = earnings_graduation_year,
    across(
      c(
        graduate_count,
        median_employment_income_2yr,
        median_employment_income_5yr,
        median_employment_income_10yr
      ),
      ~ parse_number(
        .x,
        na = c("", "x", "..", "...", "F")
      )
    )
  ) |>
  select(
    qualification,
    earnings_field,
    graduation_year,
    graduate_count,
    median_employment_income_2yr,
    median_employment_income_5yr,
    median_employment_income_10yr
  )

# Ensure that the requested graduation cohort is available.

stopifnot(
  selected_graduation_year %in% earnings_data$graduation_year
)


# ------------------------------------------------------------
# 6. Validate graduate earnings data
# ------------------------------------------------------------

# Each field should appear only once per graduation year.

stopifnot(
  !anyNA(earnings_data$earnings_field),
  !anyDuplicated(
    earnings_data |>
      select(earnings_field, graduation_year)
  )
)

# Check the available fields and number of observations.

earnings_field_summary <- earnings_data |>
  count(earnings_field, name = "observations")

print(earnings_field_summary, n = Inf)

# Count missing values for each numerical measurement.

earnings_missing_summary <- earnings_data |>
  summarise(
    across(
      c(
        graduate_count,
        median_employment_income_2yr,
        median_employment_income_5yr,
        median_employment_income_10yr
      ),
      ~ sum(is.na(.x))
    )
  )

print(earnings_missing_summary)

# Inspect the graduation cohort used in the combined dataset.

earnings_data |>
  filter(graduation_year == selected_graduation_year) |>
  print(n = Inf)

glimpse(earnings_data)


# ------------------------------------------------------------
# 7. Read undergraduate tuition data
# ------------------------------------------------------------

# The tuition CSV also contains headers and metadata.
# Read the file line by line to isolate the data table.

tuition_lines <- readLines(
  tuition_path,
  encoding = "UTF-8"
)

# Locate the table header.
# Data begins two lines after the "Field of study" header.

tuition_header <- grep(
  '^"Field of study"',
  tuition_lines
)[1]

stopifnot(!is.na(tuition_header))

# The table ends immediately before the first blank line
# following the header.

tuition_end <- which(
  tuition_lines == "" &
    seq_along(tuition_lines) > tuition_header
)[1] - 1

stopifnot(!is.na(tuition_end))

# Extract the tuition data table.

tuition_block <- tuition_lines[
  (tuition_header + 2):tuition_end
]

tuition_raw <- read_csv(
  I(paste(tuition_block, collapse = "\n")),
  col_names = FALSE,
  col_types = cols(.default = "c")
)


# ------------------------------------------------------------
# 8. Clean and reshape undergraduate tuition data
# ------------------------------------------------------------

# The tuition dataset covers six academic years, beginning
# with 2020-2021 and ending with 2025-2026.
#
# Academic years are represented by their starting year.
# The dataset covers 2022-2023 through 2026-2027.

stopifnot(ncol(tuition_raw) == 6)

names(tuition_raw) <- c(
  "field_of_study",
  paste0("tuition_", 2022:2026)
)

# Standardize field names and convert tuition fees to numbers.
# Missing and suppressed values are converted to NA.

tuition_data <- tuition_raw |>
  mutate(
    field_of_study = clean_field_name(field_of_study),
    across(
      -field_of_study,
      ~ parse_number(
        .x,
        na = c("", "x", "..", "F")
      )
    )
  )

# Convert the dataset from wide to long format.
# Each row represents one field of study and academic year.

tuition_data <- tuition_data |>
  pivot_longer(
    cols = -field_of_study,
    names_to = "academic_year_start",
    names_prefix = "tuition_",
    values_to = "annual_tuition"
  ) |>
  mutate(
    academic_year_start = as.integer(academic_year_start)
  ) |>
  select(
    field_of_study,
    academic_year_start,
    annual_tuition
  )


# ------------------------------------------------------------
# 9. Validate undergraduate tuition data
# ------------------------------------------------------------

# Each field should appear only once per academic year.

stopifnot(
  !anyNA(tuition_data$field_of_study),
  !anyDuplicated(
    tuition_data |>
      select(field_of_study, academic_year_start)
  )
)

# Check the available fields and number of observations.
# The original dataset contains 20 categories, including
# the aggregate category for all fields of study.

tuition_field_summary <- tuition_data |>
  count(field_of_study, name = "observations")

print(tuition_field_summary, n = Inf)

# Inspect tuition fees for the selected academic year.

tuition_data |>
  filter(academic_year_start == selected_academic_year) |>
  print(n = Inf)

# Count missing tuition values.

sum(is.na(tuition_data$annual_tuition))

glimpse(tuition_data)


# ------------------------------------------------------------
# 10. Standardize fields across both datasets
# ------------------------------------------------------------

# Statistics Canada uses different field-of-study groupings
# in the tuition and graduate earnings datasets.
#
# Create a lookup table to identify corresponding fields.
#
# Some tuition fields share a broader earnings category.
# For example, Engineering and Architecture share the same
# graduate earnings category.
#
# Fields without a suitable earnings match are retained
# in the combined dataset with missing earnings values.
#
# The in_scope column indicates whether a suitable earnings
# category has been identified, not whether the tuition
# field is included in the final dataset.

field_lookup <- tribble(
  ~field_of_study, ~earnings_field, ~in_scope, ~notes,
  
  "All fields of study",
  "All fields of study",
  TRUE,
  "Overall benchmark across all fields",
  
  "Education",
  "Education",
  TRUE,
  "Direct match",
  
  "Visual and performing arts, and communications technologies",
  "Visual and performing arts, and communications technologies",
  TRUE,
  "Direct match",
  
  "Humanities",
  "Humanities",
  TRUE,
  "Direct match",
  
  "Social and behavioural sciences, and legal studies",
  "Social and behavioural sciences and law",
  TRUE,
  "Corresponding broad field with different source names",
  
  "Business, management and public administration",
  "Business, management and public administration",
  TRUE,
  "Direct match",
  
  "Physical and life sciences and technologies",
  "Physical and life sciences and technologies",
  TRUE,
  "Direct match",
  
  "Mathematics, computer and information sciences",
  "Mathematics, computer and information sciences",
  TRUE,
  "Direct match",
  
  "Engineering",
  "Architecture, engineering, and related trades",
  TRUE,
  "Earnings represent a broader field",
  
  "Architecture",
  "Architecture, engineering, and related trades",
  TRUE,
  "Shares earnings category with Engineering",
  
  "Agriculture, natural resources and conservation",
  "Agriculture, natural resources and conservation",
  TRUE,
  "Direct match",
  
  "Nursing",
  "Health and related fields",
  TRUE,
  "Earnings represent a broader health category",
  
  "Other health, parks, recreation and fitness",
  "Health and related fields",
  TRUE,
  "Shares earnings category with Nursing",
  
  "Personal, protective and transportation services",
  "Personal, protective and transportation services",
  TRUE,
  "Direct match",
  
  "Law",
  NA_character_,
  FALSE,
  "No separate matching earnings category",
  
  "Dentistry",
  NA_character_,
  FALSE,
  "No separate matching earnings category",
  
  "Medicine",
  NA_character_,
  FALSE,
  "No separate matching earnings category",
  
  "Pharmacy",
  NA_character_,
  FALSE,
  "No separate matching earnings category",
  
  "Veterinary medicine",
  NA_character_,
  FALSE,
  "No separate matching earnings category",
  
  "Optometry",
  NA_character_,
  FALSE,
  "No separate matching earnings category"
)

# Each tuition field should have only one lookup entry.

stopifnot(
  !anyDuplicated(field_lookup$field_of_study)
)


# ------------------------------------------------------------
# 11. Check field-of-study matching
# ------------------------------------------------------------

# Identify tuition fields that are missing from the lookup.
# All tuition fields should have a corresponding entry,
# including those without a suitable earnings match.

unmatched_tuition_fields <- tuition_data |>
  distinct(field_of_study) |>
  anti_join(
    field_lookup,
    by = "field_of_study"
  )

print(unmatched_tuition_fields)

# Check that every in-scope earnings category exists in
# the graduate earnings dataset.

unmatched_earnings_fields <- field_lookup |>
  filter(in_scope) |>
  anti_join(
    earnings_data,
    by = "earnings_field"
  )

print(unmatched_earnings_fields)

# Stop if any expected field names do not match.

if (
  nrow(unmatched_tuition_fields) > 0 ||
  nrow(unmatched_earnings_fields) > 0
) {
  stop("Some field names did not match. Check the lookup table.")
}

# Identify earnings categories not represented in the
# combined dataset.
#
# "Other instructional programs" is expected to appear here
# because it has no corresponding tuition category.

unused_earnings_fields <- earnings_data |>
  distinct(earnings_field) |>
  anti_join(
    field_lookup,
    by = "earnings_field"
  )

print(unused_earnings_fields)

# Review tuition fields without a suitable earnings match.
# These fields are retained in the combined dataset.

tuition_fields_without_earnings <- field_lookup |>
  filter(!in_scope)

print(tuition_fields_without_earnings, n = Inf)


# ------------------------------------------------------------
# 12. Combine tuition and graduate earnings data
# ------------------------------------------------------------

# Use tuition fees from the 2025-2026 academic year and
# graduate earnings from the 2014 graduation cohort.
#
# The earnings measurements represent employment income
# 2, 5, and 10 years after graduation.

selected_earnings <- earnings_data |>
  filter(graduation_year == selected_graduation_year)

selected_tuition <- tuition_data |>
  filter(academic_year_start == selected_academic_year)

# Match tuition fields to their corresponding earnings fields.
#
# Use left joins to preserve all available tuition fields,
# including those without corresponding earnings information.
#
# A many-to-one relationship allows multiple tuition fields
# to share the same broader earnings category.

joined_data <- selected_tuition |>
  left_join(
    field_lookup,
    by = "field_of_study",
    relationship = "one-to-one"
  ) |>
  left_join(
    selected_earnings,
    by = "earnings_field",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    estimated_four_year_tuition = annual_tuition * 4
  )

# The four-year tuition estimate assumes that annual tuition
# remains constant. It does not include living expenses,
# additional fees, or future tuition increases.
#
# Graduate counts and earnings remain missing for fields
# without a suitable earnings category.

# Graduate counts may be repeated when multiple tuition
# fields share the same earnings category.
# Do not sum graduate counts across this combined dataset.

joined_data <- joined_data |>
  select(
    field_of_study,
    earnings_field,
    annual_tuition,
    estimated_four_year_tuition,
    graduate_count,
    median_employment_income_2yr,
    median_employment_income_5yr,
    median_employment_income_10yr
  )


# ------------------------------------------------------------
# 13. Validate the final dataset
# ------------------------------------------------------------

# Ensure that all tuition fields are preserved.
# Each field should appear exactly once.

stopifnot(
  nrow(joined_data) == nrow(selected_tuition),
  !anyDuplicated(joined_data$field_of_study),
  !anyNA(joined_data$field_of_study),
  setequal(
    joined_data$field_of_study,
    selected_tuition$field_of_study
  )
)

# Ensure that missing earnings categories correspond to
# the fields intentionally left unmatched in the lookup.

stopifnot(
  setequal(
    joined_data$field_of_study[
      is.na(joined_data$earnings_field)
    ],
    field_lookup$field_of_study[
      !field_lookup$in_scope
    ]
  )
)

# Review fields without matching earnings information.

joined_data |>
  filter(is.na(earnings_field)) |>
  print(n = Inf)

# Count missing values for every column.

missing_summary <- joined_data |>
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

print(joined_data, n = Inf)

glimpse(joined_data)

# View(joined_data)


# ------------------------------------------------------------
# 14. Export the clean datasets
# ------------------------------------------------------------

# Export the individual datasets to preserve all available
# fields of study and year 2014.
#
# Export the lookup table to document how fields were matched.
# Export the combined dataset for use in the Shiny app.

write_csv(
  earnings_data,
  earnings_output_path,
  na = ""
)

write_csv(
  tuition_data,
  tuition_output_path,
  na = ""
)

write_csv(
  field_lookup,
  crosswalk_output_path,
  na = ""
)

write_csv(
  joined_data,
  joined_output_path,
  na = ""
)

message("Clean tuition and graduate earnings datasets successfully exported.")