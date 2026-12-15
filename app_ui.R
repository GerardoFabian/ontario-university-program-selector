# ============================================================
# Ontario Undergraduate Decision Support Application - UI
# ============================================================
# Purpose: Navigation, inputs, chart and table containers,
# accessible styling, and plain-language data documentation.
# ============================================================

# ------------------------------------------------------------
# 1. Theme and reusable UI elements
# ------------------------------------------------------------

app_theme <- bs_theme(version = 5, bootswatch = "flatly",
                      primary = "#215B78", bg = "#F5F7FA", fg = "#203342")

note <- function(...) tags$p(class = "app-note", ...)
source_link <- function(url, label) tags$a(href = url, target = "_blank",
                                           rel = "noopener noreferrer", label)
priority_control <- function(id, left, right) {
  tagList(
    sliderInput(id, "What matters more to you?", min = 0, max = 100,
                value = 50, step = 10, post = "%"),
    tags$div(class = "priority-labels", tags$span(left), tags$span(right)),
    note("At 50%, both matter equally.")
  )
}

app_css <- tags$style(HTML("
  .app-intro { margin: .25rem 0 1rem; max-width: 100ch; }
  .app-intro h2 { font-size: 1.55rem; margin-bottom: .35rem; }
  .app-intro p { margin-bottom: .3rem; }
  .app-note { color: #43596A; font-size: .91rem; margin: .4rem 0 .65rem; }
  .priority-labels { display:flex; justify-content:space-between; gap: .6rem;
                     font-size: .84rem; font-weight:600; margin-top:-.5rem; }
  .priority-labels span:last-child { text-align:right; }
  .card-header { font-weight: 650; background: #fff; }
  .app-actions { display:flex; flex-wrap:wrap; gap:.5rem; margin: .4rem 0; }
  .app-actions .btn { white-space:normal; text-align:left; }
  .app-details { padding:.65rem .8rem; border-left:3px solid #215B78;
                 background:#F0F5F8; margin-top:.5rem; }
  .app-details p { margin: .25rem 0; }
  .scope-note { border-left:3px solid #215B78; padding:.7rem .85rem;
                background:#EAF2F6; margin-bottom: .8rem; }
  .dataTables_wrapper {
  font-size: .91rem;
  display: flow-root;
  margin-bottom: 1rem;
  }

  #field_details,
  #university_details {
  clear: both;
  padding-top: .75rem;
  }
  table.dataTable tbody tr.selected > * { background:#D5E6F1 !important;
                                         color:#203342 !important; }
  .about-body { max-width:100ch; }
  .about-body h3 { font-size:1.2rem; margin-top:1rem; }
  .about-body li { margin-bottom:.3rem; }
  :focus-visible { outline: 3px solid #B36B00; outline-offset: 2px; }
"))

# ------------------------------------------------------------
# 2. Compare fields of study
# ------------------------------------------------------------

fields_tab <- nav_panel(
  "Compare fields of study", value = "fields",
  layout_sidebar(
    sidebar = sidebar(
      width = 295,
      h4("Your priorities"),
      sliderInput("field_budget", "Maximum annual tuition (CAD)",
                  min = budget_min, max = budget_max, value = budget_max,
                  step = budget_step, pre = "$", sep = ","),
      note("Ontario-wide tuition averages."),
      radioButtons("field_horizon", "Earnings measured _ years after graduation",
                   choices = c("2 years" = "2", "5 years" = "5", "10 years" = "10"),
                   selected = "5"),
      priority_control("field_priority", "Lower tuition / ", "Higher earnings"),
      textOutput("field_weights"),
      actionButton("reset_fields", "Reset filters", class = "btn-outline-primary"),
      tags$hr(),
      note("Fit scores are calculated based on your priorities and the available information."),
    ),
    tags$div(class = "app-intro",
      h2("Find a field that fits your budget and goals"),
      p("Compare Ontario undergrad programs. Adjust the controls to see which fields match your priorities."),
      note(paste0("Tuition data is from ", tuition_year_label, " | Earnings data is from ", cohort_label,
                  " graduates."))
    ),
    card(
      card_header("Compare fields and build your shortlist"),
      note("Click a column heading to sort, search by field name, or select a row for more details. Scores use the full dataset, even when you filter."),
      DTOutput("field_table", fill = FALSE),
      uiOutput("field_details"),
      tags$div(class = "app-actions",
        actionButton("add_field", "Add selected field", class = "btn-primary"),
        actionButton("add_top_fields", "Add top 3 by fit", class = "btn-outline-primary"),
        actionButton("open_field_shortlist", "View my shortlist", class = "btn-outline-secondary")
      ),
      textOutput("field_shortlist_count")
    ),
    card(
      card_header("How do tuition costs and graduate earnings compare?"),
      plotlyOutput("field_scatter", height = "410px"),
      note("Fields in the upper-left area have lower tuition and higher historical earnings. The dashed line shows the overall median graduate earnings in Ontario across all fields of study. Hover over any point for more details."),
      note("Fields with missing data are listed in the table above but are not shown in the chart."),
    )
  )
)

# ------------------------------------------------------------
# 3. Compare universities
# ------------------------------------------------------------

universities_tab <- nav_panel(
  "Compare universities", value = "universities",
  layout_sidebar(
    sidebar = sidebar(
      width = 295,
      h4("Your priorities"),
      selectInput("university_rank_scope", "Ranking scope",
                  choices = names(rank_columns), selected = "Ontario"),
      priority_control("university_priority", "Better ranking / ", "Higher employment"),
      textOutput("university_weights"),
      actionButton("reset_universities", "Reset filters", class = "btn-outline-primary"),
      tags$hr(),
      note("Rank 1 is the highest ranking position."),
      note("Employment rates are university-wide results, not for a specific program.")
    ),
    tags$div(class = "app-intro",
      h2("Explore universities in Ontario"),
      p("Compare universities in Ontario. Adjust the controls to see which universities match your priorities."),
      note(paste0("Employment rates are measured two years after graduation for Ontario's 2020 graduating cohort."))
    ),
    card(
      card_header("Compare universities and build your shortlist"),
      note("Sort by any column or select a row. Acceptance rates are estimates where applicable, not your chances of admission. Enrollment may include graduate students."),
      DTOutput("university_table", fill = FALSE),
      uiOutput("university_details"),
      tags$div(class = "app-actions",
        actionButton("add_university", "Add selected university", class = "btn-primary"),
        actionButton("add_top_universities", "Add top 3 by fit", class = "btn-outline-primary"),
        actionButton("open_university_shortlist", "View my shortlist", class = "btn-outline-secondary")
      ),
      textOutput("university_shortlist_count")
    ),
    card(
      card_header("How do universities compare with Ontario's employment rate?"),
      plotlyOutput("university_employment", height = "550px"),
      note("The dashed line represents Ontario's employment rate. The horizontal scale may be narrowed to make differences easier to see."),
    )
  )
)

# ------------------------------------------------------------
# 4. Independent shortlists
# ------------------------------------------------------------

shortlist_tab <- nav_panel(
  "My shortlist", value = "shortlist",
  layout_sidebar(
    sidebar = sidebar(
      width = 295,
      h4("Your saved options"),
      selectizeInput("short_fields", "Fields of study", choices = field_choices,
                     selected = character(0), multiple = TRUE,
                     options = list(placeholder = "Choose fields", plugins = list("remove_button"))),
      selectizeInput("short_universities", "Universities", choices = university_choices,
                     selected = character(0), multiple = TRUE,
                     options = list(placeholder = "Choose universities", plugins = list("remove_button"))),
      actionButton("clear_shortlist", "Clear both lists", class = "btn-outline-secondary"),
      note("Selections are kept while you use this app. They are not saved when you close the session.")
    ),
    tags$div(class = "app-intro",
      h2("Compare the options you are considering"),
      p("Keep separate lists of fields and universities as a starting point for your own research.")
    ),
    tags$div(class = "scope-note", strong("Important: "),
      "These are separate lists. Selecting a field and a university does not establish that the university offers that field or that its graduates earn the amounts shown."),
    card(
      card_header("Your fields of study"),
      DTOutput("short_field_table", fill = FALSE),
      note("Four-year tuition is annual tuition × 4. It assumes unchanged fees and excludes living costs and additional fees."),
      note("Earnings at 2, 5 and 10 years are historical cohort medians, not individual salary paths. Shared earnings categories are identified in the table."),
      downloadButton("download_fields", "Download field shortlist", class = "btn-outline-primary")
    ),
    card(
      card_header("Your universities"),
      DTOutput("short_university_table", fill = FALSE),
      note("Rankings and employment data refer to different periods. Estimated acceptance rates are not admission probabilities."),
      downloadButton("download_universities", "Download university shortlist", class = "btn-outline-primary")
    ),
    card(
      card_header("What to research next"),
      tags$ul(
        tags$li("Check whether each university offers your preferred program and its admission requirements."),
        tags$li("Look up actual tuition, compulsory fees, scholarships and living expenses."),
        tags$li("Explore course content, co-op opportunities, student support and recent graduate outcomes.")
      )
    )
  )
)

# ------------------------------------------------------------
# 5. Data documentation
# ------------------------------------------------------------

about_tab <- nav_panel(
  "About the data", value = "about",
  card(card_header("What the data can tell you"),
    tags$div(class = "about-body",
      h2("About this decision tool"),
      p("Designed for prospective Canadian undergraduate students considering study in Ontario. It supports initial comparisons and shortlisting, not admissions decisions or financial forecasts."),
      h3("Fields of study"),
      tags$ul(
        tags$li(source_link("https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3710000301", "Statistics Canada — Table 37-10-0003-01"),
          paste0(": Ontario weighted average tuition for full-time Canadian undergraduate students, academic year ", tuition_year_label, ", in current Canadian dollars.")),
        tags$li(source_link("https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3710028701", "Statistics Canada — Table 37-10-0287-01"),
          paste0(": historical median employment income for the Ontario Canadian undergraduate degree cohort labelled ", cohort_label, ", measured 2, 5 and 10 years after graduation. The current published table uses ", income_dollars_label, ".")),
        tags$li("Median means the middle income among the relevant graduates in the source analysis. It is not a guaranteed salary; employment income is not the same as an employment rate."),
        tags$li("Tuition and earnings use different reference years and dollar bases. No return-on-investment estimate is calculated."),
        tags$li("Fields were matched using a documented lookup. Engineering and Architecture share a broader earnings group; Nursing and Other health share another. Graduate counts may repeat and must not be added together."),
        tags$li("Fields such as Law, Dentistry and Medicine have no separate matching earnings category in the lookup. Where present in the tuition export, they remain visible with missing earnings. Some may require prior university study or have non-four-year durations."),
        tags$li("The all-fields provincial row is used only as a benchmark. Four-year tuition is illustrative, not a total cost estimate.")
      ),
      h3("Universities"),
      tags$ul(
        tags$li(source_link("https://data.ontario.ca/dataset/ontario-university-graduate-survey", "Ontario University Graduate Survey"),
          ": 2022–23 workbook, Summary (2010–2020), columns 2019 and 2020. The survey is administered two years after graduation and asks about employment at six months and two years. The app retains the original column labels; the specific time-point of the extracted summary is not independently confirmed."),
        tags$li("The survey generally measures employment among respondents in the labour force (employed or seeking work)."),
        tags$li(source_link("https://edurank.org/geo/ontario/", "EduRank — Ontario University Rankings"),
          paste0(": ranking snapshot labelled ", ranking_year_label, ". Rankings reflect research performance, non-academic prominence and alumni influence, not directly undergraduate teaching quality.")),
        tags$li("Acceptance rates may be estimated. Enrollment can include undergraduate and graduate students and may refer to different years."),
        tags$li("The comparison includes only universities found in both the employment survey and ranking datasets, not necessarily all universities in Ontario. The provincial employment benchmark comes directly from the survey, rather than being calculated as an average of the universities shown.")
      ),
      h3("How the fit scores work"),
      p("Each available measure is rescaled from 0 to 1 using its minimum and maximum across all individual options in the corresponding dataset. Lower tuition and lower rank numbers are reversed so that higher normalized values always mean a closer fit."),
      p("The fit score ranges from 0 to 100 and reflects how well an option matches the user's priorities. Each measure is first converted to a common scale and then weighted according to the slider. At 50%, both measures are given equal importance."),
      p("The scores are calculated using the full dataset before applying filters, so filtering out options does not change the scores of the remaining ones. Missing values are excluded when determining the scale. If all values for a measure are equal, they receive a neutral normalized value of 0.5. If a measure is missing but contributes to the score, the score is unavailable. If its weight is zero, it is ignored."),
      p("Options are sorted from highest to lowest fit score before rounding, with alphabetical order used to break ties. The top-three feature selects up to three options with the highest available scores."),
      p("The fit score is a simple tool for comparing options based on personal preferences. It is not a prediction, a probability of success, or an objective measure of educational quality. University ranking positions are treated as numerical values to simplify the comparison."),
      h3("Missing data and scope"),
      p("Missing data is marked as \"Unavailable.\" Fields with unknown tuition are only shown when the full budget range is selected. Charts only display options with the required data, and missing scores are not estimated."),
      p("Field-of-study and university statistics are separate. The app cannot determine tuition, earnings, or employment rates for specific programs at individual universities. It also cannot confirm which universities offer a particular field of study."),
      h3("Source attribution"),
      p("The source links above identify the original data providers. The application uses locally prepared CSV snapshots; source pages may be updated independently. Refer to the original sources for reuse terms and data definitions.")
    )
  )
)

# ------------------------------------------------------------
# 6. Main navigation
# ------------------------------------------------------------

ui <- page_navbar(
  title = "Where should I apply?", id = "main_nav", selected = "fields",
  theme = app_theme, fillable = FALSE,
  fields_tab, universities_tab, shortlist_tab, about_tab
)
