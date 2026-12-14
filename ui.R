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
    note("The slider is the weight given to the right-hand priority. At 50%, both matter equally.")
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
  .dataTables_wrapper { font-size:.91rem; }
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
      note("Ontario-wide tuition averages, not individual university fees."),
      radioButtons("field_horizon", "Earnings measured after graduation",
                   choices = c("2 years" = "2", "5 years" = "5", "10 years" = "10"),
                   selected = "5"),
      priority_control("field_priority", "Lower tuition", "Higher earnings"),
      textOutput("field_weights"),
      actionButton("reset_fields", "Reset filters", class = "btn-outline-primary"),
      tags$hr(),
      note("Fit scores compare your priorities with the available data. They are not predictions."),
      note("Fields with missing earnings remain in the table if they meet the budget.")
    ),
    tags$div(class = "app-intro",
      h2("Find a field that fits your budget and goals"),
      p("Compare Ontario-wide tuition and historical graduate earnings. Adjust the controls to see which fields match your priorities."),
      note(paste0("Tuition: ", tuition_year_label, " | Earnings: ", cohort_label,
                  " graduates; historical median employment income."))
    ),
    card(
      card_header("How do tuition costs and graduate earnings compare?"),
      textOutput("field_summary"),
      plotlyOutput("field_scatter", height = "410px"),
      note("The upper-left area indicates lower tuition and higher historical earnings. The dashed line is the all-fields Ontario earnings benchmark. Hover over a point for details."),
      note("Fields missing tuition or earnings cannot be plotted; see the table below. Some fields share a broader earnings category."),
      note("Tuition uses current dollars; the current published earnings table uses 2024 constant dollars. These figures have different reference periods.")
    ),
    card(
      card_header("Compare fields and build your shortlist"),
      note("Click a column heading to sort, search by field name, or select a row for more details. Scores use the full dataset, even when you filter."),
      DTOutput("field_table"),
      uiOutput("field_details"),
      tags$div(class = "app-actions",
        actionButton("add_field", "Add selected field", class = "btn-primary"),
        actionButton("add_top_fields", "Add top 3 by fit", class = "btn-outline-primary"),
        actionButton("open_field_shortlist", "View my shortlist", class = "btn-outline-secondary")
      ),
      textOutput("field_shortlist_count")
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
      selectInput("university_year", "Employment data year label",
                  choices = rev(names(employment_columns)), selected = "2020"),
      selectInput("university_rank_scope", "Ranking scope",
                  choices = names(rank_columns), selected = "Ontario"),
      priority_control("university_priority", "Better ranking", "Higher employment"),
      textOutput("university_weights"),
      actionButton("reset_universities", "Reset filters", class = "btn-outline-primary"),
      tags$hr(),
      note("Rank 1 is the highest ranking position. EduRank does not directly measure undergraduate teaching quality."),
      note("Employment rates describe past university-wide outcomes, not a specific program.")
    ),
    tags$div(class = "app-intro",
      h2("Explore universities in Ontario"),
      p("Compare historical graduate employment rates and ranking positions to identify universities worth researching."),
      note(paste0("Employment source: 2022–23 survey workbook (2019/2020 columns). EduRank: ", ranking_year_label, "."))
    ),
    card(
      card_header("How do universities compare with Ontario's employment rate?"),
      textOutput("university_summary"),
      plotlyOutput("university_employment", height = "550px"),
      note("Universities are sorted by employment rate, not fit score. The dashed line is the provincial survey benchmark. The horizontal scale may be narrowed to make differences easier to see."),
      note("Universities without employment data remain in the table. Hover over a point for details.")
    ),
    card(
      card_header("Compare universities and build your shortlist"),
      note("Sort by any column or select a row. Acceptance rates are estimates where applicable, not your chances of admission. Enrollment may include graduate students."),
      DTOutput("university_table"),
      uiOutput("university_details"),
      tags$div(class = "app-actions",
        actionButton("add_university", "Add selected university", class = "btn-primary"),
        actionButton("add_top_universities", "Add top 3 by fit", class = "btn-outline-primary"),
        actionButton("open_university_shortlist", "View my shortlist", class = "btn-outline-secondary")
      ),
      textOutput("university_shortlist_count")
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
      DTOutput("short_field_table"),
      note("Four-year tuition is annual tuition × 4. It assumes unchanged fees and excludes living costs and additional fees."),
      note("Earnings at 2, 5 and 10 years are historical cohort medians, not individual salary paths. Shared earnings categories are identified in the table."),
      downloadButton("download_fields", "Download field shortlist", class = "btn-outline-primary")
    ),
    card(
      card_header("Your universities"),
      textOutput("short_university_context"),
      DTOutput("short_university_table"),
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
        tags$li("The survey generally measures employment among respondents in the labour force (employed or seeking work). See ", source_link("https://uwaterloo.ca/institutional-analysis-planning/surveys/ontario-university-graduate-survey-ougs", "the University of Waterloo survey description"), ". Confirm the exact definition for the extracted workbook rows."),
        tags$li(source_link("https://edurank.org/geo/ontario/", "EduRank — Ontario University Rankings"),
          paste0(": ranking snapshot labelled ", ranking_year_label, ". Rankings reflect research performance, non-academic prominence and alumni influence, not directly undergraduate teaching quality.")),
        tags$li("Acceptance rates may be estimated. Enrollment can include undergraduate and graduate students and may refer to different years."),
        tags$li("The comparison population is the institutions retained by the employment-survey/ranking join, not necessarily every institution in Ontario. The employment benchmark is the separate provincial survey row, not an average of the displayed universities.")
      ),
      h3("How the fit scores work"),
      p("Each available measure is rescaled from 0 to 1 using its minimum and maximum across all individual options in the corresponding dataset. Lower tuition and lower rank numbers are reversed so that higher normalized values always mean a closer fit."),
      p("Fit = 100 × (weight for the first measure × its normalized value + remaining weight × the other normalized value). The slider is the weight for earnings or employment. At 50%, each measure contributes equally."),
      p("Bounds are calculated before filtering, separately for each measure, horizon, year and ranking scope. Missing observations do not define bounds. If all observed values of a measure are equal, they receive 0.5. If a positively weighted measure is missing, the fit is unavailable; a zero-weight measure is ignored."),
      p("Scores are sorted using unrounded values, with alphabetical order for exact ties. A top-three action takes the first three scored options in that order, or fewer if not enough are available. A score is a relative preference heuristic, not a probability, prediction, or objective quality measure. Ranking positions are treated numerically as a simplification."),
      h3("Missing data and scope"),
      p("Missing values are shown as Unavailable. Unknown tuition is visible only at the full budget range because affordability cannot be confirmed. Charts show only observations with the necessary plotted measurements. Scores are never imputed."),
      p("Field statistics and university statistics cannot be combined to estimate a particular university program's tuition, earnings or employment rate. The app cannot establish which universities offer a field."),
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
  header = tagList(app_css, tags$div(class = "app-note",
    style = "padding: .45rem 1rem 0; margin: 0;",
    "Explore undergraduate fields and universities in Ontario • DATA*6200 Group 7")),
  fields_tab, universities_tab, shortlist_tab, about_tab
)
