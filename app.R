# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(
    area_fips = col_character(),
    industry_code = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

oews_nat <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(
    area = col_character(),
    occ_code = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)
qcew_national <- read_csv(
  "data/bls_qcew_national.csv",
  col_types = cols(
    industry_code = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------
qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_label != "Total_All_Industries",
    annual_avg_estabs > 0,
    annual_avg_emplvl > 0,
    annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips = str_sub(area_fips, 1, 2),
    industry_clean = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

oews_clean <- oews_nat |>
  filter(o_group == "detailed") |>
  mutate(
    soc_group = str_sub(occ_code, 1, 2),
    
    spread_ratio = if_else(
      a_pct10 > 0,
      a_pct90 / a_pct10,
      NA_real_
    ),
    
    dollar_gap = a_pct90 - a_pct10,
    
    pay_skew = if_else(
      a_median > 0,
      (a_mean - a_median) / a_median,
      NA_real_
    )
  )

oews_clean <- oews_clean |>
  mutate(
    occupation_family = case_when(
      soc_group == "15" ~ "Computer and Mathematical",
      soc_group == "29" ~ "Healthcare Practitioners",
      soc_group == "31" ~ "Healthcare Support",
      soc_group == "51" ~ "Production",
      soc_group == "41" ~ "Sales",
      TRUE ~ "Other"
    )
  )

audit_summary <- tibble(
  `Audit Check` = c(
    "Original QCEW rows",
    "Cleaned QCEW rows",
    "Removed QCEW rows",
    "Missing values in cleaned QCEW",
    "Original OEWS rows",
    "Detailed OEWS occupations",
    "Removed OEWS hierarchy rows",
    "Missing annual mean wages",
    "Missing annual median wages",
    "Missing 10th percentile wages",
    "Missing 90th percentile wages",
    "Missing spread ratios"
  ),
  
  Result = c(
    nrow(qcew_raw),
    nrow(qcew_clean),
    nrow(qcew_raw) - nrow(qcew_clean),
    sum(is.na(qcew_clean)),
    nrow(oews_nat),
    nrow(oews_clean),
    nrow(oews_nat) - nrow(oews_clean),
    sum(is.na(oews_clean$a_mean)),
    sum(is.na(oews_clean$a_median)),
    sum(is.na(oews_clean$a_pct10)),
    sum(is.na(oews_clean$a_pct90)),
    sum(is.na(oews_clean$spread_ratio))
  )
)

features_summary <- tibble(
  Feature = c(
    "workers_per_estab",
    "state_fips",
    "industry_clean",
    "soc_group",
    "occupation_family",
    "spread_ratio",
    "dollar_gap",
    "pay_skew"
  ),
  
  Formula = c(
    "Employment / Establishments",
    "First 2 characters of FIPS",
    "Replace underscores with spaces",
    "First 2 characters of SOC code",
    "Group occupations by SOC prefix",
    "90th percentile / 10th percentile",
    "90th percentile - 10th percentile",
    "(Mean - Median) / Median"
  ),
  
  Meaning = c(
    "Average workplace size",
    "State identifier",
    "Readable industry name",
    "Occupational classification",
    "Readable occupational family",
    "Relative wage inequality",
    "Absolute annual wage gap",
    "Relative difference between mean and median pay"
  )
)

weighted_summary <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    num_counties = n(),
    total_employment = sum(annual_avg_emplvl),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg = weighted.mean(
      annual_avg_wkly_wage,
      annual_avg_emplvl
    ),
    gap_pct = 100 * (
      weighted_avg / unweighted_median - 1
    )
  )

national_verification <- qcew_clean |>
  group_by(industry_code, industry_clean) |>
  summarise(
    county_employment = sum(annual_avg_emplvl),
    calculated_wage = weighted.mean(
      annual_avg_wkly_wage,
      annual_avg_emplvl
    ),
    .groups = "drop"
  ) |>
  left_join(
    qcew_national,
    by = "industry_code"
  ) |>
  mutate(
    wage_difference = calculated_wage -
      official_weekly_wage,
    
    percent_difference = 100 *
      wage_difference / official_weekly_wage,
    
    employment_coverage = 100 *
      county_employment / official_employment
  )

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(qcew_clean$industry_clean))

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------
wage_test <- aov(
  annual_avg_wkly_wage ~ industry_clean,
  data = qcew_clean
)

wage_test_summary <- broom::tidy(wage_test)

test_p_value <- wage_test_summary$p.value[1]

test_statistic <- wage_test_summary$statistic[1]

test_decision <- if_else(
  test_p_value < 0.05,
  "Reject the null hypothesis",
  "Fail to reject the null hypothesis"
)

hypothesis_summary <- tibble(
  Metric = c(
    "Statistical Test",
    "Sample Size",
    "Null Hypothesis",
    "Alternative Hypothesis",
    "F-statistic",
    "P-value",
    "Significance Level",
    "Decision"
  ),
  
  Result = c(
    "One-way ANOVA",
    as.character(nrow(qcew_clean)),
    "All industries have equal mean weekly wages",
    "At least one industry has a different mean weekly wage",
    as.character(round(test_statistic, 2)),
    if_else(
      test_p_value < 0.001,
      "< 0.001",
      as.character(round(test_p_value, 4))
    ),
    "0.05",
    test_decision
  )
)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Where Work Pays", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput(
          "selected_industry",
          "Select Industry",
          choices = c("All Industries", filter_choices),
          selected = "All Industries"
        ),
        
        sliderInput(
          "min_emp",
          "Minimum County Employment",
          min = 0,
          max = 5000,
          value = 0,
          step = 50
        ),
        
        selectInput(
          "selected_region",
          "Select Region",
          choices = c(
            "All Regions",
            sort(unique(qcew_clean$region))
          )
        ),
        
        selectInput(
          "selected_occ",
          "Select Occupational Family",
          choices = c(
            "All Occupations",
            sort(unique(oews_clean$occupation_family))
          )
        ),
        
        sliderInput(
          "top_n",
          "Number of Occupations",
          min = 5,
          max = 20,
          value = 10
        )
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3(
              "Where Work Pays: Exploring Wages Across U.S. Industries and Occupations",
              style = "margin-top: 0; font-weight: 600;"
            ),
            
            p(
              "This dashboard explores how wages, employment,
  workplace size, and earnings inequality vary
  across industries and occupations in the United
  States. Using 2024 QCEW and national OEWS data
  from the Bureau of Labor Statistics, we compare
  Information, Healthcare, Manufacturing, and
  Retail Trade to better understand differences
  in compensation and geographic wage patterns.",
              style = "color: #4a5568;"
            ),
            
            tags$ol(
              tags$li(
                "How do average weekly wages differ across industries?"
              ),
              tags$li(
                "How do industry wages vary across geographic regions?"
              ),
              tags$li(
                "Which occupations have the highest wages and greatest earnings inequality?"
              ),
              tags$li(
                "Are differences in mean weekly wages across industries statistically significant?"
              ),
              tags$li(
                "Can industry type, number of establishments, and workplace size predict average weekly wages?"
              )
            )
          )
        ),

        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),

        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p(
              "The QCEW dataset was cleaned by removing aggregate
  industry records, non-county observations, territories,
  and invalid employment, establishment, and wage values.
  FIPS codes were preserved as characters and joined
  with a state lookup table.

  The OEWS dataset was filtered to detailed occupations
  to prevent double-counting. Missing annual wage
  values were retained and will be handled separately
  for each analysis. Differences in county coverage
  across industries may reflect confidentiality
  suppression."
            ),
            tableOutput("audit_table"),
            h4("Missing Values and Suppression"),
            
            p(
              "The BLS data include unavailable and top-coded
  wage estimates. Some highly paid occupations
  have missing annual wage percentiles because
  their earnings exceed the BLS reporting ceiling.
  Annual wages are used instead of hourly wages
  to accommodate occupations without standard
  working schedules. Missing values are excluded
  only from analyses requiring those variables,
  rather than removing entire occupations from
  the dataset."
            ),
            h4("Small-Area Employment Sensitivity"),
            
            p(
              "A minimum employment cutoff of 500 was tested
  to assess the influence of small county-industry
  observations. The Information industry was most
  affected, with 80.6% of observations falling below
  this threshold. Applying the cutoff reduced its
  sample from 2,279 to 441 observations and increased
  its unweighted median weekly wage from $1,238
  to $1,763, an increase of approximately 42.4%."
            ),
            
            p(
              "Employment-weighted wages were less sensitive
  to the cutoff because smaller employment groups
  contribute less to weighted calculations.
  Furthermore, the largest wage outliers in
  Healthcare, Information, and Manufacturing
  remained after filtering. Therefore, small-area
  observations were retained to preserve geographic
  coverage, and an interactive minimum employment
  slider allows users to explore the sensitivity
  of the results."
            ),
            h4("Outlier Assessment"),
            
            p(
              "Extreme wage and workplace-size observations
  were investigated rather than automatically
  removed. Eight of the ten largest absolute
  regression residuals occurred in the Information
  industry. The largest residual was approximately
  $11,252, with a Cook's distance of 0.197.
  These observations were retained because they
  may represent genuine differences in regional
  compensation. However, their potential influence
  on the regression model should be acknowledged."
            )
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p(
              "New variables were created to measure workplace size,
  geographic location, occupational classification,
  wage inequality, and differences between mean and
  median earnings."
            ),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1: Weekly Wage Distributions by Industry",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight:")),
            
            textOutput("chart1_insight")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"),
            
            hr(),
            
            h4("Official BLS National Verification"),
            
            p(
              "The following table compares employment-weighted
  county wages with official BLS national wages
  (US000) for 2024. This comparison uses the full
  cleaned dataset, regardless of sidebar filters."
            ),
            
            tableOutput("verification_table"),
            
            textOutput("verification_insight")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Highest-Paying Occupations",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 750),
            p(tags$b("Insight:")),
            
            textOutput("chart2_insight")
          ),
          box(
            title = "Chart 3: Weekly Wage Distributions",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 450),
            p(tags$b("Insight:")),
            
            textOutput("chart3_insight")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Occupational Wage Inequality",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 1100),
            p(tags$b("Insight:")),
            
            textOutput("chart4_insight")
          ),
          box(
            title = "Chart 5: Workplace Size and Wages",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 450),
            p(tags$b("Insight:")),
            
            textOutput("chart5_insight")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Geographic Wage Differences",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 400),
            p(tags$b("Insight:")),
            
            textOutput("chart6_insight")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: One-Way ANOVA of Industry Wages",
            status = "warning", solidHeader = TRUE, width = 12,
            p(
              "A one-way ANOVA was conducted to determine
  whether mean county-level weekly wages differ
  across Healthcare, Information, Manufacturing,
  and Retail Trade."
            ),
            
            p(
              tags$b("Null hypothesis: "),
              "All four industries have equal mean weekly wages."
            ),
            
            p(
              tags$b("Alternative hypothesis: "),
              "At least one industry has a different mean
  weekly wage."
            ),
            
            p(
              tags$b("Significance level: "),
              "0.05"
            ),
            tableOutput("hypothesis_test_table"),
            
            h4("Interpretation and Limitations"),
            
            textOutput("hypothesis_insight")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(
              "Multiple linear regression is used because
  average weekly wage is a continuous numerical
  response variable. Our model examines how
  industry type, number of establishments, and
  average workplace size are associated with
  weekly wages while controlling for the other
  predictors.

Healthcare and Social Assistance is the
reference industry. The model is fitted using
the complete cleaned QCEW dataset.",
              style = "color: #4a5568;"
            ),
            
            h4("Fitted Regression Equation"),
            textOutput("model_equation"),
            
            h4("Model Interpretation"),
            textOutput("model_interpretation")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 350),
            
            tableOutput("pred_table"),
            
            p(
              tags$b("Interpretation: "),
              "The predictor estimates mean weekly wages
  for the selected industry and workplace
  characteristics. The 95% confidence interval
  represents uncertainty in the estimated mean,
  not the range of individual wages. Predictions
  should be interpreted cautiously because the
  model explains approximately 34.47% of wage
  variation, and regression assumptions may
  be violated. Extreme input combinations may
  also result in unreliable extrapolation."
            )
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 450),
            
            p(
              tags$b("Insight: "),
              "All four industries exhibit a positive linear
  relationship between workplace size and weekly
  wages. The Information industry displays a
  steeper fitted slope and substantially greater
  wage variability, while Retail and Healthcare
  show more concentrated wage distributions.
  Manufacturing has a more gradual positive
  trend across a wider range of workplace sizes.
  These relationships are unadjusted and do not
  establish causation.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 450),
            
            p(
              tags$b("Diagnostics & Limitations: "),
              "The residual plot suggests violations of
  linearity and constant variance. The red
  smoothing line curves downward at higher
  fitted values, indicating potential model
  misspecification. Residual variability differs
  across industries, particularly in Information,
  suggesting heteroscedasticity. Several extreme
  positive residuals indicate that the model
  substantially underpredicts some county wages.
  Omitted geographic and occupational factors
  and repeated observations from the same county
  may also limit model performance. Therefore,
  conventional confidence intervals and
  statistical significance should be interpreted
  with caution.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(
      comma(nrow(qcew_clean)),
      "County-Industry Observations",
      color = "light-blue",
      width = NULL
    )
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(
      comma(nrow(oews_clean)),
      "Detailed Occupations",
      color = "teal",
      width = NULL
    )
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(
      n_distinct(qcew_clean$industry_clean),
      "Industries Analyzed",
      color = "purple",
      width = NULL
    )
  })
  output$audit_table <- renderTable({
    audit_summary
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    features_summary
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  filtered_data <- reactive({
    
    df <- qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp)
    
    if (input$selected_industry != "All Industries") {
      df <- df |>
        filter(industry_clean == input$selected_industry)
    }
    
    if (input$selected_region != "All Regions") {
      df <- df |>
        filter(region == input$selected_region)
    }
    
    df
  })
  
  filtered_oews <- reactive({
    
    df <- oews_clean
    
    if (input$selected_occ != "All Occupations") {
      df <- df |>
        filter(occupation_family == input$selected_occ)
    }
    
    df
  })
  
  filtered_weighted <- reactive({
    
    filtered_data() |>
      group_by(industry_clean) |>
      summarise(
        num_counties = n(),
        total_employment = sum(annual_avg_emplvl),
        unweighted_median = median(annual_avg_wkly_wage),
        weighted_avg = weighted.mean(
          annual_avg_wkly_wage,
          annual_avg_emplvl
        ),
        gap_pct = 100 * (
          weighted_avg / unweighted_median - 1
        )
      )
  })

  output$kpi_total_emp <- renderValueBox({
    
    valueBox(
      comma(sum(filtered_data()$annual_avg_emplvl)),
      "Total Employment",
      color = "light-blue",
      width = NULL
    )
  })
  output$kpi_weighted_avg <- renderValueBox({
    
    df <- filtered_data()
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    valueBox(
      dollar(weighted.mean(
        df$annual_avg_wkly_wage,
        df$annual_avg_emplvl
      )),
      "Employment-Weighted Weekly Wage",
      color = "teal",
      width = NULL
    )
  })
  output$kpi_unweighted_med <- renderValueBox({
    
    df <- filtered_data()
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    valueBox(
      dollar(median(df$annual_avg_wkly_wage)),
      "Median County-Industry Weekly Wage",
      color = "purple",
      width = NULL
    )
  })

  output$task3_table <- renderTable({
    
    filtered_weighted() |>
      transmute(
        Industry = industry_clean,
        Counties = num_counties,
        `Unweighted Median` = dollar(unweighted_median),
        `Weighted Average` = dollar(weighted_avg),
        `Gap (%)` = round(gap_pct, 2)
      )
    
  }, striped = TRUE, width = "100%")
  output$verification_table <- renderTable({
    
    national_verification |>
      transmute(
        Industry = industry_clean,
        Calculated = dollar(calculated_wage),
        Official = dollar(official_weekly_wage),
        `Difference (%)` = round(percent_difference, 2),
        `Coverage (%)` = round(employment_coverage, 1)
      )
    
  }, striped = TRUE, width = "100%")
  output$verification_insight <- renderText({
    
    max_difference <- max(
      abs(national_verification$percent_difference)
    )
    
    min_coverage <- min(
      national_verification$employment_coverage
    )
    
    paste0(
      "Our calculated employment-weighted wages ",
      "closely match the official BLS national figures. ",
      "The largest absolute percentage difference ",
      "is only ",
      round(max_difference, 2),
      "%. Employment coverage is at least ",
      round(min_coverage, 1),
      "% across all four industries. Remaining ",
      "differences may reflect confidentiality ",
      "suppression, excluded geographic records, ",
      "and rounding."
    )
  })

  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({
    
    df <- filtered_data()
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    ggplot(
      df,
      aes(
        x = industry_clean,
        y = annual_avg_wkly_wage,
        fill = industry_clean
      )
    ) +
      
      geom_violin(alpha = 0.6, trim = TRUE) +
      
      geom_boxplot(
        width = 0.12,
        fill = "white",
        outlier.shape = NA
      ) +
      
      geom_point(
        data = filtered_weighted(),
        aes(
          x = industry_clean,
          y = weighted_avg,
          color = "Employment-weighted average"
        ),
        inherit.aes = FALSE,
        size = 3
      ) +
      
      scale_color_manual(
        name = NULL,
        values = c(
          "Employment-weighted average" = "red"
        )
      ) +
      
      scale_y_log10(labels = dollar) +
      
      labs(
        title = "Weekly Wages Across Industries",
        subtitle = "County wage distributions and employment-weighted averages",
        x = "Industry",
        y = "Average Weekly Wage ($, log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls() +
      
      guides(fill = "none") +
      
      theme(
        axis.text.x = element_text(
          angle = 30,
          hjust = 1
        )
      )
    
  }, res = 96)
  output$chart1_insight <- renderText({
    
    df <- filtered_weighted()
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    largest_gap <- df |>
      slice_max(gap_pct, n = 1, with_ties = FALSE)
    
    paste0(
      largest_gap$industry_clean,
      " has the largest weighted-versus-unweighted ",
      "percentage gap in the current selection. ",
      "Its employment-weighted weekly wage is ",
      dollar(largest_gap$weighted_avg),
      ", compared with an unweighted county median of ",
      dollar(largest_gap$unweighted_median),
      ". The percentage gap is ",
      round(largest_gap$gap_pct, 1),
      "%. Positive gaps can suggest that employment ",
      "is concentrated in higher-paying counties, ",
      "although differences in the wage distribution ",
      "can also contribute."
    )
  })
  output$chart_2 <- renderPlot({
    
    df <- filtered_oews() |>
      filter(!is.na(a_median)) |>
      slice_max(
        a_median,
        n = input$top_n,
        with_ties = FALSE
      )
    
    validate(
      need(nrow(df) > 0, "No matching occupations")
    )
    
    ggplot(
      df,
      aes(
        x = reorder(occ_title, a_median),
        y = a_median,
        fill = occupation_family
      )
    ) +
      geom_col() +
      coord_flip() +
      
      scale_y_continuous(
        labels = label_dollar(
          scale = 0.001,
          suffix = "K"
        ),
        n.breaks = 5
      ) +
      
      labs(
        title = "Highest-Paying Occupations",
        subtitle = "Ranked by median annual wages",
        x = "Occupation",
        y = "Median Annual Wage ($)",
        fill = "Occupational Family",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls() +
      
      theme(
        legend.position = "none",
        axis.text.y = element_text(size = 9)
      )
    
  }, res = 96)
  output$chart2_insight <- renderText({
    
    df <- filtered_oews() |>
      filter(!is.na(a_median))
    
    validate(
      need(nrow(df) > 0, "No matching occupations")
    )
    
    highest <- df |>
      slice_max(
        a_median,
        n = 1,
        with_ties = FALSE
      )
    
    paste0(
      highest$occ_title,
      " has the highest reported median annual wage ",
      "in the current selection at ",
      dollar(highest$a_median),
      ". The chart highlights differences in ",
      "compensation across occupations. Occupations ",
      "with unavailable or top-coded median wages ",
      "are excluded from this comparison."
    )
  })
  output$chart_3 <- renderPlot({
    
    df <- filtered_data()
    
    validate(
      need(nrow(df) >= 2, "Not enough matching observations")
    )
    
    ggplot(
      df,
      aes(x = annual_avg_wkly_wage)
    ) +
      
      geom_histogram(
        aes(y = after_stat(density)),
        bins = 80,
        fill = "steelblue",
        color = "white",
        alpha = 0.7
      ) +
      
      geom_density(
        color = "darkred",
        linewidth = 1
      ) +
      
      facet_wrap(
        ~ industry_clean,
        scales = "free_y"
      ) +
      
      scale_x_continuous(labels = dollar) +
      
      labs(
        title = "Distribution of Weekly Wages",
        subtitle = "Comparing wage variability across industries",
        x = "Average Weekly Wage ($)",
        y = "Density",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls()
    
  }, res = 96)
  output$chart3_insight <- renderText({
    
    df <- filtered_data() |>
      group_by(industry_clean) |>
      summarise(
        mean_wage = mean(annual_avg_wkly_wage),
        median_wage = median(annual_avg_wkly_wage),
        sd_wage = sd(annual_avg_wkly_wage)
      ) |>
      filter(!is.na(sd_wage))
    
    validate(
      need(nrow(df) > 0, "Not enough matching observations")
    )
    
    highest_sd <- df |>
      slice_max(
        sd_wage,
        n = 1,
        with_ties = FALSE
      )
    
    paste0(
      highest_sd$industry_clean,
      " has the greatest wage variability in the ",
      "current selection, with a standard deviation of ",
      dollar(highest_sd$sd_wage),
      ". Its mean weekly wage is ",
      dollar(highest_sd$mean_wage),
      ", compared with a median of ",
      dollar(highest_sd$median_wage),
      ". Differences between the mean and median ",
      "can indicate asymmetry in the wage distribution."
    )
  })
  output$chart_4 <- renderPlot({
    
    df <- filtered_oews() |>
      filter(!is.na(dollar_gap)) |>
      slice_max(
        dollar_gap,
        n = input$top_n,
        with_ties = FALSE
      )
    
    validate(
      need(nrow(df) > 0, "No matching occupations")
    )
    
    ggplot(
      df,
      aes(y = reorder(occ_title, dollar_gap))
    ) +
      
      geom_segment(
        aes(
          x = a_pct10,
          xend = a_pct90,
          yend = reorder(occ_title, dollar_gap)
        ),
        color = "grey70",
        linewidth = 1.5
      ) +
      
      geom_point(
        aes(
          x = a_pct10,
          color = "10th Percentile"
        ),
        size = 3
      ) +
      
      geom_point(
        aes(
          x = a_pct90,
          color = "90th Percentile"
        ),
        size = 3
      ) +
      
      scale_color_manual(
        name = NULL,
        values = c(
          "10th Percentile" = "steelblue",
          "90th Percentile" = "darkorange"
        )
      ) +
      
      scale_x_continuous(
        labels = label_dollar(
          scale = 0.001,
          suffix = "K"
        ),
        n.breaks = 4
      ) +
      
      scale_y_discrete(
        labels = function(x) str_wrap(x, width = 30)
      ) +
      
      labs(
        title = "Occupational Wage Inequality",
        subtitle = "Occupations with the largest annual wage gaps",
        x = "Annual Wage ($)",
        y = "Occupation",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls(base_size = 10) +
      
      theme(
        axis.text.y = element_text(size = 9)
      )
    
  }, res = 96)
  output$chart4_insight <- renderText({
    
    df <- filtered_oews() |>
      filter(!is.na(dollar_gap))
    
    validate(
      need(nrow(df) > 0, "No matching occupations")
    )
    
    largest_gap <- df |>
      slice_max(
        dollar_gap,
        n = 1,
        with_ties = FALSE
      )
    
    paste0(
      largest_gap$occ_title,
      " has the largest reported annual wage gap ",
      "in the current selection. Its 10th percentile ",
      "wage is ",
      dollar(largest_gap$a_pct10),
      ", while its 90th percentile wage is ",
      dollar(largest_gap$a_pct90),
      ". This represents a difference of ",
      dollar(largest_gap$dollar_gap),
      ". Differences in experience, specialization, ",
      "geographic location, and employer characteristics ",
      "may contribute to this variation."
    )
  })
  output$chart_5 <- renderPlot({
    
    df <- filtered_data()
    
    validate(
      need(nrow(df) >= 2, "Not enough matching observations")
    )
    
    ggplot(
      df,
      aes(
        x = workers_per_estab,
        y = annual_avg_wkly_wage,
        color = industry_clean
      )
    ) +
      
      geom_point(
        alpha = 0.3,
        size = 1.5
      ) +
      
      geom_smooth(
        method = "lm",
        formula = y ~ x,
        se = FALSE,
        linewidth = 1
      ) +
      
      scale_y_continuous(labels = dollar) +
      
      labs(
        title = "Workplace Size and Weekly Wages",
        subtitle = "County-level observations with industry-specific linear trends",
        x = "Workers per Establishment",
        y = "Average Weekly Wage ($)",
        color = "Industry",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls() +
      
      theme(
        legend.position = "bottom",
        legend.text = element_text(size = 8),
        legend.title = element_blank()
      ) +
      
      guides(
        color = guide_legend(
          nrow = 2,
          byrow = TRUE
        )
      )
    
  }, res = 96)
  output$chart5_insight <- renderText({
    
    df <- filtered_data() |>
      group_by(industry_clean) |>
      summarise(
        correlation = if (
          n() >= 2 &&
          sd(workers_per_estab) > 0 &&
          sd(annual_avg_wkly_wage) > 0
        ) {
          cor(
            workers_per_estab,
            annual_avg_wkly_wage
          )
        } else {
          NA_real_
        },
        .groups = "drop"
      ) |>
      filter(!is.na(correlation))
    
    validate(
      need(nrow(df) > 0, "Not enough matching observations")
    )
    
    strongest <- df |>
      slice_max(
        abs(correlation),
        n = 1,
        with_ties = FALSE
      )
    
    direction <- if_else(
      strongest$correlation > 0,
      "positive",
      if_else(
        strongest$correlation < 0,
        "negative",
        "zero"
      )
    )
    
    paste0(
      strongest$industry_clean,
      " has the strongest linear association ",
      "between workplace size and weekly wages ",
      "in the current selection, with a correlation of ",
      round(strongest$correlation, 3),
      ". This indicates a ",
      direction,
      " linear association. However, correlation ",
      "does not establish causation, and other ",
      "factors may influence weekly wages."
    )
  })
  output$chart_6 <- renderPlot({
    
    df <- filtered_data() |>
      group_by(region, industry_clean) |>
      summarise(
        weighted_wage = weighted.mean(
          annual_avg_wkly_wage,
          annual_avg_emplvl
        ),
        .groups = "drop"
      )
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    ggplot(
      df,
      aes(
        x = region,
        y = industry_clean,
        fill = weighted_wage
      )
    ) +
      
      geom_tile(
        color = "white",
        linewidth = 1.5
      ) +
      
      geom_text(
        aes(
          label = dollar(weighted_wage, accuracy = 1)
        ),
        color = "black",
        size = 4
      ) +
      
      scale_fill_gradient(
        low = "#F7FBFF",
        high = "#6BAED6",
        labels = dollar,
        n.breaks = 4
      ) +
      
      guides(
        fill = guide_colorbar(
          barwidth = grid::unit(8, "cm"),
          barheight = grid::unit(0.4, "cm")
        )
      ) +
      
      labs(
        title = "Geographic Differences in Weekly Wages",
        subtitle = "Employment-weighted wages by industry and region",
        x = "U.S. Census Region",
        y = "Industry",
        fill = "Weekly Wage",
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      
      theme_bls() +
      
      theme(
        panel.grid = element_blank(),
        legend.position = "bottom"
      )
    
  }, res = 96)
  output$chart6_insight <- renderText({
    
    df <- filtered_data() |>
      group_by(region, industry_clean) |>
      summarise(
        weighted_wage = weighted.mean(
          annual_avg_wkly_wage,
          annual_avg_emplvl
        ),
        .groups = "drop"
      )
    
    validate(
      need(nrow(df) > 0, "No matching observations")
    )
    
    highest <- df |>
      slice_max(
        weighted_wage,
        n = 1,
        with_ties = FALSE
      )
    
    lowest <- df |>
      slice_min(
        weighted_wage,
        n = 1,
        with_ties = FALSE
      )
    
    paste0(
      "The highest employment-weighted weekly wage ",
      "in the current selection is ",
      dollar(highest$weighted_wage),
      " in ",
      highest$industry_clean,
      " in the ",
      highest$region,
      " region. The lowest is ",
      dollar(lowest$weighted_wage),
      " in ",
      lowest$industry_clean,
      " in the ",
      lowest$region,
      " region. The difference between these ",
      "industry-region combinations is ",
      dollar(
        highest$weighted_wage -
          lowest$weighted_wage
      ),
      " per week. These differences may reflect ",
      "regional labor markets, industry composition, ",
      "and differences in the cost of living."
    )
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    
    hypothesis_summary
    
  }, striped = TRUE, width = "100%")
  output$hypothesis_insight <- renderText({
    
    paste0(
      "The one-way ANOVA produced an F-statistic of ",
      round(test_statistic, 2),
      ". The p-value is less than 0.001. ",
      "At the 5% significance level, we reject ",
      "the null hypothesis. Under the ANOVA ",
      "assumptions, there is statistically ",
      "significant evidence that mean county-level ",
      "weekly wages differ across industries. ",
      "However, unequal wage variances and repeated ",
      "county observations across industries may ",
      "violate the assumptions of traditional ANOVA. ",
      "The results should therefore be interpreted ",
      "with caution."
    )
  })

  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  wage_lm <- lm(
    annual_avg_wkly_wage ~
      industry_clean +
      annual_avg_estabs +
      workers_per_estab,
    data = qcew_clean
  )
  
  wage_lm_glance <- broom::glance(wage_lm)
  
  wage_lm_tidy <- broom::tidy(
    wage_lm,
    conf.int = TRUE
  )
  
  wage_lm_aug <- broom::augment(
    wage_lm,
    data = qcew_clean
  )
  output$model_equation <- renderText({
    
    b <- coef(wage_lm)
    
    paste0(
      "Predicted Weekly Wage = ",
      round(b[1], 2),
      " + ", round(b[2], 2), " (Information)",
      " + ", round(b[3], 2), " (Manufacturing)",
      " - ", round(abs(b[4]), 2), " (Retail)",
      " + ", round(b[5], 6), " (Establishments)",
      " + ", round(b[6], 3), " (Workers per Establishment)"
    )
  })
  
  output$model_interpretation <- renderText({
    
    paste0(
      "The model has an R-squared of ",
      percent(wage_lm_glance$r.squared, accuracy = 0.01),
      " and an adjusted R-squared of ",
      percent(wage_lm_glance$adj.r.squared, accuracy = 0.01),
      ". Approximately 34.47% of the observed wage variation ",
      "is explained by industry, establishment count, ",
      "and average workplace size. Other geographic, ",
      "economic, and occupational factors may explain ",
      "some of the remaining variation. Industry indicators ",
      "equal one for the selected industry and zero otherwise."
    )
  })

  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2 <- renderValueBox({
    valueBox(
      percent(wage_lm_glance$adj.r.squared, accuracy = 0.01),
      "Adjusted R-squared",
      color = "light-blue",
      width = NULL
    )
  })
  
  output$kpi_n <- renderValueBox({
    valueBox(
      comma(wage_lm_glance$nobs),
      "Model Sample Size",
      color = "teal",
      width = NULL
    )
  })
  
  output$kpi_fstat <- renderValueBox({
    valueBox(
      round(wage_lm_glance$statistic, 2),
      "F-statistic | p < 0.001",
      color = "green",
      width = NULL
    )
  })

  output$lm_coef_table <- renderTable({
    
    wage_lm_tidy |>
      mutate(
        interpretation = case_when(
          
          term == "(Intercept)" ~
            "Predicted Healthcare wage at zero numerical predictors; not a realistic workplace scenario",
          
          term == "industry_cleanInformation Tech Media" ~
            "Information wages are $379.93 higher than Healthcare, holding other predictors constant",
          
          term == "industry_cleanManufacturing" ~
            "Manufacturing wages are $140.14 higher than Healthcare, holding other predictors constant",
          
          term == "industry_cleanRetail Trade" ~
            "Retail wages are $365.97 lower than Healthcare, holding other predictors constant",
          
          term == "annual_avg_estabs" ~
            "100 additional establishments are associated with $0.89 higher weekly wages, holding other predictors constant",
          
          term == "workers_per_estab" ~
            "One additional average worker per establishment is associated with $4.20 higher weekly wages, holding other predictors constant"
        )
      ) |>
      transmute(
        Predictor = term,
        Coefficient = round(estimate, 4),
        `Standard Error` = round(std.error, 4),
        `t-statistic` = round(statistic, 3),
        `p-value` = if_else(
          p.value < 0.001,
          "< 0.001",
          as.character(round(p.value, 4))
        ),
        `Lower 95% CI` = round(conf.low, 4),
        `Upper 95% CI` = round(conf.high, 4),
        `Plain-English Meaning` = interpretation
      )
    
  }, striped = TRUE, width = "100%", digits = 4)
  live_prediction <- reactive({
    
    req(
      input$pred_industry,
      input$pred_estabs,
      input$pred_wpe
    )
    
    new_data <- tibble(
      industry_clean = input$pred_industry,
      annual_avg_estabs = input$pred_estabs,
      workers_per_estab = input$pred_wpe
    )
    
    predict(
      wage_lm,
      newdata = new_data,
      interval = "confidence",
      level = 0.95
    )
  })
  output$pred_table <- renderTable({
    
    prediction <- live_prediction()
    
    industry_data <- qcew_clean |>
      filter(
        industry_clean == input$pred_industry
      )
    
    benchmark <- weighted.mean(
      industry_data$annual_avg_wkly_wage,
      industry_data$annual_avg_emplvl
    )
    
    difference <- prediction[1, "fit"] - benchmark
    
    tibble(
      Metric = c(
        "Predicted Weekly Wage",
        "Lower 95% Confidence Limit",
        "Upper 95% Confidence Limit",
        "Industry Weighted Average",
        "Difference from Industry Average"
      ),
      
      Value = c(
        dollar(prediction[1, "fit"]),
        dollar(prediction[1, "lwr"]),
        dollar(prediction[1, "upr"]),
        dollar(benchmark),
        dollar(difference)
      )
    )
    
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    
    prediction <- live_prediction()
    
    industry_data <- qcew_clean |>
      filter(
        industry_clean == input$pred_industry
      )
    
    benchmark <- weighted.mean(
      industry_data$annual_avg_wkly_wage,
      industry_data$annual_avg_emplvl
    )
    
    ggplot(
      industry_data,
      aes(x = annual_avg_wkly_wage)
    ) +
      
      geom_histogram(
        bins = 40,
        fill = "steelblue",
        color = "white",
        alpha = 0.6
      ) +
      
      geom_vline(
        xintercept = prediction[1, "fit"],
        color = "red",
        linewidth = 1.3
      ) +
      
      geom_vline(
        xintercept = prediction[1, "lwr"],
        color = "red",
        linetype = "dashed"
      ) +
      
      geom_vline(
        xintercept = prediction[1, "upr"],
        color = "red",
        linetype = "dashed"
      ) +
      
      geom_vline(
        xintercept = benchmark,
        color = "darkgreen",
        linewidth = 1.2
      ) +
      
      scale_x_continuous(labels = dollar) +
      
      labs(
        title = "Predicted Wage vs. Industry Benchmark",
        subtitle = input$pred_industry,
        x = "Weekly Wage ($)",
        y = "Number of Counties",
        caption = paste(
          "Red: predicted mean wage;",
          "Dashed red: 95% confidence limits;",
          "Green: weighted industry average"
        )
      ) +
      
      theme_bls()
    
  }, res = 96)
  output$lm_trend_plot <- renderPlot({
    
    ggplot(
      qcew_clean,
      aes(
        x = workers_per_estab,
        y = annual_avg_wkly_wage,
        color = industry_clean
      )
    ) +
      
      geom_point(
        alpha = 0.25,
        size = 1
      ) +
      
      geom_smooth(
        method = "lm",
        formula = y ~ x,
        se = TRUE
      ) +
      
      facet_wrap(~ industry_clean) +
      
      scale_y_continuous(labels = dollar) +
      
      labs(
        title = "Workplace Size and Weekly Wages",
        subtitle = "Separate linear trends by industry",
        x = "Workers per Establishment",
        y = "Weekly Wage ($)",
        caption = "Source: BLS QCEW, 2024"
      ) +
      
      theme_bls() +
      
      theme(legend.position = "none")
    
  }, res = 96)
  output$lm_resid_plot <- renderPlot({
    
    ggplot(
      wage_lm_aug,
      aes(
        x = .fitted,
        y = .resid
      )
    ) +
      
      geom_point(
        aes(color = industry_clean),
        alpha = 0.3,
        size = 1
      ) +
      
      geom_hline(
        yintercept = 0,
        linetype = "dashed",
        color = "black"
      ) +
      
      geom_smooth(
        method = "loess",
        formula = y ~ x,
        se = FALSE,
        color = "red",
        linewidth = 1
      ) +
      
      scale_x_continuous(labels = dollar) +
      
      scale_y_continuous(labels = dollar) +
      
      labs(
        title = "Residuals vs. Fitted Values",
        subtitle = "Assessing linearity and constant variance",
        x = "Predicted Weekly Wage",
        y = "Residual",
        color = "Industry",
        caption = "Source: BLS QCEW, 2024"
      ) +
      
      theme_bls() +
      
      theme(
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size = 8)
      ) +
      
      guides(
        color = guide_legend(nrow = 2, byrow = TRUE)
      )
    
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
