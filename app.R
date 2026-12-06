# PenTAG Resource Planner - Shiny entry point
# Run with: shiny::runApp()   (working directory = this folder)
# Shiny automatically sources every file in R/ before this runs.

# The server clock is UTC; the team works on UK time. Without this, "today" is the day before between 00:00 and 01:00
# in summer, and a default month or an import date can be a day out.
Sys.setenv(TZ = "Europe/London")

library(shiny)
library(bslib)
library(DBI)
library(RPostgres)
library(RSQLite)
library(pool)
library(DT)
library(openxlsx)
library(readxl)

db_init()
onStop(function() db_close())

theme <- bs_theme(
  version = 5,
  primary = "#007d69",
  secondary = "#003c3c",
  base_font = font_collection("Outfit", "system-ui", "sans-serif")
)

# A function, so the page is built again for every visitor: the "this month" and "today" defaults (heatmap start,
# holiday date) then follow the real date instead of the day the R process started.
ui <- function(request) page_navbar(
  id = "main_tab",
  title = "PenTAG Resource Planner",
  window_title = "PenTAG Resource Planner",
  theme = theme,
  fillable = FALSE, # normal page flow: every card grows to fit its content, nothing scrolls inside a card
  header = tags$head(
    # fonts load in parallel with the page instead of blocking inside custom.css
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Outfit:wght@300;400;500;600;700&display=swap"),
    tags$link(rel = "stylesheet", href = "custom.css")
  ),
  nav_panel("Overview", div(class = "page-wrap", mod_overview_ui("overview"))),
  nav_panel("Project",  div(class = "page-wrap", mod_project_ui("project"))),
  nav_panel("Employee", div(class = "page-wrap", mod_employee_ui("employee"))),
  nav_panel("Team",     div(class = "page-wrap", mod_team_ui("team"))),
  nav_panel("Input",    div(class = "page-wrap", mod_input_ui("input")))
)

server <- function(input, output, session) {
  # Shared counter: every write bumps it.
  data_version <- reactiveVal(0)

  # Shared store: each table is read ONCE per change and every tab uses the same copy.
  # (A reactive runs its query the first time it is used, then serves the cached result until
  #  data_version changes.) Employees include inactive ones: use active_only() for dropdowns.
  store <- list(
    projects    = reactive({ data_version(); repo_projects() }),
    employees   = reactive({ data_version(); repo_employees(all = TRUE) }),
    roles       = reactive({ data_version(); repo_roles() }),
    types       = reactive({ data_version(); repo_types() }),
    role_hours  = reactive({ data_version(); repo_role_hours() }),
    assignments = reactive({ data_version(); repo_assignments() }),
    leave       = reactive({ data_version(); repo_leave() }),
    fte         = reactive({ data_version(); repo_fte_history() }),
    holidays    = reactive({ data_version(); repo_holidays() }),
    config      = reactive(repo_config_values(CONFIG_DEFAULTS)) # settings never change in the app: once per session
  )

  # Opening a tab re-reads the data, so edits other people saved meanwhile show up (each browser keeps its own copy).
  observeEvent(input$main_tab, data_version(data_version() + 1), ignoreInit = TRUE)

  mod_overview_server("overview", data_version, store)
  mod_project_server("project", data_version, store)
  mod_employee_server("employee", data_version, store)
  mod_team_server("team", data_version, store)
  mod_input_server("input", data_version, store)
}

shinyApp(ui, server)