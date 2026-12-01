# Team tab: every active employee x 12 months, coloured by utilisation.
# Use it to spot who is overburdened and who has spare hours for new work.

mod_team_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      class = "mb-3",
      card_body(
        div(
          class = "filter-bar",
          strong("Team capacity:"),
          selectInput(ns("scope"), "Projects", choices = STATUS_SCOPES, selected = "active", width = "200px"),
          selectInput(ns("from"), "Starts", choices = month_choices(), selected = current_month(), width = "160px"),
          radioButtons(ns("mode"), "Show", choices = c("Utilisation %" = "util", "Spare hours" = "spare"), inline = TRUE)
        )
      )
    ),
    card(
      card_header(
        h5(class = "mb-0", "Team Heatmap"),
        p(class = "text-muted small mb-0",
          "Active employees only. Utilisation = project hours \u00f7 available hours (FTE and holidays included).",
          "Spare hours = available \u2212 project hours (negative means overloaded).")
      ),
      uiOutput(ns("heatmap"))
    )
  )
}

mod_team_server <- function(id, data_version, store) {
  moduleServer(id, function(input, output, session) {

    team <- reactive({
      req(input$scope, input$from)
      team_planning(input$scope, as.Date(input$from), planning_data_from_store(store))
    })

    output$heatmap <- renderUI({
      tp <- team()
      if (nrow(tp$employees) == 0) {
        return(div(class = "text-center text-muted py-5", "No active employees yet. Add them on the Input tab."))
      }
      mw <- tp$months
      rows <- lapply(seq_len(nrow(tp$employees)), function(i) {
        e <- tp$employees[i, ]
        mon <- tp$result[[as.character(e$id)]]$monthly
        tags$tr(
          tags$td(class = "fw-semibold", e$name),
          tags$td(e$primary_role %or% "\u2014"),
          tags$td(sprintf("%.1f", e$fte)),
          lapply(seq_len(nrow(mon)), function(j) {
            tags$td(class = paste("fw-semibold", paste0("rag-", mon$rag[j])), cell_text(mon[j, ], input$mode))
          })
        )
      })
      tagList(
        div(
          class = "table-responsive",
          tags$table(
            class = "table table-sm heatmap",
            tags$thead(tags$tr(tags$th("Employee"), tags$th("Primary role"), tags$th("FTE"), lapply(mw$label, tags$th))),
            tags$tbody(rows)
          )
        ),
        div(
          class = "legend",
          span(class = "rag-GREEN", "\u2264 80%"), span(class = "rag-AMBER", "81\u2013100%"),
          span(class = "rag-RED", "> 100%"), span(class = "rag-UNAVAILABLE", "No available hours")
        )
      )
    })
  })
}
