# Overview tab: status cards, cascading filters, editable project grid, Gantt chart.

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("cards")),
    card(
      class = "mb-3",
      card_body(
        div(
          class = "filter-bar",
          strong("Filters:"),
          selectInput(ns("status"), "Status", choices = c("All", STATUSES), width = "170px"),
          selectInput(ns("type"), "Project type", choices = "All", width = "170px"),
          selectInput(ns("pm"), "PM", choices = "All", width = "170px"),
          selectInput(ns("pd"), "PD", choices = "All", width = "170px"),
          actionLink(ns("reset"), "Reset all")
        )
      )
    ),
    card(
      class = "mb-3",
      card_header(
        div(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          h5(class = "mb-0", "Projects"),
          div(
            class = "d-flex align-items-center gap-2",
            actionButton(ns("add"), "+ Add project", class = "btn-primary btn-sm btn-single-line"),
            actionButton(ns("edit"), "Edit selected", class = "btn-outline-secondary btn-sm btn-single-line"),
            actionButton(ns("delete"), "Delete selected", class = "btn-outline-danger btn-sm btn-single-line")
          )
        )
      ),
      card_body(DT::DTOutput(ns("table")))
    ),
    card(
      card_header(
        div(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          h5(class = "mb-0", "Project Timeline"),
          div(
            class = "d-flex align-items-center gap-2 filter-inline",
            span(class = "text-muted small", "Timeline starts"),
            selectInput(ns("g_from"), NULL, choices = character(0), width = "150px")
          )
        )
      ),
      card_body(uiOutput(ns("gantt")))
    )
  )
}

mod_overview_server <- function(id, data_version, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    bump <- function() data_version(data_version() + 1)
    editing_id <- reactiveVal(NULL)

    projects <- store$projects

    filter_eq <- function(df, col, val) {
      if (is.null(val) || val == "All") return(df)
      df[!is.na(df[[col]]) & df[[col]] == val, , drop = FALSE]
    }

    filtered <- reactive({
      p <- projects()
      p <- filter_eq(p, "status", input$status)
      p <- filter_eq(p, "type_name", input$type)
      p <- filter_eq(p, "pm_name", input$pm)
      filter_eq(p, "pd_name", input$pd)
    })

    # ---- status cards (counts ignore filters; click to filter) ----
    output$cards <- renderUI({
      p <- projects()
      div(
        class = "status-cards",
        lapply(PLANNING_STATUSES, function(s) {
          actionButton(
            ns(paste0("card_", s)),
            label = tagList(span(class = "count", sum(p$status == s)), span(class = "lbl", s)),
            class = paste("status-card", paste0("card-", tolower(s)))
          )
        })
      )
    })
    lapply(PLANNING_STATUSES, function(s) {
      observeEvent(input[[paste0("card_", s)]], {
        updateSelectInput(session, "status", selected = if (identical(input$status, s)) "All" else s)
      })
    })

    # ---- cascading filter choices: each dropdown only offers valid options ----
    set_choices <- function(input_id, values) {
      cur <- isolate(input[[input_id]])
      ch <- c("All", sort(unique(values[!is.na(values)])))
      updateSelectInput(session, input_id, choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else "All")
    }
    observe({
      p <- filter_eq(projects(), "status", input$status)
      set_choices("type", p$type_name)
    })
    observe({
      p <- filter_eq(filter_eq(projects(), "status", input$status), "type_name", input$type)
      set_choices("pm", p$pm_name)
    })
    observe({
      p <- filter_eq(filter_eq(filter_eq(projects(), "status", input$status), "type_name", input$type), "pm_name", input$pm)
      set_choices("pd", p$pd_name)
    })
    observeEvent(input$reset, {
      for (i in c("status", "type", "pm", "pd")) updateSelectInput(session, i, selected = "All")
    })

    # ---- grid ----
    # The grid is drawn ONCE; later data changes are pushed into it with a proxy, so the page, the page size and the
    # selected row survive (redrawing it used to jump back to page 1 and drop the selection).
    grid_data <- function(p) {
      df <- data.frame(
        p$id, p$code %or% rep("", nrow(p)), p$name, p$type_name, p$status, p$pm_name, p$pd_name,
        as.Date(p$start_date), as.Date(p$end_date),
        stringsAsFactors = FALSE
      )
      names(df) <- c("#", "ID", "Project title", "Project type", "Status", "PM", "PD", "Start date", "End date")
      df$ID[is.na(df$ID)] <- ""
      df
    }
    shown <- reactiveVal(NULL)   # what the grid currently displays: row numbers the browser sends back refer to THIS
    output$table <- DT::renderDT({
      df <- grid_data(isolate(filtered()))
      shown(df)
      dt <- DT::datatable(
        df, rownames = FALSE, selection = "single",
        options = list(pageLength = 5, lengthMenu = c(5, 10, 25, 50), dom = "lrtip", scrollX = TRUE)
      )
      dt <- DT::formatDate(
        dt, c("Start date", "End date"), method = "toLocaleDateString",
        params = list("en-GB", list(day = "2-digit", month = "short", year = "numeric", timeZone = "UTC"))
      )
      DT::formatStyle(
        dt, "Status",
        backgroundColor = DT::styleEqual(
          c("Ongoing", "Incoming", "Completed", "Removed"),
          c("#d1fae5", "#dbeafe", "#f3f4f6", "#fee2e2")
        )
      )
    })
    grid <- DT::dataTableProxy("table")
    last_filters <- list("All", "All", "All", "All")   # the dropdowns start on All
    observeEvent(filtered(), {
      keys <- list(input$status, input$type, input$pm, input$pd)
      filters_changed <- !identical(keys, last_filters)
      last_filters <<- keys
      old <- shown()
      prev_id <- if (length(input$table_rows_selected) == 1 && !is.null(old)) old[["#"]][input$table_rows_selected] else NULL
      df <- grid_data(filtered())
      shown(df)
      DT::replaceData(grid, df, rownames = FALSE, resetPaging = filters_changed, clearSelection = "none")
      # keep the same PROJECT selected (by its id), never the same row number: rows move when someone else adds or deletes
      keep <- if (!filters_changed && !is.null(prev_id)) which(df[["#"]] == prev_id) else integer(0)
      DT::selectRows(grid, keep)
    }, ignoreInit = TRUE)

    # The project behind the selected row. Looked up by id in the data the grid actually shows, so a stale row number
    # can never point at a different project (Delete selected would otherwise hit the wrong one).
    selected_project <- reactive({
      idx <- input$table_rows_selected
      df <- shown()
      if (length(idx) != 1 || is.null(df) || idx > nrow(df)) return(NULL)
      p <- projects()
      p <- p[p$id == df[["#"]][idx], , drop = FALSE]
      if (nrow(p) == 1) p else NULL
    })

    # ---- add / edit ----
    project_modal <- function(title, p = NULL) {
      types <- store$types()
      emps <- store$employees()
      modalDialog(
        title = title, easyClose = TRUE,
        textInput(ns("f_code"), "ID (letters and numbers only, optional)", value = p$code %or% ""),
        textInput(ns("f_name"), "Project title", value = p$name %or% ""),
        selectInput(ns("f_type"), "Project type", choices = id_choices(types, none = "\u2014 None \u2014"),
                    selected = as.character(p$project_type_id %or% "")),
        selectInput(ns("f_status"), "Status", choices = STATUSES, selected = p$status %or% "Incoming"),
        selectInput(ns("f_pm"), "PM", choices = people_choices(emps, p$pm_id, "\u2014 None \u2014"),
                    selected = as.character(p$pm_id %or% "")),
        selectInput(ns("f_pd"), "PD", choices = people_choices(emps, p$pd_id, "\u2014 None \u2014"),
                    selected = as.character(p$pd_id %or% "")),
        dateInput(ns("f_start"), "Start date", value = p$start_date %or% as.character(Sys.Date()), min = DATE_MIN, max = DATE_MAX,
                  format = "dd/mm/yyyy", weekstart = 1),
        dateInput(ns("f_end"), "End date", value = p$end_date %or% as.character(Sys.Date() + 90), min = DATE_MIN, max = DATE_MAX,
                  format = "dd/mm/yyyy", weekstart = 1),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save"), "Save", class = "btn-primary"))
      )
    }

    observeEvent(input$add, {
      editing_id(NULL)
      showModal(project_modal("Add project"))
    })
    observeEvent(input$edit, {
      p <- selected_project()
      if (is.null(p)) return(showNotification("Select a project row first.", type = "warning"))
      editing_id(p$id)
      showModal(project_modal("Edit project", p))
    })

    observeEvent(input$save, {
      code <- trimws(input$f_code %or% "")
      name <- trimws(input$f_name %or% "")
      start <- input$f_start
      end <- input$f_end
      if (!nzchar(name)) return(showNotification("Project title is required.", type = "error"))
      if (nzchar(code) && !grepl("^[A-Za-z0-9]+$", code)) {
        return(showNotification("Project ID can only contain letters and numbers.", type = "error"))
      }
      if (length(start) != 1 || length(end) != 1 || is.na(start) || is.na(end) || end < start) {
        return(showNotification("Enter valid dates (end on or after start).", type = "error"))
      }
      vals <- list(
        code = if (nzchar(code)) code else NA_character_,
        name = name,
        project_type_id = as_id(input$f_type),
        status = input$f_status,
        start_date = format(start), end_date = format(end),
        pm_id = as_id(input$f_pm), pd_id = as_id(input$f_pd)
      )
      ok <- safe_run(if (is.null(editing_id())) repo_project_add(vals) else repo_project_update(editing_id(), vals))
      if (ok) {
        removeModal()
        bump()
      }
    })

    observeEvent(input$delete, {
      p <- selected_project()
      if (is.null(p)) return(showNotification("Select a project row first.", type = "warning"))
      editing_id(p$id)
      showModal(modalDialog(
        title = "Delete project", easyClose = TRUE,
        paste0("Are you sure you want to delete \u201c", p$name, "\u201d? Its role assignments are deleted too."),
        footer = tagList(modalButton("Cancel"), actionButton(ns("del_ok"), "Delete", class = "btn-danger"))
      ))
    })
    observeEvent(input$del_ok, {
      if (!is.null(editing_id()) && safe_run(repo_project_delete(editing_id()))) {
        removeModal()
        bump()
      }
    })

    # ---- Gantt chart: HTML/CSS timeline, 12 months, month names along the TOP ----
    # Window = 12 months from "Timeline starts" (default: the earliest project start). Projects
    # outside the window are counted in a note under the chart, never dropped silently.
    month_floor <- function(d) as.Date(format(d, "%Y-%m-01"))

    observe({
      p <- filtered()
      if (nrow(p) == 0) return()
      starts <- seq(month_floor(min(as.Date(p$start_date))), month_floor(max(as.Date(p$end_date))), by = "month")
      starts <- head(starts, 120)
      ch <- stats::setNames(format(starts), format(starts, "%b %Y"))
      cur <- isolate(input$g_from)
      # keep the month the user picked; otherwise start at the current month (old finished projects must not push
      # today's work off the chart), or at the nearest month the projects cover
      now <- month_floor(Sys.Date())
      dflt <- if (now %in% starts) now else if (now > max(starts)) max(starts) else min(starts)
      updateSelectInput(session, "g_from", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else format(dflt))
    })

    output$gantt <- renderUI({
      p <- filtered()
      if (nrow(p) == 0) return(div(class = "text-center text-muted py-5", "No projects match the filters."))

      p$s <- as.Date(p$start_date)
      p$e <- as.Date(p$end_date)
      p <- p[order(p$s, p$id), , drop = FALSE]
      t_start <- if (is.null(input$g_from) || input$g_from == "") month_floor(min(p$s)) else month_floor(as.Date(input$g_from))
      bounds <- seq(t_start, by = "month", length.out = 13)
      t_end <- bounds[13] - 1
      total <- as.numeric(t_end - t_start) + 1
      pct <- function(d) as.numeric(d - t_start) / total * 100

      inside <- p$e >= t_start & p$s <= t_end
      hidden_n <- sum(!inside)
      shown <- p[inside, , drop = FALSE]

      months <- lapply(1:12, function(i) {
        tags$div(class = "gantt-month", style = sprintf("left:%.3f%%;width:%.3f%%", pct(bounds[i]), pct(bounds[i + 1]) - pct(bounds[i])),
                 format(bounds[i], "%b %y"))
      })
      lines <- lapply(1:12, function(i) tags$div(class = "gantt-line", style = sprintf("left:%.3f%%", pct(bounds[i]))))
      rows <- lapply(seq_len(nrow(shown)), function(i) {
        r <- shown[i, ]
        s <- max(r$s, t_start)
        e <- min(r$e, t_end)
        # at least 0.6% wide so a short project stays visible, but never past the right edge of the chart
        width <- min(max(0.6, (as.numeric(e - s) + 1) / total * 100), 100 - pct(s))
        colr <- unname(STATUS_COLOURS[r$status]) %or% "#9ca3af"
        tip <- sprintf("%s\n%s \u2013 %s\nStatus: %s", r$name, fmt_date(r$start_date), fmt_date(r$end_date), r$status)
        tags$div(
          class = "gantt-row",
          tags$div(class = "gantt-label", title = r$name,
                   if (!is.na(r$code) && nzchar(r$code)) tags$span(class = "gantt-code", r$code), tags$span(class = "gantt-name", r$name)),
          tags$div(class = "gantt-track",
                   tags$div(class = "gantt-bar", title = tip,
                            style = sprintf("left:%.3f%%;width:%.3f%%;background:%s", pct(s), width, colr)))
        )
      })

      tags$div(
        class = "gantt",
        tags$div(
          class = "gantt-scroll",
          tags$div(
            class = "gantt-inner",
            tags$div(class = "gantt-head", tags$div(class = "gantt-label"), tags$div(class = "gantt-track", months)),
            tags$div(class = "gantt-body", tags$div(class = "gantt-grid", lines), rows)
          )
        ),
        tags$div(
          class = "gantt-legend",
          lapply(STATUSES, function(st) {
            tags$span(class = "gantt-key", tags$span(class = "gantt-dot", style = paste0("background:", STATUS_COLOURS[[st]])), st)
          })
        ),
        if (hidden_n > 0) {
          tags$p(class = "text-muted small px-3 pb-2 mb-0",
                 sprintf("%d project%s fall outside this 12-month window. Change \u201cTimeline starts\u201d to see them.",
                         hidden_n, if (hidden_n == 1) "" else "s"))
        }
      )
    })
  })
}
