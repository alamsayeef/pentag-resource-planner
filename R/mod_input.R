# Input tab: employees, personal holidays, public holidays, roles, hours per project type, and bulk Excel import.
# (Template building and import validation live in R/excel.R; SQL lives in R/repo.R.)

mod_input_ui <- function(id) {
  ns <- NS(id)
  
  info_badge <- function(text) {
    tags$span(
      class = "badge rounded-circle bg-secondary text-white",
      style = "cursor: help; width: 20px; height: 20px; display: inline-flex; align-items: center; justify-content: center; font-size: 0.75rem;",
      title = text, "?"
    )
  }
  # Card header: title + info icon on the left, optional button on the right, all on one line
  card_hdr <- function(title_text, tooltip_text, btn_id = NULL, btn_label = NULL) {
    card_header(
      div(
        class = "d-flex justify-content-between align-items-center gap-3",
        div(class = "d-flex align-items-center gap-2", h5(class = "mb-0", title_text), info_badge(tooltip_text)),
        if (!is.null(btn_id)) actionButton(btn_id, btn_label, class = "btn-primary btn-sm btn-single-line")
      )
    )
  }
  
  tagList(
    card(
      class = "mb-3",
      card_hdr(
        "Employees",
        "Changes save automatically. Renaming updates every tab. The FTE shown is today's: changing it asks from which date it applies, and it never rewrites earlier months. Inactive employees disappear from dropdowns and the Team tab but keep their history. Project role assignments are made on the Project tab.",
        ns("add_emp"), "+ Add employee"
      ),
      uiOutput(ns("employees"))
    ),
    card(
      class = "mb-3",
      card_hdr("Personal holidays", "Pick an employee, then add date ranges. Weekends inside a range are skipped automatically."),
      card_body(
        selectInput(ns("leave_emp"), "Employee", choices = c("Select employee\u2026" = ""), width = "260px"),
        uiOutput(ns("leave_ui"))
      )
    ),
    card(
      class = "mb-3",
      card_hdr("Public holidays", "Bank holidays and university closure days. They are removed from everyone's working days. Add the dates for each new year here; weekends need not be added."),
      card_body(
        # hidden until asked for: click "Show public holidays" to open the list
        tags$details(
          class = "hol-details",
          tags$summary("Show public holidays"),
          selectInput(ns("hol_year"), "Year", choices = format(Sys.Date(), "%Y"), width = "140px"),
          uiOutput(ns("hol_list"))
        ),
        div(
          class = "d-flex flex-wrap align-items-end gap-2 mt-3",
          dateInput(ns("hol_date"), "Date", value = Sys.Date(), format = "dd/mm/yyyy", weekstart = 1, width = "150px"),
          textInput(ns("hol_name"), "Name", width = "230px"),
          selectInput(ns("hol_type"), "Type", choices = c("Bank Holiday", "UoE Closure"), width = "160px"),
          actionButton(ns("hol_add"), "Add", class = "btn-primary btn-sm mb-3")
        )
      )
    ),
    card(
      class = "mb-3",
      card_hdr(
        "Roles",
        "Rename roles by editing them in place. PM and PD are held by each project's PM and PD and can't be removed. A new role gets 50 hours in every project type and shows as unassigned on each project.",
        ns("add_role"), "+ Add role"
      ),
      uiOutput(ns("roles"))
    ),
    card(
      class = "mb-3",
      card_hdr(
        "Project Types \u2014 Allocated Hours",
        "Hours per role for each project type. Role hours are split equally between everyone holding the role on a project and do not change with FTE. PM and PD hours go in full to the project's PM and PD.",
        ns("add_type"), "+ Add project type"
      ),
      uiOutput(ns("types"))
    ),
    card(
      class = "mb-3",
      card_hdr(
        "Bulk Excel Import & Template",
        "Download the template (one sheet per tab of the app, headers identical to the app's labels), fill it in and upload it. The file is checked first: if anything is wrong nothing is imported and you see which rows to fix. Existing items are updated, new ones added, and blank optional cells never wipe existing values."
      ),
      card_body(
        div(
          class = "d-flex flex-wrap align-items-center gap-3",
          downloadButton(ns("dl_template"), "Download Excel Template", class = "btn-outline-primary btn-sm"),
          fileInput(ns("up_excel"), "Upload Completed Excel File (.xlsx)", accept = c(".xlsx"), buttonLabel = "Browse...", placeholder = "No file selected", width = "320px")
        )
      )
    )
  )
}

mod_input_server <- function(id, data_version, store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # lv re-draws this tab's tables; data_version tells the other tabs to re-read.
    # Edits that don't change the layout don't redraw here, so keyboard focus is kept.
    lv <- reactiveVal(0)
    touch <- function(redraw = FALSE) {
      data_version(data_version() + 1)
      if (redraw) lv(lv() + 1)
    }
    
    employees <- reactive({ lv(); repo_employees(all = TRUE) })
    roles <- reactive({ lv(); repo_roles() })
    types <- reactive({ lv(); repo_types() })
    
    invalid <- function(msg = "Invalid value.") {
      showNotification(msg, type = "error")
      touch(TRUE) # redraw to restore the stored value
    }
    
    # ================= Employees =================
    output$employees <- renderUI({
      e <- employees()
      rc <- id_choices(roles())
      div(
        class = "table-responsive",
        tags$table(
          class = "table table-sm align-middle",
          tags$thead(tags$tr(lapply(c("Employee", "Primary role", "Employment status", "FTE (today)"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(e)), function(i) {
            pl <- function(field) sprintf("id: %d, field: '%s'", e$id[i], field)
            tags$tr(
              tags$td(inline_text(ns("emp_edit"), pl("name"), e$name[i], width = "200px")),
              tags$td(inline_select(ns("emp_edit"), pl("primary_role_id"), rc,
                                    selected = as.character(e$primary_role_id[i] %or% ""), placeholder = "\u2014 None \u2014")),
              tags$td(inline_select(ns("emp_edit"), pl("is_active"), c(Active = "1", Inactive = "0"),
                                    selected = as.character(e$is_active[i]), placeholder = NULL)),
              tags$td(inline_number(ns("emp_edit"), pl("fte"), e$fte[i], min = 0, max = 1, step = 0.1))
            )
          }))
        )
      )
    })
    
    pending_fte <- reactiveVal(NULL)
    observeEvent(input$emp_edit, {
      a <- input$emp_edit
      id <- as.integer(a$id)
      v <- a$value
      
      if (identical(a$field, "fte")) {
        n <- suppressWarnings(as.numeric(v))
        if (is.na(n) || n < 0 || n > 1) return(invalid("FTE must be a number between 0 and 1."))
        e <- employees()
        row <- e[e$id == id, , drop = FALSE]
        if (nrow(row) == 1 && abs(row$fte - n) < 1e-9) return()
        pending_fte(list(id = id, fte = n))
        hist <- repo_fte_history()
        hist <- hist[hist$employee_id == id, , drop = FALSE]
        showModal(modalDialog(
          title = paste("Change FTE for", row$name), easyClose = FALSE,
          p(sprintf("New FTE: %.2f (currently %.2f).", n, row$fte)),
          dateInput(ns("fte_from"), "Applies from", value = Sys.Date(), format = "dd/mm/yyyy", weekstart = 1),
          p(class = "text-muted small",
            "It applies from this date onwards. Earlier months keep the FTE they had. Choosing a date that already has a change replaces that change."),
          if (nrow(hist) > 0) tagList(
            p(class = "small fw-semibold mb-1", "FTE history"),
            tags$ul(class = "small", lapply(seq_len(nrow(hist)), function(i) {
              tags$li(paste0(if (hist$effective_from[i] == "1900-01-01") "From the start" else paste("From", fmt_date(hist$effective_from[i])),
                             ": ", format(hist$fte[i])))
            }))
          ),
          footer = tagList(actionButton(ns("fte_cancel"), "Cancel"), actionButton(ns("fte_save"), "Save FTE change", class = "btn-primary"))
        ))
        return()
      }
      
      vals <- switch(
        a$field,
        name = if (nzchar(trimws(v))) list(name = trimws(v)) else NULL,
        primary_role_id = list(primary_role_id = as_id(v)),
        is_active = list(is_active = as.integer(v)),
        NULL
      )
      if (is.null(vals)) return(invalid("Name can't be empty."))
      if (safe_run(repo_employee_update(id, vals))) touch(FALSE) else touch(TRUE)
    })
    observeEvent(input$fte_cancel, {
      pending_fte(NULL)
      removeModal()
      touch(TRUE) # restore the FTE shown in the table
    })
    observeEvent(input$fte_save, {
      p <- pending_fte()
      from <- input$fte_from
      if (is.null(p) || length(from) != 1 || is.na(from)) return(showNotification("Choose a valid date.", type = "error"))
      if (safe_run(repo_fte_set(p$id, p$fte, from))) {
        pending_fte(NULL)
        removeModal()
        touch(TRUE)
      }
    })
    
    observeEvent(input$add_emp, {
      showModal(modalDialog(
        title = "Add employee", easyClose = TRUE,
        textInput(ns("n_name"), "Name"),
        selectInput(ns("n_role"), "Primary role", choices = id_choices(roles(), none = "\u2014 None \u2014")),
        numericInput(ns("n_fte"), "FTE", value = 1, min = 0, max = 1, step = 0.1),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_emp"), "Save employee", class = "btn-primary"))
      ))
    })
    observeEvent(input$save_emp, {
      name <- trimws(input$n_name %or% "")
      fte <- input$n_fte
      if (!nzchar(name) || length(fte) != 1 || is.na(fte) || fte < 0 || fte > 1) {
        return(showNotification("Enter a name and an FTE between 0 and 1.", type = "error"))
      }
      if (safe_run(repo_employee_add(name, fte, as_id(input$n_role)))) {
        removeModal()
        touch(TRUE)
      }
    })
    
    # ================= Personal holidays =================
    observe({
      e <- store$employees()
      cur <- isolate(input$leave_emp)
      ch <- c("Select employee\u2026" = "", id_choices(e))
      updateSelectInput(session, "leave_emp", choices = ch, selected = if (!is.null(cur) && cur %in% ch) cur else "")
    })
    leave_v <- reactiveVal(0)
    output$leave_ui <- renderUI({
      leave_v()
      if (is.null(input$leave_emp) || input$leave_emp == "") return(p(class = "text-muted", "Select an employee to see and add holidays."))
      lv_df <- repo_leave(as.integer(input$leave_emp))
      tagList(
        div(
          class = "chips",
          if (nrow(lv_df) == 0) span(class = "text-muted small", "No personal holidays"),
          lapply(seq_len(nrow(lv_df)), function(i) {
            span(class = "chip", paste(fmt_date(lv_df$start_date[i]), "\u2013", fmt_date(lv_df$end_date[i])),
                 remove_link(ns("leave_del"), sprintf("id: %d", lv_df$id[i]), "Remove holiday"))
          })
        ),
        div(
          class = "d-flex align-items-end gap-2 mt-3",
          dateRangeInput(ns("leave_range"), "Add holiday", start = Sys.Date(), end = Sys.Date(),
                         format = "dd/mm/yyyy", weekstart = 1),
          actionButton(ns("leave_add"), "Add", class = "btn-primary btn-sm mb-3")
        )
      )
    })
    observeEvent(input$leave_add, {
      r <- input$leave_range
      if (is.null(input$leave_emp) || input$leave_emp == "" || length(r) != 2 || any(is.na(r)) || r[2] < r[1]) {
        return(showNotification("Choose an employee and a valid date range.", type = "error"))
      }
      if (safe_run(repo_leave_add(as.integer(input$leave_emp), r[1], r[2]))) {
        leave_v(leave_v() + 1)
        touch(FALSE)
      }
    })
    observeEvent(input$leave_del, {
      if (!safe_run(repo_leave_delete(as.integer(input$leave_del$id)))) return()
      leave_v(leave_v() + 1)
      touch(FALSE)
    })
    observeEvent(input$leave_emp, leave_v(leave_v() + 1), ignoreInit = TRUE)
    
    # ================= Public holidays =================
    hol_v <- reactiveVal(0)
    observe({
      yr <- as.integer(format(Sys.Date(), "%Y"))
      yrs <- sort(unique(c(as.character(yr), as.character(yr + 1), format(store$holidays(), "%Y"))))
      cur <- isolate(input$hol_year)
      updateSelectInput(session, "hol_year", choices = yrs, selected = if (!is.null(cur) && cur %in% yrs) cur else as.character(yr))
    })
    output$hol_list <- renderUI({
      hol_v()
      req(input$hol_year)
      h <- repo_holidays_table()
      h <- h[substr(h$date, 1, 4) == input$hol_year, , drop = FALSE]
      if (nrow(h) == 0) return(p(class = "text-muted", paste("No public holidays recorded for", input$hol_year, "yet.")))
      div(
        class = "table-responsive",
        tags$table(
          class = "table table-sm align-middle",
          tags$thead(tags$tr(lapply(c("Date", "Name", "Type", ""), tags$th))),
          tags$tbody(lapply(seq_len(nrow(h)), function(i) {
            tags$tr(
              tags$td(fmt_date(h$date[i])), tags$td(h$name[i]), tags$td(h$holiday_type[i]),
              tags$td(remove_link(ns("hol_del"), sprintf("id: %d", h$id[i]), "Remove holiday"))
            )
          }))
        )
      )
    })
    observeEvent(input$hol_add, {
      d <- input$hol_date
      nm <- trimws(input$hol_name %or% "")
      if (length(d) != 1 || is.na(d) || !nzchar(nm)) return(showNotification("Enter a date and a name.", type = "error"))
      if (d %in% store$holidays()) return(showNotification("A public holiday already exists on that date.", type = "error"))
      if (safe_run(repo_holiday_add(nm, d, input$hol_type))) {
        updateTextInput(session, "hol_name", value = "")
        hol_v(hol_v() + 1)
        touch(FALSE)
      }
    })
    observeEvent(input$hol_del, {
      if (!safe_run(repo_holiday_delete(as.integer(input$hol_del$id)))) return()
      hol_v(hol_v() + 1)
      touch(FALSE)
    })
    
    # ================= Roles =================
    output$roles <- renderUI({
      r <- roles()
      div(
        class = "chips p-3",
        lapply(seq_len(nrow(r)), function(i) {
          div(
            class = "d-flex align-items-center gap-1",
            inline_text(ns("role_rename"), sprintf("id: %d", r$id[i]), r$name[i], width = "190px"),
            if (is.na(r$system_key[i])) remove_link(ns("role_remove"), sprintf("id: %d", r$id[i]), "Remove role")
          )
        })
      )
    })
    observeEvent(input$role_rename, {
      a <- input$role_rename
      v <- trimws(a$value)
      if (!nzchar(v)) return(invalid("Role name can't be empty."))
      safe_run(repo_role_rename(as.integer(a$id), v))
      touch(TRUE)
    })
    pending_role <- reactiveVal(NULL)
    observeEvent(input$role_remove, {
      pending_role(as.integer(input$role_remove$id))
      r <- roles()
      nm <- r$name[r$id == pending_role()]
      # people still assigned to this role: their hours stop counting while the role is removed
      a <- store$assignments()
      a <- a[a$role_id == pending_role(), , drop = FALSE]
      pr <- store$projects()
      pnames <- pr$name[match(unique(a$project_id), pr$id)]
      showModal(modalDialog(
        title = "Remove role", easyClose = TRUE,
        p(paste0("Remove \u201c", nm, "\u201d? It disappears from all tabs and from anyone's primary role. Past data is kept.")),
        if (nrow(a) > 0) div(
          class = "alert alert-warning mb-0",
          strong(sprintf("%d assignment%s on %d project%s use this role: ", nrow(a), if (nrow(a) == 1) "" else "s",
                         length(pnames), if (length(pnames) == 1) "" else "s")),
          paste0(paste(c(head(pnames, 8), if (length(pnames) > 8) sprintf("and %d more", length(pnames) - 8)), collapse = ", "),
                 ". Their hours stop counting on every heatmap while the role is removed. Adding the role again brings them back.")
        ),
        footer = tagList(modalButton("Cancel"), actionButton(ns("role_remove_ok"), "Remove", class = "btn-danger"))
      ))
    })
    observeEvent(input$role_remove_ok, {
      if (safe_run(repo_role_remove(pending_role()))) removeModal()
      touch(TRUE)
    })
    observeEvent(input$add_role, {
      showModal(modalDialog(
        title = "Add role", easyClose = TRUE,
        textInput(ns("new_role"), "Role name"),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_role"), "Save role", class = "btn-primary"))
      ))
    })
    observeEvent(input$save_role, {
      n <- trimws(input$new_role %or% "")
      if (!nzchar(n)) return(showNotification("Enter a role name.", type = "error"))
      if (safe_run(repo_role_add(n))) {
        removeModal()
        touch(TRUE)
      }
    })
    
    # ================= Project types x role hours =================
    output$types <- renderUI({
      r <- roles()
      t <- types()
      rh <- repo_role_hours()
      div(
        class = "table-responsive",
        tags$table(
          class = "table table-sm align-middle",
          tags$thead(tags$tr(tags$th("Project type"), lapply(r$name, tags$th))),
          tags$tbody(lapply(seq_len(nrow(t)), function(i) {
            tags$tr(
              tags$td(inline_text(ns("type_rename"), sprintf("id: %d", t$id[i]), t$name[i], width = "200px")),
              lapply(seq_len(nrow(r)), function(j) {
                h <- rh$hours[rh$project_type_id == t$id[i] & rh$role_id == r$id[j]]
                tags$td(inline_number(ns("type_hours"), sprintf("type: %d, role: %d", t$id[i], r$id[j]),
                                      if (length(h) == 1) h else 0, min = 0, step = 1))
              })
            )
          }))
        )
      )
    })
    observeEvent(input$type_hours, {
      a <- input$type_hours
      n <- suppressWarnings(as.numeric(a$value))
      if (is.na(n) || n < 0) return(invalid("Hours must be a number of 0 or more."))
      if (safe_run(repo_set_hours(as.integer(a$type), as.integer(a$role), n))) touch(FALSE) else touch(TRUE)
    })
    observeEvent(input$type_rename, {
      a <- input$type_rename
      v <- trimws(a$value)
      if (!nzchar(v)) return(invalid("Project type name can't be empty."))
      if (safe_run(repo_type_rename(as.integer(a$id), v))) touch(FALSE) else touch(TRUE)
    })
    observeEvent(input$add_type, {
      showModal(modalDialog(
        title = "Add project type", easyClose = TRUE,
        textInput(ns("new_type"), "Project type name"),
        p(class = "text-muted small", "New types start with 50 hours for every role."),
        footer = tagList(modalButton("Cancel"), actionButton(ns("save_type"), "Save project type", class = "btn-primary"))
      ))
    })
    observeEvent(input$save_type, {
      n <- trimws(input$new_type %or% "")
      if (!nzchar(n)) return(showNotification("Enter a name.", type = "error"))
      if (safe_run(repo_type_add(n))) {
        removeModal()
        touch(TRUE)
      }
    })
    
    # ================= Bulk Excel Template & Upload =================
    output$dl_template <- downloadHandler(
      filename = function() paste0("pentag-resource-planner-template-", Sys.Date(), ".xlsx"),
      content = function(file) build_template(file)
    )
    
    observeEvent(input$up_excel, {
      req(input$up_excel)
      res <- tryCatch(
        parse_import(input$up_excel$datapath),
        error = function(e) list(ok = FALSE, errors = paste("Could not read the file:", conditionMessage(e)), warnings = character())
      )
      if (!res$ok) {
        showModal(modalDialog(
          title = "Import failed - nothing was changed", easyClose = TRUE,
          p("Fix these rows in the Excel file and upload it again:"),
          tags$ul(lapply(head(res$errors, 30), tags$li)),
          if (length(res$errors) > 30) p(class = "text-muted", paste0("...and ", length(res$errors) - 30, " more."))
        ))
        return()
      }
      n <- tryCatch(
        repo_import_apply(res$data),
        error = function(e) {
          showNotification(paste("Import failed, nothing was changed:", conditionMessage(e)), type = "error", duration = 12)
          NULL
        }
      )
      if (is.null(n)) return()
      showNotification(
        sprintf("Imported: %d employees, %d roles, %d project types, %d hour entries, %d projects, %d project roles, %d personal holidays.",
                n$employees, n$roles, n$types, n$hours, n$projects, n$assignments, n$leave),
        type = "message", duration = 12
      )
      for (w in res$warnings) showNotification(w, type = "warning", duration = 15)
      touch(TRUE)
      leave_v(leave_v() + 1)
    })
  })
}