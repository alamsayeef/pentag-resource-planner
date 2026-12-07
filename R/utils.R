# Small shared helpers: constants, formatting, and raw-HTML inputs.
# Nothing here touches the database.

# Hours a new role or project type starts with for every pairing (editable per project type on the Input tab)
DEFAULT_ROLE_HOURS <- 50

# Dates the app accepts (projects, leave, holidays). Change here only. A typo such as year 0026 or 2926 would otherwise
# make the capacity maths build thousands of days. DATE_FLOOR: leave that ended before DATE_MIN but after this is real
# history and is skipped quietly on import; anything earlier than DATE_FLOOR is treated as a typo.
DATE_MIN <- as.Date("2025-01-01")
DATE_MAX <- as.Date("2032-12-31")
DATE_FLOOR <- as.Date("2000-01-01")
date_range_text <- function() paste(format(DATE_MIN, "%d/%m/%Y"), "and", format(DATE_MAX, "%d/%m/%Y"))
# Backstop for every write: stop with a plain message if a date is outside the allowed range
check_dates <- function(...) {
  d <- as.Date(unlist(lapply(list(...), function(x) if (is.null(x)) NA_character_ else format(as.Date(x)))))
  if (any(is.na(d) | d < DATE_MIN | d > DATE_MAX)) stop("Dates must be between ", date_range_text(), ".", call. = FALSE)
  invisible(TRUE)
}

STATUSES <- c("Ongoing", "Incoming", "Completed", "Removed")
PLANNING_STATUSES <- c("Ongoing", "Incoming", "Completed")
STATUS_COLOURS <- c(Ongoing = "#00a87e", Incoming = "#60a5fa", Completed = "#9ca3af", Removed = "#fca5a5")

# What the Employee and Team heatmaps can show: one status, or Ongoing + Incoming together
STATUS_SCOPES <- c("Ongoing + Incoming" = "active", "Ongoing" = "Ongoing", "Incoming" = "Incoming", "Completed" = "Completed")
scope_statuses <- function(scope) if (identical(scope, "active")) c("Ongoing", "Incoming") else scope
scope_label <- function(scope) names(STATUS_SCOPES)[match(scope, STATUS_SCOPES)]

# Returns b when a is NULL, empty or NA
`%or%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) return(b)
  if (length(a) == 1 && is.na(a)) return(b)
  a
}

# "" / NULL / NA -> NA_integer_, otherwise integer
as_id <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || identical(as.character(x), "")) return(NA_integer_)
  as.integer(x)
}

# Named character vector for selectInput(): names = labels, values = ids
id_choices <- function(df, label = "name", none = NULL) {
  ch <- stats::setNames(as.character(df$id), df[[label]])
  if (!is.null(none)) ch <- c(stats::setNames("", none), ch)
  ch
}

active_only <- function(e) e[e$is_active == 1, , drop = FALSE]

# Dropdown of active employees, plus the current holder even if they have since become inactive
people_choices <- function(emps, current = NA, none = NULL) {
  keep <- emps[emps$is_active == 1 | emps$id %in% current, , drop = FALSE]
  keep$name <- ifelse(keep$is_active == 1, keep$name, paste0(keep$name, " (inactive)"))
  id_choices(keep, none = none)
}

# Months for the heatmap window selector: 24 back, the current month, 12 forward
month_choices <- function(today = Sys.Date()) {
  first <- as.Date(format(today, "%Y-%m-01"))
  back <- rev(seq(first, by = "-1 month", length.out = 25)[-1])
  starts <- c(back, seq(first, by = "month", length.out = 13))
  stats::setNames(format(starts), format(starts, "%b %Y"))
}
current_month <- function(today = Sys.Date()) format(as.Date(format(today, "%Y-%m-01")))

# Text inside one heatmap cell. m = one row of a monthly table (available, load, util, spare, rag)
cell_text <- function(m, mode = "util") {
  if (mode == "spare") {
    return(if (m$available <= 0 && m$load <= 0) "n/a" else sprintf("%.0f", round(m$spare) + 0))   # + 0 turns a negative zero (-0.4 rounds to -0) into 0
  }
  if (m$rag == "UNAVAILABLE") return("n/a")
  if (m$available <= 0) return("no capacity")
  sprintf("%.0f%%", m$util)
}

# Run a database action; show a friendly error instead of crashing the app
safe_run <- function(expr) {
  tryCatch({
    force(expr)
    TRUE
  }, error = function(e) {
    msg <- conditionMessage(e)
    if (grepl("unique|duplicate key", msg, ignore.case = TRUE)) {
      msg <- "That name or ID is already in use."
    } else if (grepl("SQLSTATE|constraint|syntax error|violates|Failed to|does not exist|no such|connection|RSQLite|RPostgres|pool", msg, ignore.case = TRUE)) {
      message("Database error: ", msg)   # full text for the server log only; users get a plain sentence
      msg <- "Could not save that change. Nothing was changed. Please try again, and tell the app owner if it keeps happening."
    }
    shiny::showNotification(msg, type = "error", duration = 8)
    FALSE
  })
}

# ---- raw HTML inputs that report changes straight to a module's input ------
# They send list(<payload>, value, nonce) to input_id, e.g. input$emp_edit.
# This lets a table of many inputs live in one renderUI with one handler.

js_send <- function(input_id, payload) {
  sprintf(
    "Shiny.setInputValue('%s', {%s, value: this.value, nonce: Math.random()}, {priority: 'event'})",
    input_id, payload
  )
}

inline_text <- function(input_id, payload, value, width = NULL) {
  htmltools::tags$input(
    type = "text", class = "form-control form-control-sm", value = value %or% "",
    style = if (!is.null(width)) paste0("width:", width) else NULL,
    onchange = js_send(input_id, payload)
  )
}

inline_number <- function(input_id, payload, value, min = 0, max = NULL, step = 1) {
  htmltools::tags$input(
    type = "number", class = "form-control form-control-sm num-input",
    value = value, min = min, max = max, step = step,
    onchange = js_send(input_id, payload)
  )
}

inline_select <- function(input_id, payload, choices, selected = "", placeholder = "Select...") {
  vals <- unname(choices)
  labs <- names(choices)
  opts <- lapply(seq_along(vals), function(i) {
    htmltools::tags$option(
      value = vals[i],
      selected = if (identical(as.character(vals[i]), as.character(selected))) NA else NULL,
      labs[i]
    )
  })
  htmltools::tags$select(
    class = "form-select form-select-sm inline-select",
    onchange = js_send(input_id, payload),
    if (!is.null(placeholder)) {
      htmltools::tags$option(value = "", selected = if (identical(as.character(selected), "")) NA else NULL, placeholder)
    },
    opts
  )
}

remove_link <- function(input_id, payload, title = "Remove") {
  htmltools::tags$a(
    href = "#", class = "remove-link", title = title,
    onclick = sprintf(
      "Shiny.setInputValue('%s', {%s, nonce: Math.random()}, {priority: 'event'}); return false;",
      input_id, payload
    ),
    htmltools::HTML("&times;")
  )
}

fmt_date <- function(x) {
  d <- as.Date(x)
  ifelse(is.na(d), "", format(d, "%d %b %Y"))
}

# One heatmap cell: traffic-light colour, plus diagonal lines and a tooltip when the person has leave that month
heat_cell <- function(m, mode = "util") {
  on_leave <- m$leave_days > 0
  htmltools::tags$td(
    class = paste("fw-semibold", paste0("rag-", m$rag), if (on_leave) "has-leave"),
    title = if (on_leave) paste("On leave:", m$leave_text),
    cell_text(m, mode)
  )
}

# cfg = the settings list (store$config()): the legend shows the limits the colours really use
heatmap_legend <- function(cfg = list(rag_green_max = 80, rag_amber_max = 100)) {
  g <- format(cfg$rag_green_max, trim = TRUE)
  a <- format(cfg$rag_amber_max, trim = TRUE)
  htmltools::div(
    class = "legend",
    htmltools::span(class = "rag-GREEN", paste0("\u2264 ", g, "%")), htmltools::span(class = "rag-AMBER", paste0("> ", g, "% to ", a, "%")),
    htmltools::span(class = "rag-RED", paste0("> ", a, "%")), htmltools::span(class = "rag-UNAVAILABLE", "No available hours"),
    htmltools::span(class = "has-leave legend-leave", "Diagonal lines = on leave that month")
  )
}
