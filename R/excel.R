# Excel template and bulk import (Input tab -> "Bulk Excel Import & Template").
# parse_import() reads and VALIDATES a filled workbook without touching the database;
# repo_import_apply() (R/repo.R) then writes it in a single transaction.
#
# Every header is EXACTLY the label used in the app (case, spaces and underscores are ignored):
#   Employees          Employee | Primary role | Employment status | FTE
#   Personal holidays  Employee | Start date | End date
#   Roles              Role                                   (PM and PD always exist)
#   Project types      Project type
#   Allocated hours    Project type | Role | Hours
#   Projects           ID | Project title | Project type | Status | PM | PD | Start date | End date
#   Project roles      Project | Role | Employee              (Project = its ID, or its exact title)
# PM, PD and Employee cells hold people's NAMES. Blank optional cells never wipe existing values.

XL <- list(
  employees = "Employees", leave = "Personal holidays", roles = "Roles", types = "Project types",
  hours = "Allocated hours", projects = "Projects", assignments = "Project roles"
)

build_template <- function(file) {
  wb <- openxlsx::createWorkbook()
  hdr <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#003c3c", textDecoration = "bold")
  date_style <- openxlsx::createStyle(numFmt = "dd/mm/yyyy")
  add <- function(name, df, widths = 24, date_cols = integer()) {
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, df, headerStyle = hdr)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = widths)
    openxlsx::freezePane(wb, name, firstRow = TRUE)
    for (cidx in date_cols) {
      openxlsx::addStyle(wb, name, date_style, rows = 2:1000, cols = cidx, gridExpand = TRUE, stack = TRUE)
    }
  }
  # A list that points at the workbook's own sheets only suggests: with blank sheets it starts empty, and people or
  # roles that already exist in the app are not on those sheets. The import checks every name anyway.
  pick <- function(sheet, cols, value) {
    openxlsx::dataValidation(wb, sheet, cols = cols, rows = 2:1000, type = "list", value = value,
                             showErrorMsg = startsWith(value, '"'))
  }

  openxlsx::addWorksheet(wb, "READ ME")
  openxlsx::writeData(wb, "READ ME", data.frame(Instructions = c(
    "PenTAG Resource Planner - Excel import",
    "Fill in the sheets, save, then upload on the Input tab (Bulk Excel Import & Template). Leave a sheet empty to skip it.",
    "Keep the header row of every sheet exactly as it is: the headers are the same words used in the app.",
    "Names (employees, roles, project types, projects) must match across sheets; upper/lower case does not matter.",
    "The file is checked first. If anything is wrong NOTHING is imported and you are shown which rows to fix.",
    "Existing items are updated, new ones are added. Blank optional cells leave existing values unchanged.",
    "Dates: normal Excel dates (e.g. 15/03/2026). Status: Ongoing, Incoming, Completed or Removed. Employment status: Active or Inactive.",
    "FTE: for a new employee it applies from the beginning; for an existing employee a different FTE applies from the day you import.",
    "    (To set an FTE change from a specific date, use the Input tab.)",
    "Projects: ID is optional (letters and numbers only). PM and PD are people's names. Projects are matched by ID, or by title if ID is blank.",
    "Project roles: one row per person per role per project. Do not list PM or PD here: they are set on the Projects sheet.",
    "Personal holidays: one row per date range. Weekends inside a range are skipped automatically.",
    "The sheets start empty on purpose: nothing is imported except what you type in."
  )), headerStyle = hdr)
  openxlsx::setColWidths(wb, "READ ME", cols = 1, widths = 140)

  # Header rows only. Sample rows were removed: uploading the unedited template used to add made-up people and projects.
  blank <- function(...) {
    cn <- c(...)
    as.data.frame(stats::setNames(rep(list(character()), length(cn)), cn), check.names = FALSE, stringsAsFactors = FALSE)
  }
  add(XL$employees, blank("Employee", "Primary role", "Employment status", "FTE"))
  add(XL$leave, blank("Employee", "Start date", "End date"), date_cols = c(2, 3))
  add(XL$roles, blank("Role"))
  add(XL$types, blank("Project type"))
  add(XL$hours, blank("Project type", "Role", "Hours"))
  add(XL$projects, blank("ID", "Project title", "Project type", "Status", "PM", "PD", "Start date", "End date"), date_cols = c(7, 8))
  add(XL$assignments, blank("Project", "Role", "Employee"))

  # dropdowns so typos cannot happen in Excel
  emp_ref <- "'Employees'!$A$2:$A$1000"
  pick(XL$employees, 2, "'Roles'!$A$2:$A$1000")
  pick(XL$employees, 3, '"Active,Inactive"')
  openxlsx::dataValidation(wb, XL$employees, cols = 4, rows = 2:1000, type = "decimal", operator = "between", value = c(0, 1))
  pick(XL$leave, 1, emp_ref)
  pick(XL$hours, 1, "'Project types'!$A$2:$A$1000")
  pick(XL$hours, 2, "'Roles'!$A$2:$A$1000")
  pick(XL$projects, 3, "'Project types'!$A$2:$A$1000")
  pick(XL$projects, 4, '"Ongoing,Incoming,Completed,Removed"')
  pick(XL$projects, 5:6, emp_ref)
  pick(XL$assignments, 2, "'Roles'!$A$2:$A$1000")
  pick(XL$assignments, 3, emp_ref)

  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

# Excel dates arrive as text: ISO, dd/mm/yyyy, or a serial number like 46266 - accept all
xl_date <- function(x) {
  out <- rep(as.Date(NA), length(x))
  num <- suppressWarnings(as.numeric(x))
  isnum <- !is.na(num)
  if (any(isnum)) out[isnum] <- as.Date(num[isnum], origin = "1899-12-30")
  for (i in which(!isnum & !is.na(x))) {
    s <- trimws(substr(as.character(x[i]), 1, 10))
    out[i] <- as.Date(s, tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y"), optional = TRUE)
  }
  out
}

parse_import <- function(path) {
  sheets <- readxl::excel_sheets(path)
  errs <- character()
  E <- function(m) errs <<- c(errs, m)
  nn <- function(x) tolower(gsub("[^A-Za-z0-9]", "", x))
  low <- function(x) tolower(trimws(x))
  txt <- function(x) {
    x <- trimws(as.character(x))
    x[!is.na(x) & x == ""] <- NA_character_
    x
  }
  read <- function(name) {
    i <- match(tolower(name), tolower(sheets))
    if (is.na(i)) return(NULL)
    df <- as.data.frame(readxl::read_excel(path, sheet = sheets[i], col_types = "text"), stringsAsFactors = FALSE)
    if (nrow(df) == 0) return(NULL)
    names(df) <- nn(names(df))
    df$.row <- seq_len(nrow(df)) + 1
    keep <- rowSums(!is.na(df[, setdiff(names(df), ".row"), drop = FALSE])) > 0
    df <- df[keep, , drop = FALSE]
    if (nrow(df) == 0) NULL else df
  }
  # Returns the named columns as trimmed text, or NULL (after reporting) if a required header is missing
  cols <- function(df, sheet, required, optional = character()) {
    out <- list()
    ok <- TRUE
    for (lab in c(required, optional)) {
      i <- match(nn(lab), names(df))
      if (is.na(i)) {
        if (lab %in% required) {
          E(sprintf("%s: column '%s' not found. Download a fresh template - the headers match the app's labels.", sheet, lab))
          ok <- FALSE
        }
        out[[lab]] <- rep(NA_character_, nrow(df))
      } else out[[lab]] <- txt(df[[i]])
    }
    if (ok) out else NULL
  }

  ex_roles <- repo_roles()
  ex_emps <- repo_employees(all = TRUE)
  ex_types <- repo_types()
  ex_proj <- repo_projects()

  # ---- Roles (PM and PD are built in, so they are skipped)
  roles <- character()
  df <- read(XL$roles)
  if (!is.null(df)) {
    cc <- cols(df, XL$roles, "Role")
    if (!is.null(cc)) {
      v <- unique(cc$Role[!is.na(cc$Role)])
      roles <- v[!(toupper(v) %in% c("PM", "PD"))]
    }
  }
  known_roles <- low(c(ex_roles$name, roles, "PM", "PD"))

  # ---- Project types
  types <- character()
  df <- read(XL$types)
  if (!is.null(df)) {
    cc <- cols(df, XL$types, "Project type")
    if (!is.null(cc)) types <- unique(cc[["Project type"]][!is.na(cc[["Project type"]])])
  }
  known_types <- low(c(ex_types$name, types))

  # ---- Employees (blank optional cells stay NA = "leave unchanged / use the default")
  employees <- data.frame(name = character(), primary_role = character(), is_active = integer(),
                          fte = numeric(), stringsAsFactors = FALSE)
  df <- read(XL$employees)
  if (!is.null(df)) {
    cc <- cols(df, XL$employees, "Employee", c("Primary role", "Employment status", "FTE"))
    if (!is.null(cc)) {
      n <- nrow(df)
      nm <- cc$Employee
      prole <- cc[["Primary role"]]
      st <- cc[["Employment status"]]
      fte <- suppressWarnings(as.numeric(cc$FTE))
      active <- rep(NA_integer_, n)
      for (i in seq_len(n)) {
        r <- df$.row[i]
        if (is.na(nm[i])) E(sprintf("Employees row %d: Employee is empty.", r))
        if (!is.na(st[i])) {
          if (low(st[i]) %in% c("active", "yes", "y", "1")) active[i] <- 1L
          else if (low(st[i]) %in% c("inactive", "no", "n", "0")) active[i] <- 0L
          else E(sprintf("Employees row %d: Employment status must be Active or Inactive (got '%s').", r, st[i]))
        }
        if (!is.na(cc$FTE[i]) && (is.na(fte[i]) || fte[i] < 0 || fte[i] > 1)) {
          E(sprintf("Employees row %d: FTE must be a number between 0 and 1.", r))
        }
        if (!is.na(prole[i]) && !(low(prole[i]) %in% known_roles)) {
          E(sprintf("Employees row %d: primary role '%s' is not on the Roles sheet or in the app.", r, prole[i]))
        }
      }
      for (u in unique(low(nm)[duplicated(low(nm)) & !is.na(nm)])) E(sprintf("Employees: '%s' appears more than once.", u))
      employees <- data.frame(name = nm, primary_role = prole, is_active = active, fte = fte, stringsAsFactors = FALSE)
      employees <- employees[!is.na(employees$name), , drop = FALSE]
    }
  }
  known_emps <- low(c(ex_emps$name, employees$name))

  # ---- Personal holidays
  leave <- data.frame(employee = character(), start = as.Date(character()), end = as.Date(character()), stringsAsFactors = FALSE)
  df <- read(XL$leave)
  if (!is.null(df)) {
    cc <- cols(df, XL$leave, c("Employee", "Start date", "End date"))
    if (!is.null(cc)) {
      s <- xl_date(cc[["Start date"]])
      e <- xl_date(cc[["End date"]])
      keep <- rep(TRUE, nrow(df))
      for (i in seq_len(nrow(df))) {
        r <- df$.row[i]
        valid <- !is.na(s[i]) && !is.na(e[i]) && e[i] >= s[i]
        if (valid && e[i] < DATE_MIN && e[i] >= DATE_FLOOR) { keep[i] <- FALSE; next }   # old leave: ignored, no message
        if (is.na(cc$Employee[i]) || !(low(cc$Employee[i]) %in% known_emps)) {
          E(sprintf("Personal holidays row %d: employee '%s' is not on the Employees sheet or in the app.", r, cc$Employee[i]))
        }
        if (!valid) E(sprintf("Personal holidays row %d: Start date and End date must be valid dates, end on or after start.", r))
        else if (s[i] < DATE_FLOOR || e[i] > DATE_MAX) E(sprintf("Personal holidays row %d: dates must be between %s.", r, date_range_text()))
      }
      leave <- data.frame(employee = cc$Employee, start = s, end = e, stringsAsFactors = FALSE)[keep, , drop = FALSE]
    }
  }

  # ---- Allocated hours
  hours <- data.frame(type = character(), role = character(), hours = numeric(), stringsAsFactors = FALSE)
  df <- read(XL$hours)
  if (!is.null(df)) {
    cc <- cols(df, XL$hours, c("Project type", "Role", "Hours"))
    if (!is.null(cc)) {
      tn <- cc[["Project type"]]
      rn <- cc$Role
      h <- suppressWarnings(as.numeric(cc$Hours))
      ok <- rep(TRUE, nrow(df))
      for (i in seq_len(nrow(df))) {
        r <- df$.row[i]
        if (is.na(tn[i]) || !(low(tn[i]) %in% known_types)) { E(sprintf("Allocated hours row %d: project type '%s' is not on the Project types sheet or in the app.", r, tn[i])); ok[i] <- FALSE }
        if (is.na(rn[i]) || !(low(rn[i]) %in% known_roles)) { E(sprintf("Allocated hours row %d: role '%s' is not on the Roles sheet or in the app.", r, rn[i])); ok[i] <- FALSE }
        if (is.na(h[i]) || h[i] < 0) { E(sprintf("Allocated hours row %d: Hours must be a number of 0 or more.", r)); ok[i] <- FALSE }
      }
      hours <- data.frame(type = tn, role = rn, hours = h, stringsAsFactors = FALSE)[ok, , drop = FALSE]
    }
  }

  # ---- Projects
  projects <- data.frame(code = character(), title = character(), type = character(), status = character(),
                         start = as.Date(character()), end = as.Date(character()), pm = character(), pd = character(),
                         stringsAsFactors = FALSE)
  df <- read(XL$projects)
  if (!is.null(df)) {
    cc <- cols(df, XL$projects, c("Project title", "Start date", "End date"), c("ID", "Project type", "Status", "PM", "PD"))
    if (!is.null(cc)) {
      n <- nrow(df)
      title <- cc[["Project title"]]
      code <- cc$ID
      type <- cc[["Project type"]]
      stat <- cc$Status
      pm <- cc$PM
      pd <- cc$PD
      s <- xl_date(cc[["Start date"]])
      e <- xl_date(cc[["End date"]])
      status <- STATUSES[match(low(stat), low(STATUSES))]
      for (i in seq_len(n)) {
        r <- df$.row[i]
        if (is.na(title[i])) E(sprintf("Projects row %d: Project title is empty.", r))
        if (!is.na(code[i]) && !grepl("^[A-Za-z0-9]+$", code[i])) E(sprintf("Projects row %d: ID '%s' may only contain letters and numbers.", r, code[i]))
        if (is.na(s[i]) || is.na(e[i]) || e[i] < s[i]) E(sprintf("Projects row %d: Start date and End date must be valid dates, end on or after start.", r))
        else if (s[i] < DATE_MIN || e[i] > DATE_MAX) E(sprintf("Projects row %d: dates must be between %s.", r, date_range_text()))
        if (!is.na(stat[i]) && is.na(status[i])) E(sprintf("Projects row %d: Status '%s' must be Ongoing, Incoming, Completed or Removed.", r, stat[i]))
        if (!is.na(type[i]) && !(low(type[i]) %in% known_types)) E(sprintf("Projects row %d: Project type '%s' is not on the Project types sheet or in the app.", r, type[i]))
        if (!is.na(pm[i]) && !(low(pm[i]) %in% known_emps)) E(sprintf("Projects row %d: PM '%s' is not on the Employees sheet or in the app.", r, pm[i]))
        if (!is.na(pd[i]) && !(low(pd[i]) %in% known_emps)) E(sprintf("Projects row %d: PD '%s' is not on the Employees sheet or in the app.", r, pd[i]))
        # a title or ID may belong to only one project
        if (!is.na(title[i])) {
          clash <- ex_proj[low(ex_proj$name) == low(title[i]), , drop = FALSE]
          if (nrow(clash) && !is.na(code[i]) && !is.na(clash$code[1]) && low(clash$code[1]) != low(code[i])) {
            E(sprintf("Projects row %d: the title '%s' already belongs to project %s. Use that ID, or change the title.", r, title[i], clash$code[1]))
          }
          if (nrow(clash) && !is.na(code[i]) && is.na(clash$code[1])) {
            E(sprintf("Projects row %d: '%s' already exists without an ID. Leave ID blank to update that project.", r, title[i]))
          }
        }
      }
      for (u in unique(low(code)[duplicated(low(code)) & !is.na(code)])) E(sprintf("Projects: ID '%s' appears more than once.", u))
      for (u in unique(low(title)[duplicated(low(title)) & !is.na(title)])) E(sprintf("Projects: title '%s' appears more than once.", u))
      projects <- data.frame(code = code, title = title, type = type, status = status, start = s, end = e,
                             pm = pm, pd = pd, stringsAsFactors = FALSE)
      projects <- projects[!is.na(projects$title), , drop = FALSE]
    }
  }

  # ---- Project roles
  assignments <- data.frame(project = character(), role = character(), employee = character(), stringsAsFactors = FALSE)
  df <- read(XL$assignments)
  if (!is.null(df)) {
    cc <- cols(df, XL$assignments, c("Project", "Role", "Employee"))
    if (!is.null(cc)) {
      known_p <- low(c(projects$code, projects$title, ex_proj$code, ex_proj$name))
      for (i in seq_len(nrow(df))) {
        r <- df$.row[i]
        if (is.na(cc$Project[i]) || !(low(cc$Project[i]) %in% known_p)) E(sprintf("Project roles row %d: project '%s' not found (use its ID or exact title).", r, cc$Project[i]))
        if (is.na(cc$Role[i]) || !(low(cc$Role[i]) %in% known_roles)) E(sprintf("Project roles row %d: role '%s' not found.", r, cc$Role[i]))
        else if (toupper(cc$Role[i]) %in% c("PM", "PD")) E(sprintf("Project roles row %d: PM and PD are set on the Projects sheet, not here.", r))
        if (is.na(cc$Employee[i]) || !(low(cc$Employee[i]) %in% known_emps)) E(sprintf("Project roles row %d: employee '%s' not found.", r, cc$Employee[i]))
      }
      assignments <- data.frame(project = cc$Project, role = cc$Role, employee = cc$Employee, stringsAsFactors = FALSE)
    }
  }

  all_types <- unique(c(types, projects$type[!is.na(projects$type)]))
  if (!length(roles) && !length(all_types) &&
      nrow(employees) + nrow(leave) + nrow(hours) + nrow(projects) + nrow(assignments) == 0) {
    E("No data found. Fill in at least one sheet (keep the sheet names and header rows as in the template).")
  }
  list(ok = length(errs) == 0, errors = errs,
       data = list(roles = roles, types = all_types, employees = employees, leave = leave,
                   hours = hours, projects = projects, assignments = assignments))
}
