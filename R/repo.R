# Repository layer: every SQL query and write lives here.
# Modules call these functions and never write SQL themselves.
# SQL uses "?" placeholders and SQLite-style INSERT OR IGNORE; db.R translates for Postgres.

repo_update <- function(table, id, values, allowed) {
  values <- values[names(values) %in% allowed]
  if (length(values) == 0) return(invisible(0))
  sets <- paste0(names(values), " = ?", collapse = ", ")
  db_write(sprintf("UPDATE %s SET %s WHERE id = ?", table, sets), c(unname(values), list(id)))
}

# ---- config -----------------------------------------------------------------
# Several settings in ONE query: repo_config_values(list(rag_green_max = 80, ...))
repo_config_values <- function(defaults) {
  r <- db_read("SELECT key, value FROM app_config")
  out <- defaults
  for (k in names(defaults)) {
    i <- match(k, r$key)
    if (!is.na(i)) {
      v <- suppressWarnings(as.numeric(r$value[i]))
      if (!is.na(v)) out[[k]] <- v
    }
  }
  out
}

# ---- roles ------------------------------------------------------------------
# PM first, PD second, then the rest by name
repo_roles <- function(active_only = TRUE) {
  sql <- "SELECT id, name, system_key, is_active FROM roles"
  if (active_only) sql <- paste(sql, "WHERE is_active = 1")
  r <- db_read(sql)
  key <- ifelse(is.na(r$system_key), "", r$system_key)
  rank <- ifelse(key == "PM", 0, ifelse(key == "PD", 1, 2))
  r <- r[order(rank, r$name), , drop = FALSE]
  rownames(r) <- NULL
  r
}

repo_role_add <- function(name) {
  db_tx(function(con) {
    ex <- con_query(con, "SELECT id, is_active FROM roles WHERE lower(name) = lower(?)", list(name))
    if (nrow(ex) > 0 && ex$is_active[1] == 1) stop("UNIQUE: a role with that name already exists")
    if (nrow(ex) > 0) {
      con_exec(con, "UPDATE roles SET is_active = 1 WHERE id = ?", list(ex$id[1]))
      rid <- ex$id[1]
    } else {
      rid <- con_insert(con, "INSERT INTO roles (name) VALUES (?)", list(name))
    }
    # every project type gets the default hours for the new role (keeps edited hours if it existed)
    con_exec(
      con,
      sprintf("INSERT OR IGNORE INTO role_hours (project_type_id, role_id, hours) SELECT id, CAST(? AS INTEGER), %d FROM project_types", DEFAULT_ROLE_HOURS),
      list(rid)
    )
  })
}

repo_role_rename <- function(id, name) {
  # a removed role keeps its name reserved (history), so say so instead of a vague "already in use"
  gone <- db_read("SELECT id FROM roles WHERE lower(name) = lower(?) AND id <> ? AND is_active = 0", list(name, id))
  if (nrow(gone) > 0) stop("A removed role is already called that. Add a role with that name to bring it back, or pick another name.")
  repo_update("roles", id, list(name = name), "name")
}

# Deactivates the role (history kept). PM and PD can't be removed.
repo_role_remove <- function(id) {
  r <- db_read("SELECT system_key FROM roles WHERE id = ?", list(id))
  if (nrow(r) == 0) return(invisible(0))
  if (!is.na(r$system_key[1])) stop("The PM and PD roles can't be removed.")
  db_tx(function(con) {
    con_exec(con, "UPDATE roles SET is_active = 0 WHERE id = ?", list(id))
    con_exec(con, "UPDATE employees SET primary_role_id = NULL WHERE primary_role_id = ?", list(id))
  })
}

# ---- employees --------------------------------------------------------------
# `fte` is the FTE in force on `on` (today by default); the full history is in employee_fte.
repo_employees <- function(all = FALSE, on = Sys.Date()) {
  sql <- paste(
    "SELECT e.id, e.name, e.is_active, e.primary_role_id, r.name AS primary_role,",
    "COALESCE((SELECT f.fte FROM employee_fte f WHERE f.employee_id = e.id AND f.effective_from <= ?",
    "ORDER BY f.effective_from DESC LIMIT 1),",
    "(SELECT f2.fte FROM employee_fte f2 WHERE f2.employee_id = e.id ORDER BY f2.effective_from ASC LIMIT 1),",
    "1.0) AS fte",
    "FROM employees e LEFT JOIN roles r ON r.id = e.primary_role_id",
    if (!all) "WHERE e.is_active = 1" else "",
    "ORDER BY e.name"
  )
  db_read(sql, list(format(on)))
}

repo_fte_history <- function() {
  db_read("SELECT employee_id, effective_from, fte FROM employee_fte ORDER BY employee_id, effective_from")
}

# New employee: the first FTE row applies "from the beginning of time" so past months are not empty
repo_employee_add <- function(name, fte = 1, primary_role_id = NA_integer_) {
  db_tx(function(con) {
    id <- con_insert(con, "INSERT INTO employees (name, primary_role_id) VALUES (?, ?)", list(name, primary_role_id))
    con_exec(con, "INSERT INTO employee_fte (employee_id, effective_from, fte) VALUES (?, ?, ?)",
             list(as.integer(id), "1900-01-01", fte))
    id
  })
}

repo_employee_update <- function(id, values) {
  repo_update("employees", id, values, c("name", "is_active", "primary_role_id"))
}

# An FTE change takes effect from `from` onwards. Setting the same date again replaces that change.
repo_fte_set <- function(employee_id, fte, from) {
  db_write(
    paste("INSERT INTO employee_fte (employee_id, effective_from, fte) VALUES (?, ?, ?)",
          "ON CONFLICT(employee_id, effective_from) DO UPDATE SET fte = excluded.fte"),
    list(employee_id, format(from), fte)
  )
}

# ---- personal leave ---------------------------------------------------------
repo_leave <- function(employee_id = NULL) {
  if (is.null(employee_id)) {
    db_read("SELECT id, employee_id, start_date, end_date FROM employee_leave ORDER BY start_date")
  } else {
    db_read(
      "SELECT id, employee_id, start_date, end_date FROM employee_leave WHERE employee_id = ? ORDER BY start_date",
      list(employee_id)
    )
  }
}

repo_leave_add <- function(employee_id, start_date, end_date) {
  check_dates(start_date, end_date)
  db_write(
    "INSERT INTO employee_leave (employee_id, start_date, end_date) VALUES (?, ?, ?)",
    list(employee_id, format(start_date), format(end_date))
  )
}

repo_leave_delete <- function(id) db_write("DELETE FROM employee_leave WHERE id = ?", list(id))

# ---- public / closure holidays ----------------------------------------------
repo_holidays_table <- function() db_read("SELECT id, name, date, holiday_type FROM org_holidays ORDER BY date")
repo_holidays <- function() as.Date(db_read("SELECT date FROM org_holidays")$date)

repo_holiday_add <- function(name, date, type = "Bank Holiday") {
  check_dates(date)
  db_write("INSERT INTO org_holidays (name, date, holiday_type) VALUES (?, ?, ?)", list(name, format(date), type))
}

repo_holiday_delete <- function(id) db_write("DELETE FROM org_holidays WHERE id = ?", list(id))

# ---- project types and hours ------------------------------------------------
repo_types <- function() db_read("SELECT id, name FROM project_types ORDER BY name")

repo_role_hours <- function() db_read("SELECT project_type_id, role_id, hours FROM role_hours")

repo_type_add <- function(name) {
  db_tx(function(con) {
    tid <- con_insert(con, "INSERT INTO project_types (name) VALUES (?)", list(name))
    con_exec(
      con,
      sprintf("INSERT INTO role_hours (project_type_id, role_id, hours) SELECT CAST(? AS INTEGER), id, %d FROM roles WHERE is_active = 1", DEFAULT_ROLE_HOURS),
      list(tid)
    )
    tid
  })
}

repo_type_rename <- function(id, name) repo_update("project_types", id, list(name = name), "name")

repo_set_hours <- function(type_id, role_id, hours) {
  db_write(
    paste(
      "INSERT INTO role_hours (project_type_id, role_id, hours) VALUES (?, ?, ?)",
      "ON CONFLICT(project_type_id, role_id) DO UPDATE SET hours = excluded.hours"
    ),
    list(type_id, role_id, hours)
  )
}

# ---- projects ---------------------------------------------------------------
repo_projects <- function() {
  db_read(paste(
    "SELECT p.id, p.code, p.name, p.project_type_id, pt.name AS type_name, p.status,",
    "p.start_date, p.end_date, p.pm_id, pm.name AS pm_name, p.pd_id, pd.name AS pd_name",
    "FROM projects p",
    "LEFT JOIN project_types pt ON pt.id = p.project_type_id",
    "LEFT JOIN employees pm ON pm.id = p.pm_id",
    "LEFT JOIN employees pd ON pd.id = p.pd_id",
    "ORDER BY p.id"
  ))
}

PROJECT_COLS <- c("code", "name", "project_type_id", "status", "start_date", "end_date", "pm_id", "pd_id")

repo_project_add <- function(values) {
  check_dates(values$start_date, values$end_date)
  db_insert(
    sprintf("INSERT INTO projects (%s) VALUES (%s)", paste(PROJECT_COLS, collapse = ", "),
            paste(rep("?", length(PROJECT_COLS)), collapse = ", ")),
    unname(values[PROJECT_COLS])
  )
}

repo_project_update <- function(id, values) {
  if (!is.null(values$start_date) || !is.null(values$end_date)) check_dates(values$start_date, values$end_date)
  repo_update("projects", id, values, PROJECT_COLS)
}

repo_project_delete <- function(id) db_write("DELETE FROM projects WHERE id = ?", list(id))

# ---- role assignments (technical roles only; PM/PD live on the project) -----
repo_assignments <- function(project_id = NULL) {
  if (is.null(project_id)) {
    db_read("SELECT project_id, employee_id, role_id FROM project_assignments")
  } else {
    db_read("SELECT project_id, employee_id, role_id FROM project_assignments WHERE project_id = ?", list(project_id))
  }
}

repo_assign <- function(project_id, employee_id, role_id) {
  r <- db_read("SELECT system_key FROM roles WHERE id = ?", list(role_id))
  if (nrow(r) == 1 && !is.na(r$system_key[1])) stop("PM and PD are set on the project itself, not assigned here.")
  db_write(
    "INSERT OR IGNORE INTO project_assignments (project_id, employee_id, role_id) VALUES (?, ?, ?)",
    list(project_id, employee_id, role_id)
  )
}

repo_unassign <- function(project_id, employee_id, role_id) {
  db_write(
    "DELETE FROM project_assignments WHERE project_id = ? AND employee_id = ? AND role_id = ?",
    list(project_id, employee_id, role_id)
  )
}

# ---- Excel import: writes the validated data from parse_import() (R/excel.R) --
# ONE transaction: if anything fails, nothing is changed.
# A blank optional cell never wipes an existing value (use the app to clear things).
repo_import_apply <- function(d) {
  db_tx(function(con) {
    q <- function(sql, p = NULL) con_query(con, sql, p)
    x <- function(sql, p = NULL) con_exec(con, sql, p)
    ins <- function(sql, p = NULL) con_insert(con, sql, p)
    find <- function(name, names) match(tolower(trimws(name)), tolower(names))
    today <- Sys.Date()
    n <- list(roles = 0, employees = 0, types = 0, hours = 0, projects = 0, assignments = 0, leave = 0)

    # roles
    roles <- q("SELECT id, name, system_key, is_active FROM roles")
    for (nm in d$roles) {
      i <- find(nm, roles$name)
      if (is.na(i)) {
        rid <- ins("INSERT INTO roles (name) VALUES (?)", list(nm))
        roles <- rbind(roles, data.frame(id = rid, name = nm, system_key = NA_character_, is_active = 1L, stringsAsFactors = FALSE))
        n$roles <- n$roles + 1
      } else if (roles$is_active[i] != 1) {
        x("UPDATE roles SET is_active = 1 WHERE id = ?", list(roles$id[i]))
        roles$is_active[i] <- 1L
      }
    }
    active <- roles[roles$is_active == 1, , drop = FALSE]
    role_id <- function(nm) {
      i <- find(nm, active$name)
      if (!is.na(i)) return(as.integer(active$id[i]))
      j <- match(toupper(trimws(nm)), active$system_key) # "PM"/"PD" still work if those roles were renamed
      if (is.na(j)) NA_integer_ else as.integer(active$id[j])
    }

    # employees (matched by name). New: FTE applies from the beginning. Existing: a different FTE applies from today.
    emps <- q("SELECT id, name FROM employees")
    fte_hist <- q("SELECT employee_id, effective_from, fte FROM employee_fte")
    for (i in seq_len(nrow(d$employees))) {
      e <- d$employees[i, ]
      pr <- if (is.na(e$primary_role)) NA_integer_ else role_id(e$primary_role)
      j <- find(e$name, emps$name)
      if (is.na(j)) {
        id <- ins("INSERT INTO employees (name, is_active, primary_role_id) VALUES (?, ?, ?)",
                  list(e$name, if (is.na(e$is_active)) 1L else e$is_active, pr))
        x("INSERT INTO employee_fte (employee_id, effective_from, fte) VALUES (?, ?, ?)",
          list(as.integer(id), "1900-01-01", if (is.na(e$fte)) 1 else e$fte))
        emps <- rbind(emps, data.frame(id = id, name = e$name, stringsAsFactors = FALSE))
      } else {
        x("UPDATE employees SET is_active = COALESCE(?, is_active), primary_role_id = COALESCE(?, primary_role_id) WHERE id = ?",
          list(e$is_active, pr, emps$id[j]))
        if (!is.na(e$fte)) {
          cur <- fte_at(fte_hist[fte_hist$employee_id == emps$id[j], , drop = FALSE], today)
          if (is.na(cur) || abs(cur - e$fte) > 1e-9) {
            x(paste("INSERT INTO employee_fte (employee_id, effective_from, fte) VALUES (?, ?, ?)",
                    "ON CONFLICT(employee_id, effective_from) DO UPDATE SET fte = excluded.fte"),
              list(as.integer(emps$id[j]), format(today), e$fte))
          }
        }
      }
      n$employees <- n$employees + 1
    }
    emp_id <- function(nm) as.integer(emps$id[find(nm, emps$name)])

    # project types
    types <- q("SELECT id, name FROM project_types")
    for (nm in d$types) {
      if (!is.na(find(nm, types$name))) next
      tid <- ins("INSERT INTO project_types (name) VALUES (?)", list(nm))
      types <- rbind(types, data.frame(id = tid, name = nm, stringsAsFactors = FALSE))
      n$types <- n$types + 1
    }
    type_id <- function(nm) if (is.na(nm)) NA_integer_ else as.integer(types$id[find(nm, types$name)])

    # every project type x active role pair without hours starts at DEFAULT_ROLE_HOURS (same rule as the Input tab)
    x(paste(
      "INSERT INTO role_hours (project_type_id, role_id, hours)",
      sprintf("SELECT pt.id, r.id, %d FROM project_types pt CROSS JOIN roles r", DEFAULT_ROLE_HOURS),
      "WHERE r.is_active = 1 AND NOT EXISTS",
      "(SELECT 1 FROM role_hours rh WHERE rh.project_type_id = pt.id AND rh.role_id = r.id)"
    ))
    for (i in seq_len(nrow(d$hours))) {
      h <- d$hours[i, ]
      x(paste("INSERT INTO role_hours (project_type_id, role_id, hours) VALUES (?, ?, ?)",
              "ON CONFLICT(project_type_id, role_id) DO UPDATE SET hours = excluded.hours"),
        list(type_id(h$type), role_id(h$role), h$hours))
      n$hours <- n$hours + 1
    }

    # projects: matched by ID when given, otherwise by title
    ex <- q("SELECT id, code, name FROM projects")
    for (i in seq_len(nrow(d$projects))) {
      p <- d$projects[i, ]
      j <- if (!is.na(p$code)) find(p$code, ex$code) else find(p$title, ex$name)
      tid <- type_id(p$type)
      pmid <- if (is.na(p$pm)) NA_integer_ else emp_id(p$pm)
      pdid <- if (is.na(p$pd)) NA_integer_ else emp_id(p$pd)
      if (is.na(j)) {
        id <- ins("INSERT INTO projects (code, name, project_type_id, status, start_date, end_date, pm_id, pd_id) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
                  list(p$code, p$title, tid, if (is.na(p$status)) "Incoming" else p$status, format(p$start), format(p$end), pmid, pdid))
        ex <- rbind(ex, data.frame(id = id, code = p$code, name = p$title, stringsAsFactors = FALSE))
      } else {
        x(paste("UPDATE projects SET code = COALESCE(?, code), name = ?, project_type_id = COALESCE(?, project_type_id),",
                "status = COALESCE(?, status), start_date = ?, end_date = ?, pm_id = COALESCE(?, pm_id), pd_id = COALESCE(?, pd_id)",
                "WHERE id = ?"),
          list(p$code, p$title, tid, p$status, format(p$start), format(p$end), pmid, pdid, ex$id[j]))
      }
      n$projects <- n$projects + 1
    }

    # who holds which role on which project
    projs <- q("SELECT id, code, name FROM projects")
    for (i in seq_len(nrow(d$assignments))) {
      a <- d$assignments[i, ]
      j <- find(a$project, projs$code)
      if (is.na(j)) j <- find(a$project, projs$name)
      n$assignments <- n$assignments + x(
        "INSERT OR IGNORE INTO project_assignments (project_id, employee_id, role_id) VALUES (?, ?, ?)",
        list(as.integer(projs$id[j]), emp_id(a$employee), role_id(a$role))
      )
    }

    # personal holidays (exact duplicates are skipped)
    have <- q("SELECT employee_id, start_date, end_date FROM employee_leave")
    seen <- paste(have$employee_id, have$start_date, have$end_date)
    for (i in seq_len(nrow(d$leave))) {
      l <- d$leave[i, ]
      eid <- emp_id(l$employee)
      key <- paste(eid, format(l$start), format(l$end))
      if (key %in% seen) next
      x("INSERT INTO employee_leave (employee_id, start_date, end_date) VALUES (?, ?, ?)",
        list(eid, format(l$start), format(l$end)))
      seen <- c(seen, key)
      n$leave <- n$leave + 1
    }
    n
  })
}
