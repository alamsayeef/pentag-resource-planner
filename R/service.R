# Service layer: repo data + planning.R -> ready-to-display structures for the tabs.
# The tabs pass in data they already hold (the shared store in app.R), so a screen costs
# no extra database queries. Any argument left out is read from the database.

CONFIG_DEFAULTS <- list(standard_hours_per_day = 7.3, rag_green_max = 80, rag_amber_max = 100)

load_planning_data <- function(emps = repo_employees(all = TRUE), projects = repo_projects(),
                               roles = repo_roles(), role_hours = repo_role_hours(), hol = repo_holidays(),
                               cfg = repo_config_values(CONFIG_DEFAULTS), fte = repo_fte_history(),
                               leave = repo_leave(), asg = repo_assignments()) {
  list(emps = emps, projects = projects, roles = roles, role_hours = role_hours, hol = hol,
       cfg = cfg, fte = fte, leave = leave, asg = asg)
}

# Same thing, built from the shared reactive store (call inside a reactive / render function)
planning_data_from_store <- function(store) {
  load_planning_data(
    emps = store$employees(), projects = store$projects(), roles = store$roles(),
    role_hours = store$role_hours(), hol = store$holidays(), cfg = store$config(),
    fte = store$fte(), leave = store$leave(), asg = store$assignments()
  )
}

project_detail <- function(project_id, d = load_planning_data()) {
  p <- d$projects[d$projects$id == project_id, , drop = FALSE]
  if (nrow(p) == 0) return(NULL)
  
  asg <- d$asg[d$asg$project_id == project_id, , drop = FALSE]
  ro <- build_roster(p, d$roles, d$role_hours, asg)
  hpd <- d$cfg$standard_hours_per_day
  totals <- tapply(ro$entries$hours, ro$entries$employee_id, sum)
  
  person <- function(b, kind, eid) {
    base <- data.frame(
      role_id = b$role_id, role_name = b$role_name, system_key = b$system_key, role_hours = b$role_hours,
      kind = kind, employee_id = NA_integer_, name = NA_character_, fte = NA_real_, hours = NA_real_,
      total = NA_real_, available = NA_real_, stringsAsFactors = FALSE
    )
    if (is.na(eid)) return(base)
    e <- d$emps[d$emps$id == eid, , drop = FALSE]
    leave <- leave_to_days(d$leave[d$leave$employee_id == eid, , drop = FALSE])
    hist <- d$fte[d$fte$employee_id == eid, , drop = FALSE]
    days <- working_days(p$start_date, p$end_date, d$hol, leave)
    key <- as.character(eid)
    base$employee_id <- as.integer(eid)
    base$name <- if (e$is_active == 1) e$name else paste0(e$name, " (inactive)")
    base$fte <- e$fte # FTE today; the available hours below use the FTE in force on each day
    base$hours <- round(b$share, 2)
    base$total <- round(if (key %in% names(totals)) unname(totals[key]) else 0, 2)
    base$available <- available_hours_days(days, hist, hpd)
    base
  }
  
  rows <- list()
  for (b in ro$blocks) {
    if (!is.na(b$system_key)) {
      eid <- if (b$system_key == "PM") p$pm_id else p$pd_id
      rows[[length(rows) + 1]] <- person(b, "lead", eid)
    } else {
      for (eid in b$employee_ids) rows[[length(rows) + 1]] <- person(b, "person", eid)
      rows[[length(rows) + 1]] <- person(b, "add", NA_integer_)
    }
  }
  list(project = p, rows = do.call(rbind, rows))
}

# ---- capacity ----------------------------------------------------------------
# For each employee: their projects in the chosen statuses, hours per project per month, and a
# monthly table (available, load, utilisation, spare hours, traffic light) for 12 months from `from`.
compute_capacity <- function(employee_ids, statuses, from, d, detail = TRUE) {
  mw <- month_window(from)
  sp <- d$projects[d$projects$status %in% statuses, , drop = FALSE]
  hpd <- d$cfg$standard_hours_per_day
  
  rosters <- lapply(seq_len(nrow(sp)), function(i) {
    build_roster(sp[i, , drop = FALSE], d$roles, d$role_hours, d$asg[d$asg$project_id == sp$id[i], , drop = FALSE])
  })
  # working days without personal leave, worked out once and trimmed per person below
  proj_days <- lapply(seq_len(nrow(sp)), function(i) working_days(sp$start_date[i], sp$end_date[i], d$hol))
  month_days <- lapply(seq_len(nrow(mw)), function(j) working_days(mw$start[j], mw$end[j], d$hol))
  
  lapply(employee_ids, function(eid) {
    leave <- leave_to_days(d$leave[d$leave$employee_id == eid, , drop = FALSE])
    hist <- d$fte[d$fte$employee_id == eid, , drop = FALSE]
    my_leave <- d$leave[d$leave$employee_id == eid, , drop = FALSE]
    rows <- list()
    mat <- list()
    for (i in seq_len(nrow(sp))) {
      ent <- rosters[[i]]$entries
      mine <- ent[ent$employee_id == eid, , drop = FALSE]
      if (nrow(mine) == 0) next
      total <- sum(mine$hours)
      days <- load_days(proj_days[[i]], sp$start_date[i], sp$end_date[i], leave)
      mat[[length(mat) + 1]] <- spread_hours(total, days, mw$key)
      if (!detail) next   # the Team heatmap only needs the monthly table: skip the per-project rows
      rows[[length(rows) + 1]] <- data.frame(
        id = sp$id[i], code = sp$code[i], name = sp$name[i], type_name = sp$type_name[i], status = sp$status[i],
        pm_name = sp$pm_name[i], pd_name = sp$pd_name[i], start_date = sp$start_date[i], end_date = sp$end_date[i],
        roles = paste(mine$role_name, collapse = ", "), total_hours = round(total, 2), stringsAsFactors = FALSE
      )
    }
    projects <- if (length(rows)) do.call(rbind, rows) else NULL
    mat <- if (length(mat)) do.call(rbind, mat) else NULL
    
    # one pass over the months with plain vectors, then ONE data frame (building 12 small ones per person was the slow part)
    n <- nrow(mw)
    avail <- load <- numeric(n)
    leave_days <- integer(n)
    leave_text <- character(n)
    for (j in seq_len(n)) {
      md <- month_days[[j]]
      avail[j] <- available_hours_days(md[!(md %in% leave)], hist, hpd)
      load[j] <- if (is.null(mat)) 0 else round(sum(mat[, mw$key[j]]), 2)
      if (nrow(my_leave) == 0) next   # most people: no leave at all, skip the work
      lo <- leave_overlap(my_leave, mw$start[j], mw$end[j], d$hol)   # leave on working days of this month
      leave_days[j] <- sum(lo$days)
      leave_text[j] <- paste(sprintf("%s \u2013 %s", fmt_date(lo$start), fmt_date(lo$end)), collapse = "; ")
    }
    util <- ifelse(avail > 0, round(load / avail * 100, 1), 0)
    monthly <- data.frame(key = mw$key, available = avail, load = load, util = util, spare = round(avail - load, 2),
                          rag = vapply(seq_len(n), function(j) rag_status(util[j], avail[j], d$cfg$rag_green_max, d$cfg$rag_amber_max, load[j]), ""),
                          leave_days = leave_days, leave_text = leave_text, stringsAsFactors = FALSE)
    list(projects = projects, matrix = mat, monthly = monthly)
  })
}

# Would giving `employee_id` a place on this project clash with their leave? Returns NULL when there is no
# problem, otherwise list(leave = leave periods inside the project, months = months that would be red).
# A warning needs BOTH: leave inside the project AND a red month (over the amber limit, or work with no
# available hours) in one of the project's months. Not only the leave months: leave pushes a person's hours
# into the remaining days, so the overload can show up in the neighbouring months. Set `role_id` for a technical role, or
# `lead` = "PM" / "PD". The change is only simulated here; nothing is saved.
leave_conflict <- function(project_id, employee_id, role_id = NA_integer_, lead = NULL, d) {
  p <- d$projects[d$projects$id == project_id, , drop = FALSE]
  if (nrow(p) != 1) return(NULL)
  lv <- leave_overlap(d$leave[d$leave$employee_id == employee_id, , drop = FALSE], p$start_date, p$end_date, d$hol)
  if (nrow(lv) == 0) return(NULL)
  d2 <- d
  if (!is.null(lead)) {
    d2$projects[[if (identical(lead, "PM")) "pm_id" else "pd_id"]][d2$projects$id == project_id] <- employee_id
  } else {
    d2$asg <- rbind(d2$asg, data.frame(project_id = project_id, employee_id = employee_id, role_id = role_id))
  }
  proj_keys <- unique(format(days_between(p$start_date, p$end_date), "%Y-%m"))
  statuses <- union(scope_statuses("active"), p$status)
  first <- as.Date(format(as.Date(p$start_date), "%Y-%m-01"))
  hit <- NULL
  for (k in 0:4) {                       # 12-month windows, up to 5 years of project length
    from <- seq(first, by = "month", length.out = 12 * k + 1)[12 * k + 1]
    if (from > as.Date(p$end_date)) break
    m <- compute_capacity(employee_id, statuses, from, d2, detail = FALSE)[[1]]$monthly
    m <- m[m$key %in% proj_keys & m$rag == "RED", , drop = FALSE]
    if (nrow(m)) hit <- rbind(hit, m[, c("key", "available", "load", "util")])
  }
  if (is.null(hit)) return(NULL)
  list(leave = lv, months = hit[!duplicated(hit$key), , drop = FALSE])
}

# One employee. scope = "active" (Ongoing + Incoming) or a single status.
employee_planning <- function(employee_id, scope, from = Sys.Date(), d = load_planning_data()) {
  emp <- d$emps[d$emps$id == employee_id, , drop = FALSE]
  if (nrow(emp) == 0) return(NULL)
  res <- compute_capacity(employee_id, scope_statuses(scope), from, d)[[1]]
  list(employee = emp, months = month_window(from), projects = res$projects, matrix = res$matrix, monthly = res$monthly)
}

# Every active employee, for the Team tab.
team_planning <- function(scope, from = Sys.Date(), d = load_planning_data()) {
  emps <- active_only(d$emps)
  res <- compute_capacity(emps$id, scope_statuses(scope), from, d, detail = FALSE)
  list(employees = emps, months = month_window(from), result = stats::setNames(res, as.character(emps$id)))
}