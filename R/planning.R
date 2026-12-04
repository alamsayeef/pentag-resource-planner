# Pure planning logic: data frames in, data frames out. No database, no Shiny.
# This is the part that is unit-tested (tests/testthat/test-planning.R).

empty_dates <- function() as.Date(character())

days_between <- function(from, to) {
  from <- as.Date(from)
  to <- as.Date(to)
  if (length(from) != 1 || length(to) != 1 || is.na(from) || is.na(to) || to < from) return(empty_dates())
  seq(from, to, by = "day")
}

# Mon-Fri minus public/closure holidays minus personal leave days
working_days <- function(from, to, holidays = empty_dates(), leave_days = empty_dates()) {
  d <- days_between(from, to)
  if (!length(d)) return(d)
  weekday <- as.integer(format(d, "%u"))
  d[weekday <= 5 & !(d %in% holidays) & !(d %in% leave_days)]
}

# Every calendar day covered by a set of leave ranges
leave_to_days <- function(leave) {
  if (is.null(leave) || nrow(leave) == 0) return(empty_dates())
  out <- do.call(c, lapply(seq_len(nrow(leave)), function(i) days_between(leave$start_date[i], leave$end_date[i])))
  if (is.null(out)) empty_dates() else unique(out)
}

# Who holds which role on a project, and how many hours each person gets.
#  - role hours come from the project type
#  - PM / PD roles (system_key) are held by the project's PM / PD only
#  - any other role is split equally between everyone assigned to it
#  - the hours are fixed: a lower FTE never changes the hours a role needs
build_roster <- function(project, roles, role_hours, assignments) {
  blocks <- lapply(seq_len(nrow(roles)), function(i) {
    r <- roles[i, , drop = FALSE]
    hours <- 0
    if (!is.na(project$project_type_id)) {
      h <- role_hours$hours[role_hours$project_type_id == project$project_type_id & role_hours$role_id == r$id]
      if (length(h) == 1 && !is.na(h)) hours <- h
    }
    key <- r$system_key
    ids <- if (identical(key, "PM")) {
      project$pm_id
    } else if (identical(key, "PD")) {
      project$pd_id
    } else {
      assignments$employee_id[assignments$role_id == r$id]
    }
    ids <- unique(ids[!is.na(ids)])
    list(
      role_id = r$id, role_name = r$name, system_key = key, role_hours = hours,
      employee_ids = ids, share = if (length(ids)) hours / length(ids) else 0
    )
  })
  parts <- lapply(blocks, function(b) {
    if (length(b$employee_ids) == 0) return(NULL)
    data.frame(employee_id = b$employee_ids, role_name = b$role_name, hours = b$share, stringsAsFactors = FALSE)
  })
  entries <- do.call(rbind, parts)
  if (is.null(entries)) {
    entries <- data.frame(employee_id = integer(), role_name = character(), hours = numeric(), stringsAsFactors = FALSE)
  }
  list(blocks = blocks, entries = entries)
}

# ---- FTE over time -----------------------------------------------------------
# fte_hist: one row per change (effective_from, fte) for ONE employee. A change applies from its
# date onwards and never rewrites the past. Days before the first row use the first row's FTE.
fte_for_days <- function(days, fte_hist) {
  if (!length(days)) return(numeric())
  if (is.null(fte_hist) || nrow(fte_hist) == 0) return(rep(1, length(days)))
  h <- fte_hist[order(as.Date(fte_hist$effective_from)), , drop = FALSE]
  idx <- findInterval(as.numeric(days), as.numeric(as.Date(h$effective_from)))
  idx[idx < 1] <- 1
  h$fte[idx]
}

fte_at <- function(fte_hist, date) {
  if (is.null(fte_hist) || nrow(fte_hist) == 0) return(NA_real_)
  fte_for_days(as.Date(date), fte_hist)[1]
}

available_hours <- function(fte, hours_per_day, n_days) round(fte * hours_per_day * n_days, 2)

# Hours available over specific working days, using the FTE in force on each day
available_hours_days <- function(days, fte_hist, hours_per_day) {
  round(sum(fte_for_days(days, fte_hist)) * hours_per_day, 2)
}

# Traffic-light status. Someone with NO available hours who still has work is RED, not "n/a".
rag_status <- function(util, available, green_max = 80, amber_max = 100, load = 0) {
  if (available <= 0) return(if (load > 0) "RED" else "UNAVAILABLE")
  if (util > amber_max) "RED" else if (util > green_max) "AMBER" else "GREEN"
}

# 12 calendar months starting at the month of `from`
month_window <- function(from, n = 12) {
  first <- as.Date(format(as.Date(from), "%Y-%m-01"))
  starts <- seq(first, by = "month", length.out = n)
  ends <- seq(first, by = "month", length.out = n + 1)[-1] - 1
  data.frame(key = format(starts, "%Y-%m"), label = format(starts, "%b %y"),
             start = starts, end = ends, stringsAsFactors = FALSE)
}

# The days a person's hours on one project are spread over. Normally the project's working days minus their
# leave. If that leaves nothing (on leave for the whole project, or a project that covers only weekends or
# holidays) the hours must still land somewhere, never vanish: fall back to the working days ignoring leave,
# then to Mon-Fri ignoring holidays, then to every calendar day of the project.
# `days` = the project's working days (holidays removed, leave not removed), worked out once by the caller.
load_days <- function(days, start, end, leave = empty_dates()) {
  mine <- days[!(days %in% leave)]
  if (length(mine)) return(mine)
  if (length(days)) return(days)
  weekdays_only <- working_days(start, end)
  if (length(weekdays_only)) return(weekdays_only)
  days_between(start, end)
}

# Leave periods that overlap a project, trimmed to the project's dates and counted in working days.
# Leave that covers no working day of the project (weekend or holiday only) is left out.
leave_overlap <- function(leave, start, end, holidays = empty_dates()) {
  out <- data.frame(start = empty_dates(), end = empty_dates(), days = integer(), stringsAsFactors = FALSE)
  start <- as.Date(start)
  end <- as.Date(end)
  if (is.null(leave) || nrow(leave) == 0 || length(start) != 1 || length(end) != 1 || is.na(start) || is.na(end)) return(out)
  for (i in seq_len(nrow(leave))) {
    s <- max(as.Date(leave$start_date[i]), start)
    e <- min(as.Date(leave$end_date[i]), end)
    if (is.na(s) || is.na(e) || e < s) next
    n <- length(working_days(s, e, holidays))
    if (n > 0) out[nrow(out) + 1, ] <- list(s, e, n)
  }
  out[order(out$start), , drop = FALSE]
}

# Spread `total` hours equally over `days`, then sum per month key
spread_hours <- function(total, days, keys) {
  out <- stats::setNames(numeric(length(keys)), keys)
  if (!length(days) || total == 0) return(out)
  agg <- tapply(rep(total / length(days), length(days)), format(days, "%Y-%m"), sum)
  agg <- agg[names(agg) %in% keys]
  out[names(agg)] <- as.numeric(agg)
  out
}