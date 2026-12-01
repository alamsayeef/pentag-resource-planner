# PenTAG Resource Planner - Specification

**Version:** 1.0.1  **Last updated:** 2026-11-30

## 1. Purpose

Show PenTAG's projects, employees and bandwidth in one place, so that nobody is overburdened and spare capacity is easy to
find. Replaces a shared Excel file. Runs as an R Shiny app on a server, stores everything in Supabase, and aims to cost nothing.

### Users
PenTAG team members (researchers, project leads, administrators). Internal use only. There is no login.

## 2. Stack

| Layer | Technology |
|---|---|
| App | R Shiny, bslib (Bootstrap 5), DT |
| Data access | DBI, pool (connection pool), RPostgres / RSQLite |
| Database | Supabase PostgreSQL (SQLite for local use) |
| Excel | openxlsx (template), readxl (import) |
| Hosting | shinyapps.io |
| Backup | GitHub Actions, daily 04:00 UTC, CSV export (30 days) |

## 3. Data model

Dates are ISO text (YYYY-MM-DD). Names are unique ignoring upper/lower case.

- **roles** (id, name, system_key, is_active): PM and PD carry `system_key` PM / PD, are renamable and cannot be removed.
- **employees** (id, name, is_active, primary_role_id)
- **employee_fte** (employee_id, effective_from, fte): the FTE history. The first row is dated 1900-01-01.
- **employee_leave** (id, employee_id, start_date, end_date)
- **org_holidays** (id, name, date, holiday_type)
- **project_types** (id, name)
- **role_hours** (project_type_id, role_id, hours): default 50.
- **projects** (id, code, name, project_type_id, status, start_date, end_date, pm_id, pd_id): `code` is the optional user-editable ID.
- **project_assignments** (project_id, employee_id, role_id): technical roles only.
- **app_config** (key, value): `standard_hours_per_day` 7.3, `rag_green_max` 80, `rag_amber_max` 100.

Statuses: Ongoing, Incoming, Completed, Removed.

## 4. Planning rules

1. A role's hours come from the project type and are split equally between everyone holding it. **FTE never changes them.**
2. PM / PD hours go in full to the project's PM / PD. A PM or PD who also holds a technical role gets both.
3. A person's hours on a project are spread equally over their working days within the project dates.
4. Working days = Mon-Fri minus public/closure holidays minus personal holidays.
5. Available hours (per month or project window) = 7.3 x the FTE in force on each working day, summed.
6. FTE changes apply from their effective date onwards, never backwards.
7. Utilisation = load / available. Green <= 80%, amber <= 100%, red > 100%. Available 0 with work assigned = red; with no work = n/a.
8. Spare hours = available - load.

## 5. Screens

- **Overview**: status cards (counts ignore filters), cascading filters (Status, Project type, PM, PD), project grid (#, ID, Project title,
  Project type, Status, PM, PD, Start date, End date; page sizes 5/10/25/50; add / edit / delete), Gantt timeline (see 5.1 rule 4).
- **Project**: pick status then project. Shows details and a Roles & Hours table: role hours, employee, FTE, hours on role, total on
  project, available hours, load. Assign / remove people per role; PM and PD are single-person dropdowns.
- **Employee**: pick employee and status (Ongoing, Incoming, Completed or Ongoing + Incoming) and a start month (default: current
  month). Card 1 lists their projects; card 2 is the 12-month heatmap (hours per project, total load, available, utilisation).
- **Team**: all active employees x 12 months from a chosen month, for Ongoing + Incoming (default) or one status; shows
  utilisation % or spare hours.
- **Input**: Employees (name, primary role, employment status, FTE with effective date), Personal holidays, Public holidays (by
  year), Roles, Project Types - Allocated Hours, Bulk Excel Import & Template.

### 5.1 UI conventions (regression guard - check every one after ANY UI change)

These exist because each was broken once. After changing UI, open all five tabs and confirm each point.

1. **Cards grow to fit their content; nothing scrolls inside a card.** `page_navbar(fillable = FALSE)` in `app.R`, plus the rule
   `.card, .bslib-card, .card-body { overflow: visible !important }` in `www/custom.css`. bslib cards otherwise clip their contents,
   which made every dropdown list scroll inside its small filter card. Only wide tables scroll, and only sideways (`.table-responsive`).
2. **Dropdown lists float above the page and show every option without an inner scrollbar** (`.selectize-dropdown` z-index 2000,
   list height capped at 70% of the screen, so only unusually long lists, such as the 37-month selector, scroll inside their own list).
3. **The navbar stays visible when scrolling** (`.navbar { position: sticky; top: 0 }`; needs rule 1's non-fillable page).
4. **Gantt chart = HTML/CSS timeline, never a plot image.** Month names run along the TOP; 12 months; 14rem label column; 44px rows;
   20px rounded bars coloured by status; labels 14px and month names 12px in the app font (Outfit); minimal grid; hover tooltip with
   name, dates and status; status legend underneath; no "today" line. The window starts at the earliest project start of the filtered
   projects (selectable via "Timeline starts"); projects outside it are counted in a note, never dropped silently.
5. **Card help = an info icon with the text on hover**, not paragraphs under the title. Buttons sit top right of their card, on one line.
6. **One vocabulary:** a label in the app, the Excel template header and the docs are the same words (e.g. "Project type", "Project title").
7. **Heatmaps start at the current month** by default and run 12 months; traffic-light colours are identical on the Employee and Team tabs.

## 6. Excel import

Sheets and headers are listed in `README.md`. Rules: the whole file is validated before anything is written; one transaction;
existing items updated by name (projects by ID, or title if ID blank); blank optional cells never overwrite; unknown names are
errors; a new employee's FTE applies from the beginning, an existing employee's changed FTE applies from the import day.

## 7. Performance

Pooled database connections; one quick check at start-up once the database exists; a shared reactive store so each table is read
once per change; the Project / Employee / Team tabs compute from that store without extra queries.

## 8. Hosting, cost and risks

- shinyapps.io free plan: monthly active-hours allowance; no application authentication.
- Supabase free plan: pauses after a week without activity; no automatic backups. The daily GitHub Action covers both.
- Row Level Security is enabled on all tables (the app connects directly, so it is unaffected).
- Credentials live in `.Renviron` (git-ignored) and in the deployed bundle; never in the repository.

## 9. Possible later work

Application login (needs a paid host plan or another host), per-assignment hour overrides, a settings screen for thresholds,
an Excel sheet for public holidays.
