# PenTAG Resource Planner

Resource and capacity planning for PenTAG, University of Exeter: projects, employees, and who has the
bandwidth to take on more work. R Shiny app, data in Supabase (PostgreSQL), hosted on shinyapps.io.

See `SPEC.md` for the full specification and `CHANGELOG.md` for what changed.

## Tabs

- **Overview** - status cards, cascading filters, project grid (select a row, then Edit / Delete, or + Add project), Gantt timeline (months along the top, 12-month window you can move).
- **Project** - choose a status, then a project: details, who holds which role, hours and load. Assign people to roles here; set the PM and PD (one person each).
- **Employee** - one person's projects and a 12-month capacity heatmap. Choose Ongoing, Incoming, Completed, or **Ongoing + Incoming** together.
- **Team** - every active employee x 12 months, as utilisation % or spare hours. Use it to see who is overloaded and who can take new work.
- **Input** - employees (and FTE changes), personal holidays, public holidays, roles, hours per role per project type, and Excel import.

## Run it locally (Windows)

1. Install **R** (4.2 or newer) and **RStudio**.
2. Open `pentag-resource-planner.Rproj`.
3. Once only: `source("scripts/install_packages.R")`
4. Start: `shiny::runApp()`

With no database settings the app uses a local SQLite file (`data/pentag.sqlite`, created on first start).
Demo data: `source("data-raw/seed_demo.R")` on an empty database.

## Database: Supabase (PostgreSQL)

If `DB_HOST` is set the app uses PostgreSQL, otherwise SQLite. Put these in a git-ignored `.Renviron` file in the project folder
and restart R:

```
DB_HOST=...     DB_PORT=5432     DB_NAME=postgres
DB_USER=...     DB_PASSWORD=...  DB_SSLMODE=require
```

- Use Supabase's **Session pooler** (or direct) connection on port 5432. Not the Transaction pooler (6543): the driver's prepared statements do not work there.
- Pick the Supabase region nearest your users. Every query is a network round trip.
- Tables are created automatically on first start (`sql/postgres_schema.sql`); later start-ups do one quick check.
- **Existing database from before v1.0:** run `sql/migrations/001_v1_existing_supabase.sql` once in the Supabase SQL editor, then redeploy.
- **Bank holidays for 2028:** a database created before this was added does not have them. Run `sql/migrations/002_holidays_2028.sql` once in the Supabase SQL editor (safe to run again). Add the university closure days on the Input tab.
- The migration also switches on Row Level Security, which blocks Supabase's public web API from the tables. The app connects directly and is not affected.
  New databases get it from `sql/postgres_schema.sql`. **A database the app created before this was added has it off.** Check it in the Supabase SQL editor:
  `SELECT relname, relrowsecurity FROM pg_class WHERE relname IN ('roles','employees','projects');` (all should say `true`). If not, run once:

```sql
ALTER TABLE roles ENABLE ROW LEVEL SECURITY;
ALTER TABLE employees ENABLE ROW LEVEL SECURITY;
ALTER TABLE employee_fte ENABLE ROW LEVEL SECURITY;
ALTER TABLE employee_leave ENABLE ROW LEVEL SECURITY;
ALTER TABLE org_holidays ENABLE ROW LEVEL SECURITY;
ALTER TABLE project_types ENABLE ROW LEVEL SECURITY;
ALTER TABLE role_hours ENABLE ROW LEVEL SECURITY;
ALTER TABLE projects ENABLE ROW LEVEL SECURITY;
ALTER TABLE project_assignments ENABLE ROW LEVEL SECURITY;
ALTER TABLE app_config ENABLE ROW LEVEL SECURITY;
```

- Use the same database user (`DB_USER`) for the app and for the backup. It owns the tables, so Row Level Security does not apply to it. A different user would see no rows.

### Daily backup (and keep-alive)

`.github/workflows/backup.yml` runs every day at 04:00 UTC, exports every table to CSV and keeps the files for 30 days
(GitHub repo -> Actions -> the run -> Artifacts). Reading the database also stops Supabase's free plan pausing it.
One-off setup: GitHub repo -> Settings -> Secrets and variables -> Actions -> add `DB_HOST`, `DB_PORT`, `DB_NAME`, `DB_USER`, `DB_PASSWORD`.

To restore into an empty database:

1. Create the tables from `sql/postgres_schema.sql`. Do not start the app yet: on an empty database it adds default roles,
   holidays and settings, which would clash with the rows in the CSV files.
2. Load each CSV in this order with psql `\copy table from 'file.csv' csv header`:
   roles, employees, employee_fte, employee_leave, org_holidays, project_types, role_hours, projects, project_assignments, app_config.
3. Reset the ID counters. The CSV files carry their own ids, so the counters still start at 1 and the next row you add in the app
   would fail with a duplicate-key error. Run this once in psql after the last `\copy` (it is safe to run again):

```sql
SELECT setval(pg_get_serial_sequence('roles', 'id'),          COALESCE(MAX(id), 0) + 1, false) FROM roles;
SELECT setval(pg_get_serial_sequence('employees', 'id'),      COALESCE(MAX(id), 0) + 1, false) FROM employees;
SELECT setval(pg_get_serial_sequence('employee_leave', 'id'), COALESCE(MAX(id), 0) + 1, false) FROM employee_leave;
SELECT setval(pg_get_serial_sequence('org_holidays', 'id'),   COALESCE(MAX(id), 0) + 1, false) FROM org_holidays;
SELECT setval(pg_get_serial_sequence('project_types', 'id'),  COALESCE(MAX(id), 0) + 1, false) FROM project_types;
SELECT setval(pg_get_serial_sequence('projects', 'id'),       COALESCE(MAX(id), 0) + 1, false) FROM projects;
```

## Excel import

Input tab -> Bulk Excel Import & Template. One sheet per tab of the app; every header is the same word used in the app.

| Sheet | Columns |
|---|---|
| Employees | Employee, Primary role, Employment status, FTE |
| Personal holidays | Employee, Start date, End date |
| Roles | Role |
| Project types | Project type |
| Allocated hours | Project type, Role, Hours |
| Projects | ID, Project title, Project type, Status, PM, PD, Start date, End date |
| Project roles | Project (its ID or exact title), Role, Employee |

PM, PD and Employee cells hold people's **names**. The file is validated first: any problem and nothing is imported (you get the
rows to fix). Existing items are updated and new ones added; blank optional cells never wipe existing values.

## UI conventions

Cards grow to fit their content and never scroll internally; dropdown lists float over the page and show all options; the navbar
is sticky; the Gantt chart is an HTML timeline with months along the top. Full list and the reasons: `SPEC.md` section 5.1.
After any UI change, check all five tabs against that list.

## Planning rules

- Role hours come from the project type and are split equally between everyone holding the role. A lower FTE does **not** change them.
- PM and PD roles are held only by the project's PM / PD, who get those hours in full.
- A person's hours on a project are spread equally over their working days in the project window.
- Working days = Mon-Fri minus public/closure holidays minus the person's personal holidays.
- Available hours = 7.3 h x FTE x working days. FTE is kept as a history: a change applies from its date onwards, never backwards.
- Utilisation = load / available. Traffic light: green up to 80%, amber 81-100%, red over 100%. No available hours but work assigned is red.
- Heatmaps run 12 months from a chosen month (the current month by default).

## Folder tree

```
app.R                  entry point: packages, theme, navbar, shared data store, wires the tabs
R/
  utils.R              constants, formatting, inline HTML inputs
  db.R                 SQLite / Postgres connection (pooled), SQL translation, first-run set-up
  repo.R               ALL SQL: queries and writes, including the Excel import writer
  planning.R           pure business logic (working days, hour splitting, FTE over time, traffic lights)
  service.R            repo data + planning -> what each tab displays
  excel.R              Excel template builder and import validation
  mod_overview.R  mod_project.R  mod_employee.R  mod_team.R  mod_input.R    one module per tab
sql/                   schema.sql (SQLite), postgres_schema.sql, migrations/
data-raw/seed_demo.R   optional demo data (local SQLite)
scripts/               install_packages.R
tests/testthat/        unit tests
www/custom.css         styling
.github/workflows/     daily Supabase backup
```

Layers: **module (UI) -> service -> planning (pure) + repo -> db**. Modules never write SQL.
Write SQL once with `?` placeholders and `INSERT OR IGNORE`; `db_sql()` translates it for Postgres.
The shared store in `app.R` reads each table once per change and every tab reuses it.

## Tests

`testthat::test_dir("tests/testthat")`

## Known limits

- No login: shinyapps.io offers application authentication only on paid plans. The link is the only protection.
- The free shinyapps.io plan has a monthly active-hours allowance.
- Only active employees appear in dropdowns and on the Team tab; inactive people still count in projects they are assigned to.