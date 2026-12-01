# \# Changelog

# 

# The earlier React / Express version is kept in git under the tag `legacy-react-node` and is no longer maintained.

# 

# \## \[1.0.1] - 2026-11-30

# 

# UI fixes. Rules to keep them fixed are in `SPEC.md` section 5.1.

# 

# \### Fixed

# \- Dropdowns in the Overview, Project, Employee and Team filter cards no longer scroll inside a small card: cards now size to their

# &#x20; content on every tab (`page\_navbar(fillable = FALSE)` and non-clipping card CSS), and dropdown lists float above the page.

# 

# \### Changed

# \- Overview Gantt chart is back to the original HTML timeline style: month names along the top, rounded colour-coded bars, 14px labels,

# &#x20; Outfit font, minimal grid, legend underneath. It replaces the small base-graphics plot.

# \- Gantt window: 12 months from the earliest project start, now adjustable with "Timeline starts"; projects outside the window are

# &#x20; counted in a note instead of disappearing.

# 

# \## \[1.0.0] - 2026-11-27

# 

# First release of the consolidated R Shiny version.

# 

# \### Added

# \- \*\*Team tab\*\*: every active employee x 12 months, as utilisation % or spare hours.

# \- \*\*Employee tab\*\*: "Ongoing + Incoming" status choice; heatmap window now starts at the current month (selectable).

# \- \*\*FTE history\*\*: an FTE change applies from a chosen date onwards and never rewrites earlier months.

# \- \*\*Public holidays card\*\* (Input tab): add and remove bank holidays and closure days by year.

# \- \*\*Excel import\*\*: new sheets "Project roles" and "Personal holidays"; the whole file is validated first (nothing is imported on any

# &#x20; error); headers now match the app's labels; PM and PD are people's names.

# \- Daily Supabase backup and keep-alive (GitHub Action).

# \- Row Level Security enabled on all tables; names unique ignoring case.

# 

# \### Changed

# \- Overview grid header "Type" is now "Project type" (matches the rest of the app and the Excel template).

# \- Someone with no available hours but work assigned now shows red instead of grey "n/a".

# \- Inactive PMs / PDs / assignees stay visible (marked "(inactive)") instead of silently disappearing from dropdowns.

# \- An import never wipes existing values with blank cells; ID is kept when a project is matched by title.

# 

# \### Removed

# \- Employee email (app, schema, Excel template).

# \- All Node / React files.

# 

# \### Fixed

# \- Writes on Supabase: SQL now uses placeholders and syntax PostgreSQL accepts (translated in one place, `db.R`).

# \- `postgres\_schema.sql` comments (`#`) broke table creation, and `db\_init` hid the error; errors now stop start-up with a message.

# \- A mistyped status or a text date in an Excel import could crash the Gantt chart or planning screens.

# \- Roles and project types created by an import now get the 50-hour defaults.

# 

# \### Performance

# \- Connection pool; single-query start-up check; shared data store across tabs; no per-person queries on the Project tab; font loaded

# &#x20; in parallel with the page.

# 

