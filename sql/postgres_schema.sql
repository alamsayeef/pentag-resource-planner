-- PenTAG Resource Planner schema (PostgreSQL / Supabase). Dates are stored as ISO text: YYYY-MM-DD.
-- Statements are separated by semicolons. Do not put semicolons inside comments.
-- Names are unique ignoring upper/lower case, so imports and dropdowns never meet two "John Smith"s.

CREATE TABLE IF NOT EXISTS roles (
  id SERIAL PRIMARY KEY,
  name TEXT NOT NULL,
  system_key TEXT UNIQUE,
  is_active INTEGER NOT NULL DEFAULT 1
);
CREATE UNIQUE INDEX IF NOT EXISTS roles_name_lower ON roles (lower(name));

CREATE TABLE IF NOT EXISTS employees (
  id SERIAL PRIMARY KEY,
  name TEXT NOT NULL,
  is_active INTEGER NOT NULL DEFAULT 1,
  primary_role_id INTEGER REFERENCES roles(id) ON DELETE SET NULL
);
CREATE UNIQUE INDEX IF NOT EXISTS employees_name_lower ON employees (lower(name));

CREATE TABLE IF NOT EXISTS employee_fte (
  employee_id INTEGER NOT NULL REFERENCES employees(id) ON DELETE CASCADE,
  effective_from TEXT NOT NULL,
  fte DOUBLE PRECISION NOT NULL,
  PRIMARY KEY (employee_id, effective_from)
);

CREATE TABLE IF NOT EXISTS employee_leave (
  id SERIAL PRIMARY KEY,
  employee_id INTEGER NOT NULL REFERENCES employees(id) ON DELETE CASCADE,
  start_date TEXT NOT NULL,
  end_date TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS org_holidays (
  id SERIAL PRIMARY KEY,
  name TEXT NOT NULL,
  date TEXT NOT NULL UNIQUE,
  holiday_type TEXT NOT NULL DEFAULT 'Bank Holiday'
);

CREATE TABLE IF NOT EXISTS project_types (
  id SERIAL PRIMARY KEY,
  name TEXT NOT NULL
);
CREATE UNIQUE INDEX IF NOT EXISTS project_types_name_lower ON project_types (lower(name));

CREATE TABLE IF NOT EXISTS role_hours (
  project_type_id INTEGER NOT NULL REFERENCES project_types(id) ON DELETE CASCADE,
  role_id INTEGER NOT NULL REFERENCES roles(id) ON DELETE CASCADE,
  hours DOUBLE PRECISION NOT NULL DEFAULT 50,
  PRIMARY KEY (project_type_id, role_id)
);

CREATE TABLE IF NOT EXISTS projects (
  id SERIAL PRIMARY KEY,
  code TEXT,
  name TEXT NOT NULL,
  project_type_id INTEGER REFERENCES project_types(id) ON DELETE SET NULL,
  status TEXT NOT NULL DEFAULT 'Incoming',
  start_date TEXT NOT NULL,
  end_date TEXT NOT NULL,
  pm_id INTEGER REFERENCES employees(id) ON DELETE SET NULL,
  pd_id INTEGER REFERENCES employees(id) ON DELETE SET NULL
);
CREATE UNIQUE INDEX IF NOT EXISTS projects_name_lower ON projects (lower(name));
CREATE UNIQUE INDEX IF NOT EXISTS projects_code_lower ON projects (lower(code));

CREATE TABLE IF NOT EXISTS project_assignments (
  project_id INTEGER NOT NULL REFERENCES projects(id) ON DELETE CASCADE,
  employee_id INTEGER NOT NULL REFERENCES employees(id) ON DELETE CASCADE,
  role_id INTEGER NOT NULL REFERENCES roles(id) ON DELETE CASCADE,
  PRIMARY KEY (project_id, employee_id, role_id)
);

CREATE TABLE IF NOT EXISTS app_config (
  key TEXT PRIMARY KEY,
  value TEXT NOT NULL
);

-- Row Level Security: blocks Supabase's public web API (anon and authenticated keys) from these tables.
-- The app connects as the table owner, which is not affected. Safe to run more than once.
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