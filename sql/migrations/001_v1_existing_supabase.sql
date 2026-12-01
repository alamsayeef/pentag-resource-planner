-- Run ONCE in the Supabase SQL editor on the EXISTING database, then redeploy the app straight away
-- (the old app version stops working once employees.fte is dropped). Runs as one transaction:
-- if anything fails, nothing changes. Fresh databases do not need this file.

BEGIN;

-- 1. Employee email is no longer used
ALTER TABLE employees DROP COLUMN IF EXISTS email;

-- 2. FTE history: a change applies from its effective date onwards, never backwards
CREATE TABLE IF NOT EXISTS employee_fte (
  employee_id INTEGER NOT NULL REFERENCES employees(id) ON DELETE CASCADE,
  effective_from TEXT NOT NULL,
  fte DOUBLE PRECISION NOT NULL,
  PRIMARY KEY (employee_id, effective_from)
);
INSERT INTO employee_fte (employee_id, effective_from, fte)
  SELECT e.id, '1900-01-01', e.fte FROM employees e
  WHERE NOT EXISTS (SELECT 1 FROM employee_fte f WHERE f.employee_id = e.id);
ALTER TABLE employees DROP COLUMN IF EXISTS fte;

-- 3. Names unique ignoring case (fails, and rolls everything back, if you already have clashing names)
CREATE UNIQUE INDEX IF NOT EXISTS roles_name_lower ON roles (lower(name));
CREATE UNIQUE INDEX IF NOT EXISTS employees_name_lower ON employees (lower(name));
CREATE UNIQUE INDEX IF NOT EXISTS project_types_name_lower ON project_types (lower(name));
CREATE UNIQUE INDEX IF NOT EXISTS projects_name_lower ON projects (lower(name));
CREATE UNIQUE INDEX IF NOT EXISTS projects_code_lower ON projects (lower(code));

-- 4. Row Level Security: blocks Supabase's public web API from these tables.
--    The app connects directly as the database owner, which is not affected.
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

COMMIT;
