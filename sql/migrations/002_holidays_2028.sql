-- Run ONCE in the Supabase SQL editor on an EXISTING database (new databases already get these dates).
-- Adds the England and Wales bank holidays for 2028. Safe to run again: dates already there are skipped.
-- University closure days are not included: add them on the Input tab (Public holidays).
INSERT INTO org_holidays (name, date, holiday_type) VALUES
  ('New Year''s Day (substitute)', '2028-01-03', 'Bank Holiday'),
  ('Good Friday', '2028-04-14', 'Bank Holiday'),
  ('Easter Monday', '2028-04-17', 'Bank Holiday'),
  ('Early May Bank Holiday', '2028-05-01', 'Bank Holiday'),
  ('Spring Bank Holiday', '2028-05-29', 'Bank Holiday'),
  ('Summer Bank Holiday', '2028-08-28', 'Bank Holiday'),
  ('Christmas Day', '2028-12-25', 'Bank Holiday'),
  ('Boxing Day', '2028-12-26', 'Bank Holiday')
ON CONFLICT (date) DO NOTHING;
