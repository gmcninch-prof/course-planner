import CoursePlannerTests.Util
open Tests CoursePlanner.Utils

/-! Tests for the date helpers. 2026-01-14 is a Wednesday. -/

#guard Calendar.actualDow (date "2026-01-14") == .wednesday
#guard Calendar.actualDow (date "2026-01-18") == .sunday

-- the Monday on or before a date
#guard prevMonday (date "2026-01-12") == date "2026-01-12"
#guard prevMonday (date "2026-01-14") == date "2026-01-12"
#guard prevMonday (date "2026-01-18") == date "2026-01-12"
#guard prevMonday (date "2026-01-01") == date "2025-12-29"

-- weeks are numbered from 1 and change on Mondays
#guard weekSince (date "2026-01-14") (date "2026-01-14") == 1
#guard weekSince (date "2026-01-14") (date "2026-01-18") == 1
#guard weekSince (date "2026-01-14") (date "2026-01-19") == 2
#guard weekSince (date "2026-01-14") (date "2026-04-27") == 16

-- ranges include both ends
#guard dateRange (date "2026-01-14") (date "2026-01-14") == [date "2026-01-14"]
#guard dateRange (date "2026-01-30") (date "2026-02-02") ==
  [date "2026-01-30", date "2026-01-31", date "2026-02-01", date "2026-02-02"]
#guard (dateRange (date "2024-02-28") (date "2024-03-01")).length == 3  -- leap year
#guard (dateRange (date "2026-02-28") (date "2026-03-01")).length == 2

-- current behavior: a backwards range is just its first day
#guard dateRange (date "2026-01-14") (date "2026-01-10") == [date "2026-01-14"]
