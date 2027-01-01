import CoursePlannerTests.Util
open Tests Calendar Course Semester

/-! Tests for decoding mlml text into calendar, semester and course types. -/

--------------------------------------------------------------------------------
-- calendar types

#guard decodesTo "[Mon Tue Wed Thu Fri Sat Sun]"
  [DOW.monday, .tuesday, .wednesday, .thursday, .friday, .saturday, .sunday]
#guard fails (parseAndDecode (α := DOW) "Monday")

#guard decodesTo "[Fall Spring]" [Term.fall, .spring]
#guard fails (parseAndDecode (α := Term) "Summer")

#guard decodesTo "Semester { ay = 2025 term = Fall }" ({ term := .fall, ay := 2025 } : Calendar.Semester)
#guard failsWith "missing field: ay" (parseAndDecode (α := Calendar.Semester) "Semester { term = Fall }")

#guard decodesTo "AllDay" EventTime.allDay
#guard decodesTo "PointInTime { time = \"23:59\" }" (EventTime.pointInTime "23:59")
#guard decodesTo "TimeRange { start = \"10:30\" stop = \"11:45\" }"
  (EventTime.timeRange "10:30" "11:45")
#guard failsWith "missing field: stop"
  (parseAndDecode (α := EventTime) "TimeRange { start = \"10:30\" }")

--------------------------------------------------------------------------------
-- semester exceptions

-- a date is either a string or a range
#guard decodesTo "Holiday { descr = \"MLK\" date = \"2026-01-19\" }"
  (Semester.Exception.holiday "MLK" (.single "2026-01-19"))
#guard decodesTo "NoClass { descr = \"break\" date = Range { start = \"2026-03-14\" stop = \"2026-03-22\" } }"
  (Semester.Exception.noClass "break" (.range { start := "2026-03-14", stop := "2026-03-22" }))

-- unknown fields are ignored
#guard decodesTo "Admin { type = \"x\" descr = \"add\" date = \"2026-01-21\" }"
  (Semester.Exception.admin "add" (.single "2026-01-21"))

#guard decodesTo "AltDow { descr = \"Mon schedule\" date = \"2026-01-21\" dow = Mon }"
  (Semester.Exception.altDow "Mon schedule" (.single "2026-01-21") .monday)
#guard failsWith "missing field: dow"
  (parseAndDecode (α := Semester.Exception) "AltDow { descr = \"x\" date = \"2026-01-21\" }")
#guard fails (parseAndDecode (α := Semester.Exception) "Holiday { descr = \"x\" date = 3 }")
#guard fails (parseAndDecode (α := Semester.Exception) "Vacation { descr = \"x\" date = \"2026-01-21\" }")

--------------------------------------------------------------------------------
-- schedules

#guard decodesTo "DowTufts { dow = Mon time = AllDay location = \"here\" }"
  (ScheduleDetails.dowTufts .monday .allDay "here")
#guard decodesTo "DowActual { dow = Mon time = AllDay location = \"here\" }"
  (ScheduleDetails.dowActual .monday .allDay "here")
#guard decodesTo "Date { date = \"2026-02-18\" time = AllDay location = \"here\" }"
  (ScheduleDetails.date "2026-02-18" .allDay "here")
#guard decodesTo "DateDue { date = \"2026-02-18\" deadline = AllDay }"
  (ScheduleDetails.dateDue "2026-02-18" .allDay)

-- `firstDue` is optional, but must be a date on the right weekday
#guard decodesTo "DowDue { dow = Fri deadline = AllDay }"
  (ScheduleDetails.dowDue .friday .allDay none)
#guard decodesTo "DowDue { dow = Fri deadline = AllDay firstDue = \"2026-01-23\" }"
  (ScheduleDetails.dowDue .friday .allDay (some "2026-01-23"))
#guard failsWith
  "DowDue: firstDue 2026-01-22 falls on Calendar.DOW.thursday, but dow is Calendar.DOW.friday"
  (parseAndDecode (α := ScheduleDetails)
    "DowDue { dow = Fri deadline = AllDay firstDue = \"2026-01-22\" }")
#guard fails (parseAndDecode (α := ScheduleDetails)
  "DowDue { dow = Fri deadline = AllDay firstDue = \"soon\" }")

-- likewise the anchor of an every-other-week schedule
#guard decodesTo
  "EveryOtherWeek { anchor = \"2026-01-23\" inner = DowDue { dow = Fri deadline = AllDay } }"
  (ScheduleDetails.everyOtherWeek "2026-01-23" (.due .friday .allDay))
#guard failsWith
  "everyOtherWeek: anchor 2026-01-22 falls on Calendar.DOW.thursday, but inner matches Calendar.DOW.friday"
  (parseAndDecode (α := ScheduleDetails)
    "EveryOtherWeek { anchor = \"2026-01-22\" inner = DowDue { dow = Fri deadline = AllDay } }")
#guard fails (parseAndDecode (α := ScheduleDetails)
  "EveryOtherWeek { anchor = \"soon\" inner = DowDue { dow = Fri deadline = AllDay } }")

-- only weekly patterns can be thinned to every other week
#guard fails (parseAndDecode (α := ScheduleDetails)
  "EveryOtherWeek { anchor = \"2026-01-23\" inner = DateDue { date = \"2026-01-23\" deadline = AllDay } }")

--------------------------------------------------------------------------------
-- malformed dates are errors, wherever they occur

def badDate (s : String) : String :=
  match checkDate s with
  | .ok _    => "no error"
  | .error e => e

#guard succeedsWith "2026-01-21" (checkDate "2026-01-21")
#guard (badDate "Jan 21").startsWith "couldn't parse date \"Jan 21\" (expected YYYY-MM-DD): "
#guard fails (checkDate "")
#guard fails (checkDate "2026-1-21")
#guard fails (checkDate "2026-13-01")
#guard fails (checkDate "2026-02-29")
#guard succeedsWith "2024-02-29" (checkDate "2024-02-29")  -- leap year

#guard failsWith s!"start: {badDate "Jan 21"}"
  (parseAndDecode (α := Calendar.DateRange) "Range { start = \"Jan 21\" stop = \"2026-01-22\" }")
#guard failsWith s!"stop: {badDate "Jan 22"}"
  (parseAndDecode (α := Calendar.DateRange) "Range { start = \"2026-01-21\" stop = \"Jan 22\" }")
#guard failsWith (badDate "Jan 21")
  (parseAndDecode (α := Semester.Exception) "Holiday { descr = \"x\" date = \"Jan 21\" }")
#guard failsWith s!"stop: {badDate "Jan 22"}"
  (parseAndDecode (α := Semester.Exception)
    "Holiday { descr = \"x\" date = Range { start = \"2026-01-21\" stop = \"Jan 22\" } }")
#guard failsWith s!"date: {badDate "Jan 21"}"
  (parseAndDecode (α := ScheduleDetails) "Date { date = \"Jan 21\" time = AllDay location = \"here\" }")
#guard failsWith s!"date: {badDate "Jan 21"}"
  (parseAndDecode (α := ScheduleDetails) "DateDue { date = \"Jan 21\" deadline = AllDay }")

--------------------------------------------------------------------------------
-- course components

#guard decodesTo "Appointment { kind = Lecture description = \"d\" sched = [] topics = [\"a\" \"b\"] }"
  (CourseComponent.appointment [] "d" ["a", "b"] .Lecture)
-- `topics` is optional
#guard decodesTo "Appointment { kind = OfficeHour {} description = \"d\" sched = [] }"
  (CourseComponent.appointment [] "d" [] .OfficeHours)
#guard decodesTo "Appointment { kind = Recitation { Instructor = \"TBD\" } description = \"d\" sched = [] }"
  (CourseComponent.appointment [] "d" [] (.Recitation "TBD"))
#guard decodesTo "Assignment { description = \"d\" sched = [] assignments = [\"a\"] }"
  (CourseComponent.assignment [] "d" ["a"])
#guard decodesTo "Exam { description = \"d\" sched = [] }" (CourseComponent.exam [] "d")
#guard decodesTo "Task { description = \"d\" sched = [] }" (CourseComponent.task [] "d")

-- `assignments` is required
#guard failsWith "missing field: assignments"
  (parseAndDecode (α := CourseComponent) "Assignment { description = \"d\" sched = [] }")

-- the topic for a sequence number, which counts from 1
def lecture : CourseComponent := .appointment [] "d" ["a", "b"] .Lecture
#guard lecture.topicForSeq 1 == some "a"
#guard lecture.topicForSeq 2 == some "b"
#guard lecture.topicForSeq 3 == none
#guard (CourseComponent.exam [] "d").topicForSeq 1 == none

--------------------------------------------------------------------------------
-- courses

-- `sections`, `teachingAssts` and `components` are optional
#guard decodesTo "
Course {
  semester = Semester { ay = 2025 term = Spring }
  title = \"Math1\"
  description = \"A course\"
  instructors = [\"Someone\"]
}"
  ({ semester := { term := .spring, ay := 2025 }, title := "Math1", sections := []
   , instructors := ["Someone"], teachingAssts := [], description := "A course"
   , components := [] } : Course)
#guard failsWith "missing field: semester"
  (parseAndDecode (α := Course) "Course { title = \"Math1\" }")
