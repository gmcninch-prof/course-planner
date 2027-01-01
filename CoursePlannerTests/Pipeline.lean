import CoursePlannerTests.Fixture
open Tests Calendar Course Semester Pipeline

/-! Tests for building the calendar; see `Fixture.lean` for the semester. -/

--------------------------------------------------------------------------------
-- the skeleton calendar

def skeleton : List AcademicDay := (semesterDates spec).toOption.getD []

#guard skeleton.length == 24 + 1 + 2
#guard skeleton.head? == some
  { date := date "2026-01-14", tuftsDow := .wednesday, univOpen := true
  , status := .inTerm, entries := [], week := 1 }
#guard (skeleton.filter (·.status == .readingPeriod)).map (·.date) == [date "2026-02-09"]
#guard (skeleton.filter (·.status == .inFinals)).map (·.date) ==
  [date "2026-02-11", date "2026-02-12"]
#guard skeleton.getLast?.map (·.week) == some 5

#guard fails (semesterDates { spec with semDates := { start := "soon", stop := "2026-02-06" } })

--------------------------------------------------------------------------------
-- exceptions

def openDay : AcademicDay := makeDay (date "2026-01-14") .inTerm (date "2026-01-21")

#guard applyException (.holiday "H" (.single "2026-01-21")) openDay ==
  { openDay with univOpen := false, entries := [.noClass "H"] }
#guard applyException (.noClass "N" (.single "2026-01-21")) openDay ==
  { openDay with univOpen := false, entries := [.noClass "N"] }
#guard applyException (.admin "A" (.single "2026-01-21")) openDay ==
  { openDay with entries := [.admin "A"] }
#guard applyException (.altDow "M" (.single "2026-01-21") .monday) openDay ==
  { openDay with tuftsDow := .monday, entries := [.admin "M"] }

-- other days are unchanged
#guard applyException (.holiday "H" (.single "2026-01-22")) openDay == openDay

-- ranges include both ends
#guard matchDate (.range { start := "2026-01-20", stop := "2026-01-21" }) openDay
#guard matchDate (.range { start := "2026-01-21", stop := "2026-01-22" }) openDay
#guard !matchDate (.range { start := "2026-01-22", stop := "2026-01-23" }) openDay

--------------------------------------------------------------------------------
-- which days a schedule matches

/-- The dates in the semester matching `sd`, once exceptions are applied. -/
def matching (sd : ScheduleDetails) : List String :=
  (applyExceptions spec.exceptions skeleton).filter (matchesSchedule sd)
    |>.map (OrgOutput.formatOrgDate ·.date)

-- `dowTufts` follows the university's schedule, and `dowActual` the real weekday
#guard matching (.dowTufts .monday .allDay "") ==
  ["2026-01-19", "2026-01-21", "2026-01-26", "2026-02-02", "2026-02-09"]
#guard matching (.dowActual .monday .allDay "") ==
  ["2026-01-19", "2026-01-26", "2026-02-02", "2026-02-09"]
#guard matching (.dowTufts .wednesday .allDay "") ==
  ["2026-01-14", "2026-01-28", "2026-02-04", "2026-02-11"]
#guard matching (.dowActual .wednesday .allDay "") ==
  ["2026-01-14", "2026-01-21", "2026-01-28", "2026-02-04", "2026-02-11"]

#guard matching (.dowDue .friday .allDay none) ==
  ["2026-01-16", "2026-01-23", "2026-01-30", "2026-02-06"]
#guard matching (.dowDue .friday .allDay (some "2026-01-23")) ==
  ["2026-01-23", "2026-01-30", "2026-02-06"]

#guard matching (.date "2026-01-28" .allDay "") == ["2026-01-28"]
#guard matching (.dateDue "2026-01-28" .allDay) == ["2026-01-28"]
#guard matching (.date "2026-07-01" .allDay "") == []

-- every other week, starting from the anchor
#guard matching (.everyOtherWeek "2026-01-16" (.due .friday .allDay)) ==
  ["2026-01-16", "2026-01-30"]
#guard matching (.everyOtherWeek "2026-01-23" (.due .friday .allDay)) ==
  ["2026-01-23", "2026-02-06"]
#guard matching (.everyOtherWeek "2026-01-28" (.actual .wednesday .allDay "")) ==
  ["2026-01-28", "2026-02-11"]

--------------------------------------------------------------------------------
-- course components

/-- The date, sequence number and description of each course entry. -/
def courseEntries (components : List CourseComponent) :
    Except String (List (String × Option Nat × String)) := do
  let cc ← calendarFor components
  return cc.days.flatMap fun day => day.entries.filterMap fun e =>
    let d := OrgOutput.formatOrgDate day.date
    match e with
    | .event _ _ _ desc _ seq _  => some (d, seq, desc)
    | .deadline _ desc _ seq _   => some (d, seq, desc)
    | .task desc _               => some (d, none, desc)
    | _                          => none

def monWed : List ScheduleDetails :=
  [.dowTufts .monday morning "JCC", .dowTufts .wednesday morning "JCC"]

def lectures (topics : List String) : CourseComponent :=
  .appointment monWed "lecture" topics .Lecture

def exam (d : String) : CourseComponent := .exam [.date d morning "JCC"] "midterm"

-- Lectures are numbered and take their topics in order, then fall back to the
-- description. There are none on the holiday, or outside of term.
#guard succeedsWith
  [ ("2026-01-14", some 1, "a")
  , ("2026-01-21", some 2, "b")
  , ("2026-01-26", some 3, "c")
  , ("2026-01-28", some 4, "lecture")
  , ("2026-02-02", some 5, "lecture")
  , ("2026-02-04", some 6, "lecture") ]
  (courseEntries [lectures ["a", "b", "c"]])

-- an exam replaces that day's lecture, using up its number and topic ...
#guard succeedsWith
  [ ("2026-01-14", some 1, "a")
  , ("2026-01-21", some 2, "b")
  , ("2026-01-26", none,   "midterm")
  , ("2026-01-28", some 4, "d")
  , ("2026-02-02", some 5, "lecture")
  , ("2026-02-04", some 6, "lecture") ]
  (courseEntries [lectures ["a", "b", "c", "d"], exam "2026-01-26"])

-- ... but not on a day when there was no lecture
#guard succeedsWith
  [ ("2026-01-14", some 1, "lecture")
  , ("2026-01-21", some 2, "lecture")
  , ("2026-01-26", some 3, "lecture")
  , ("2026-01-27", none,   "midterm")
  , ("2026-01-28", some 4, "lecture")
  , ("2026-02-02", some 5, "lecture")
  , ("2026-02-04", some 6, "lecture") ]
  (courseEntries [lectures [], exam "2026-01-27"])

-- an exam can be in finals, but not on a holiday
#guard succeedsWith [("2026-02-11", none, "midterm")] (courseEntries [exam "2026-02-11"])
#guard succeedsWith [] (courseEntries [exam "2026-01-19"])

-- assignments are numbered, and are still due on the day of an exam
def homework : CourseComponent :=
  .assignment [.dowDue .friday (.pointInTime "23:59") (some "2026-01-23")] "homework" ["hw a"]

#guard succeedsWith
  [ ("2026-01-23", some 1, "hw a")
  , ("2026-01-30", some 2, "homework")
  , ("2026-02-06", some 3, "homework") ]
  (courseEntries [homework])
#guard succeedsWith
  [ ("2026-01-23", some 1, "hw a")
  , ("2026-01-23", none,   "midterm")
  , ("2026-01-30", some 2, "homework")
  , ("2026-02-06", some 3, "homework") ]
  (courseEntries [homework, exam "2026-01-23"])

-- office hours and tasks are not numbered
#guard succeedsWith
  [("2026-01-15", none, "oh"), ("2026-01-22", none, "oh"),
   ("2026-01-29", none, "oh"), ("2026-02-05", none, "oh")]
  (courseEntries [.appointment [.dowTufts .thursday morning "JCC"] "oh" [] .OfficeHours])

-- a task does not suppress a lecture, and can fall outside of term
#guard succeedsWith
  [("2026-01-14", none, "meet"), ("2026-01-14", some 1, "a")]
  ((courseEntries [lectures ["a"], .task [.date "2026-01-14" .allDay ""] "meet"]).map (·.take 2))
#guard succeedsWith [("2026-02-09", none, "meet")]
  (courseEntries [.task [.date "2026-02-09" .allDay ""] "meet"])

-- the semester has to be one of those given
#guard failsWith "No semester spec found for AY2025-2026--Spring"
  ((courseCalendar (course []) []).map fun _ => ())
#guard fails ((courseCalendar { course [] with semester := { term := .fall, ay := 2025 } } [spec]).map fun _ => ())
