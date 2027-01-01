import CoursePlannerTests.Fixture
open Tests Calendar Course Output OrgOutput

/-! Tests for the markdown and org reports. -/

--------------------------------------------------------------------------------
-- formatting

#guard formatDate (date "2026-01-05") == "01/05"
#guard formatDate (date "2026-12-31") == "12/31"
#guard formatOrgDate (date "2026-01-05") == "2026-01-05"

#guard formatOrgTimestamp (date "2026-01-14") .wednesday morning == "<2026-01-14 Wed 10:30-11:45>"
#guard formatOrgTimestamp (date "2026-01-14") .wednesday (.pointInTime "23:59") ==
  "<2026-01-14 Wed 23:59>"
#guard formatOrgTimestamp (date "2026-01-14") .wednesday .allDay == "<2026-01-14 Wed>"

#guard entryLabel (.event morning "" .Lecture "" [] (some 3) none) == "Lecture 3"
#guard entryLabel (.event morning "" .OfficeHour "" [] none none) == "Office Hours"
#guard entryLabel (.deadline .allDay "" [] (some 2) none) == "Assignment 2"
#guard entryLabel (.deadline .allDay "" [] none none) == "Assignment"

--------------------------------------------------------------------------------
-- whole reports, for a course with one entry of each kind

def components : List CourseComponent :=
  [ .appointment [.dowTufts .monday morning "JCC 140"] "lecture" ["limits"] .Lecture
  , .assignment [.dateDue "2026-01-23" (.pointInTime "23:59")] "homework" []
  , .exam [.date "2026-02-02" morning "JCC 140"] "midterm"
  , .task [.date "2026-01-27" .allDay ""] "write exam" ]

def output (f : Pipeline.CourseCalendar → String) : String :=
  match calendarFor components with
  | .ok cc   => f cc
  | .error e => s!"error: {e}"

def table (title : String) (rows : List String) : String :=
  "\n".intercalate <|
    [ s!"# Math1 - {title} - AY2025-2026--Spring"
    , ""
    , "| Date | DOW | Desc | Week | Details |"
    , "| --- | --- | --- | --- | --- |" ] ++ rows

-- 1/21 has a Monday schedule, but is shown as the Wednesday that it is
#guard output (report · "Calendar" allEntries) == table "Calendar"
  [ "| 01/19 | Mon | Univ | 2 | **No classes** *MLK* |"
  , "| 01/21 | Wed | Lecture 1 | 2 | 10:30-11:45 JCC 140 - limits |"
  , "| 01/21 | Wed | Univ | 2 | *Monday schedule* |"
  , "| 01/23 | Fri | Assignment 1 | 2 | 23:59 homework |"
  , "| 01/26 | Mon | Lecture 2 | 3 | 10:30-11:45 JCC 140 - lecture |"
  , "| 01/27 | Tue | Task | 3 | write exam |"
  , "| 02/02 | Mon | Exam | 4 | 10:30-11:45 JCC 140 - midterm |" ]

#guard output (report · "Lectures" lectureEntries) == table "Lectures"
  [ "| 01/19 | Mon | Univ | 2 | **No classes** *MLK* |"
  , "| 01/21 | Wed | Lecture 1 | 2 | 10:30-11:45 JCC 140 - limits |"
  , "| 01/26 | Mon | Lecture 2 | 3 | 10:30-11:45 JCC 140 - lecture |"
  , "| 02/02 | Mon | Exam | 4 | 10:30-11:45 JCC 140 - midterm |" ]

#guard output (report · "Assignments" assignmentEntries) == table "Assignments"
  ["| 01/23 | Fri | Assignment 1 | 2 | 23:59 homework |"]

-- university entries are left out of the org file
#guard output courseCalendarToOrg == "* Math1
:PROPERTIES:
:CATEGORY: Math1
:END:

** Math1: limits
   <2026-01-21 Wed 10:30-11:45>
   JCC 140
   Lecture 1
   limits
** Math1: Assignment 1
   <2026-01-23 Fri 23:59>
   homework
** Math1: lecture
   <2026-01-26 Mon 10:30-11:45>
   JCC 140
   Lecture 2
   lecture
** Math1: write exam
   <2026-01-27 Tue>
** Math1: midterm
   <2026-02-02 Mon 10:30-11:45>
   JCC 140
   Exam
   midterm"

#guard output orgFileName == "Math1--AY2025-2026--Spring.org"
