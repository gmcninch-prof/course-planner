import CoursePlannerTests.Util
open Calendar Course Semester

/-!
A short made-up semester. `*` marks days with an exception:

           Mon   Tue   Wed   Thu   Fri
  week 1               1/14  1/15  1/16
  week 2   1/19* 1/20  1/21* 1/22  1/23
  week 3   1/26  1/27  1/28  1/29  1/30
  week 4   2/2   2/3   2/4   2/5   2/6
  week 5   2/9 (reading period)    2/11-2/12 (finals)

1/19 is a holiday, and 1/21 follows a Monday schedule.
-/

namespace Tests

def spec : SemSpec :=
  { semester    := { term := .spring, ay := 2025 }
  , semDates    := { start := "2026-01-14", stop := "2026-02-06" }
  , rpDates     := { start := "2026-02-09", stop := "2026-02-09" }
  , finalsDates := { start := "2026-02-11", stop := "2026-02-12" }
  , exceptions  :=
      [ .holiday "MLK" (.single "2026-01-19")
      , .altDow "Monday schedule" (.single "2026-01-21") .monday ] }

def course (components : List CourseComponent) : Course :=
  { semester := spec.semester, title := "Math1", sections := [], instructors := []
  , teachingAssts := [], description := "A course", components }

def morning : EventTime := .timeRange "10:30" "11:45"

def calendarFor (components : List CourseComponent) : Except String Pipeline.CourseCalendar :=
  Pipeline.courseCalendar (course components) [spec]

end Tests
