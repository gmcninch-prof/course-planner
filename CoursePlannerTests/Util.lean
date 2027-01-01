import CoursePlanner
import MLML.Pipeline

/-! Equality instances and helpers shared by the tests. -/

open Calendar Course Semester

deriving instance BEq for Calendar.DateRange, ExceptDate, Semester.Exception, SemSpec
deriving instance BEq for DowPattern, ScheduleDetails, AppointmentType, CourseComponent, Course
deriving instance BEq for CalEntry, AcademicDay

namespace Tests

/-- The date written "YYYY-MM-DD". -/
def date (s : String) : Std.Time.PlainDate :=
  match Std.Time.PlainDate.parse s with
  | .ok d    => d
  | .error e => panic! s!"bad date {s} in a test: {e}"

def succeedsWith [BEq α] (expected : α) : Except String α → Bool
  | .ok a    => a == expected
  | .error _ => false

def failsWith (msg : String) : Except String α → Bool
  | .ok _    => false
  | .error e => e == msg

def fails : Except String α → Bool
  | .ok _    => false
  | .error _ => true

/-- The mlml text `s` decodes to `expected`. -/
def decodesTo [Codec.Decode α] [BEq α] (s : String) (expected : α) : Bool :=
  succeedsWith expected (parseAndDecode s)

end Tests
