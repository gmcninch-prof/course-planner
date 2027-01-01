-- Root of the unit tests; run with `lake test`.
--
-- The tests are `#guard` commands, so they are checked at compile time:
-- a failing test is a build error at the offending line.

import CoursePlannerTests.DateUtils
import CoursePlannerTests.Decode
import CoursePlannerTests.Pipeline
import CoursePlannerTests.Output
