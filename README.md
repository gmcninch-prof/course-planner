# course-planner

A Lean 4 tool for generating course calendar reports from structured course
and semester specifications written in `mlml`, a simple configuration language.

## Overview

`course-planner` takes a course specification file and a directory of semester
specification files, builds a structured academic calendar, and emits reports
in both Markdown and org-mode formats.

The pipeline:
1. Parse course and semester specs from `mlml` files
2. Build a skeleton calendar from semester date ranges
3. Apply university-wide exceptions (holidays, alternate schedules, admin dates)
4. Annotate calendar days with course events (lectures, exams, assignments, meetings)
5. Emit reports

## Usage

```bash
course-planner <conf-file.mlml> <output-dir> <org-output-dir> <semester-dir>
```

Semester spec files are read from `<semester-dir>`

Markdown reports written to `<output-dir>`:
- `calendar.md` — full course calendar
- `lectures.md` — lectures and exams only
- `assignments.md` — assignment deadlines only

Org reports written to `<org-output-dir>`:
- `<Course>--<AY>--<Term>.org` — emacs org-mode calendar info

An example course spec and semester specs are in `examples/`. To generate its
reports in `output/`, run `make check-examples`. With `pandoc` installed,
`make example-md` also tidies the Markdown, and `make example-html` and
`make example-pdf` convert it.

The lecture report looks like this:

| Date | DOW | Desc | Week | Details |
| --- | --- | --- | --- | --- |
| 01/14 | Wed | Lecture 1 | 1 | 10:30-11:45 JCC 140 - 13.1: Limits; 13.2: partial derivatives |
| 01/19 | Mon | Univ | 2 | **No classes** *MLK Holiday* |

and the org report like this:

```org
** Math136: 13.1: Limits; 13.2: partial derivatives
   <2026-01-14 Wed 10:30-11:45>
   JCC 140
   Lecture 1
   13.1: Limits; 13.2: partial derivatives
```

## Tests

`lake test` runs the unit tests in `CoursePlannerTests/`. They are checked at
compile time, so a failing test is a build error.

`make test` runs the unit tests and then `make check-examples`, which runs the
program on the example specs. CI does the same.

## Per-course Makefile

Each course/seminar/advisee directory should have a thin `Makefile` that sets
a few variables and includes the shared recipes in
[`course.mk`](./course.mk). A ready-to-copy template is provided at
[`course-makefile.sample`](./course-makefile.sample) in this repo. Copy it to
your directory, rename it `Makefile`, and adjust the variables at the top to
match your setup.

The sample looks like this:

```makefile
COURSE_FILE  = math136-spring26.mlml
OUTPUT_DIR   = course-pages
MD_FILES     = $(OUTPUT_DIR)/calendar.md $(OUTPUT_DIR)/lectures.md $(OUTPUT_DIR)/assignments.md
REPORT_TYPES = calendar,lectures,assignments,org

# SEMESTER_DIR and ORG_DIR default to $(HOME)/prof-univ/semester-specs and
# $(HOME)/org respectively (see course.mk); override here if needed.

include $(HOME)/.local/bin/course.mk
```

`REPORT_TYPES` is the comma-separated list passed as the tool's final
argument (see `Main.lean`); it should match whatever `MD_FILES` names plus
`org` if you want the org-mode calendar written. `course.mk` provides the
`reports`, `html`, `pdf`, and `all` targets, along with the `pandoc`
post-processing steps — a per-directory Makefile shouldn't need to redefine
any of that.

`make install` copies `course.mk` to `$(HOME)/.local/bin` alongside the
`course-planner` binary, so per-directory Makefiles include the installed
copy rather than reaching into this source checkout.

## Dependencies

- [Lean 4](https://leanprover.github.io/)
- [MLML](https://github.com/gmcninch-prof/mlml) — configuration language and codec
- [Std4](https://github.com/leanprover/std4) — for `Std.Time` date handling
- [Markdown](https://github.com/predictable-machines/lean4-markdown)
  (or [here](https://github.com/gmcninch-prof/lean4-markdown) —
  Markdown generation library
- `pandoc` — for prettifying and converting output

