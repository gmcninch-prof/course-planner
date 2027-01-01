LAKE_BINARY = course_planner
INSTALLED_NAME = course-planner

BUILD_DIR = .lake/build/bin
INSTALL_DIR = $(HOME)/.local/bin

OUTPUT_DIR = output

TEST_DATA         = examples/math136-spring26.mlml
TEST_SEMESTER_DIR = examples/semester-specs


.PHONY: all build install clean reports test unit-tests check-examples example-md example-html example-pdf

all: build # test

build:
	lake build

install: build
	cp $(BUILD_DIR)/$(LAKE_BINARY) $(INSTALL_DIR)/$(INSTALLED_NAME)
	cp course.mk $(INSTALL_DIR)/course.mk

$(OUTPUT_DIR):
	mkdir -p $(OUTPUT_DIR)

# reports: $(OUTPUT_DIR)
# 	$(INSTALL_DIR)/$(BINARY) $(COURSE_FILE) $(OUTPUT_DIR)

clean:
	lake clean
	rm -f $(addprefix $(OUTPUT_DIR)/*.,md html pdf org)

update:
	lake update


#--------------------------------------------------------------------------------
# testing...

# the same checks as CI
test: unit-tests check-examples

unit-tests:
	lake test

# parses the example course spec and runs it through the pipeline --
# catches drift between examples/*.mlml and the current decoders/schema
# (course_planner now exits non-zero on a Course/Pipeline error, so this
# fails loudly rather than silently printing and continuing)
# reports are written to $(OUTPUT_DIR), which git ignores
check-examples: | $(OUTPUT_DIR)
	lake exe course_planner $(TEST_DATA) $(OUTPUT_DIR) $(OUTPUT_DIR) $(TEST_SEMESTER_DIR)

#--------------------------------------------------------------------------------
# format the example reports; these need pandoc

example-md: check-examples
	for f in $(OUTPUT_DIR)/*.md; do pandoc -f markdown-smart -t gfm -o $$f $$f; done

example-html: example-md
	for f in $(OUTPUT_DIR)/*.md; do \
	    pandoc -f markdown-smart -t html5 -o $${f%.md}.html $$f; \
	done

example-pdf: example-md
	for f in $(OUTPUT_DIR)/*.md; do \
	    pandoc -f markdown-smart -t pdf -o $${f%.md}.pdf $$f; \
	done
