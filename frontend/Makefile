# You can set these variables from the command line.
SPHINXOPTS         =
SPHINXBUILD        = sphinx-build
SPHINXPROJ         = learnadacorecom
SPHINXCONF         = sphinx
BUILDDIR           = dist
SRC_TEST_DIR       = $(BUILDDIR)/test_output
TEST_LAMBDA       ?= 0
CODE_EXAMPLE_CHECK_JOBS ?= 4
TEST_LOCAL_DRIVER  = PYTHONPATH="$$PYTHONPATH:sphinx" python3 tests/compile_blocks.py \
                     --keep_files -B $(SRC_TEST_DIR) --jobs $(CODE_EXAMPLE_CHECK_JOBS)
TEST_OPTIONS      ?=
TEST_LAMBDA_DRIVER = PYTHONPATH="$$PYTHONPATH:sphinx" python3 tests/execute_rst_code_blocks.py --halt-on-failure

ifeq ($(strip $(TEST_LAMBDA)),1)
TEST_DRIVER 	:= $(TEST_LAMBDA_DRIVER)
else
TEST_DRIVER 	:= $(TEST_LOCAL_DRIVER)
endif

MKFILE_PATH  	:= $(abspath $(lastword $(MAKEFILE_LIST)))
MKFILE_DIR   	:= $(dir $(MKFILE_PATH))

BUILD_MANIFEST 	:= $(MKFILE_DIR)/build-manifest.json

CONTENT_DIR   	= $(MKFILE_DIR)/../content

# Optional: limit the local/dev Sphinx build to a single content unit.
# conf.py reads SPHINX_UNIT and adds all other unit directories to
# exclude_patterns, so only the target unit's RST files are processed.
# The source root stays content/ and the output paths are unchanged.
# Usage: make local UNIT=courses/intro-to-ada
UNIT ?=

# Validate UNIT immediately at parse time so a typo fails loudly before
# Sphinx is invoked.  Every valid unit has a conf.ini at its root.
ifneq ($(UNIT),)
ifeq ($(wildcard $(CONTENT_DIR)/$(UNIT)/conf.ini),)
$(error UNIT="$(UNIT)": not found or missing conf.ini under $(CONTENT_DIR). Check for typos.)
endif
endif

TEST_CONTENT    = tests/rst
TEST_BUILDDIR   = tests/html
TEST_EXAMPLE_DIR = $(abspath $(TEST_BUILDDIR)/examples)

HIDDEN_BOOKS 	?= $(CONTENT_DIR)/hidden.txt
HIDDEN_CONTENTS	?= $(CONTENT_DIR)/hidden_contents.txt

WEBSOCKET_URL_PROD     ?= wss://backend.learn.adacore.com
export CODE_SERVER_URL := wss://sandbox.backend.learn.adacore.com

COMPLETE_SITE_BOOK = learning-ada



help:                                                                          ## Show this help.
	@awk 'BEGIN {FS = ":.*##"; printf "\nUsage:\n  make \033[36m\033[0m\n"}             \
		/^[a-zA-Z_-]+:.*?##/ { printf "  \033[36m%-60s\033[0m %s\n", $$1, $$2 }     \
		/^##@/ { printf "\n\033[1m%s\033[0m\n", substr($$0, 5) }                    \
		' $(MAKEFILE_LIST)


# Resolve hidden files, wildcard matches and directory prefixes once for
# both the course checks and the source archive.
hidden_content_entries := $(if $(strip $(HIDDEN_CONTENTS)),$(file <$(HIDDEN_CONTENTS)))
hidden_paths := $(patsubst %/,%,$(foreach entry,$(hidden_content_entries),$(wildcard $(CONTENT_DIR)/$(entry))))
hidden_patterns := $(hidden_paths) $(addsuffix /%,$(hidden_paths))

course_chapter_dir = $(CONTENT_DIR)/courses/$(1)/$(if $(filter advanced-ada,$(1)),parts,chapters)
course_chapters = $(wildcard $(call course_chapter_dir,$(1))/$(if $(filter advanced-ada,$(1)),*/*.rst,*.rst))
course_rst_files = $(filter-out $(hidden_patterns),$(call course_chapters,$(1)))
RST_FILES = $(call course_rst_files,$(COURSE))

define test_content
	$(eval COURSE := $(patsubst test_content_courses_%,%,$@))
	$(if $(wildcard $(call course_chapter_dir,$(COURSE))/.),,$(error Missing chapters directory for $(COURSE)))
	@$(call retire_course_chapters,$(COURSE))
	@$(if $(strip $(RST_FILES)),$(TEST_DRIVER) $(TEST_OPTIONS) $(if $(filter 1,$(strip $(TEST_LAMBDA))),,--max-columns $(1)) $(RST_FILES),echo "No visible chapters in $(COURSE).")
	@echo ""
endef

##@ Test source-code examples of individual courses
test_content_courses_intro-to-ada:                                             ## Test course: Intro to Ada.
	@echo "===== INTRO TO ADA ====="
	$(eval MAX_SRC_COLUMNS := 50)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_intro-to-spark:                                           ## Test course: Intro to SPARK.
	@echo "===== INTRO TO SPARK ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_intro-to-embedded-sys-prog:                               ## Test course: Intro to Embedded System Programming.
	@echo "===== INTRO TO EMBEDDED SYS PROG ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_advanced-ada:                                             ## Test course: Advanced Ada.
	@echo "===== ADVANCED ADA ====="
	$(eval MAX_SRC_COLUMNS := 50)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_advanced-spark:                                           ## Test course: Advanced SPARK.
	@echo "===== ADVANCED SPARK ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_ada-in-practice:                                          ## Test course: Ada In Practice.
	@echo "===== ADA IN PRACTICE ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_whats-new-in-ada-2022:                                    ## Test course: What's New in Ada 2022.
	@echo "===== WHAT'S NEW IN ADA 2022 ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_SPARK_for_the_MISRA_C_Developer:                          ## Test course: SPARK for the MISRA-C Developer.
	@echo "===== SPARK FOR MISRA C DEV ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_Ada_For_The_CPP_Java_Developer:                           ## Test course: Ada for the C++/Java Developer.
	@echo "===== ADA FOR THE CPP JAVA DEV ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_Ada_For_The_Embedded_C_Developer:                         ## Test course: Ada for the Embedded C Developer.
	@echo "===== ADA FOR THE EMBEDDED C DEV ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

test_content_courses_GNAT_Toolchain_Intro:                                     ## Test course: Intro to the GNAT Toolchain.
	@echo "===== GNAT TOOLCHAIN INTRO ====="
	$(eval MAX_SRC_COLUMNS := 80)
	$(call test_content,$(MAX_SRC_COLUMNS))

##@ Test source-code examples of various courses
test_content_courses:                                                          ## Test all published courses.
example_courses := intro-to-ada intro-to-spark intro-to-embedded-sys-prog \
	advanced-ada advanced-spark ada-in-practice whats-new-in-ada-2022 SPARK_for_the_MISRA_C_Developer \
	Ada_For_The_CPP_Java_Developer Ada_For_The_Embedded_C_Developer GNAT_Toolchain_Intro
hidden_books := $(if $(strip $(HIDDEN_BOOKS)),$(file <$(HIDDEN_BOOKS)))
hidden_book_dirs := $(abspath $(foreach book,$(hidden_books),$(wildcard $(CONTENT_DIR)/$(book))))
hidden_courses := $(patsubst $(abspath $(CONTENT_DIR))/courses/%,%,$(hidden_book_dirs))
published_courses = $(filter-out $(hidden_courses),$(example_courses))

retire_chapters = python3 tests/retire_missing_chapters.py \
	--build-dir "$(SRC_TEST_DIR)" --courses-dir "$(CONTENT_DIR)/courses" \
	$(if $(strip $(HIDDEN_CONTENTS)),--hidden-contents "$(HIDDEN_CONTENTS)",--include-hidden)

# argparse accepts both --option=value and abbreviated option names.
test_option_names := $(foreach opt,$(filter --%,$(TEST_OPTIONS)),\
	$(firstword $(subst =, ,$(opt))))
partial_course_options := $(filter $(addsuffix %,$(test_option_names)),\
	--code-block-at --changed-files --since-commit)
skip_chapter_cleanup := $(strip \
	$(filter 1,$(TEST_LAMBDA)) \
	$(filter-out file,$(origin RST_FILES)) \
	$(partial_course_options))

ifndef skip_chapter_cleanup
retire_course_chapters = $(retire_chapters) --chapter-dir "$(call course_chapter_dir,$(1))"
endif

# A full local build with the default course list shares one cleanup.
skip_shared_cleanup := $(strip $(skip_chapter_cleanup) $(filter-out file,$(origin example_courses)))
shared_cleanup_goals := $(if $(skip_shared_cleanup),,$(MAKECMDGOALS))
ifneq ($(filter test_all_content,$(shared_cleanup_goals)),)
course_checks := $(addprefix test_content_courses_,$(example_courses))
$(course_checks): private retire_course_chapters :=
$(course_checks): | retire_missing_chapters

.PHONY: retire_missing_chapters
retire_missing_chapters:
	@$(retire_chapters) --all-courses $(foreach c,$(example_courses),--chapter-dir "$(call course_chapter_dir,$(c))")
endif

test_content_courses: $(addprefix test_content_courses_,$(published_courses))
	@echo ""

# A changed visibility file must take effect even if all examples are cached.
published_rst_files = $(foreach c,$(published_courses),$(call course_rst_files,$(c)))

test_content: test_content_courses                                             ## Test all published courses and create source-code zip file.
	@python3 tests/archive_examples.py "$(SRC_TEST_DIR)" "$(BUILDDIR)/zip/$(COMPLETE_SITE_BOOK)_code.zip" $(published_rst_files)

test_hidden_content:                                                           ## Test all hidden courses.
test_hidden_content: $(addprefix test_content_courses_,$(filter $(hidden_courses),$(example_courses)))
	@echo ""

test_all_content: test_content test_hidden_content                             ## Test all (published and hidden) courses.
	@echo ""

##@ General tests
test_engine: webpack-production                                                ## Test the engine.
	@echo "===== ENGINE TEST ====="
	@$(SPHINXBUILD) -M html $(CONTENT_DIR) \
	"$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"
	@echo ""

PARSER_PIPELINE_SRC := python/rst_code_example_pipeline/src/rst_code_example_pipeline

test_parser:                                                                   ## Test the parser.
	@coverage run --source=sphinx,$(PARSER_PIPELINE_SRC) \
		-m unittest discover --start-directory sphinx
	@coverage report --fail-under=90 --precision=2 -m sphinx/widget/*.py sphinx/footnote_checks.py \
		$(PARSER_PIPELINE_SRC)/chop.py $(PARSER_PIPELINE_SRC)/resource.py

# Parser discovery skips tests/pdf because it has no __init__.py. The books
# workflow runs this module explicitly with the PDF tools installed.
test_pdf_example_references:                                                   ## Verify saved example references in a compiled PDF (epub VM).
	@cd sphinx && python -m unittest -v tests.pdf.test_pdf_example_references

test_rst_pipeline:                                                             ## Test the rst_code_example_pipeline package (epub VM).
	@cd python/rst_code_example_pipeline && pytest

test_compile_blocks:                                                          ## Test the example-checking wrapper with real tools.
	@python -m pytest tests/test_compile_blocks.py

test_rst_pipeline_smoke:                                                       ## Toolchain-free smoke test; does NOT validate the package.
	@cd python/rst_code_example_pipeline && pytest -m "not toolchain" --no-cov

##@ Build website
publish:                                                                       ## [DEPRECATED] Publish contents to the learn website.
	@echo "Publishing current branch to learn..."
	@if [ ! -d learn-html-pages ] ;\
        then \
                git clone -b gh-pages git@github.com:AdaCore/learn-html-pages.git; \
        fi && \
	( cd learn-html-pages && \
	  git checkout gh-pages && git pull && \
	  rm -rf * && \
	  git checkout CNAME ) && \
        cp -R $(BUILDDIR)/html/. learn-html-pages/ && \
		cp -R $(BUILDDIR)/pdf_books learn-html-pages/ && \
        ( cd learn-html-pages && \
          git add -A && git commit -m "Regenerate" && git push origin gh-pages ) && \
        rm -rf learn-html-pages

# Development target, rebuilds the site, with it pointing to the local
# code server.
# This should only be called from `pnpm run dev`
local:
	@SPHINX_CONF_INI="$(SPHINX_CONF_INI)" \
	  SPHINX_UNIT="$(UNIT)" \
	  SRC_TEST_DIR="$(SRC_TEST_DIR)" \
	  $(SPHINXBUILD) -M html $(CONTENT_DIR) \
	  "$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"

webpack-production:
	pnpm run production

webpack-sandbox:
	pnpm run sandbox

sphinx-production:
	SPHINX_CONF_INI="$(SPHINX_CONF_INI)" \
	SRC_TEST_DIR="$(SRC_TEST_DIR)" \
	HIDDEN_BOOKS="$(HIDDEN_BOOKS)" \
	HIDDEN_CONTENTS="$(HIDDEN_CONTENTS)" \
	CODE_SERVER_URL="$(WEBSOCKET_URL_PROD)" \
	GEN_LEARN_SITE=yes \
	$(SPHINXBUILD) -M html $(CONTENT_DIR) \
        "$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"

sphinx-sandbox:
	SPHINX_CONF_INI="$(SPHINX_CONF_INI)" \
	SRC_TEST_DIR="$(SRC_TEST_DIR)" \
	HIDDEN_BOOKS="$(HIDDEN_BOOKS)" \
	HIDDEN_CONTENTS="$(HIDDEN_CONTENTS)" \
	$(SPHINXBUILD) -M html $(CONTENT_DIR) \
        "$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"

# Build the site pointing to 'cloudchecker.learn.r53.adacore.com'
site:                                                                          ## Build the learn website.
site: cleanall test_content webpack-production sphinx-production all_books complete_site_books
	@echo Building $@

site-sandbox:                                                                  ## Build the learn-sandbox website.
site-sandbox: cleanall test_content webpack-sandbox sphinx-sandbox all_books complete_site_books
	@echo Building $@

site-testing: cleantest                                                        ## Build a testing version of the learn website.
	extract-code --build-dir "$(TEST_EXAMPLE_DIR)" "$(TEST_CONTENT)/code_block_info.rst"
	check-code --build-dir "$(TEST_EXAMPLE_DIR)"
	FRONTEND_TESTING=true SRC_TEST_DIR="$(TEST_EXAMPLE_DIR)" \
        $(SPHINXBUILD) -M html $(TEST_CONTENT) \
        "$(TEST_BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"

BOOKS = $(wildcard $(CONTENT_DIR)/courses/*/.) $(wildcard $(CONTENT_DIR)/labs/*/.)  $(wildcard $(CONTENT_DIR)/booklets/*/.)

PDF_BOOKS_DIR := $(BUILDDIR)/pdf_books

lowercase_word = $(shell echo $(1) | tr '[:upper:]' '[:lower:]')

define build_book_preps_pdf
	$(eval SPHINX_DIR := $(1))
	@mkdir -p $(PDF_BOOKS_DIR)/$(SPHINX_DIR)
	@mkdir -p $(BUILDDIR)/latex
endef

define build_book_preps_epub
	$(eval SPHINX_DIR := $(1))
	@mkdir -p $(EPUB_BOOKS_DIR)/$(SPHINX_DIR)
	@rm   -rf $(BUILDDIR)/epub
	@mkdir -p $(BUILDDIR)/epub/_static
endef

define build_book_generic
	$(eval TARGET_NAME := $(1))
	$(eval TARGET_TYPE := $(2))
	$(eval TARGET_TYPE_LC := $(call lowercase_word,$(TARGET_TYPE)))
	$(eval SPHINX_CONTENT_DIR := $(3))
	$(eval SPHINX_CONF_INI := $(shell [ -f ${SPHINX_CONTENT_DIR}/conf.ini ] && echo ${SPHINX_CONTENT_DIR}/conf.ini))
	$(if $(findstring PDF,$(TARGET_TYPE)),$(eval SPHINX_TARGET_TYPE := latexpdf))
	$(if $(findstring PDF,$(TARGET_TYPE)),$(eval SPHINX_OUTPUT := latex/learnadacorecom.pdf))
	$(if $(findstring EPUB,$(TARGET_TYPE)),$(eval SPHINX_TARGET_TYPE := epub))
	$(if $(findstring EPUB,$(TARGET_TYPE)),$(eval SPHINX_OUTPUT := epub/learnadacorecom.epub))
	@export SPHINX_CONF_INI="$(SPHINX_CONF_INI)"; \
	  export SRC_TEST_DIR="$(SRC_TEST_DIR)"; \
	  export HIDDEN_BOOKS="$(HIDDEN_BOOKS)"; \
	  export HIDDEN_CONTENTS="$(HIDDEN_CONTENTS)"; \
	GEN_LEARN_SITE=yes $(SPHINXBUILD) -M $(SPHINX_TARGET_TYPE) $(SPHINX_CONTENT_DIR) \
	   "$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"
	@mv $(BUILDDIR)/$(SPHINX_OUTPUT) $@
endef

define build_book
	$(eval TARGET_NAME := $(1))
	$(eval TARGET_TYPE := $(2))
	$(eval TARGET_TYPE_LC := $(call lowercase_word,$(TARGET_TYPE)))
	$(eval SPHINX_DIR := $(shell basename $(shell dirname $(TARGET_NAME))))
	$(eval SPHINX_BOOK := $(shell basename $@ .$(TARGET_TYPE_LC)))
	$(eval SPHINX_CONTENT_DIR := $(CONTENT_DIR)/$(SPHINX_DIR)/$(SPHINX_BOOK))
	$(call build_book_preps_$(TARGET_TYPE_LC),$(SPHINX_DIR))
	$(call build_book_generic,$(TARGET_NAME),$(TARGET_TYPE),$(SPHINX_CONTENT_DIR))
endef

define build_complete_book_preps_pdf
	@mkdir -p $(PDF_BOOKS_DIR)
	@mkdir -p $(BUILDDIR)/latex
endef

define build_complete_book_preps_epub
	@mkdir -p $(EPUB_BOOKS_DIR)
	@rm   -rf $(BUILDDIR)/epub
	@mkdir -p $(BUILDDIR)/epub/_static
endef

define build_complete_book
	$(eval TARGET_NAME := $(1))
	$(eval TARGET_TYPE := $(2))
	$(eval TARGET_TYPE_LC := $(call lowercase_word,$(TARGET_TYPE)))
	@rm -rf "$(BUILDDIR)/doctrees"
	$(eval SPHINX_CONTENT_DIR := $(CONTENT_DIR))
	$(call build_complete_book_preps_$(TARGET_TYPE_LC))
	$(call build_book_generic,$(TARGET_NAME),$(TARGET_TYPE),$(SPHINX_CONTENT_DIR))
endef

%.pdf:
	@echo Building $@ PDF
	$(call build_book,$@,PDF)

$(PDF_BOOKS_DIR)/$(COMPLETE_SITE_BOOK).pdf:
	@echo Building $@ PDF
	$(call build_complete_book,$@,PDF)

generate_book_list = \
	$(foreach book_dir, $(BOOKS), \
		$(eval TARGET_TYPE := $(1)) \
		$(eval TARGET_TYPE_LC := $(call lowercase_word,$(TARGET_TYPE))) \
		$(eval SPHINX_DIR := $(shell basename $(shell dirname $(shell dirname ${book_dir})))) \
		$(eval SPHINX_BOOK := $(shell basename $(shell dirname ${book_dir}))) \
		$(eval SPHINX_BOOK_FULL := $(SPHINX_BOOK).$(TARGET_TYPE_LC)) \
		$(eval HIDDEN_BOOKS_FOUND := $(or $(and $(wildcard $(HIDDEN_BOOKS)),1),0)) \
		$(if $(findstring 1,$(HIDDEN_BOOKS_FOUND)), \
			$(eval HIDDEN_BOOK := $(shell grep -c $(SPHINX_DIR)/$(SPHINX_BOOK) $(HIDDEN_BOOKS))), \
			$(eval HIDDEN_BOOK := 0)) \
		$(if $(findstring 0,$(HIDDEN_BOOK)),$(eval $(TARGET_TYPE)_BOOKS += $($(TARGET_TYPE)_BOOKS_DIR)/$(SPHINX_DIR)/$(SPHINX_BOOK_FULL))) \
	)

##@ Generate e-books
# Generate list: PDF_BOOKS
$(call generate_book_list,PDF)

pdf_books: $(PDF_BOOKS)                                                        ## Build all PDF books.
	@echo $@ completed.

EPUB_BOOKS_DIR := $(BUILDDIR)/epub_books

%.epub:
	@echo Building $@ EPUB
	$(call build_book,$@,EPUB)

$(EPUB_BOOKS_DIR)/$(COMPLETE_SITE_BOOK).epub:
	@echo Building $@ PDF
	$(call build_complete_book,$@,EPUB)

# Generate list: EPUB_BOOKS
$(call generate_book_list,EPUB)

epub_books: $(EPUB_BOOKS)                                                      ## Build all EPUB books.
	@echo $@ completed.

complete_site_books:                                                           ## Build single e-books (PDF/EPUB) with the complete website.
complete_site_books: 	$(PDF_BOOKS_DIR)/$(COMPLETE_SITE_BOOK).pdf \
			$(EPUB_BOOKS_DIR)/$(COMPLETE_SITE_BOOK).epub
	@echo $@ completed.

all_books: pdf_books epub_books                                                ## Build all e-books (PDF/EPUB formats).
	@echo $@ completed.

##@ Clean-ups
cleanall:                                                                      ## Delete all local website publishing data.
	@rm -rf "$(BUILDDIR)"
	@rm -f $(BUILD_MANIFEST)

cleantest:                                                                     ## Delete all test data.
	@rm -rf "$(TEST_BUILDDIR)"


# Catch-all target: route all unknown targets to Sphinx using the new
# "make mode" option.  $(O) is meant as a shortcut for $(SPHINXOPTS).
%: Makefile
	@export SPHINX_CONF_INI="$(SPHINX_CONF_INI)"; \
	  export SRC_TEST_DIR="$(SRC_TEST_DIR)"; \
	  export HIDDEN_BOOKS="$(HIDDEN_BOOKS)"; \
	  export HIDDEN_CONTENTS="$(HIDDEN_CONTENTS)"; \
	  export SPHINX_LOCAL_BUILD=true; \
	$(SPHINXBUILD) -M $@ $(CONTENT_DIR) \
	"$(BUILDDIR)" $(SPHINXOPTS) $(O) -v -c "$(SPHINXCONF)"

.PHONY: Makefile help test_content test_engine test_pdf_example_references \
	pdf_books epub_books $(BOOKS)
