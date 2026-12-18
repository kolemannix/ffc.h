.PHONY: test test_linkage example exhaustive fetch-supplemental-data supplemental_tests print_version_tag

# Detect linux and define _DEFAULT_SOURCE if so
UNAME_S := $(shell uname -s)
ifeq ($(UNAME_S),Linux)
    EXTRA_CFLAGS := -D_DEFAULT_SOURCE
endif

CLANG_FLAGS := -xc -Wall -Wextra -Wpedantic -O3 -g -std=c99 $(EXTRA_CFLAGS)

ffc.h: src/ffc.h src/common.h src/parse.h src/digit_comparison.h src/api.h src/bigint.h src/format.h amalgamate.py
	python3 amalgamate.py > ffc.h

out/example: ffc.h example.c | out
	clang -xc -Wall -Wformat -Wpedantic -std=c99 example.c -o out/example

example: out/example
	./out/example

out/print_version_tag: tools/print_version_tag.c src/api.h | out
	clang $(CLANG_FLAGS) -I. tools/print_version_tag.c -o out/print_version_tag

print_version_tag: out/print_version_tag
	./out/print_version_tag

out:
	mkdir -p out

out/test_runner: ffc.h test_src/test.c | out
	gcc -xc -Wall -Wextra -Wpedantic ffc.h -fsyntax-only
	clang $(CLANG_FLAGS) -I. -Itest_src test_src/test.c -o out/test_runner -lm

test: out/test_runner out/test_int_runner out/test_format_runner out/test_include_runner test_linkage
	./out/test_runner
	./out/test_int_runner
	./out/test_format_runner
	./out/test_include_runner

# Separate-TU link check of the force-inlined API, in C99/C++17 combinations,
# and a check that it is inlined in the FFC_IMPL TU.
test_linkage: ffc.h test_src/test_linkage.py
	python3 test_src/test_linkage.py

out/test_int_runner: ffc.h test_src/test_int.c | out
	clang $(CLANG_FLAGS) -I. -Itest_src test_src/test_int.c -o out/test_int_runner -lm

out/test_format_runner: ffc.h test_src/test_format.c | out
	clang $(CLANG_FLAGS) -I. -Itest_src test_src/test_format.c -o out/test_format_runner -lm

out/test_include_runner: ffc.h test_src/test_include.c | out
	clang $(CLANG_FLAGS) -I. -Itest_src test_src/test_include.c -o out/test_include_runner -lm


# Supplemental test stuff

SUPPLEMENTAL_TEST_FILES_DIR := out/supplemental_test_files
SUPPLEMENTAL_TEST_DATA_DIR := $(SUPPLEMENTAL_TEST_FILES_DIR)/data

fetch-supplemental-data: | out
	git clone --depth 1 https://github.com/fastfloat/supplemental_test_files.git $(SUPPLEMENTAL_TEST_FILES_DIR)

$(SUPPLEMENTAL_TEST_DATA_DIR):
	@test -d "$(SUPPLEMENTAL_TEST_DATA_DIR)" || { \
		echo "Missing supplemental test data at $(SUPPLEMENTAL_TEST_DATA_DIR)." >&2; \
		echo "Run 'make fetch-supplemental-data' first." >&2; \
		exit 1; \
	}

out/supplemental_tests: ffc.h test_src/supplemental_tests.c $(SUPPLEMENTAL_TEST_DATA_DIR) | out
	clang $(CLANG_FLAGS) -I. -Itest_src -DSUPPLEMENTAL_TEST_DATA_DIR=\"$(SUPPLEMENTAL_TEST_DATA_DIR)\" test_src/supplemental_tests.c -o out/supplemental_tests -lm

supplemental_tests: out/supplemental_tests
	./out/supplemental_tests


# Exhaustive stuff

exhaustive: out/test_exhaustive_runner
	./out/test_exhaustive_runner

out/test_exhaustive_runner: ffc.h test_src/test_exhaustive.c | out
	clang $(CLANG_FLAGS) -pthread -I. -Itest_src test_src/test_exhaustive.c -o out/test_exhaustive_runner -lm
