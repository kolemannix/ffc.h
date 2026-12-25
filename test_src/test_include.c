/* Include-pattern test: ffc.h must be usable as a plain header first and as the
 * implementation later in the same translation unit, and any further include
 * must be a no-op. See https://github.com/kolemannix/ffc.h/issues/34
 *
 * Do not define FFC_IMPL on the command line for this file: the first include
 * has to be declarations-only. */
#ifdef FFC_IMPL
#error "test_include.c must be compiled without FFC_IMPL defined"
#endif

/* 1. Declarations only, twice, as if reached through other headers. */
#include "ffc.h"
#include "ffc.h"

#ifdef FFC_IMPL_INCLUDED
#error "including ffc.h without FFC_IMPL must not include the implementation"
#endif

/* The version must work in preprocessor expressions as well as C code. */
#if (FFC_VERSION >> 16) != FFC_VERSION_YEAR || \
    ((FFC_VERSION >> 8) & 0xff) != FFC_VERSION_MONTH || \
    (FFC_VERSION & 0xff) != FFC_VERSION_BUILD
#error "FFC_VERSION does not encode year, month and build"
#endif

/* Uses the API before the implementation has been seen. */
static double parse_before_impl(const char *start, const char *end, ffc_result *result) {
  double out = 0;
  *result = ffc_from_chars_double(start, end, &out);
  return out;
}

/* 2. Declarations again, plus the implementation. */
#define FFC_IMPL
#include "ffc.h"

#ifndef FFC_IMPL_INCLUDED
#error "including ffc.h with FFC_IMPL must include the implementation"
#endif

/* 3. FFC_IMPL is still defined; this must not redefine anything. */
#include "ffc.h"

#include <stdio.h>
#include <string.h>

#define CHECK(cond) do { \
  if (!(cond)) { \
    printf("FAILED %s:%d: %s\n", __FILE__, __LINE__, #cond); \
    return 1; \
  } \
} while (0)

int main(void) {
  char version[32];
  snprintf(version, sizeof version, "%02d.%02d.%02d",
           FFC_VERSION_YEAR, FFC_VERSION_MONTH, FFC_VERSION_BUILD);
  CHECK(strcmp(FFC_VERSION_STRING, version) == 0);

  const char input[] = "1.25";
  const char *end = input + 4;

  ffc_result result;
  double d = parse_before_impl(input, end, &result);
  CHECK(result.outcome == FFC_OUTCOME_OK);
  CHECK(result.ptr == end);
  CHECK(d == 1.25);

  d = 0;
  result = ffc_from_chars_double(input, end, &d);
  CHECK(result.outcome == FFC_OUTCOME_OK);
  CHECK(result.ptr == end);
  CHECK(d == 1.25);

  float f = 0;
  result = ffc_from_chars_float(input, end, &f);
  CHECK(result.outcome == FFC_OUTCOME_OK);
  CHECK(result.ptr == end);
  CHECK(f == 1.25f);

  int64_t i = 0;
  result = ffc_parse_i64(3, "-42", 10, &i);
  CHECK(result.outcome == FFC_OUTCOME_OK);
  CHECK(i == -42);

  printf("include tests: all checks passed\n");
  return 0;
}
