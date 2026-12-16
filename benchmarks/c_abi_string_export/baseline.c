#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_string_export.tl. Every argument word and
 * every byte of a string is one decimal digit; a result lists them in order. */

typedef struct {
  const char *ptr;
  int64_t len;
} String;

typedef struct {
  int64_t a, b, c;
} Wide;

typedef String Tail(int64_t, double, String, Wide, int64_t);

extern int64_t tl_string_export_first(String, int64_t, double);
extern int64_t tl_string_export_fourth(int64_t, double, int64_t, String, String, int64_t);
extern int64_t tl_string_export_sixth(int64_t, int64_t, int64_t, int64_t, int64_t, String, int64_t, double);
extern String tl_string_export_make(int64_t, int64_t);
extern Tail tl_string_export_tail;

static int64_t digits(int64_t seed, String s) {
  for (int64_t i = 0; i < s.len; i++) seed = seed * 10 + (s.ptr[i] - '0');
  return seed;
}

static String text(const char *ptr, int64_t len) {
  String s = {ptr, len};
  return s;
}

/* 0, or the number of the first call of an export that went wrong. `tail` is
 * the address of tl_string_export_tail. */
int64_t tl_string_export_calls(Tail *tail) {
  Wide wide = {1, 2, 3};
  String s = text("56789", 5);
  if (tl_string_export_first(s, 4, 3.0) != 5678943) return 1;
  if (tl_string_export_fourth(1, 2.0, 3, s, text("12", 2), 4) != 12356789124) return 2;
  if (tl_string_export_sixth(1, 2, 3, 4, 5, s, 6, 7.0) != 123455678967) return 3;
  if (digits(0, tl_string_export_make(3, 4)) != 3456) return 4;
  if (digits(0, tl_string_export_tail(2, 1.0, s, wide, 6)) != 789) return 5;
  if (tail != tl_string_export_tail) return 6;
  if (digits(0, tail(3, 1.0, s, wide, 6)) != 89) return 7;
  /* The struct a callee gets is its own copy. */
  if (digits(0, s) != 56789) return 8;
  return 0;
}

/* The callee owns its argument, so writing to it must not reach the caller. */
int64_t tl_string_export_write(int64_t a, String s, String t, int64_t b) {
  int64_t result = digits(digits(a, s), t) * 10 + b;
  s = text("", 0);
  *(volatile int64_t *)&t.len = s.len;
  return result;
}

String tl_string_export_skip(String s, int64_t count) {
  return text(s.ptr + count, s.len - count);
}
