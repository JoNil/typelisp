/* A TypeLisp String in an extern signature is this struct by value. */
#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

typedef struct {
  const char *ptr;
  int64_t len;
} String;

/* The bytes as a decimal number: "123" gives 123. The length is the only end. */
static int64_t number(String s) {
  int64_t n = 0;
  for (int64_t i = 0; i < s.len; i++)
    n = n * 10 + (s.ptr[i] - '0');
  return n;
}

/* A String after 0 to 6 integers, with an integer and a double after it. The
   result names every argument by its decimal place. */
int64_t tl_cabi_string_0(String s, int64_t y, double z) {
  return number(s) * 100 + y * 10 + (int64_t)z;
}
int64_t tl_cabi_string_1(int64_t a, String s, int64_t y, double z) {
  return a * 1000000 + tl_cabi_string_0(s, y, z);
}
int64_t tl_cabi_string_2(int64_t a, int64_t b, String s, int64_t y, double z) {
  return a * 10000000 + tl_cabi_string_1(b, s, y, z);
}
int64_t tl_cabi_string_3(int64_t a, int64_t b, int64_t c, String s, int64_t y,
                         double z) {
  return a * 100000000 + tl_cabi_string_2(b, c, s, y, z);
}
int64_t tl_cabi_string_4(int64_t a, int64_t b, int64_t c, int64_t d, String s,
                         int64_t y, double z) {
  return a * 1000000000 + tl_cabi_string_3(b, c, d, s, y, z);
}
int64_t tl_cabi_string_5(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                         String s, int64_t y, double z) {
  return a * 10000000000 + tl_cabi_string_4(b, c, d, e, s, y, z);
}
int64_t tl_cabi_string_6(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                         int64_t f, String s, int64_t y, double z) {
  return a * 100000000000 + tl_cabi_string_5(b, c, d, e, f, s, y, z);
}

/* Floats use their own registers: the String and `e` still fit. */
int64_t tl_cabi_string_floats(double a, int64_t b, double c, int64_t d,
                              String s, int64_t e) {
  return ((int64_t)(a * 2.0) * 1000 + b * 100 + (int64_t)(c * 2.0) * 10 + d) *
             10000 +
         number(s) * 10 + e;
}

/* The first String fits in registers; the second does not, and `e` takes the
   register it left. */
int64_t tl_cabi_string_two(int64_t a, int64_t b, int64_t c, String s, String t,
                           int64_t e) {
  return (a * 100 + b * 10 + c) * 10000000 + number(s) * 10000 +
         number(t) * 10 + e;
}

static const char digits[] = "123456789";

String tl_cabi_string_make(int64_t from, int64_t len) {
  String out = {digits + from, len};
  return out;
}

String tl_cabi_string_tail(String s, int64_t from) {
  String out = {s.ptr + from, s.len - from};
  return out;
}
