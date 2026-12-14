#include <stdarg.h>
#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_global_float_args.tl. Each digit of a
 * result is one argument or field, in order. */

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Words24;

typedef struct {
  double a;
  double b;
} Floats16;

typedef struct {
  double a;
  int64_t b;
  double c;
} Mixed24;

typedef struct {
  double a;
} Float8;

typedef struct {
  float a;
  float b;
} Pair8;

double tl_cabi_extern_f64 = 6.0;
Float8 tl_cabi_extern_float8 = {6.0};
Pair8 tl_cabi_extern_pair8 = {6.0f, 7.0f};

int64_t tl_cabi_gf_f64(int64_t a, int64_t b, double c) {
  return a * 100 + b * 10 + (int64_t)c;
}

int64_t tl_cabi_gf_f32(int64_t a, float b, int64_t c) {
  return a * 100 + (int64_t)b * 10 + c;
}

int64_t tl_cabi_gf_mixed(int64_t a, int64_t b, int64_t c, double d, float e) {
  return (a * 100 + b * 10 + c) * 100 + (int64_t)d * 10 + (int64_t)e;
}

int64_t tl_cabi_gf_stack(double s, double z, Mixed24 m, double a, double b,
                         Floats16 d) {
  return (int64_t)(s * 1000000.0 + z * 100000.0 + m.a * 10000.0 + a * 1000.0 +
                   b * 100.0 + d.a * 10.0 + d.b);
}

static int64_t words_f64(Words24 w, double x) {
  return (w.a * 100 + w.b * 10 + w.c) * 10 + (int64_t)x;
}

static int64_t words_f32(Words24 w, float x) {
  return (w.a * 100 + w.b * 10 + w.c) * 10 + (int64_t)x;
}

static Words24 make_words(double x) {
  Words24 out = {(int64_t)x, (int64_t)(x * 2.0), (int64_t)(x * 3.0)};
  return out;
}

int64_t (*tl_cabi_gf_words_f64)(Words24, double) = words_f64;
int64_t (*tl_cabi_gf_words_f32)(Words24, float) = words_f32;
Words24 (*tl_cabi_gf_make_words)(double) = make_words;

/* Reads an integer, a double and an integer after `a`. */
int64_t tl_cabi_gf_variadic(int64_t a, ...) {
  va_list args;
  va_start(args, a);
  int64_t b = va_arg(args, int64_t);
  double c = va_arg(args, double);
  int64_t d = va_arg(args, int64_t);
  va_end(args);
  return (a * 100 + b * 10 + (int64_t)c) * 10 + d;
}
