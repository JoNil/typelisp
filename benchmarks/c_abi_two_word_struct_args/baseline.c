#include <stdarg.h>
#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_two_word_struct_args.tl. Every argument
 * word is one decimal digit, and a result lists the digits in order. */

typedef struct {
  int64_t a;
  int64_t b;
} Ints;

typedef struct {
  int64_t i;
  double f;
} IntFloat;

typedef struct {
  double f;
  int64_t i;
} FloatInt;

typedef struct {
  double a;
  double b;
} Floats;

typedef struct {
  int32_t a;
  int32_t b;
  int32_t c;
} Words12;

typedef struct {
  float a;
  float b;
  float c;
} Floats12;

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Words24;

static int64_t add(int64_t digits, double digit) {
  return digits * 10 + (int64_t)digit;
}

static int64_t fold(double a, double b, double c, double d, double e,
                    double f) {
  return add(add(add(add(add(add(0, a), b), c), d), e), f);
}

/* One integer register is left: `p` goes on the stack and `f` takes it. */
int64_t tl_cabi_two_ints(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                         Ints p, int64_t f) {
  return add(add(add(fold(a, b, c, d, e, p.a), p.b), f), 0);
}

int64_t (*tl_cabi_two_ints_ptr)(int64_t, int64_t, int64_t, int64_t, int64_t,
                                Ints, int64_t) = tl_cabi_two_ints;

/* No integer register is left: the double goes on the stack too. */
int64_t tl_cabi_two_mixed(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                          int64_t f, IntFloat x, double g) {
  return add(add(add(fold(a, b, c, d, e, f), x.i), x.f), g);
}

/* One vector register is left, then none. */
int64_t tl_cabi_two_floats(double a, double b, double c, double d, double e,
                           double f, double g, Floats x, double h, FloatInt y,
                           int64_t i) {
  return add(add(add(add(add(add(add(fold(a, b, c, d, e, f), g), x.a), x.b), h),
                     y.f),
                 y.i),
             i);
}

/* Several structs that do not fit, with scalars that do. */
int64_t tl_cabi_two_several(int64_t a, int64_t b, int64_t c, int64_t d,
                            int64_t e, Words12 x, double f, Ints y, int64_t g,
                            Floats12 z, int64_t h) {
  int64_t digits = fold(a, b, c, d, e, x.a);
  digits = add(add(add(digits, x.b), x.c), f);
  digits = add(add(add(digits, y.a), y.b), g);
  return add(add(add(add(digits, z.a), z.b), z.c), h);
}

/* The result takes the first integer register. */
Words24 tl_cabi_two_sret(int64_t a, int64_t b, int64_t c, int64_t d, Ints x,
                         int64_t e, IntFloat y) {
  Words24 out = {fold(0, 0, a, b, c, d), fold(0, 0, 0, x.a, x.b, e),
                 fold(0, 0, 0, 0, y.i, y.f)};
  return out;
}

/* The result comes back in two registers. */
Ints tl_cabi_two_pair(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                      Words12 x, Words24 y, int64_t f, Ints z) {
  Ints out = {add(add(fold(a, b, c, d, e, x.a), x.b), x.c),
              fold(y.a, y.b, y.c, f, z.a, z.b)};
  return out;
}

Ints (*tl_cabi_two_pair_ptr)(int64_t, int64_t, int64_t, int64_t, int64_t,
                             Words12, Words24, int64_t, Ints) = tl_cabi_two_pair;

/* The caller passes globals and literals, and one vector register is left. */
int64_t tl_cabi_two_globals(float a, double b, float c, double d, float e,
                            double f, float g, Floats12 x, double h, int64_t i) {
  return add(add(add(add(add(add(fold(a, b, c, d, e, f), g), x.a), x.b), x.c),
                 h),
             i);
}

/* A TypeLisp string is its address and length. Here it takes the last two
 * integer registers, so `x` goes on the stack. */
int64_t tl_cabi_two_string_mixed(int64_t a, int64_t b, int64_t c, int64_t d,
                                 const char *s, int64_t length, IntFloat x) {
  return add(add(fold(a, b, c, d, length, x.i), x.f), *s == 'h');
}

/* One integer register is left after the string, and `f` takes it. */
int64_t tl_cabi_two_string_ints(int64_t a, int64_t b, int64_t c,
                                const char *s, int64_t length, Ints x,
                                int64_t f) {
  return add(add(fold(a, b, c, length, x.a, x.b), f), *s == 'f');
}

/* Reads a Floats, `ints` integers, an IntFloat and a double after `ints`. The
 * Floats are the first vector registers, so %al must count them. */
int64_t tl_cabi_two_variadic(int64_t ints, ...) {
  va_list args;
  va_start(args, ints);
  Floats x = va_arg(args, Floats);
  int64_t digits = add(add(0, x.a), x.b);
  for (int64_t k = 0; k < ints; k++) digits = add(digits, (double)va_arg(args, int64_t));
  IntFloat y = va_arg(args, IntFloat);
  digits = add(add(digits, (double)y.i), y.f);
  digits = add(digits, va_arg(args, double));
  va_end(args);
  return digits;
}

/* Defined in the TypeLisp program. */
int64_t tl_cabi_two_exported(int64_t a, int64_t b, int64_t c, int64_t d,
                             int64_t e, Ints x, IntFloat y, int64_t f);

/* Calls back with the words of its own arguments exchanged. */
int64_t tl_cabi_two_callback(int64_t a, int64_t b, int64_t c, int64_t d,
                             int64_t e, Ints x, IntFloat y, int64_t f) {
  Ints p = {x.b, x.a};
  IntFloat q = {(int64_t)y.f, (double)y.i};
  return tl_cabi_two_exported(e, d, c, b, a, p, q, f);
}
