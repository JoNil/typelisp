#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_declared_args.tl. Every argument word is
 * one decimal digit, and a result lists the digits in order. A narrow integer
 * is a digit below its type's minimum or maximum, so that it is wrong unless
 * it is read with its own width. */

typedef struct {
  float f;
  int32_t i;
} Word;

typedef struct {
  int64_t i;
  double f;
} Mixed;

typedef struct {
  double a;
  double b;
} Floats;

typedef struct {
  int64_t a;
  double b;
  int64_t c;
} Big;

typedef struct {
  double d;
  float f;
} Tail;

static int64_t add(int64_t digits, double digit) {
  return digits * 10 + (int64_t)digit;
}

static int64_t big(int64_t digits, Big s) {
  return add(add(add(digits, (double)s.a), s.b), (double)s.c);
}

static int64_t mixed(int64_t digits, Mixed x) {
  return add(add(digits, (double)x.i), x.f);
}

/* Every register is free after the struct in memory. */
int64_t tl_cabi_declared_after(Big s, int64_t a, int64_t b, double c, float d,
                               int64_t e) {
  return add(add(add(add(add(big(0, s), a), b), c), d), e);
}

/* The structs lie among arguments that fill the integer registers. */
int64_t tl_cabi_declared_between(int64_t a, Big s, int64_t b, Big t, int64_t c,
                                 int64_t d, int64_t e, int64_t f, int64_t g,
                                 float h) {
  int64_t digits = big(add(big(a, s), b), t);
  return add(add(add(add(add(add(digits, c), d), e), f), g), h);
}

/* The two-word struct takes the last integer register. */
int64_t tl_cabi_declared_last(int64_t a, int64_t b, int64_t c, int64_t d,
                              int64_t e, Mixed x, float f, int64_t g, Word y) {
  int64_t digits = mixed(add(add(add(add(a, b), c), d), e), x);
  return add(add(add(add(digits, f), g), y.f), y.i);
}

/* One vector register is left: `x` is on the stack and `h` takes it. */
int64_t tl_cabi_declared_floats(double a, float b, double c, float d, double e,
                                float f, double g, Floats x, float h, double i,
                                Word y) {
  int64_t digits = add(add(add(add(add(add(a, b), c), d), e), f), g);
  return add(add(add(add(add(add(digits, x.a), x.b), h), i), y.f), y.i);
}

/* Narrow integers in registers and, after the sixth, on the stack. */
int64_t tl_cabi_declared_narrow(uint8_t a, Big s, int8_t b, Mixed x, uint16_t c,
                                int16_t d, bool e, int8_t f, uint8_t g,
                                int16_t h) {
  int64_t digits = mixed(add(big(add(0, a - 250), s), b + 128), x);
  digits = add(add(add(digits, c - 65527), d + 32768), e);
  return add(add(add(digits, f + 128), g - 250), h + 32768);
}

/* The result pointer takes the first integer register, so `x` still fits. */
Big tl_cabi_declared_stored(int64_t a, Big s, int64_t b, int64_t c, int64_t d,
                            Mixed x, float e, uint8_t f, int64_t g) {
  Big out = {big(a, s), (double)add(add(add(0, b), c), d),
             add(add(add(mixed(0, x), e), f - 250), g)};
  return out;
}

Big (*tl_cabi_declared_stored_ptr)(int64_t, Big, int64_t, int64_t, int64_t,
                                   Mixed, float, uint8_t,
                                   int64_t) = tl_cabi_declared_stored;

/* The result pointer leaves no register for both words of `x`. */
Big tl_cabi_declared_full(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                          Mixed x, float f, int64_t g) {
  Big out = {add(add(a, b), c), (double)add(d, e),
             add(add(mixed(0, x), f), g)};
  return out;
}

/* The result comes back in two registers. */
Mixed tl_cabi_declared_pair(Big s, Mixed x, int64_t a, int16_t b, float c) {
  Mixed out = {big(0, s), (double)add(add(add(mixed(0, x), a), b + 32768), c)};
  return out;
}

/* Three integers, a Big, a double, a Mixed and an integer after `x`. */
int64_t tl_cabi_declared_variadic(Big s, float f, Mixed x, ...) {
  va_list args;
  va_start(args, x);
  int64_t digits = mixed(add(big(0, s), f), x);
  if (s.a != 0) {
    for (int i = 0; i < 3; i++)
      digits = add(digits, (double)va_arg(args, int64_t));
    digits = big(digits, va_arg(args, Big));
    digits = add(digits, va_arg(args, double));
    digits = mixed(digits, va_arg(args, Mixed));
    digits = add(digits, va_arg(args, int) + 128);
  }
  va_end(args);
  return digits;
}

/* The result pointer comes first in a variadic call too. */
Big tl_cabi_declared_variadic_stored(Big s, int64_t count, ...) {
  va_list args;
  va_start(args, count);
  Big out = {big(0, s), 0, count};
  for (int64_t i = 0; i < count; i++)
    out.b = (double)big((int64_t)out.b, va_arg(args, Big));
  va_end(args);
  return out;
}

/* An integer after `x`. */
Big tl_cabi_declared_variadic_stored_floats(double a, Floats x, ...) {
  va_list args;
  va_start(args, x);
  Big out = {add(add(add(0, a), x.a), x.b), 0, va_arg(args, int64_t)};
  va_end(args);
  return out;
}

/* A float alone in the second word. */
int64_t tl_cabi_declared_tail(Tail x, int64_t a) {
  return add(add(add(0, x.d), x.f), a);
}
