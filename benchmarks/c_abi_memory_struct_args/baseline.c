#include <stdarg.h>
#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_memory_struct_args.tl. On System V a
 * Words12 takes two registers and a Words24 goes on the stack; Win64 passes the
 * address of either. Each digit of a result is one field, in argument order. */

typedef struct {
  int64_t a;
} Word8;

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

static int64_t fold(int64_t x, int64_t y, int64_t z) {
  return x * 100 + y * 10 + z;
}

int64_t tl_cabi_word8(Word8 x, int64_t b, int64_t c) {
  return fold(x.a, b, c);
}

int64_t tl_cabi_words12(Words12 x, Words24 y, int64_t k) {
  return (fold(x.a, x.b, x.c) * 1000 + fold(y.a, y.b, y.c)) * 10 + k;
}

int64_t tl_cabi_floats12(Floats12 x, Words24 y, int64_t k) {
  Words12 w = {(int32_t)x.a, (int32_t)x.b, (int32_t)x.c};
  return tl_cabi_words12(w, y, k);
}

Words24 tl_cabi_words12_sret(Words12 x, Words24 y, int64_t k) {
  Words24 out = {fold(x.a, x.b, x.c), fold(y.a, y.b, y.c), k};
  return out;
}

int64_t (*tl_cabi_words12_ptr)(Words12, Words24, int64_t) = tl_cabi_words12;

/* `unit` is what a TypeLisp `unit` argument passes. */
int64_t tl_cabi_unit_after_int(Words24 y, int64_t p, int64_t n, int64_t unit,
                               int64_t k) {
  (void)unit;
  return (fold(y.a, y.b, y.c) * 100 + p * 10 + n) * 10 + k;
}

/* Reads an integer, a double, a Words24 and an integer after `d`. */
Words24 tl_cabi_variadic_sret(double d, ...) {
  va_list args;
  va_start(args, d);
  int64_t i = va_arg(args, int64_t);
  double e = va_arg(args, double);
  Words24 y = va_arg(args, Words24);
  int64_t k = va_arg(args, int64_t);
  va_end(args);
  Words24 out = {fold((int64_t)(d * 2.0), i, (int64_t)(e * 2.0)),
                 fold(y.a, y.b, y.c), k};
  return out;
}
