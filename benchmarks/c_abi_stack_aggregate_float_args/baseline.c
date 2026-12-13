#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Every function returns the 1-based position of the first argument that did
 * not arrive as the caller passed it, or 0. The checks take pointers because
 * those links have no memcpy for clang to copy a large struct with. */

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Words24;

typedef struct {
  Words24 head;
  double d;
  double e;
} Words40;

typedef struct {
  uint8_t a;
  uint8_t b;
  uint8_t c;
} Bytes3;

typedef struct {
  Bytes3 a;
  Bytes3 b;
  Bytes3 c;
} Bytes9;

/* 27 = 16 + 8 + 2 + 1: every tail width of a stack copy. */
typedef struct {
  Bytes9 a;
  Bytes9 b;
  Bytes9 c;
} Bytes27;

static int words24_ok(const Words24 *v, int64_t first) {
  return v->a == first && v->b == first + 1 && v->c == first + 2;
}

static int words40_ok(const Words40 *v, int64_t first) {
  return words24_ok(&v->head, first) && v->d == (double)(first + 3) &&
         v->e == (double)(first + 4);
}

static int bytes27_ok(const Bytes27 *v, uint8_t first) {
  const uint8_t *bytes = (const uint8_t *)v;
  for (int i = 0; i < 27; i++) {
    if (bytes[i] != (uint8_t)(first + i)) return 0;
  }
  return 1;
}

int64_t tl_cabi_stack_f3_w24(double a, double b, double c, Words24 t) {
  if (a != 1.0) return 1;
  if (b != 2.0) return 2;
  if (c != 3.0) return 3;
  return words24_ok(&t, 10) ? 0 : 4;
}

int64_t tl_cabi_stack_f4_b27(float a, double b, float c, double d, Bytes27 t) {
  if (a != 1.0f) return 1;
  if (b != 2.0) return 2;
  if (c != 3.0f) return 3;
  if (d != 4.0) return 4;
  return bytes27_ok(&t, 50) ? 0 : 5;
}

int64_t tl_cabi_stack_mixed(int64_t a, double b, Words40 t, double c, int64_t d,
                            float e, Words24 u, double f, int64_t g) {
  if (a != 1) return 1;
  if (b != 2.0) return 2;
  if (!words40_ok(&t, 20)) return 3;
  if (c != 4.0) return 4;
  if (d != 5) return 5;
  if (e != 6.0f) return 6;
  if (!words24_ok(&u, 10)) return 7;
  if (f != 8.0) return 8;
  return g == 9 ? 0 : 9;
}

int64_t tl_cabi_stack_full(double a, double b, double c, double d, double e,
                           double f, double g, double h, int64_t i, int64_t j,
                           int64_t k, int64_t l, int64_t m, int64_t n,
                           Words24 t, Words40 u) {
  if (a != 1.0) return 1;
  if (b != 2.0) return 2;
  if (c != 3.0) return 3;
  if (d != 4.0) return 4;
  if (e != 5.0) return 5;
  if (f != 6.0) return 6;
  if (g != 7.0) return 7;
  if (h != 8.0) return 8;
  if (i != 9) return 9;
  if (j != 10) return 10;
  if (k != 11) return 11;
  if (l != 12) return 12;
  if (m != 13) return 13;
  if (n != 14) return 14;
  if (!words24_ok(&t, 10)) return 15;
  return words40_ok(&u, 20) ? 0 : 16;
}

int64_t (*tl_cabi_stack_mixed_ptr)(int64_t, double, Words40, double, int64_t,
                                   float, Words24, double, int64_t) =
  tl_cabi_stack_mixed;

Words24 tl_cabi_stack_sret(double a, double b, double c, Words24 t) {
  Words24 out = {tl_cabi_stack_f3_w24(a, b, c, t), 77, 88};
  return out;
}

Words24 (*tl_cabi_stack_sret_ptr)(double, double, double, Words24) =
  tl_cabi_stack_sret;
