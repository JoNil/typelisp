#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* Called by tests/integration/c_abi_sret_struct_args.tl. Every result is
 * returned through a hidden pointer, on System V and on Win64. */

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Words24;

typedef struct {
  int64_t a;
  int64_t b;
} Words16;

typedef struct {
  int64_t a;
} Words8;

typedef struct {
  double d;
  int64_t w;
} Mixed16;

Words24 tl_cabi_sret_scale(int64_t k, Words24 t) {
  Words24 out = {t.a * k, t.b * k, t.c * k};
  return out;
}

Words24 (*tl_cabi_sret_scale_ptr)(int64_t, Words24) = tl_cabi_sret_scale;

/* Writes to its own copy of `t`, which the caller must not see. */
Words24 tl_cabi_sret_clobber(int64_t k, Words24 t) {
  volatile Words24 *own = &t;
  Words24 out = {own->a * k, own->b * k, own->c * k};
  own->a = -100;
  own->b = -100;
  own->c = -100;
  return out;
}

/* Its register arguments are the caller's own, one register further on. */
Words24 tl_cabi_sret_words8(Words8 a, int64_t b, Words8 c) {
  Words24 out = {a.a, b, c.a};
  return out;
}

/* The fields are the 1-based positions of the first and second arguments that
 * did not arrive as passed, or 0, and then 77. */
Words24 tl_cabi_sret_mixed(Words24 a, double b, Words16 c, float d, Words24 e,
                           Mixed16 f, int64_t g, int64_t h, int64_t i) {
  int64_t first = 0;
  int64_t second = 0;
#define CHECK(position, ok) \
  if (!(ok)) {              \
    if (first == 0)         \
      first = (position);   \
    else if (second == 0)   \
      second = (position);  \
  }
  CHECK(1, a.a == 1 && a.b == 2 && a.c == 3)
  CHECK(2, b == 2.5)
  CHECK(3, c.a == 4 && c.b == 5)
  CHECK(4, d == 3.5f)
  CHECK(5, e.a == 6 && e.b == 7 && e.c == 8)
  CHECK(6, f.d == 4.5 && f.w == 9)
  CHECK(7, g == 10)
  CHECK(8, h == 11)
  CHECK(9, i == 12)
#undef CHECK
  Words24 out = {first, second, 77};
  return out;
}
