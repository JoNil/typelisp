#include <stdint.h>

#ifdef _WIN32
/* clang's float-use marker for the CRT-free Windows link. */
int _fltused = 0;
#endif

typedef struct {
  uint64_t a;
  uint64_t b;
} Pair;

typedef struct {
  double a;
  double b;
} Doubles;

typedef struct {
  float a;
  float b;
} Floats;

typedef struct {
  int64_t a;
  double b;
} Mixed;

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Triple;

typedef struct {
  int32_t a;
  int32_t b;
  int32_t c;
} Words;

typedef struct {
  uint8_t a;
  uint8_t b;
  uint8_t c;
} Bytes;

#define SHAPE(type, name, ...)                                  \
  type cabi_value_##name##_make(int64_t n) {                    \
    type out = {__VA_ARGS__};                                   \
    return out;                                                 \
  }

SHAPE(Pair, pair, (uint64_t)(n + 1), (uint64_t)(n * 2))
SHAPE(Doubles, doubles, (double)n + 0.5, (double)n * 2.0)
SHAPE(Floats, floats, (float)n + 0.5f, (float)n * 2.0f)
SHAPE(Mixed, mixed, n + 3, (double)n / 2.0)
SHAPE(Triple, triple, n, n + 1, n + 2)
SHAPE(Words, words, (int32_t)n, (int32_t)-n, (int32_t)(n + 2))
SHAPE(Bytes, bytes, (uint8_t)n, (uint8_t)(n + 1), (uint8_t)(n + 2))

int64_t cabi_value_pair_score(int64_t k, Pair p, int64_t m) {
  return k * 1000 + (int64_t)(p.a * 10 + p.b) + m;
}

int64_t cabi_value_doubles_score(int64_t k, Doubles p, int64_t m) {
  return k * 1000 + (int64_t)(p.a * 10.0 + p.b) + m;
}

int64_t cabi_value_floats_score(int64_t k, Floats p, int64_t m) {
  return k * 1000 + (int64_t)(p.a * 10.0f + p.b) + m;
}

int64_t cabi_value_mixed_score(int64_t k, Mixed p, int64_t m) {
  return k * 1000 + p.a * 10 + (int64_t)(p.b * 2.0) + m;
}

int64_t cabi_value_triple_score(int64_t k, Triple p, int64_t m) {
  return k * 1000 + p.a * 100 + p.b * 10 + p.c + m;
}

int64_t cabi_value_words_score(int64_t k, Words p, int64_t m) {
  return k * 1000 + p.a * 100 + p.b * 10 + p.c + m;
}

int64_t cabi_value_bytes_score(int64_t k, Bytes p, int64_t m) {
  return k * 1000 + p.a * 100 + p.b * 10 + p.c + m;
}

typedef struct {
  double a;
} Single;

int64_t cabi_value_single_score(Single s, double a, double b, double c,
                                double d, double e, double f, double g,
                                double h, Single last) {
  double sum = a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * g + 8 * h;
  return (int64_t)(s.a + 10 * sum + 18000 * last.a);
}

typedef struct {
  double a;
  int64_t b;
} Flipped;

#define INTS5 int64_t a, int64_t b, int64_t c, int64_t d, int64_t e
#define FLOATS7 double a, double b, double c, double d, double e, double f, double g

int64_t cabi_value_split_ints(INTS5, Pair s, int64_t t) {
  return (a + b + c + d + e) * 1000 + (int64_t)(s.a * 100 + s.b * 10) + t;
}

Pair cabi_value_split_ints_pair(INTS5, Pair s, int64_t t) {
  Pair out = {(uint64_t)(a + b + c + d + e) * 100 + s.a * 10 + s.b, (uint64_t)t};
  return out;
}

int64_t cabi_value_split_floats(FLOATS7, Doubles s, double t) {
  return (int64_t)((a + b + c + d + e + f + g) * 1000 + s.a * 100 + s.b * 10 + t);
}

int64_t cabi_value_mixed_no_ints(INTS5, int64_t f, Mixed s, double t, int64_t u) {
  return (a + b + c + d + e + f) * 10000 + (int64_t)s.a * 1000 +
         (int64_t)s.b * 100 + (int64_t)t * 10 + u;
}

int64_t cabi_value_mixed_no_floats(FLOATS7, double h, Mixed s, double t, int64_t u) {
  return (int64_t)(a + b + c + d + e + f + g + h) * 10000 + (int64_t)s.a * 1000 +
         (int64_t)s.b * 100 + (int64_t)t * 10 + u;
}

int64_t cabi_value_flipped_no_ints(INTS5, int64_t f, Flipped s, double t, int64_t u) {
  return (a + b + c + d + e + f) * 10000 + (int64_t)s.a * 1000 +
         (int64_t)s.b * 100 + (int64_t)t * 10 + u;
}

int64_t cabi_value_flipped_no_floats(FLOATS7, double h, Flipped s, double t, int64_t u) {
  return (int64_t)(a + b + c + d + e + f + g + h) * 10000 + (int64_t)s.a * 1000 +
         (int64_t)s.b * 100 + (int64_t)t * 10 + u;
}

Triple cabi_value_ints_triple(int64_t a, int64_t b, int64_t c) {
  Triple out = {a, b, c};
  return out;
}

Triple cabi_value_pair_triple(int64_t a, int64_t b, Pair s) {
  Triple out = {a + b, (int64_t)s.a, (int64_t)s.b};
  return out;
}

/* A C function defines only the low bits of a narrow result; optimized C often
   leaves the rest of the return register dirty. Returning the whole register
   does so on every target and at every C optimization level. The TypeLisp side
   declares the narrow result type. */
int64_t cabi_value_dirty(int64_t a) { return a * 3; }

int64_t cabi_value_dirty_varargs(int64_t a, ...) { return a * 3; }

int64_t cabi_value_dirty_equal(int64_t a, int64_t b) {
  return ((a + 1) << 8) | (a == b);
}

int64_t cabi_value_dirty_varargs_equal(int64_t a, int64_t b, ...) {
  return cabi_value_dirty_equal(a, b);
}

int64_t cabi_value_dirty_triple(Triple t) { return t.a * 3; }

int64_t cabi_value_dirty_triple_equal(Triple t, int64_t b) {
  return ((t.a + 1) << 8) | (t.a == b);
}
