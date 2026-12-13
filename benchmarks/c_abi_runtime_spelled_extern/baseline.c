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
  int64_t a;
  double b;
} IntDouble;

typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} Triple;

Pair cabi_spelled_pair_make(uint64_t n) {
  Pair out = {n + 1, n * 2};
  return out;
}

int64_t cabi_spelled_pair_score(Pair p, int64_t k) {
  return (int64_t)(p.a * 10 + p.b) + k;
}

IntDouble cabi_spelled_int_double_make(int64_t n) {
  IntDouble out = {n + 3, (double)n / 2.0};
  return out;
}

int64_t cabi_spelled_int_double_score(IntDouble p, int64_t k) {
  return p.a * 10 + (int64_t)(p.b * 2.0) + k;
}

/* Not compiler runtime symbols: a C library may export any `tl_` name. */
Triple tl_cabi_spelled_triple_make(int64_t n) {
  Triple out = {n, n + 1, n + 2};
  return out;
}

int64_t tl_cabi_spelled_triple_score(Triple t, int64_t k) {
  return t.a * 100 + t.b * 10 + t.c + k;
}

Pair (*cabi_spelled_pair_make_ptr)(uint64_t) = cabi_spelled_pair_make;
