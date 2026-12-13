#include <stdint.h>

/* MSVC ABI float-use marker needed for -NODEFAULTLIB integration links. */
int _fltused = 0;

/* One-word structs whose word is a double or a pair of floats. System V passes
 * the word in an SSE register, Win64 in an integer register. */
typedef struct {
  double d;
} F1;

typedef struct {
  F1 inner;
} Wrap;

typedef struct {
  double d[1];
} Array1;

typedef struct {
  float a;
  float b;
} Pair32;

int64_t tl_cabi_f1_int(F1 x) { return (int64_t)x.d; }

int64_t tl_cabi_f1_wrap_int(Wrap x) { return (int64_t)x.inner.d; }

int64_t tl_cabi_f1_array_int(Array1 x) { return (int64_t)x.d[0]; }

int64_t tl_cabi_f1_pair32_int(Pair32 x) {
  return (int64_t)x.a * 100 + (int64_t)x.b;
}

/* The second argument follows integer and float arguments. */
int64_t tl_cabi_f1_two(F1 x, int64_t i, double e, F1 y) {
  return (int64_t)x.d * 1000 + i * 100 + (int64_t)e * 10 + (int64_t)y.d;
}

F1 tl_cabi_f1_next(F1 x) {
  F1 out = {x.d + 1.0};
  return out;
}

Pair32 tl_cabi_f1_pair32_next(Pair32 x) {
  Pair32 out = {x.a + 1.0f, x.b + 1.0f};
  return out;
}

int64_t (*tl_cabi_f1_int_ptr)(F1) = tl_cabi_f1_int;
F1 (*tl_cabi_f1_next_ptr)(F1) = tl_cabi_f1_next;

/* Storage the TypeLisp side reads and writes. */
F1 tl_cabi_f1_extern = {7.0};
Pair32 tl_cabi_f1_pair32_extern = {1.0f, 2.0f};

/* Exported by the TypeLisp side. */
F1 tl_cabi_f1_export(F1 x);
F1 (*tl_cabi_f1_export_ptr)(F1) = tl_cabi_f1_export;

int64_t tl_cabi_f1_call_export(double d) {
  F1 x = {d};
  return (int64_t)tl_cabi_f1_export(x).d;
}

int64_t tl_cabi_f1_call_back(F1 (*callback)(F1), double d) {
  F1 x = {d};
  return (int64_t)callback(x).d;
}
