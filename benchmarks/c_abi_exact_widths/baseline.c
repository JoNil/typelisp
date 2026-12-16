#include <stdint.h>

typedef struct { uint8_t a, b, c; } T3;
typedef struct { uint8_t a, b, c, d, e; } T5;
typedef struct { uint8_t a, b, c, d, e, f; } T6;
typedef struct { uint8_t a, b, c, d, e, f, g; } T7;
typedef struct { T5 x; T6 y; } T11;

static int valid5(T5 x) {
  return x.a == 4 && x.b == 5 && x.c == 6 && x.d == 7 && x.e == 208;
}

static int valid6(T6 x) {
  return x.a == 9 && x.b == 10 && x.c == 11 && x.d == 12 && x.e == 13 && x.f == 214;
}

T3 tl_check_widths(T3 x, T5 y, T6 z, T7 w) {
  if (x.a != 1 || x.b != 2 || x.c != 203 || !valid5(y) || !valid6(z) ||
      w.a != 15 || w.b != 16 || w.c != 17 || w.d != 18 ||
      w.e != 19 || w.f != 220 || w.g != 221)
    x.a = 0;
  return x;
}

T11 tl_check_tail(T11 v) {
  if (!valid5(v.x) || !valid6(v.y))
    v.x.a = 0;
  return v;
}

T11 (*tl_check_tail_ptr)(T11) = tl_check_tail;
