#include <stdint.h>

#if defined(_WIN32)
/* MSVC ABI float-use marker for the freestanding -NODEFAULTLIB link. */
int _fltused = 0;
#endif

/* Called by tests/integration/c_abi_direct_memory_stack_args.tl. System V passes
 * all three structs on the stack; Win64 passes their addresses. */
typedef struct {
  int64_t a;
  int64_t b;
  int64_t c;
} W24;

typedef struct {
  double a;
  int64_t b;
  int64_t c;
  double d;
} W32;

W24 tl_cabi_direct_memory(float a0, W32 a1, double a2, uint8_t a3, uint8_t a4,
                          W24 a5, W24 a6) {
  W24 result = {0, 77, 88};
  if (a0 != -851.0f || a2 != -352.0 || a3 != 102 || a4 != 133)
    result.a = 1;
  if (a1.a != 977.0 || a1.b != 8 || a1.c != 9 || a1.d != -27.0)
    result.a = 2;
  if (a5.a != 1 || a5.b != 2 || a5.c != 3)
    result.a = 3;
  if (a6.a != 4 || a6.b != 5 || a6.c != 6)
    result.a = 4;
  return result;
}
