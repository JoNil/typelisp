#include <stdint.h>

/* Called by tests/integration/c_abi_indirect_memory_stack_arg.tl through the
 * pointer below. System V passes the 40-byte struct in six stack words together
 * with `g`; Win64 passes its address. */
typedef struct {
  int64_t f[5];
} S;

int64_t tl_cabi_indirect_memory(int64_t a, int64_t b, int64_t c, int64_t d,
                                int64_t e, int64_t f, int64_t g, S s) {
  return a + b + c + d + e + f + g + s.f[0] + s.f[4];
}

int64_t (*tl_cabi_indirect_memory_ptr)(int64_t, int64_t, int64_t, int64_t,
                                       int64_t, int64_t, int64_t,
                                       S) = tl_cabi_indirect_memory;
