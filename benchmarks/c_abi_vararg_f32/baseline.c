/* Callees for tests/integration/c_abi_vararg_f32.tl (#12653). C promotes a
   variadic `float`, so every float in the tail is read as a `double`. */
#include <stdarg.h>

#ifdef _WIN32
/* clang's float-use marker for the CRT-free Windows link. */
int _fltused = 0;
#endif

float tl_cabi_vararg_f32_half(float x) { return x * 0.5f; }

double tl_cabi_vararg_f32_fold(long long count, ...) {
  va_list args;
  double r = 0;
  va_start(args, count);
  for (long long i = 0; i < count; i++)
    r = 2 * r + va_arg(args, double);
  va_end(args);
  return r;
}

/* `fixed` stays a single. Each round reads a double, an int and a long long. */
double tl_cabi_vararg_f32_mixed(float fixed, long long rounds, ...) {
  va_list args;
  double r = fixed;
  va_start(args, rounds);
  for (long long i = 0; i < rounds; i++) {
    r = 2 * r + va_arg(args, double);
    r = 2 * r + va_arg(args, int);
    r = 2 * r + (double)va_arg(args, long long);
  }
  va_end(args);
  return r;
}
