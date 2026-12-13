#include <stdarg.h>
#include <stdint.h>

/* Needed by the freestanding Windows link for any float-using object. */
int _fltused = 0;

/* Called by tests/integration/c_abi_variadic_stack_args.tl. Folds `count`
 * integers, a double, then `count` more integers, so the last ones arrive in
 * the caller's outgoing stack area. */
int64_t tl_cabi_variadic_fold(int64_t count, ...) {
  va_list args;
  int64_t folded = 1;
  va_start(args, count);
  for (int64_t i = 0; i < count; i++)
    folded = 3 * folded + va_arg(args, int64_t);
  folded = 3 * folded + (int64_t)(2.0 * va_arg(args, double));
  for (int64_t i = 0; i < count; i++)
    folded = 3 * folded + va_arg(args, int64_t);
  va_end(args);
  return folded;
}
