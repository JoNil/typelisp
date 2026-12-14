/* Callees for tests/integration/c_abi_narrow_args.tl (#11805). System V callers
   extend a narrow argument to 32 bits, and clang's callees rely on it. Declaring
   the parameters `int` makes every compiler read the whole 32-bit register. A
   Win64 callee extends for itself, so it keeps the narrow types there. */
#include <stdarg.h>
#include <stdbool.h>

#ifdef _WIN32
/* clang's float-use marker for the CRT-free Windows link. */
int _fltused = 0;
#define NARROW(type) type
#else
#define NARROW(type) int
#endif

long long tl_cabi_narrow_identity(long long x) { return x; }

long long tl_cabi_narrow_u8(NARROW(unsigned char) x) { return x; }
long long tl_cabi_narrow_i8(NARROW(signed char) x) { return x; }
long long tl_cabi_narrow_u16(NARROW(unsigned short) x) { return x; }
long long tl_cabi_narrow_i16(NARROW(short) x) { return x; }
long long tl_cabi_narrow_char(NARROW(char) x) { return x; }

long long (*tl_cabi_narrow_u8_pointer)(NARROW(unsigned char)) = tl_cabi_narrow_u8;
long long (*tl_cabi_narrow_i16_pointer)(NARROW(short)) = tl_cabi_narrow_i16;

/* Nonzero bytes follow each value. */
#define GLOBAL(type, name, value)                                              \
  struct {                                                                     \
    type value_;                                                               \
    unsigned char after[7];                                                    \
  } name = {value, {0x5a, 0x5a, 0x5a, 0x5a, 0x5a, 0x5a, 0x5a}}
GLOBAL(unsigned char, tl_cabi_narrow_global_u8, 200);
GLOBAL(signed char, tl_cabi_narrow_global_i8, -56);
GLOBAL(unsigned short, tl_cabi_narrow_global_u16, 60000);
GLOBAL(short, tl_cabi_narrow_global_i16, -5536);
GLOBAL(char, tl_cabi_narrow_global_char, -56);
GLOBAL(bool, tl_cabi_narrow_global_bool, true);

long long tl_cabi_narrow_mixed(long long a, NARROW(unsigned char) b,
                               NARROW(short) c, double d, NARROW(signed char) e,
                               NARROW(unsigned short) f, NARROW(bool) g,
                               NARROW(char) h, NARROW(unsigned char) i,
                               NARROW(short) j) {
  long long r = a;
  r = r * 31 + b;
  r = r * 31 + c;
  r = r * 31 + (long long)d;
  r = r * 31 + e;
  r = r * 31 + f;
  r = r * 31 + g;
  r = r * 31 + h;
  r = r * 31 + i;
  r = r * 31 + j;
  return r;
}

long long tl_cabi_narrow_variadic(long long r, ...) {
  va_list args;
  va_start(args, r);
  for (int i = 0; i < 7; i++)
    r = r * 31 + va_arg(args, int);
  va_end(args);
  return r;
}
