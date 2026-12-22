// C side of tests/integration/c421_scalar_c_calls.tl.
#include <stdarg.h>

#if defined(_WIN32)
/* MSVC ABI float-use marker for the freestanding -NODEFAULTLIB link. */
int _fltused = 0;
#endif

int tl_c421_floats(float a, double b, int c, float d) {
    return (int)(a * 100) + (int)(b * 10) + c + (int)(d * 1000);
}

// `n` arguments, `long long` and `double` in turn.
int tl_c421_variadic(int n, ...) {
    va_list ap;
    int r = 0;
    va_start(ap, n);
    for (int i = 0; i < n; i++)
        r = r * 3 + (i % 2 ? (int)(va_arg(ap, double) * 4)
                           : (int)va_arg(ap, long long));
    va_end(ap);
    return r;
}

int tl_c421_narrow(signed char a, unsigned char b, short c, unsigned short d,
                    int e, unsigned f, signed char g, unsigned char h,
                    short i) {
    return a + 2 * b + 3 * c + 5 * d + 7 * e + (int)(f >> 20) + 13 * g +
           17 * h + 19 * i;
}

int (*tl_c421_floats_ptr)(float, double, int, float) = tl_c421_floats;
int (*tl_c421_narrow_ptr)(signed char, unsigned char, short, unsigned short,
                           int, unsigned, signed char, unsigned char,
                           short) = tl_c421_narrow;
