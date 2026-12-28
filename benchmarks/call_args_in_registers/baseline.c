// C side of tests/integration/call_args_in_registers.tl.
#include <stdarg.h>

#if defined(_WIN32)
/* MSVC ABI float-use marker for the freestanding -NODEFAULTLIB link. */
int _fltused = 0;
#endif

struct call_args_words {
    long long a;
    long long b;
    long long c;
};

struct call_args_mixed {
    long long a;
    double b;
};

long long call_args_c_weigh(long long a, double x, int b, float y, long long c, double z) {
    return a + 10 * (long long)x + 100 * b + 1000 * (long long)y + 10000 * c + 100000 * (long long)z;
}

long long (*call_args_c_weigh_ptr)(long long, double, int, float, long long, double) = call_args_c_weigh;

long long call_args_c_struct(double x, struct call_args_words w, long long a, double y) {
    return (long long)x + 10 * w.a + 100 * w.b + 1000 * w.c + 10000 * a + 100000 * (long long)y;
}

struct call_args_mixed call_args_c_pair(double x, long long a, double y, long long b) {
    struct call_args_mixed r;
    r.a = a + 10 * b;
    r.b = x + 10 * y;
    return r;
}

// The arguments after `n` alternate between i64 and f64.
long long call_args_c_variadic(long long n, ...) {
    va_list rest;
    long long sum = 0;
    va_start(rest, n);
    for (long long i = 0; i < n; i++) {
        long long v = i % 2 == 0 ? va_arg(rest, long long) : (long long)va_arg(rest, double);
        sum = sum * 10 + v;
    }
    va_end(rest);
    return sum;
}
