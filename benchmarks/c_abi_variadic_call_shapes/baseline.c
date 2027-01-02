#include <stdarg.h>
#include <stdint.h>

// Windows: a float-using object refers to it.
int _fltused = 0;

typedef struct { int64_t a; double b; int64_t c; } Big3;
typedef struct { int64_t a, b, c, d, e; } Big5;

// Win64 passes a large struct as its address. Its links have no memcpy for
// clang to copy one with, so the struct is read where it lies.
#ifdef _WIN32
#define BIG_ARG(args, type) va_arg(args, const type *)
#else
#define BIG_ARG(args, type) ((const type[1]){va_arg(args, type)})
#endif

int64_t tl_cabi_variadic_shapes(int64_t kind, int64_t unit, ...) {
    va_list args;
    int64_t out = 0;
    va_start(args, unit);
    if (kind == 1) {
        const Big3 *s = BIG_ARG(args, Big3);
        out = s->a * 100 + (int64_t)s->b * 10 + s->c;
        out = out * 10 + va_arg(args, int);
    } else if (kind == 2) {
        const Big5 *s = BIG_ARG(args, Big5);
        out = s->a * 10000 + s->b * 1000 + s->c * 100 + s->d * 10 + s->e;
        out = out * 10 + va_arg(args, int);
    } else {
        double x = va_arg(args, double);
        double y = va_arg(args, double);
        out = (int64_t)((x + y) * 100.0) + va_arg(args, int);
    }
    va_end(args);
    return out * unit;
}

Big3 tl_cabi_variadic_shapes_big(int64_t kind, ...) {
    va_list args;
    Big3 out;
    va_start(args, kind);
    double x = va_arg(args, double);
    const Big3 *s = BIG_ARG(args, Big3);
    const Big3 *t = BIG_ARG(args, Big3);
    va_end(args);
    out.a = s->a * 10 + t->a;
    out.b = x * 100.0 + s->b * 10.0 + t->b;
    out.c = s->c * 10 + t->c;
    return out;
}
