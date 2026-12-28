// C side of tests/integration/float_registers_full.tl.

#if defined(_WIN32)
/* MSVC ABI float-use marker for the freestanding -NODEFAULTLIB link. */
int _fltused = 0;
#endif

long long float_full_entered(double x, double y);

// More values than Win64 has callee-saved XMM registers live across the call,
// so the compiler keeps one in each of XMM6 to XMM15 there.
long long float_full_c_hold(double x, double y) {
    volatile double source = x;
    double a = source, b = source + 1, c = source + 2, d = source + 3;
    double e = source + 4, g = source + 5, h = source + 6, i = source + 7;
    double j = source + 8, k = source + 9, l = source + 10, m = source + 11;
    long long r = float_full_entered(x, y);
    source = 0;
    double sum = a + source;
    sum = sum * 2 + b;
    sum = sum * 2 + c;
    sum = sum * 2 + d;
    sum = sum * 2 + e;
    sum = sum * 2 + g;
    sum = sum * 2 + h;
    sum = sum * 2 + i;
    sum = sum * 2 + j;
    sum = sum * 2 + k;
    sum = sum * 2 + l;
    sum = sum * 2 + m;
    return r * 100000 + (long long)sum;
}

// A leaf that uses many registers itself.
double float_full_c_spread(double x) {
    volatile double source = x;
    double v[16];
    for (int i = 0; i < 16; i++) v[i] = source + i;
    double a = v[0] * v[1], b = v[2] * v[3], c = v[4] * v[5], d = v[6] * v[7];
    double e = v[8] * v[9], f = v[10] * v[11], g = v[12] * v[13], h = v[14] * v[15];
    return (a + b) - (c + d) + (e + f) - (g + h);
}
