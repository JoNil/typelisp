#ifdef _WIN32
int _fltused = 0;
#endif

/* Each symbol is followed by nonzero bytes that are not part of it. */
#define GUARDED(type, name, init)                                             \
    struct {                                                                  \
        type value;                                                           \
        unsigned char guard[15];                                              \
    } name = {init, {1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1}}

GUARDED(_Bool, tl_narrow_false, 0);
GUARDED(_Bool, tl_narrow_true, 1);
GUARDED(unsigned char, tl_narrow_char, 'A');
GUARDED(signed char, tl_narrow_i8, -5);
GUARDED(unsigned char, tl_narrow_u8, 200);
GUARDED(short, tl_narrow_i16, -500);
GUARDED(unsigned short, tl_narrow_u16, 60000);
GUARDED(int, tl_narrow_i32, -70000);
GUARDED(unsigned int, tl_narrow_u32, 4000000000u);
GUARDED(float, tl_narrow_f32, 1.5f);

static int guarded(const unsigned char *guard) {
    for (int i = 0; i < 15; i++) {
        if (guard[i] != 1) {
            return 0;
        }
    }
    return 1;
}

/* Every symbol was negated or inverted, and no guard byte changed. */
long long tl_narrow_stored(void) {
    return tl_narrow_false.value == 1 && guarded(tl_narrow_false.guard)
        && tl_narrow_i8.value == 5 && guarded(tl_narrow_i8.guard)
        && tl_narrow_u8.value == 55 && guarded(tl_narrow_u8.guard)
        && tl_narrow_i16.value == 499 && guarded(tl_narrow_i16.guard)
        && tl_narrow_u16.value == 5535 && guarded(tl_narrow_u16.guard)
        && tl_narrow_i32.value == 70000 && guarded(tl_narrow_i32.guard)
        && tl_narrow_u32.value == 294967295u && guarded(tl_narrow_u32.guard)
        && tl_narrow_f32.value == 3.0f && guarded(tl_narrow_f32.guard);
}
