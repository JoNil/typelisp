#ifdef _WIN32
int _fltused = 0;
#endif

typedef struct { float a; int b; } FloatInt;
typedef struct { float a; } OneFloat;
typedef struct { signed char a, b, c; } ThreeBytes;
typedef struct { long long a; } OneWord;
typedef struct { double a; } OneDouble;
typedef struct { long long a, b; } TwoWords;
typedef struct { OneDouble a, b; } TwoDoubles;
typedef struct { double a; long long b; } DoubleInt;
typedef struct { long long a; double b; short c; } ThreeWords;
typedef struct { _Bool flag; FloatInt pair; TwoWords words; int items[3]; } Nested;
typedef struct { long long tag; } Color;
typedef struct { long long tag; union { long long one; struct { double x; int y; } two; } u; } Shape;

/* Nonzero bytes follow each symbol. */
#define GUARDED(type, name) \
    struct { type value; unsigned char guard[16]; } name

GUARDED(FloatInt, tl_structs_float_int);
GUARDED(OneFloat, tl_structs_one_float);
GUARDED(ThreeBytes, tl_structs_three_bytes);
GUARDED(OneWord, tl_structs_one_word);
GUARDED(OneDouble, tl_structs_one_double);
GUARDED(TwoWords, tl_structs_two_words);
GUARDED(TwoDoubles, tl_structs_two_doubles);
GUARDED(DoubleInt, tl_structs_double_int);
GUARDED(ThreeWords, tl_structs_three_words);
GUARDED(Nested, tl_structs_nested);
GUARDED(Color, tl_structs_color);
GUARDED(Shape, tl_structs_shape);

#define EACH(M)                                                               \
    M(tl_structs_float_int) M(tl_structs_one_float) M(tl_structs_three_bytes) \
    M(tl_structs_one_word) M(tl_structs_one_double) M(tl_structs_two_words)   \
    M(tl_structs_two_doubles) M(tl_structs_double_int)                        \
    M(tl_structs_three_words) M(tl_structs_nested) M(tl_structs_color)        \
    M(tl_structs_shape)

/* Each number in the symbols is its place in its struct, plus BASE. */
void tl_structs_fill(long long base) {
    int b = (int)base;
#define SET_GUARD(name)                                                       \
    for (int i = 0; i < 16; i++) {                                            \
        name.guard[i] = 0x5a;                                                 \
    }
    EACH(SET_GUARD)
    tl_structs_float_int.value.a = (float)(b + 1);
    tl_structs_float_int.value.b = b + 2;
    tl_structs_one_float.value.a = (float)(b + 1);
    tl_structs_three_bytes.value.a = (signed char)(b + 1);
    tl_structs_three_bytes.value.b = (signed char)(b + 2);
    tl_structs_three_bytes.value.c = (signed char)(b + 3);
    tl_structs_one_word.value.a = b + 1;
    tl_structs_one_double.value.a = b + 1;
    tl_structs_two_words.value.a = b + 1;
    tl_structs_two_words.value.b = b + 2;
    tl_structs_two_doubles.value.a.a = b + 1;
    tl_structs_two_doubles.value.b.a = b + 2;
    tl_structs_double_int.value.a = b + 1;
    tl_structs_double_int.value.b = b + 2;
    tl_structs_three_words.value.a = b + 1;
    tl_structs_three_words.value.b = b + 2;
    tl_structs_three_words.value.c = (short)(b + 3);
    tl_structs_nested.value.flag = base == 0;
    tl_structs_nested.value.pair.a = (float)(b + 1);
    tl_structs_nested.value.pair.b = b + 2;
    tl_structs_nested.value.words.a = b + 3;
    tl_structs_nested.value.words.b = b + 4;
    tl_structs_nested.value.items[0] = b + 5;
    tl_structs_nested.value.items[1] = b + 6;
    tl_structs_nested.value.items[2] = b + 7;
    tl_structs_color.value.tag = base == 0;
    tl_structs_shape.value.tag = 1;
    tl_structs_shape.value.u.two.x = b + 1;
    tl_structs_shape.value.u.two.y = b + 2;
}

/* 1 when every symbol holds what tl_structs_fill(BASE) stores in it, and no
   byte after one changed. */
long long tl_structs_holds(long long base) {
    int b = (int)base;
#define CHECK_GUARD(name)                                                     \
    for (int i = 0; i < 16; i++) {                                            \
        if (name.guard[i] != 0x5a) {                                          \
            return 0;                                                         \
        }                                                                     \
    }
    EACH(CHECK_GUARD)
    return tl_structs_float_int.value.a == b + 1
        && tl_structs_float_int.value.b == b + 2
        && tl_structs_one_float.value.a == b + 1
        && tl_structs_three_bytes.value.a == b + 1
        && tl_structs_three_bytes.value.b == b + 2
        && tl_structs_three_bytes.value.c == b + 3
        && tl_structs_one_word.value.a == b + 1
        && tl_structs_one_double.value.a == b + 1
        && tl_structs_two_words.value.a == b + 1
        && tl_structs_two_words.value.b == b + 2
        && tl_structs_two_doubles.value.a.a == b + 1
        && tl_structs_two_doubles.value.b.a == b + 2
        && tl_structs_double_int.value.a == b + 1
        && tl_structs_double_int.value.b == b + 2
        && tl_structs_three_words.value.a == b + 1
        && tl_structs_three_words.value.b == b + 2
        && tl_structs_three_words.value.c == b + 3
        && tl_structs_nested.value.flag == (base == 0)
        && tl_structs_nested.value.pair.a == b + 1
        && tl_structs_nested.value.pair.b == b + 2
        && tl_structs_nested.value.words.a == b + 3
        && tl_structs_nested.value.words.b == b + 4
        && tl_structs_nested.value.items[0] == b + 5
        && tl_structs_nested.value.items[1] == b + 6
        && tl_structs_nested.value.items[2] == b + 7
        && tl_structs_color.value.tag == (base == 0)
        && tl_structs_shape.value.tag == 1
        && tl_structs_shape.value.u.two.x == b + 1
        && tl_structs_shape.value.u.two.y == b + 2;
}
