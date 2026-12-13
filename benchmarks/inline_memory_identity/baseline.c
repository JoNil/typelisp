#include <stdint.h>

/* Targets of externs that reuse an atomic or volatile pointer helper's name.
 * Each appends its hex digit to the trace; none touches the memory. */
static int64_t words[1];
static int32_t ints[1];
static int64_t trace;

int64_t *my_words(void) { return words; }
int32_t *my_ints(void) { return ints; }

int64_t my_take_trace(void) {
    int64_t taken = trace;
    trace = 0;
    return taken;
}

static int hit(int digit, int64_t arguments) {
    trace = trace * 16 + (arguments ? digit : 15);
    return digit * 101;
}

int64_t my_atomic_i64_load(int64_t *p) { return hit(1, p == words); }
void my_atomic_i64_store(int64_t *p, int64_t v) { hit(2, p == words && v == 5); }
void my_atomic_i64_add(int64_t *p, int64_t v) { hit(3, p == words && v == 2); }
int64_t my_atomic_i64_fetch_add(int64_t *p, int64_t v) { return hit(4, p == words && v == 3); }
int64_t my_atomic_i64_cas(int64_t *p, int64_t e, int64_t v) { return hit(5, p == words && e == 10 && v == 4); }
int32_t my_atomic_i32_load(int32_t *p) { return hit(6, p == ints); }
void my_atomic_i32_store(int32_t *p, int32_t v) { hit(7, p == ints && v == 5); }
void my_atomic_i32_add(int32_t *p, int32_t v) { hit(8, p == ints && v == 2); }
int32_t my_atomic_i32_fetch_add(int32_t *p, int32_t v) { return hit(9, p == ints && v == 3); }
int32_t my_atomic_i32_cas(int32_t *p, int32_t e, int32_t v) { return hit(10, p == ints && e == 10 && v == 4); }
int64_t my_volatile_i64_load(int64_t *p) { return hit(11, p == words); }
void my_volatile_i64_store(int64_t *p, int64_t v) { hit(12, p == words && v == 5); }
int32_t my_volatile_i32_load(int32_t *p) { return hit(13, p == ints); }
void my_volatile_i32_store(int32_t *p, int32_t v) { hit(14, p == ints && v == 5); }

int64_t my_buf_load(void *items, int64_t index) { return items ? 700 + index : 0; }
