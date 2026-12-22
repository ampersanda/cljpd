// Helpers for compiled code that programs do not call by name.

#ifndef CLJPD_INTERNAL_H
#define CLJPD_INTERNAL_H

#include "cljpd.h"

extern PlaydateAPI* cljpd_pd;
extern PduiArena* cljpd_arena;

// Builds the tree: calls `app` from the program. Fits pdui_pump in pdui_test.
PduiWidget* cljpd_build(PduiArena* arena, void* userdata);

// These two are in the compiled program. The first one sets its globals.
void cljpd_start(void);
PduiWidget* cljpd_app(void);

// Copies text to keep it after this frame.
const char* cljpd_keep(const char* text);

// Copies what a callback captured into the arena. NULL when the arena is full.
static inline void* cljpd_capture(const void* values, size_t size) {
    void* copy = pdui_arena_alloc(cljpd_arena, size);

    if (copy != NULL)
        memcpy(copy, values, size);

    return copy;
}

static inline void cljpd_add(PduiWidget** children, int* count, PduiWidget* child) {
    if (child != NULL)
        children[(*count)++] = child;
}

static inline int cljpd_index(int i, int count) {
    if (i >= 0 && i < count)
        return i;
    cljpd_pd->system->error("index %d is outside a vector of %d", i, count);

    return 0;
}

static inline int cljpd_between(int i, int low, int high) {
    return i < low ? low : i > high ? high : i;
}

// Whether a vector that grows has room for one more item.
#define CLJPD_ROOM(list) cljpd_room((list).count, (int)(sizeof((list).v) / sizeof((list).v[0])))

static inline bool cljpd_room(int count, int max) {
    if (count < max)
        return true;
    cljpd_pd->system->error("this vector is full: the :max is %d", max);

    return false;
}

// Like Clojure, the result has the sign of the divisor.
static inline int cljpd_mod(int a, int b) {
    int r = a % b;

    return (r != 0 && (r < 0) != (b < 0)) ? r + b : r;
}

static inline float cljpd_modf(float a, float b) {
    float r = fmodf(a, b);

    return (r != 0.0f && (r < 0.0f) != (b < 0.0f)) ? r + b : r;
}

static inline const char* cljpd_shown(const char* text) {
    return text != NULL ? text : "";
}

static inline size_t cljpd_length(const char* text) {
    return text != NULL ? strlen(text) : 0;
}

static inline bool cljpd_same_text(const char* a, const char* b) {
    return a == b || (a != NULL && b != NULL && strcmp(a, b) == 0);
}

// Like Clojure's compare: nil comes first.
static inline int cljpd_compare_text(const char* a, const char* b) {
    return a != NULL && b != NULL ? strcmp(a, b) : (a != NULL) - (b != NULL);
}

// Keeps text that differs from what was there before.
static inline const char* cljpd_keep_new(const char* text, const char* before) {
    return cljpd_same_text(text, before) ? before : cljpd_keep(text);
}

// ---------------------------------------------------------------------------
// JSON, see cljpd_json.c
// ---------------------------------------------------------------------------

void cljpd_json_start(void);
void cljpd_json_raw(const char* json);
void cljpd_json_int(int number);
void cljpd_json_float(float number);
void cljpd_json_text(const char* text);
const char* cljpd_json_end(void); // NULL when memory ran out

const char* cljpd_json_value(const char* text);
const char* cljpd_json_field(const char* json, const char* key);
bool cljpd_json_is_array(const char* json);
const char* cljpd_json_first(const char* json);
const char* cljpd_json_next(const char* item);

// These give `other` when the value has another type or is not there.
int cljpd_json_to_int(const char* json, int other);
float cljpd_json_to_float(const char* json, float other);
bool cljpd_json_to_bool(const char* json, bool other);
const char* cljpd_json_to_text(const char* json, const char* other);
int cljpd_json_to_keyword(const char* json, const char* const* names, int count, int other);

#endif // CLJPD_INTERNAL_H
