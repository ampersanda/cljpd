// Helpers for compiled code that programs do not call by name.

#ifndef CLJPD_INTERNAL_H
#define CLJPD_INTERNAL_H

#include "cljpd.h"

// Copies what a callback captured into the arena. NULL when the arena is full.
static inline void* cljpd_capture(const void* values, size_t size) {
    void* copy = pdui_arena_alloc(cljpd_arena, size);

    if (copy != NULL)
        memcpy(copy, values, size);

    return copy;
}

static inline void cljpd_add(PduiWidget** children, int* count, PduiWidget* child) {
    if (child == NULL)
        return;

    if (*count == CLJPD_MAX_CHILDREN)
        cljpd_pd->system->error("more than %d children in one list", CLJPD_MAX_CHILDREN);
    else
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

static inline bool cljpd_room(int count, int max) {
    if (count < max)
        return true;
    cljpd_pd->system->error("this vector is full: its :max is %d", max);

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

static inline size_t cljpd_length(const char* text) {
    return text != NULL ? strlen(text) : 0;
}

static inline bool cljpd_same_text(const char* a, const char* b) {
    return a == b || (a != NULL && b != NULL && strcmp(a, b) == 0);
}

#endif // CLJPD_INTERNAL_H
