// The runtime under every compiled program. The compiler reads this file: each
// function here can be called from a program, without the cljpd_ prefix.

#ifndef CLJPD_H
#define CLJPD_H

#include "pdui.h"

#include <stdbool.h>
#include <string.h>

// Seconds since the game started, and since the last frame.
float cljpd_seconds(void);
float cljpd_dt(void);

// Degrees the crank turned since the last frame.
float cljpd_crank(void);

// Whether a button went down in this frame, and whether one is down.
bool cljpd_pressed(PDButtons button);
bool cljpd_held(PDButtons button);

void cljpd_log(const char* text);

// ---------------------------------------------------------------------------
// Used by the compiled code
// ---------------------------------------------------------------------------

#define CLJPD_MAX_CHILDREN 128 // in one list that contains a `for`

extern PlaydateAPI* cljpd_pd;
extern PduiArena* cljpd_arena;

// Builds the tree: calls `app` from the program. Fits pdui_pump in pdui_test.
PduiWidget* cljpd_build(PduiArena* arena, void* userdata);

// clang-format off
extern PduiWidget* (*const cljpd_app)(void);
// clang-format on

#endif // CLJPD_H
