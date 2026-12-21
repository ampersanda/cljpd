// The runtime under each compiled program. The compiler reads this file: each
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

// A widget that updates and draws the sprites. Sprites clear the screen behind
// them, so put it first in a stack, over the full screen.
PduiWidget* cljpd_sprites(PduiArena* arena);

// Moves a sprite until it hits another one. The first sprite it hit, or NULL.
LCDSprite* cljpd_sprite_move(LCDSprite* sprite, float x, float y);

// A sprite whose collide rect overlaps the one of this sprite, or NULL.
LCDSprite* cljpd_sprite_overlap(LCDSprite* sprite);

// The text of a file, for one frame, or NULL. Looks in the data folder of the
// game first, then in the game.
const char* cljpd_read_text(const char* path);

// Replaces a file in the data folder. False when that fails, and then the old
// file is still there.
bool cljpd_write_text(const char* path, const char* text);

// Random numbers that differ in each game: from 0 up to 1, and whole ones below `end`.
float cljpd_rand(void);
int cljpd_rand_int(int end);

// Clojure's subs and clojure.string. They count bytes, and change only a-z.
const char* cljpd_text_part(const char* text, int start, int end);
const char* cljpd_text_upper(const char* text);
const char* cljpd_text_lower(const char* text);
const char* cljpd_text_trim(const char* text);
bool cljpd_text_blank(const char* text);
bool cljpd_text_includes(const char* text, const char* part);
bool cljpd_text_starts(const char* text, const char* part);
bool cljpd_text_ends(const char* text, const char* part);

// The number that a text starts with, or `other` when there is none.
int cljpd_parse_int(const char* text, int other);
float cljpd_parse_float(const char* text, float other);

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
