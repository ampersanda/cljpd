// Runs the first frame of a program on an SDK that prints its arguments, and
// calls each callback at once.

#include "cljpd_internal.h"
#include "pdui_test.h"

#include <stdarg.h>
#include <stdio.h>

static void print(const char* format, ...) {
    va_list args;
    va_start(args, format);
    vprintf(format, args);
    va_end(args);
    putchar('\n');
}

static PDMenuItem* add_item(const char* title, PDMenuItemCallbackFunction* callback, void* userdata) {
    print("item %s", title);
    callback(userdata);
    return NULL;
}
static PDMenuItem* add_check(
    const char* title, int value, PDMenuItemCallbackFunction* callback, void* userdata) {
    print("check %s %d", title, value);
    callback(userdata);
    return NULL;
}
static PDMenuItem* add_options(const char* title, const char** options, int count,
    PDMenuItemCallbackFunction* callback, void* userdata) {
    (void)callback, (void)userdata;
    printf("options %s", title);
    for (int i = 0; i < count; i++)
        printf(" %s", options[i]);
    putchar('\n');
    return NULL;
}
static void accelerometer(float* x, float* y, float* z) {
    *x = 0.5f, *y = -1.0f, *z = 0.0f;
}

static int draw_text(const void* text, size_t len, PDStringEncoding encoding, int x, int y) {
    print("draw %s %d %s %d %d", text, (int)len, encoding == kUTF8Encoding ? "utf8" : "other", x, y);
    return 0;
}
static void set_tiles(LCDTileMap* map, uint16_t* indexes, int count, int row_width) {
    (void)map;
    printf("tiles");
    for (int i = 0; i < count; i++)
        printf(" %d", indexes[i]);
    print(" row %d", row_width);
}

static LCDSprite* const sprite = (LCDSprite*)&pdui_fake; // never read
static LCDSprite* new_sprite(void) {
    return sprite;
}
static void set_bounds(LCDSprite* s, PDRect r) {
    (void)s;
    print("bounds %g %g %g %g", (double)r.x, (double)r.y, (double)r.width, (double)r.height);
}
static void set_response(LCDSprite* s, LCDSpriteCollisionFilterProc* f) {
    print(f(s, s) == kCollisionTypeBounce ? "bounce" : "overlap");
}
static void move_by(LCDSprite* s, float x, float y) {
    (void)s;
    print("move %g %g", (double)x, (double)y);
}
static void set_update(LCDSprite* s, LCDSpriteUpdateFunction* f) {
    f(s);
}
static SpriteCollisionInfo* move_freely(LCDSprite* s, float x, float y, float* ax, float* ay, int* count) {
    (void)s;
    *ax = x, *ay = y, *count = 0;
    return NULL;
}

int main(void) {
    const struct playdate_sprite sprites = { .newSprite = new_sprite,
        .setBounds = set_bounds,
        .setCollisionResponseFunction = set_response,
        .setUpdateFunction = set_update,
        .moveBy = move_by,
        .moveWithCollisions = move_freely };
    pdui_fake_reset();
    pdui_test_clear();
    pdui_fake.system.logToConsole = print;
    pdui_fake.system.addMenuItem = add_item;
    pdui_fake.system.addCheckmarkMenuItem = add_check;
    pdui_fake.system.addOptionsMenuItem = add_options;
    pdui_fake.system.getAccelerometer = accelerometer;
    pdui_fake.graphics.drawText = draw_text;
    pdui_fake.tilemap.setTiles = set_tiles;
    pdui_fake.api.sprite = &sprites;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    cljpd_build(&pdui_test_arena, NULL);
}
