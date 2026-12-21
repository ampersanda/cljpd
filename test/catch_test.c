// Plays the catch example on the fake Playdate, with sprites and files made here.

#include "cljpd_internal.h"
#include "pdui_test.h"

#include <stdlib.h>

struct LCDSprite {
    float x, y;
};
static LCDSprite sprites[8]; // the basket comes first
static int sprite_count;
static int frames_drawn;

static LCDSprite* new_sprite(void) {
    return &sprites[sprite_count++];
}
static void ignore_sprite(LCDSprite* s) {
    (void)s;
}
static void set_size(LCDSprite* s, float w, float h) {
    (void)s, (void)w, (void)h;
}
static void set_rect(LCDSprite* s, PDRect r) {
    (void)s;
    PDUI_CHECK(r.width > 0.0f && r.height > 0.0f);
}
static void set_draw(LCDSprite* s, LCDSpriteDrawFunction* f) {
    f(s, PDRectMake(0, 0, 5, 5), PDRectMake(0, 0, 5, 5));
}
static void move_to(LCDSprite* s, float x, float y) {
    s->x = x, s->y = y;
}
static void move_by(LCDSprite* s, float x, float y) {
    s->x += x, s->y += y;
}
static void get_position(LCDSprite* s, float* x, float* y) {
    *x = s->x, *y = s->y;
}
static LCDSprite** overlapping(LCDSprite* s, int* count) {
    if (s->y < 215.0f || s->y > 235.0f || s->x < sprites[0].x - 30.0f || s->x > sprites[0].x + 30.0f)
        return NULL;
    LCDSprite** hits = cljpd_pd->system->realloc(NULL, sizeof(*hits));
    hits[0] = &sprites[0];
    *count = 1;
    return hits;
}
static void always(int flag) {
    (void)flag;
}
static void draw_all(void) {
    frames_drawn++;
}

static char disk[2][32]; // best.txt and best.txt.new
static bool exists[2];
static bool disk_full;
static int position;

static int slot(const char* path) {
    return strcmp(path, "best.txt") == 0 ? 0 : 1;
}
static SDFile* open_file(const char* path, FileOptions mode) {
    int i = slot(path);
    position = 0;
    if (mode == kFileWrite)
        memset(disk[i], 0, sizeof(disk[i])), exists[i] = true;
    return exists[i] && mode != kFileRead ? disk[i] : NULL; // nothing comes with the game
}
static int unlink_file(const char* path, int recursive) {
    (void)recursive;
    exists[slot(path)] = false;
    return 0;
}
static int close_file(SDFile* f) {
    (void)f;
    return 0;
}
static int write_file(SDFile* f, const void* data, unsigned int n) {
    if (disk_full)
        return 0;
    memcpy(f, data, n);
    return (int)n;
}
static int read_file(SDFile* f, void* data, unsigned int n) {
    (void)n;
    *(char*)data = ((char*)f)[position++]; // short reads are allowed
    return 1;
}
static int seek_file(SDFile* f, int pos, int whence) {
    position = whence == SEEK_END ? (int)strlen(f) : pos;
    return 0;
}
static int tell_file(SDFile* f) {
    (void)f;
    return position;
}
static int rename_file(const char* from, const char* to) {
    if (exists[slot(to)])
        return -1; // as on a Playdate; the Simulator replaces the file
    memcpy(disk[slot(to)], disk[slot(from)], sizeof(disk[0]));
    exists[slot(to)] = true, exists[slot(from)] = false;
    return 0;
}

static PDMenuItemCallbackFunction* menu;
static PDMenuItem* add_menu(const char* title, PDMenuItemCallbackFunction* f, void* userdata) {
    PDUI_CHECK(strcmp(title, "forget best") == 0 && userdata == NULL);
    menu = f;
    return NULL;
}

static const struct playdate_sprite fake_sprites = {
    .newSprite = new_sprite, .addSprite = ignore_sprite, .setSize = set_size,
    .setCollideRect = set_rect, .setDrawFunction = set_draw, .moveTo = move_to,
    .moveBy = move_by, .getPosition = get_position, .overlappingSprites = overlapping,
    .setAlwaysRedraw = always, .updateAndDrawSprites = draw_all,
};
static const struct playdate_file fake_files = {
    .open = open_file, .close = close_file, .write = write_file, .read = read_file,
    .seek = seek_file, .tell = tell_file, .rename = rename_file,
    .unlink = unlink_file,
};

static void frame(void) {
    pdui_pump(cljpd_build, NULL);
}

PDUI_TEST(catch_scores_saves_and_forgets) {
    pdui_fake.api.sprite = &fake_sprites;
    pdui_fake.api.file = &fake_files;
    pdui_fake.system.addMenuItem = add_menu;
    strcpy(disk[0], "12");
    exists[0] = true;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    frame();
    pdui_expect(pdui_find_text("Score 0  Best 12"), PDUI_FINDS_ONE);
    PDUI_CHECK(sprite_count == 4);
    PDUI_CHECK(frames_drawn > 0);

    pdui_turn_crank(-1000.0f);
    frame();
    PDUI_CHECK(sprites[0].x == 24.0f);
    pdui_turn_crank(0.0f);

    for (int i = 1; i <= 13; i++) {
        move_to(&sprites[1], 24.0f, 220.0f);
        frame();
        PDUI_CHECK(sprites[1].y < 0.0f); // back at the top
    }
    pdui_expect(pdui_find_text("Score 13  Best 13"), PDUI_FINDS_ONE);
    PDUI_CHECK(strcmp(disk[0], "13") == 0);

    disk_full = true;
    move_to(&sprites[1], 24.0f, 220.0f);
    frame();
    PDUI_CHECK(exists[0] && strcmp(disk[0], "13") == 0); // the old file is still there
    PDUI_CHECK(!exists[1]);
    disk_full = false;

    move_to(&sprites[2], 300.0f, 260.0f);
    frame();
    pdui_expect(pdui_find_text("Score 0  Best 14"), PDUI_FINDS_ONE);

    menu(NULL);
    frame();
    pdui_expect(pdui_find_text("Score 0  Best 0"), PDUI_FINDS_ONE);
    PDUI_CHECK(strcmp(disk[0], "0") == 0);

    // The game stopped after the old file went and before the new one took its name.
    strcpy(disk[1], "21");
    exists[0] = false, exists[1] = true;
    PDUI_CHECK(strcmp(cljpd_read_text("best.txt"), "21") == 0);
}

int main(void) {
    return pdui_run_tests(NULL);
}
