// Runs a compiled program: one tree per frame, with focus on the d-pad.

#include "cljpd_internal.h"

#include <ctype.h>
#include <stdlib.h>

#define ARENA_BYTES (128 * 1024)

PlaydateAPI* cljpd_pd;
PduiArena* cljpd_arena;

static PDButtons held;
static PDButtons pushed;
static float seconds;
static float dt;

float cljpd_seconds(void) {
    return seconds;
}

float cljpd_dt(void) {
    return dt;
}

float cljpd_crank(void) {
    return cljpd_pd->system->getCrankChange();
}

bool cljpd_pressed(PDButtons button) {
    return (pushed & button) != 0;
}

bool cljpd_held(PDButtons button) {
    return (held & button) != 0;
}

void cljpd_log(const char* text) {
    cljpd_pd->system->logToConsole("%s", text);
}

static void paint_sprites(PlaydateAPI* pd, PduiRect bounds, void* userdata) {
    (void)bounds;
    (void)userdata;
    pd->sprite->setAlwaysRedraw(1); // each frame starts with a clear screen
    pd->sprite->updateAndDrawSprites();
}

PduiWidget* cljpd_sprites(PduiArena* arena) {
    return pdui_custom_paint(arena, paint_sprites, NULL);
}

// ponytail: only the first hit, return them all when a game needs more.
LCDSprite* cljpd_sprite_move(LCDSprite* sprite, float x, float y) {
    float actual_x, actual_y;
    int count = 0;
    SpriteCollisionInfo* hits =
        cljpd_pd->sprite->moveWithCollisions(sprite, x, y, &actual_x, &actual_y, &count);
    LCDSprite* first = hits != NULL && count > 0 ? hits[0].other : NULL;

    if (hits != NULL)
        cljpd_pd->system->realloc(hits, 0);

    return first;
}

LCDSprite* cljpd_sprite_overlap(LCDSprite* sprite) {
    int count = 0;
    LCDSprite** hits = cljpd_pd->sprite->overlappingSprites(sprite, &count);
    LCDSprite* first = hits != NULL && count > 0 ? hits[0] : NULL;

    if (hits != NULL)
        cljpd_pd->system->realloc(hits, 0);

    return first;
}

// Where a new version of a file is written before it takes the place of the old one.
static const char* draft_of(const char* path) {
    return pdui_arena_printf(cljpd_arena, "%s.new", path);
}

const char* cljpd_read_text(const char* path) {
    const struct playdate_file* files = cljpd_pd->file;

    if (path == NULL)
        return NULL;
    SDFile* file = files->open(path, kFileReadData);

    if (file == NULL) { // the game stopped while cljpd_write_text replaced the file
        const char* draft = draft_of(path);
        file = draft != NULL ? files->open(draft, kFileReadData) : NULL;
    }

    if (file == NULL)
        file = files->open(path, kFileRead);

    if (file == NULL)
        return NULL;
    files->seek(file, 0, SEEK_END);
    int size = files->tell(file);
    files->seek(file, 0, SEEK_SET);
    char* text = size >= 0 ? pdui_arena_alloc(cljpd_arena, (size_t)size + 1) : NULL;
    int done = 0;

    while (text != NULL && done < size) {
        int n = files->read(file, text + done, (unsigned int)(size - done));

        if (n <= 0)
            text = NULL;
        else
            done += n;
    }
    files->close(file);

    if (text != NULL)
        text[size] = '\0';

    return text;
}

bool cljpd_write_text(const char* path, const char* text) {
    const struct playdate_file* files = cljpd_pd->file;

    if (path == NULL || text == NULL)
        return false;
    // A full disk or a dead battery must not leave half a file.
    const char* draft = draft_of(path);
    SDFile* file = draft != NULL ? files->open(draft, kFileWrite) : NULL;

    if (file == NULL)
        return false;
    int size = (int)strlen(text);
    bool written = files->write(file, text, (unsigned int)size) == size;
    written = files->close(file) == 0 && written;

    if (!written) {
        files->unlink(draft, 0);

        return false;
    }
    // On a Playdate, rename fails when the file exists, unlike in the Simulator.
    files->unlink(path, 0);

    return files->rename(draft, path) == 0;
}

const char* cljpd_keep(const char* text) {
    size_t size = cljpd_length(text) + 1;
    char* copy = text != NULL ? cljpd_pd->system->realloc(NULL, size) : NULL;

    if (copy != NULL)
        memcpy(copy, text, size);

    return copy;
}

float cljpd_rand(void) {
    static PduiRandom random;

    if (random.state == 0)
        random.state = cljpd_pd->system->getSecondsSinceEpoch(NULL) ^
                       (cljpd_pd->system->getCurrentTimeMilliseconds() << 16) ^ 1u;
    float value = pdui_randomf(&random, 0.0f, 1.0f);

    return value < 1.0f ? value : 0.0f;
}

int cljpd_rand_int(int end) {
    return (int)(cljpd_rand() * (float)end);
}

const char* cljpd_text_part(const char* text, int start, int end) {
    int size = (int)cljpd_length(text);

    if (start < 0 || end > size || start > end) {
        cljpd_pd->system->error("%d to %d is outside a text of %d", start, end, size);

        return "";
    }

    return pdui_arena_printf(cljpd_arena, "%.*s", end - start, text + start);
}

static const char* change_case(const char* text, int (*change)(int)) {
    char* copy = text != NULL ? pdui_arena_alloc(cljpd_arena, strlen(text) + 1) : NULL;

    if (copy != NULL)
        for (size_t i = 0; i <= strlen(text); i++)
            copy[i] = (char)((unsigned char)text[i] < 128 ? change(text[i]) : text[i]);

    return copy;
}

const char* cljpd_text_upper(const char* text) {
    return change_case(text, toupper);
}

const char* cljpd_text_lower(const char* text) {
    return change_case(text, tolower);
}

const char* cljpd_text_trim(const char* text) {
    int start = 0, end = (int)cljpd_length(text);

    while (start < end && isspace((unsigned char)text[start]))
        start++;

    while (end > start && isspace((unsigned char)text[end - 1]))
        end--;

    return cljpd_text_part(text, start, end);
}

bool cljpd_text_blank(const char* text) {
    return cljpd_length(cljpd_text_trim(text)) == 0;
}

bool cljpd_text_includes(const char* text, const char* part) {
    return text != NULL && part != NULL && strstr(text, part) != NULL;
}

bool cljpd_text_starts(const char* text, const char* part) {
    return text != NULL && part != NULL && strncmp(text, part, strlen(part)) == 0;
}

bool cljpd_text_ends(const char* text, const char* part) {
    size_t size = cljpd_length(text), tail = cljpd_length(part);

    return size >= tail && cljpd_same_text(text != NULL ? text + size - tail : NULL, part);
}

int cljpd_parse_int(const char* text, int other) {
    char* end = NULL;
    long number = text != NULL ? strtol(text, &end, 10) : 0;

    return end != text ? (int)number : other;
}

float cljpd_parse_float(const char* text, float other) {
    char* end = NULL;
    float number = text != NULL ? strtof(text, &end) : 0.0f;

    return end != text ? number : other;
}

PduiWidget* cljpd_build(PduiArena* arena, void* userdata) {
    (void)userdata;
    static unsigned int last;
    static bool started;
    unsigned int now = cljpd_pd->system->getCurrentTimeMilliseconds();
    dt = pdui_clampf((float)(now - last) / 1000.0f, 0.0f, 0.1f); // the menu stops the game
    seconds += dt;
    last = now;
    cljpd_pd->system->getButtonState(&held, &pushed, NULL);
    cljpd_arena = arena;

    if (!started) {
        started = true;
        cljpd_start();
    }

    return cljpd_app();
}

static int update(void* userdata) {
    (void)userdata;
    static uint8_t memory[ARENA_BYTES];
    static PduiArena arena;
    static int focus;

    if (arena.base == NULL)
        pdui_arena_init(&arena, memory, sizeof(memory));
    pdui_arena_reset(&arena);
    PduiWidget* root = cljpd_build(&arena, NULL);

    if (focus >= pdui_focus_apply(root, focus)) {
        focus = 0; // the focused button is gone
        pdui_focus_apply(root, focus);
    }
    cljpd_pd->graphics->clear(kColorWhite);
    pdui_render_frame(root, cljpd_pd);
    pdui_dispatch_press(root, pushed);
    focus = pdui_focus_move(root, focus, pushed);

    return 1;
}

#ifdef _WINDLL
__declspec(dllexport)
#endif
int eventHandler(PlaydateAPI* pd, PDSystemEvent event, uint32_t arg) {
    (void)arg;

    if (event == kEventInit) {
        cljpd_pd = pd;
        pdui_init(pd);
        pd->system->setUpdateCallback(update, NULL);
    }

    return 0;
}
