// Runs a compiled program: one tree per frame, with focus on the d-pad.

#include "cljpd.h"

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

PduiWidget* cljpd_build(PduiArena* arena, void* userdata) {
    (void)userdata;
    static unsigned int last;
    unsigned int now = cljpd_pd->system->getCurrentTimeMilliseconds();
    dt = pdui_clampf((float)(now - last) / 1000.0f, 0.0f, 0.1f); // the menu stops the game
    seconds += dt;
    last = now;
    cljpd_pd->system->getButtonState(&held, &pushed, NULL);
    cljpd_arena = arena;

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
