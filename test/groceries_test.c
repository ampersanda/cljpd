// Plays the groceries example on the fake Playdate.

#include "cljpd_internal.h"
#include "pdui_test.h"

static void frame(void) {
    pdui_pump(cljpd_build, NULL);
}

PDUI_TEST(checking_items_adds_up_and_clear_asks_first) {
    eventHandler(&pdui_fake.api, kEventInit, 0);
    frame();
    pdui_expect(pdui_find_text("Basket: $0.00"), PDUI_FINDS_ONE);
    pdui_expect(pdui_find_text("Clear"), PDUI_FINDS_NOTHING);

    pdui_press(kButtonDown);
    pdui_press(kButtonA); // the second row: its callback captured the index
    frame();
    pdui_expect(pdui_find_text("Basket: $3.00"), PDUI_FINDS_ONE);
    pdui_tap(pdui_find_text_containing("Coffee"));
    frame();
    pdui_expect(pdui_find_text("Basket: $11.00"), PDUI_FINDS_ONE);

    pdui_tap(pdui_find_text("Clear"));
    frame();
    pdui_expect(pdui_find_text("Start again?"), PDUI_FINDS_ONE);
    pdui_tap(pdui_find_text("No"));
    frame();
    pdui_expect(pdui_find_text("Start again?"), PDUI_FINDS_NOTHING);
    pdui_expect(pdui_find_text("Basket: $11.00"), PDUI_FINDS_ONE);

    pdui_tap(pdui_find_text("Clear"));
    frame();
    pdui_tap(pdui_find_text("Yes"));
    frame();
    pdui_expect(pdui_find_text("Basket: $0.00"), PDUI_FINDS_ONE);
    pdui_expect(pdui_find_text("Start again?"), PDUI_FINDS_NOTHING);
}

int main(void) {
    return pdui_run_tests(NULL);
}
