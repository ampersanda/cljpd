// Plays the sparks example on the fake Playdate.

#include "cljpd_internal.h"
#include "pdui_test.h"

PDUI_TEST(sparks_launch_stop_at_the_limit_and_fall_away) {
    eventHandler(&pdui_fake.api, kEventInit, 0);
    pdui_pump(cljpd_build, NULL);
    pdui_expect(pdui_find_text_containing("0 sparks"), PDUI_FINDS_ONE);

    pdui_press(kButtonA);
    pdui_pump(cljpd_build, NULL);
    pdui_expect(pdui_find_text_containing("10 sparks"), PDUI_FINDS_ONE);

    for (int i = 0; i < 10; i++)
        pdui_press(kButtonA);
    pdui_pump(cljpd_build, NULL);
    pdui_expect(pdui_find_text_containing("60 sparks"), PDUI_FINDS_ONE);

    pdui_turn_crank(-100.0f);
    pdui_pump(cljpd_build, NULL);
    PDUI_CHECK(pdui_find_kind(PDUI_WIDGET_BUTTON).rect.x == 90.0f);

    pdui_pump_for(cljpd_build, NULL, 4.0f);
    pdui_expect(pdui_find_text_containing("0 sparks"), PDUI_FINDS_ONE);
    pdui_expect(pdui_find_text_containing("60 sparks"), PDUI_FINDS_NOTHING);
}

int main(void) {
    return pdui_run_tests(NULL);
}
