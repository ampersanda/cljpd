// Shows a program whose root is a column. Prints what each child fills, its size
// and its texts.

#include "cljpd_internal.h"
#include "pdui_test.h"

#include <stdio.h>

static void fill_rect(int x, int y, int width, int height, LCDColor color) {
    (void)x, (void)y, (void)width, (void)height;
    printf("fill:%s ", color == kColorWhite ? "white" : "other");
}

static void fill_polygon(int points, int* coords, LCDColor color, LCDPolygonFillRule rule) {
    (void)coords, (void)color, (void)rule;
    printf("polygon:%d ", points);
}

int main(void) {
    pdui_fake_reset();
    pdui_test_clear();
    pdui_fake.graphics.fillRect = fill_rect;
    pdui_fake.graphics.fillPolygon = fill_polygon;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    PduiWidget* root = cljpd_build(&pdui_test_arena, NULL);

    for (int i = 0; i < root->count; i++) {
        pdui_fake.drawn_count = 0;
        PduiSize size = pdui_pump_widget(root->children[i], 400.0f, 240.0f);
        printf("%gx%g", (double)size.width, (double)size.height);

        for (int j = 0; j < pdui_fake.drawn_count; j++)
            printf(" %s", pdui_fake.drawn[j].text);
        putchar('\n');
    }
}
