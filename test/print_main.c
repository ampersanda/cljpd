// Runs the first frame of a program, and prints what it logs.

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

int main(void) {
    pdui_fake_reset();
    pdui_test_clear();
    pdui_fake.system.logToConsole = print;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    cljpd_build(&pdui_test_arena, NULL);
}
