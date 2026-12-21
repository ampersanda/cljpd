// Reads and writes JSON for to-json and from-json. The SDK has a JSON reader
// too, but the values here have types that are known when the program is compiled.

#include "cljpd_internal.h"

#include <ctype.h>
#include <limits.h>
#include <stdlib.h>

// ---------------------------------------------------------------------------
// Writing
// ---------------------------------------------------------------------------

static struct {
    char* text; // kept for the next time
    size_t size, room;
    bool failed;
} out;

void cljpd_json_start(void) {
    out.size = 0;
    out.failed = false;
}

static void add(const char* text, size_t size) {
    if (out.size + size > out.room) {
        size_t room = 2 * (out.size + size);
        char* larger = cljpd_pd->system->realloc(out.text, room);

        if (larger == NULL) {
            out.failed = true;

            return;
        }
        out.text = larger;
        out.room = room;
    }
    memcpy(out.text + out.size, text, size);
    out.size += size;
}

void cljpd_json_raw(const char* json) {
    if (json != NULL)
        add(json, strlen(json));
    else
        out.failed = true; // the arena was full
}

void cljpd_json_float(float number) {
    // JSON has no infinity. 9 digits give back the same float.
    cljpd_json_raw(isfinite(number) ? pdui_arena_printf(cljpd_arena, "%.9g", (double)number) : "null");
}

void cljpd_json_int(int number) {
    cljpd_json_raw(pdui_arena_printf(cljpd_arena, "%d", number));
}

void cljpd_json_text(const char* text) {
    if (text == NULL) {
        cljpd_json_raw("null");

        return;
    }
    cljpd_json_raw("\"");

    for (; *text != '\0'; text++) {
        if ((unsigned char)*text < 32)
            cljpd_json_raw(pdui_arena_printf(cljpd_arena, "\\u%04x", *text));
        else {
            if (*text == '"' || *text == '\\')
                add("\\", 1);
            add(text, 1);
        }
    }
    cljpd_json_raw("\"");
}

const char* cljpd_json_end(void) {
    char* copy = out.failed ? NULL : pdui_arena_alloc(cljpd_arena, out.size + 1);

    if (copy != NULL) {
        memcpy(copy, out.text, out.size);
        copy[out.size] = '\0';
    }

    return copy;
}

// ---------------------------------------------------------------------------
// Reading
//
// A value is a pointer to where it starts in the text, or NULL when it is not
// there. Files and servers can send anything, so nothing here trusts the text.
// ---------------------------------------------------------------------------

const char* cljpd_json_value(const char* text) {
    return text != NULL ? text + strspn(text, " \t\r\n") : NULL;
}

static const char* after_text(const char* json) {
    for (json++; *json != '\0' && *json != '"'; json++)
        if (*json == '\\' && json[1] != '\0')
            json++;

    return *json == '"' ? json + 1 : json;
}

// The first thing after a value that is not space.
static const char* after(const char* json) {
    int depth = 0;

    do {
        if (*json == '"')
            json = after_text(json);
        else {
            depth += *json == '{' || *json == '[';
            depth -= *json == '}' || *json == ']';
            json++;
        }
    } while (*json != '\0' && (depth > 0 || strchr(",]}", *json) == NULL));

    return json;
}

const char* cljpd_json_field(const char* json, const char* key) {
    if (json == NULL || *json != '{')
        return NULL;
    size_t size = strlen(key);

    do {
        const char* name = cljpd_json_value(json + 1);

        if (*name != '"')
            return NULL;
        const char* colon = cljpd_json_value(after_text(name));

        if (*colon != ':')
            return NULL;
        const char* value = cljpd_json_value(colon + 1);

        if (*value == '\0')
            return NULL;

        if (strncmp(name + 1, key, size) == 0 && name[size + 1] == '"')
            return value;
        json = after(value);
    } while (*json == ',');

    return NULL;
}

bool cljpd_json_is_array(const char* json) {
    return json != NULL && *json == '[';
}

const char* cljpd_json_first(const char* json) {
    const char* item = cljpd_json_is_array(json) ? cljpd_json_value(json + 1) : NULL;

    return item != NULL && *item != ']' && *item != '\0' ? item : NULL;
}

const char* cljpd_json_next(const char* item) {
    const char* end = after(item);

    return *end == ',' && *(end = cljpd_json_value(end + 1)) != '\0' ? end : NULL;
}

static bool is_number(const char* json) {
    return json != NULL && (*json == '-' || (*json >= '0' && *json <= '9'));
}

float cljpd_json_to_float(const char* json, float other) {
    return is_number(json) ? strtof(json, NULL) : other;
}

int cljpd_json_to_int(const char* json, int other) {
    double number = is_number(json) ? strtod(json, NULL) : (double)other;

    return number >= INT_MIN && number <= INT_MAX ? (int)number : other;
}

bool cljpd_json_to_bool(const char* json, bool other) {
    return json != NULL && (*json == 't' || *json == 'f') ? *json == 't' : other;
}

// The number in \u0041, from its digits, or -1.
static int unit(const char* digits) {
    char hex[5] = { 0 };

    for (int i = 0; i < 4; i++) {
        if (!isxdigit((unsigned char)digits[i]))
            return -1;
        hex[i] = digits[i];
    }

    return (int)strtol(hex, NULL, 16);
}

static char* add_utf8(char* to, int c) {
    static const int first[] = { 0, 0xc0, 0xe0, 0xf0 };
    int more = c < 0x80 ? 0 : c < 0x800 ? 1 : c < 0x10000 ? 2 : 3;
    *to++ = (char)(first[more] | (c >> (6 * more)));

    while (more-- > 0)
        *to++ = (char)(0x80 | ((c >> (6 * more)) & 0x3f));

    return to;
}

// Adds what an escape stands for. `json` is after the backslash. Gives its last character.
static const char* read_escape(const char* json, char** to) {
    static const char* const letters = "nrtbf";
    const char* letter = strchr(letters, *json);

    if (*json != 'u') {
        *(*to)++ = letter != NULL ? "\n\r\t\b\f"[letter - letters] : *json;

        return json;
    }
    int c = unit(json + 1);

    if (c <= 0)
        return json;
    json += 4;

    if (c >= 0xd800 && c < 0xdc00 && json[1] == '\\' && json[2] == 'u') { // the first half of a pair
        int low = unit(json + 3);

        if (low >= 0xdc00 && low < 0xe000) {
            c = 0x10000 + ((c - 0xd800) << 10) + (low - 0xdc00);
            json += 6;
        }
    }
    *to = add_utf8(*to, c);

    return json;
}

const char* cljpd_json_to_text(const char* json, const char* other) {
    if (json != NULL && *json == 'n')
        return NULL;

    if (json == NULL || *json != '"')
        return other;
    char* text = pdui_arena_alloc(cljpd_arena, (size_t)(after_text(json) - json)); // escapes only get shorter
    char* to = text;

    if (text == NULL)
        return other;

    for (json++; *json != '\0' && *json != '"'; json++) {
        if (*json == '\\' && json[1] != '\0')
            json = read_escape(json + 1, &to);
        else
            *to++ = *json;
    }
    *to = '\0';

    return text;
}

int cljpd_json_to_keyword(const char* json, const char* const* names, int count, int other) {
    const char* name = cljpd_json_to_text(json, NULL);

    for (int i = 0; name != NULL && i < count; i++)
        if (strcmp(names[i], name) == 0)
            return i;

    return other;
}
