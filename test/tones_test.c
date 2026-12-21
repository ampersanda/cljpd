// Plays the tones example on the fake Playdate, and listens to the synth.

#include "cljpd_internal.h"
#include "pdui_test.h"

static float last_note;
static int notes_played;
static float depth;
static PDSynthSignalValue* modulator;
static int lfo;

static void play_note(PDSynth* s, MIDINote note, float volume, float length, uint32_t when) {
    PDUI_CHECK(s != NULL && volume > 0.0f && length > 0.0f && when == 0);
    last_note = note;
    notes_played++;
}
static int is_playing(PDSynth* s) {
    (void)s;
    return notes_played > 0;
}
static void set_modulator(PDSynth* s, PDSynthSignalValue* value) {
    (void)s;
    modulator = value;
}
static PDSynthLFO* new_lfo(LFOType type) {
    PDUI_CHECK(type == kLFOTypeSine);
    return (PDSynthLFO*)&lfo;
}
static void set_rate(PDSynthLFO* l, float rate) {
    (void)l, (void)rate;
}
static void set_depth(PDSynthLFO* l, float value) {
    (void)l;
    depth = value;
}
static const struct playdate_sound_lfo fake_lfo = {
    .newLFO = new_lfo, .setRate = set_rate, .setDepth = set_depth};

static void tap(const char* label) {
    pdui_tap(pdui_find_text(label));
    pdui_pump(cljpd_build, NULL);
}

PDUI_TEST(tones_play_and_remember) {
    pdui_fake.synth.playMIDINote = play_note;
    pdui_fake.synth.isPlaying = is_playing;
    pdui_fake.synth.setFrequencyModulator = set_modulator;
    pdui_fake.sound.lfo = &fake_lfo;
    eventHandler(&pdui_fake.api, kEventInit, 0);
    pdui_pump(cljpd_build, NULL);
    pdui_expect(pdui_find_text("quiet"), PDUI_FINDS_ONE);
    PDUI_CHECK(modulator == (PDSynthSignalValue*)&lfo);

    tap("lowest"); // nothing played yet: middle C
    PDUI_CHECK(last_note == 60.0f);
    tap("so");
    PDUI_CHECK(last_note == 67.0f);
    tap("mi");
    tap("so");
    pdui_expect(pdui_find_text("last: so mi so"), PDUI_FINDS_ONE);
    pdui_expect(pdui_find_text("playing"), PDUI_FINDS_ONE);
    tap("lowest");
    PDUI_CHECK(last_note == 64.0f);
    tap("do");
    tap("do");
    pdui_expect(pdui_find_text("last: do do so mi"), PDUI_FINDS_ONE); // the last four

    pdui_turn_crank(360.0f);
    pdui_pump(cljpd_build, NULL);
    PDUI_CHECK(depth > 0.09f && depth < 0.11f);
}

int main(void) {
    return pdui_run_tests(NULL);
}
