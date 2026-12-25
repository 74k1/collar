/* One four-row voice field, shared by the editor and the settings preview. */
#include <stdbool.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

enum { voice_rows = 4, voice_width = 68, hist_len = 144,
       grain_count = 240, ember_count = 64, ring_count = 18 };

typedef struct {
    float t, dt, level, zcr, presence, flow, cursor, backlog;
    int caret, line;
    bool listening, finishing, onset;
} VoiceSignal;

static struct Cell { uint8_t dots, tone, prio; const char *glyph; } cells[voice_rows][voice_width];
static struct Grain { float x, y, phase, speed; } grains[grain_count];
static struct Ember { float x, y, vx, vy, heat, cool, phase; } embers[ember_count];
static struct Ring { float radius, speed, strength, life; bool inward; } rings[ring_count];
static float voice_hist[hist_len], zcr_hist[hist_len];
static float hist_acc, ember_acc, ring_acc;
static int voice_cols;
static uint32_t voice_seed;

static float voice_clamp(float x, float lo, float hi) {
    return fminf(hi, fmaxf(x, lo));
}

static float voice_hash01(int n) {
    uint32_t x = (uint32_t)n;
    x ^= x >> 16;
    x *= 0x7feb352du;
    x ^= x >> 15;
    x *= 0x846ca68bu;
    x ^= x >> 16;
    return (x & 0xffffffu) / (float)(0x1000000u);
}

static float voice_unit(void) { return voice_hash01(++voice_seed); }

static void voice_dot(float x, float y, uint8_t tone) {
    int i = (int)(lroundf(x)), j = (int)(lroundf(y));
    if (i < 0 || i >= voice_cols * 2 || j < 0 || j >= voice_rows * 4) return;
    static const uint8_t bits[] = {1, 8, 2, 16, 4, 32, 64, 128};
    struct Cell *c = &cells[j / 4][i / 2];
    c->dots |= bits[(j % 4) * 2 + i % 2];
    c->tone = fmaxf(c->tone, tone);
}

static void voice_stroke_v(int px, float y0, float y1, uint8_t tone) {
    int a = (int)(lroundf(fminf(y0, y1)));
    int b = (int)(lroundf(fmaxf(y0, y1)));
    for (int y = a; y <= b; ++y) voice_dot((float)(px), (float)(y), tone);
}

static void voice_put(int col, int row, const char *glyph, uint8_t tone, uint8_t prio) {
    if (col < 0 || col >= voice_cols || row < 0 || row >= voice_rows) return;
    struct Cell *c = &cells[row][col];
    if (!c->glyph || prio >= c->prio) {
        c->glyph = glyph;
        c->tone = tone;
        c->prio = prio;
    }
}

static float voice_sample(const float *buf, float idx) {
    if (idx <= 0.f) return buf[0];
    int i = (int)(idx);
    if (i >= hist_len - 1) return buf[hist_len - 1];
    float f = idx - i;
    return buf[i] * (1.f - f) + buf[i + 1] * f;
}

static void spawn_ember(int w, VoiceSignal s, bool near_cursor, float boost) {
    int slot = 0;
    for (int i = 1; i < ember_count; ++i)
        if (embers[i].heat < embers[slot].heat) slot = i;
    struct Ember *e = &embers[slot];
    if (near_cursor && s.caret < w - 3) {
        e->x = (float)(s.caret) + 1.6f + voice_unit() * 8.f;
        e->y = (float)(s.line) + (voice_unit() - 0.3f) * 0.8f;
        e->vx = 3.5f + voice_unit() * 5.5f;
        e->vy = (voice_unit() - 0.45f) * 1.4f;
    } else {
        float u = (voice_unit() + voice_unit() - 1.f) * 0.44f;
        float anchor = 0.5f * w + (s.cursor - 0.5f * w) * 0.35f;
        e->x = voice_clamp(anchor + u * w, 1.f, (float)(w - 2));
        e->y = (float)(voice_rows) - 0.15f - voice_unit() * 0.4f;
        e->vx = (voice_unit() - 0.35f) * 3.5f;
        e->vy = -(0.6f + voice_unit() * 1.6f);
    }
    e->heat = voice_clamp(0.24f + s.level * 0.75f + boost + (voice_unit() - 0.35f) * 0.25f, 0.18f, 1.f);
    e->cool = 0.42f + voice_unit() * 0.45f;
    e->phase = voice_unit() * 6.283f;
}

static void spawn_ring(float radius, float speed, float strength, bool inward) {
    int slot = 0;
    for (int i = 1; i < ring_count; ++i)
        if (rings[i].life < rings[slot].life) slot = i;
    rings[slot] = (struct Ring){radius, speed, strength, 1.f, inward};
}

static void voice_step(int w, VoiceSignal s) {
    hist_acc += s.dt;
    const float tick = 0.028f;
    while (hist_acc >= tick) {
        for (int i = hist_len - 1; i > 0; --i) {
            voice_hist[i] = voice_hist[i - 1];
            zcr_hist[i] = zcr_hist[i - 1];
        }
        voice_hist[0] = s.listening ? s.level : s.level * 0.45f;
        zcr_hist[0] = s.listening ? s.zcr : 0.f;
        hist_acc -= tick;
    }

    // Update embers
    for (int i = 0; i < ember_count; ++i) {
        struct Ember *e = &embers[i];
        if (e->heat <= 0.f) continue;
        e->x += (e->vx + sinf(s.t * 3.8f + e->phase) * 0.9f) * s.dt;
        e->y += e->vy * s.dt;
        if (s.finishing) {
            e->x += ((float)(s.caret + 1) - e->x) * fminf(1.f, s.dt * 1.4f);
            e->y += ((float)(s.line) - e->y) * fminf(1.f, s.dt * 1.1f);
        }
        e->heat -= e->cool * s.dt;
    }
    if (s.listening) {
        ember_acc += s.dt * (4.f + s.level * 32.f);
        while (ember_acc >= 1.f) {
            spawn_ember(w, s, voice_unit() < 0.48f, 0.f);
            ember_acc -= 1.f;
        }
        if (s.onset) {
            for (int i = 0; i < 4; ++i) spawn_ember(w, s, i < 2, 0.25f);
        }
    }

    // Update ripple rings
    for (int i = 0; i < ring_count; ++i) {
        struct Ring *r = &rings[i];
        if (r->life <= 0.f) continue;
        if (!r->inward) {
            r->radius += r->speed * s.dt;
            r->life -= s.dt * 0.82f;
        } else {
            r->radius -= r->speed * s.dt;
            r->life -= s.dt * 0.90f;
            if (r->radius <= 0.5f) r->life = 0.f;
        }
    }
    ring_acc += s.dt;
    if (s.listening) {
        if (s.onset && ring_acc >= 0.22f) {
            spawn_ring(1.f, 18.f + s.level * 12.f, fmaxf(0.45f, s.level), false);
            ring_acc = 0.f;
        } else if (ring_acc >= 0.38f && s.level > 0.12f) {
            spawn_ring(1.f, 16.f + s.level * 9.f, s.level * 0.8f, false);
            ring_acc = 0.f;
        }
    } else if (s.finishing && ring_acc >= 0.44f) {
        spawn_ring(fminf(22.f, w * 0.38f), 20.f, 0.7f, true);
        ring_acc = 0.f;
    }
}

static void draw_dust(int w, VoiceSignal s) {
    float avail = (3 - s.line) * 4;
    float cx = (float)(w);
    float base = (float)(voice_rows * 4) - 0.6f;
    float max_h = fminf(avail + 1.4f, 10.5f);

    for (int i = 0; i < grain_count; ++i) {
        struct Grain g = grains[i];
        float dir = g.phase > 3.1415f ? 1.f : -1.f;
        float u = fmodf(g.x + 1.f + s.t * (0.04f + 0.03f * g.speed) * dir + 100.f, 2.f) - 1.f;
        u *= 0.90f;
        if (fabsf(u) > s.presence) continue;
        if (fabsf(u) > 0.52f && (i & 1)) continue;
        float h_sig = voice_sample(voice_hist, fabsf(u) * 48.f);
        float z_sig = voice_sample(zcr_hist, fabsf(u) * 48.f);
        if (s.finishing) {
            u *= 0.78f + 0.16f * sinf(s.t * 2.4f + g.phase);
            h_sig = fmaxf(h_sig, 0.24f);
        }
        float swell = 0.7f + (0.22f + h_sig * 0.98f) * max_h * expf(-3.4f * u * u);
        float h = s.presence * swell;
        float lift = powf(g.y, 0.72f) * (0.82f + 0.26f * sinf(s.t * 4.6f + g.phase));
        float px = cx + w * u + sinf(g.phase + s.t * 2.8f) * (1.2f + h * 0.15f);
        float py = base - lift * h;
        uint8_t tone = (lift > 0.78f && (h_sig > 0.38f || z_sig > 0.16f || s.finishing)) ? 2
                     : (lift > 0.48f ? 1 : 0);
        voice_dot(px, py, tone);
    }

    // Airy inline stardust wake right ahead of the caret, drifting leftward to crystallize
    if (s.flow > 0.f || s.listening || s.finishing) {
        float start_px = (float)(s.caret * 2 + 2);
        float wake = (12.f + s.backlog * 14.f + s.level * 16.f) * s.presence;
        for (int i = 0; i < 28; ++i) {
            struct Grain g = grains[i];
            float p = fmodf(g.y + s.t * (0.90f + g.speed * 0.4f), 1.f);
            float px = start_px + (1.f - p) * wake + sinf(s.t * 5.f + g.phase) * 1.4f;
            float spread = (1.85f - p * 0.85f) * (0.65f + s.level * 0.55f);
            float py = s.line * 4.f + 1.8f + g.x * spread;
            uint8_t tone = p > 0.58f ? 2 : (p > 0.28f ? 1 : 0);
            voice_dot(px, py, tone);
        }
        // Subtle rising stream from bottom cloud when vertical room exists
        if (avail >= 8.f && s.flow > 0.f) {
            float target_x = fmaxf(s.cursor, (float)(s.caret)) * 2.f + 2.f;
            for (int i = 28; i < 46; ++i) {
                struct Grain g = grains[i];
                float p = fmodf(g.y + s.t * 1.25f, 1.f);
                if (p > s.flow && s.presence == 1.f) continue;
                float x = cx + (target_x - cx) * p * p * (3.f - 2.f * p);
                float y = (base - 2.5f) * (1.f - p) + (s.line * 4.f + 2.f) * p;
                x += 5.5f * (1.f - p) * (g.x + 0.35f * sinf(s.t * 7.f + p * 6.f));
                voice_dot(x, y, p > 0.55f ? 2 : 1);
            }
        }
    }
}

static void draw_ink(int w, VoiceSignal s) {
    float avail = (3 - s.line) * 4;
    float base = (float)(voice_rows * 4) - 0.5f;
    float focus = (float)(w) + (s.cursor * 2.f - (float)(w)) * 0.45f;
    float max_h = fminf(avail * 0.78f, 7.2f);

    // Variable-weight calligraphic baseline pool weighted near cursor
    for (int px = 0; px < 2 * w; ++px) {
        float u = (px - focus) / (float)(w);
        if (fabsf(u) > s.presence * 0.95f) continue;
        float h_sig = voice_sample(voice_hist, fabsf(u) * 44.f);
        if (s.finishing) h_sig = fmaxf(h_sig, 0.28f * expf(-6.f * u * u));
        float env = expf(-3.0f * u * u) * s.presence;
        float thick = (0.7f + h_sig * max_h) * env;
        int top = (int)(lroundf(thick));
        for (int j = 0; j < top; ++j) {
            if (j == top - 1 && voice_hash01(px * 19 + j * 37 + (int)(s.t * 12)) < 0.3f) continue;
            uint8_t tone = (j + 1 == top && h_sig > 0.38f) ? 1 : 0;
            voice_dot((float)(px), base - (float)(j), tone);
        }
    }
    // Bleed droplets with 2-voice_dot vertical tails
    for (int i = 0; i < 85; ++i) {
        struct Grain g = grains[i];
        float u = g.x * fabsf(g.x) * 0.85f;
        if (fabsf(u) > s.presence) continue;
        float h_sig = voice_sample(voice_hist, fabsf(u) * 44.f);
        float h = s.presence * (0.9f + h_sig * max_h * expf(-3.6f * u * u));
        float lift = g.y * (0.85f + 0.22f * sinf(s.t * 4.5f + g.phase));
        float px = focus + w * u + sinf(g.phase + s.t * 2.6f) * h * 0.14f;
        float py = base - lift * h;
        voice_dot(px, py, lift > 0.72f ? 1 : 0);
        voice_dot(px - 0.5f, py + 1.f, 0);
    }
    // Unclipped wet-ink nib + delicate ink droplets pulling laterally into caret
    if (s.listening || s.finishing || s.flow > 0.f) {
        float nib_x = (float)(s.caret * 2 + 1);
        for (int j = 0; j < 4; ++j) voice_dot(nib_x, (float)(s.line * 4 + j), 2);
        float pull = (9.f + s.backlog * 12.f + s.level * 12.f) * s.presence;
        for (int i = 0; i < 16; ++i) {
            struct Grain g = grains[i];
            float p = fmodf(g.y + s.t * 1.3f, 1.f);
            float px = nib_x + 2.f + (1.f - p) * pull;
            float py = s.line * 4.f + 1.6f + g.x * 1.5f * (1.f - p);
            voice_dot(px, py, p > 0.45f ? 2 : 1);
            if (i & 1) voice_dot(px, py + 1.f, p > 0.65f ? 2 : 0);
        }
    }
}

static void draw_ember(int w, VoiceSignal s) {
    for (int i = 0; i < ember_count; ++i) {
        struct Ember *e = &embers[i];
        if (e->heat <= 0.f) continue;
        int col = (int)(lroundf(e->x));
        int row = (int)(lroundf(e->y));
        const char *g = "˙";
        uint8_t tone = 0;
        uint8_t prio = 1;
        if (e->heat > 0.80f)      { g = "✦"; tone = 2; prio = 6; }
        else if (e->heat > 0.62f) { g = "⊹"; tone = 2; prio = 5; }
        else if (e->heat > 0.44f) { g = "+"; tone = 1; prio = 4; }
        else if (e->heat > 0.28f) { g = "∘"; tone = 1; prio = 3; }
        else if (e->heat > 0.14f) { g = "·"; tone = 0; prio = 2; }
        voice_put(col, row, g, tone, prio);
    }
    // Living pilot spark right ahead of the caret
    if ((s.listening || s.finishing) && s.caret + 1 < w) {
        float pulse = 0.5f + 0.5f * sinf(s.t * 5.f);
        const char *g = s.level > 0.55f ? "✦" : (s.level > 0.20f || (s.finishing && pulse > 0.5f) ? "⊹" : "∘");
        uint8_t tone = (s.level > 0.20f || s.finishing) ? 2 : 1;
        voice_put(s.caret + 1, s.line, g, tone, 7);
    }
}

static void draw_static(int w, VoiceSignal s) {
    static const char *ramp[5] = {"·", "∶", "∷", "░", "▒"};
    int len = s.listening
        ? (int)((5.f + s.backlog * 11.f + s.level * 12.f) * s.presence)
        : (int)((3.f + s.backlog * 7.f + 2.f * (0.5f + 0.5f * sinf(s.t * 6.f))) * s.presence);
    len = voice_clamp(len, 0, 32);

    int tick = (int)(s.t * (10.f + s.level * 8.f + s.zcr * 14.f));
    int col = s.caret + (s.caret > 0 ? 1 : 0), r = s.line;
    for (int k = 0; k < len; ++k) {
        if (col >= w) {
            col = 0;
            if (++r >= voice_rows) break;
        }
        float frac = (float)(k) / fmaxf(1, len);
        float n = voice_hash01(col * 73 + r * 197 + tick * 31);
        float base_e = s.listening ? (0.34f + s.level * 0.78f) : 0.62f;
        float d = (1.f - frac * 0.85f) * base_e * (0.52f + 0.68f * n);
        int idx = voice_clamp((int)(d * 5.f), 0, 4);
        bool frontier = (k <= 1) || (k <= 3 && (s.backlog > 0.28f || s.finishing));
        uint8_t tone = frontier ? 2 : (idx >= 2 ? 1 : 0);
        voice_put(col, r, ramp[idx], tone, 5);
        ++col;
    }

    // Subtle tuner baseline on row 3 when open
    if (s.line < voice_rows - 1) {
        int r3 = voice_rows - 1;
        int margin = fmaxf(2, w / 8);
        int half = (int)((2.f + s.level * 9.f + (s.finishing ? 3.f : 0.f)) * s.presence);
        int center = w / 2 + (int)(sinf(s.t * 2.4f + s.zcr * 4.f) * (3.f + s.level * 6.f));
        for (int c = margin; c < w - margin; ++c) {
            if (cells[r3][c].glyph) continue;
            int dist = fabsf(c - center);
            if (dist <= half) {
                float f = 1.f - (float)(dist) / fmaxf(1, half + 1);
                int idx = voice_clamp((int)(f * 4.5f), 0, 4);
                voice_put(c, r3, ramp[idx], f > 0.65f ? 2 : (f > 0.3f ? 1 : 0), 2);
            } else if (c % 2 == 0) {
                voice_put(c, r3, "┄", 0, 1);
            }
        }
    }
}

static void draw_trace(int w, VoiceSignal s) {
    int trace_top = (s.line <= 1) ? 2 : 3;
    int head_col = w - 2;
    int head_px = head_col * 2;
    // Anchor baseline cleanly inside row 3 so silence stays flat and peaks rise into row 2
    float mid_y = (trace_top == 2) ? 13.0f : 13.5f;
    float up_d = (trace_top == 2) ? 4.4f : 1.45f;
    float dn_d = (trace_top == 2) ? 2.1f : 1.45f;

    float prev_y = mid_y;
    float head_y = mid_y;
    for (int px = 0; px <= head_px; ++px) {
        float age = (float)(head_px - px) * 0.72f;
        float amp = voice_sample(voice_hist, age);
        float z = voice_sample(zcr_hist, age);
        float fade = voice_clamp((float)(px) / 14.f, 0.f, 1.f) * s.presence;
        float tape_x = s.t / 0.028f - age;
        float osc = sinf(tape_x * (0.48f + z * 1.3f)) * 0.72f
                  + sinf(tape_x * 1.35f) * 0.28f;
        float dy = (osc >= 0.f ? osc * up_d : osc * dn_d) * amp * fade;
        float y = mid_y - dy;
        uint8_t tone = px > head_px - (int)(w * 0.38f) ? 2
                     : (px > head_px - (int)(w * 1.25f) ? 1 : 0);
        if (px > 0) voice_stroke_v(px, prev_y, y, tone);
        else voice_dot((float)(px), y, tone);
        prev_y = y;
        head_y = y;
    }
    int head_row = voice_clamp((int)(lroundf(head_y)) / 4, trace_top, voice_rows - 1);
    const char *head = s.finishing ? (((int)(s.t * 4.f) & 1) ? "●" : "∘")
                                   : (s.level > 0.62f ? "◆" : "●");
    voice_put(head_col, head_row, head, 2, 6);
    if (head_col + 1 < w) voice_put(head_col + 1, head_row, "─", 0, 1);

    // Minimal caret pulse on the text line
    if (s.listening || s.finishing) {
        for (int j = 0; j < 4; ++j) voice_dot((float)(s.caret * 2 + 1), (float)(s.line * 4 + j), 2);
    }
}

static void draw_ripple(int w, VoiceSignal s) {
    int cx = w / 2;
    int cy = (s.line >= 2) ? 3 : 2;

    // Center source voice_dot
    const char *core = "·";
    uint8_t core_tone = 0;
    if (s.level > 0.52f || s.onset) { core = "◉"; core_tone = 2; }
    else if (s.level > 0.16f || s.finishing) { core = "•"; core_tone = 2; }
    else if (sinf(s.t * 3.f) > 0.f) { core = "∘"; core_tone = 1; }
    voice_put(cx, cy, core, core_tone, 7);

    for (int i = 0; i < ring_count; ++i) {
        struct Ring *r = &rings[i];
        if (r->life <= 0.f) continue;
        int rad = (int)(lroundf(r->radius));
        if (rad < 1 || rad >= cx) continue;

        const char *L = "·", *R = "·";
        uint8_t tone = 0, prio = 1;
        if (rad <= 4 || r->life > 0.72f) {
            L = r->inward ? ")" : "❨";
            R = r->inward ? "(" : "❩";
            tone = 2; prio = 5;
        } else if (rad <= 12 || r->life > 0.42f) {
            L = r->inward ? ")" : "(";
            R = r->inward ? "(" : ")";
            tone = 1; prio = 4;
        } else if (r->life > 0.18f) {
            L = r->inward ? ")" : "(";
            R = r->inward ? "(" : ")";
            tone = 0; prio = 2;
        }
        voice_put(cx - rad, cy, L, tone, prio);
        voice_put(cx + rad, cy, R, tone, prio);

        // Subtle upper/lower pond shoulder arcs when neighboring rows are free
        int srad = (int)(lroundf(r->radius * 0.64f));
        if (srad >= 2 && r->life > 0.25f) {
            bool crisp = r->life > 0.52f && !r->inward;
            if (cy - 1 > s.line) {
                voice_put(cx - srad, cy - 1, crisp ? "╭" : "·", 0, 2);
                voice_put(cx + srad, cy - 1, crisp ? "╮" : "·", 0, 2);
            }
            if (cy + 1 < voice_rows) {
                voice_put(cx - srad, cy + 1, crisp ? "╰" : "·", 0, 2);
                voice_put(cx + srad, cy + 1, crisp ? "╯" : "·", 0, 2);
            }
        }
    }
}

static const struct {
    const char *name;
    void (*draw)(int, VoiceSignal);
} voice_styles[] = {
    {"dust", draw_dust}, {"ink", draw_ink}, {"ember", draw_ember},
    {"static", draw_static}, {"trace", draw_trace}, {"ripple", draw_ripple}
};
#define VOICE_COUNT (sizeof voice_styles / sizeof voice_styles[0])

static void voice_draw(int style, int w, double elapsed, double delta, int level,
                       int zcr, int line, int caret, bool finishing, bool reset) {
    static VoiceSignal s;
    static float slow, onset, changed;
    memset(cells, 0, sizeof cells);
    if ((unsigned)style >= VOICE_COUNT || w < 4 || w > voice_width || line < 0 || line > 2) return;
    if (reset) {
        memset(voice_hist, 0, sizeof voice_hist);
        memset(zcr_hist, 0, sizeof zcr_hist);
        memset(embers, 0, sizeof embers);
        memset(rings, 0, sizeof rings);
        hist_acc = ember_acc = ring_acc = slow = onset = changed = 0;
        s = (VoiceSignal){0};
        voice_seed = 37;
        for (int i = 0; i < grain_count; i++) {
            grains[i].x = voice_unit() * 2 - 1;
            grains[i].y = voice_unit();
            grains[i].phase = voice_unit() * 6.283f;
            grains[i].speed = voice_unit();
        }
    }
    voice_cols = w;
    s.t = elapsed;
    s.dt = voice_clamp(delta, 0, 0.1f);
    float target = finishing ? 0 : level * 0.01f;
    s.level += (target - s.level) * (1 - expf(-s.dt / (target > s.level ? .045f : .18f)));
    slow += (s.level - slow) * (1 - expf(-s.dt / (s.level > slow ? .14f : .34f)));
    s.zcr += (zcr * .01f - s.zcr) * (1 - expf(-s.dt / .09f));
    s.onset = s.level - slow > .11f && s.level > .2f && s.t - onset > .14f;
    if (s.onset) onset = s.t;
    s.presence = fminf(1, s.presence + s.dt * 5);
    if (line != s.line || caret != s.caret) changed = s.t;
    s.flow = voice_clamp(s.flow + s.dt * (caret || line ? 4 : -3), 0, 1);
    if (line != s.line || caret < s.caret) s.cursor = caret;
    s.cursor += (caret - s.cursor) * (1 - expf(-s.dt / .055f));
    s.backlog = fminf(3, s.t - changed);
    s.line = line;
    s.caret = caret;
    s.listening = !finishing;
    s.finishing = finishing;
    voice_step(w, s);
    voice_styles[style].draw(w, s);
}

/* A tone change is a byte from 1 to 3. The TUI supplies the palette. */
static const char *voice_row(int y, int start) {
    static char row[voice_width * 5 + 1];
    char *p = row;
    int tone = -1;
    if ((unsigned)y >= voice_rows || start < 0) return "";
    for (int x = start; x < voice_cols; x++) {
        const struct Cell *c = &cells[y][x];
        if (!c->glyph && !c->dots) { *p++ = ' '; continue; }
        if (tone != c->tone) { tone = c->tone; *p++ = tone + 1; }
        if (c->glyph) {
            size_t n = strlen(c->glyph);
            if (n > 4) return "";
            memcpy(p, c->glyph, n);
            p += n;
        } else {
            *p++ = 0xe2;
            *p++ = 0xa0 + (c->dots >> 6);
            *p++ = 0x80 + (c->dots & 63);
        }
    }
    *p = 0;
    return row;
}
