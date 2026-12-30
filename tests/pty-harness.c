/* pty-harness.c — Minimal POSIX PTY test & microsecond startup benchmark driver.
 *
 * Modes:
 *   pty-harness bench <runs> <bin> [args...]
 *       Measures forkpty -> first synchronized frame (\x1b[?2026l) over a real PTY.
 *   pty-harness smoke <bin> [args...]
 *       Launches <bin> in an 80x24 PTY, verifies alt-screen + sync frame + logo + rail,
 *       resizes to 100x30 (SIGWINCH), sends SGR mouse drag + release (verifies the note "copied" / OSC 52),
 *       sends /quit + Enter, and verifies clean alt-screen teardown and exit 0.
 */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#if defined(__FreeBSD__)
#include <libutil.h>
#elif defined(__APPLE__) || defined(__NetBSD__) || defined(__OpenBSD__)
#include <util.h>
#else
#include <pty.h>
#endif

static double now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1000000.0;
}

static int cmp_double(const void *a, const void *b) {
    double da = *(const double *)a, db = *(const double *)b;
    return (da < db) ? -1 : (da > db) ? 1 : 0;
}

static int read_until(int fd, char *buf, size_t cap, size_t *len,
                      const char *needle, int timeout_ms) {
    double deadline = now_ms() + timeout_ms;
    while (now_ms() < deadline) {
        if (*len > 0 && needle != NULL && strstr(buf, needle) != NULL)
            return 1;
        int rem = (int)(deadline - now_ms());
        if (rem < 1) rem = 1;
        struct pollfd pfd = { .fd = fd, .events = POLLIN, .revents = 0 };
        int r = poll(&pfd, 1, rem);
        if (r > 0 && (pfd.revents & POLLIN)) {
            if (*len + 1 >= cap) return 0;
            ssize_t n = read(fd, buf + *len, cap - 1 - *len);
            if (n > 0) {
                *len += (size_t)n;
                buf[*len] = '\0';
                if (needle != NULL && strstr(buf, needle) != NULL)
                    return 1;
            } else if (n == 0) {
                break;
            }
        } else if (r > 0 && (pfd.revents & (POLLHUP | POLLERR))) {
            break;
        }
    }
    return (needle != NULL && *len > 0 && strstr(buf, needle) != NULL);
}

static void write_all(int fd, const char *s) {
    size_t len = strlen(s), off = 0;
    while (off < len) {
        ssize_t n = write(fd, s + off, len - off);
        if (n > 0) off += (size_t)n;
        else if (n < 0 && errno == EINTR) continue;
        else break;
    }
}

static int run_bench(int runs, char **argv) {
    double *samples = calloc((size_t)runs, sizeof(double));
    if (!samples) return 1;
    char *buf = malloc(131072);
    if (!buf) { free(samples); return 1; }

    for (int i = 0; i < runs; i++) {
        struct winsize ws = { .ws_row = 24, .ws_col = 80, .ws_xpixel = 0, .ws_ypixel = 0 };
        int master = -1;
        double t0 = now_ms();
        pid_t pid = forkpty(&master, NULL, NULL, &ws);
        if (pid < 0) { perror("forkpty"); return 1; }
        if (pid == 0) {
            setenv("TERM", "xterm-256color", 1);
            setenv("COLORTERM", "truecolor", 1);
            unsetenv("WAYLAND_DISPLAY");
            unsetenv("DISPLAY");
            execvp(argv[0], argv);
            _exit(127);
        }
        int fl = fcntl(master, F_GETFL, 0);
        if (fl >= 0) fcntl(master, F_SETFL, fl | O_NONBLOCK);
        size_t len = 0;
        buf[0] = '\0';
        int ok = read_until(master, buf, 131072, &len, "\x1b[?2026l", 3000);
        double dt = now_ms() - t0;
        if (!ok) {
            fprintf(stderr, "bench run %d: timed out waiting for first sync frame\n", i);
            kill(pid, SIGKILL);
            waitpid(pid, NULL, 0);
            close(master);
            free(buf); free(samples);
            return 1;
        }
        samples[i] = dt;
        /* Clean exit via Ctrl+D */
        write_all(master, "\x04");
        int st = 0;
        double wd = now_ms() + 1000;
        while (waitpid(pid, &st, WNOHANG) == 0 && now_ms() < wd) usleep(2000);
        if (waitpid(pid, &st, WNOHANG) == 0) { kill(pid, SIGKILL); waitpid(pid, &st, 0); }
        close(master);
    }

    qsort(samples, (size_t)runs, sizeof(double), cmp_double);
    double min_v = samples[0];
    double med_v = samples[runs / 2];
    double p95_v = samples[(int)((runs - 1) * 0.95)];
    printf("startup (%s, %d runs): min=%.2fms median=%.2fms p95=%.2fms\n",
           argv[0], runs, min_v, med_v, p95_v);

    free(buf);
    free(samples);
    return 0;
}

static int run_smoke(char **argv) {
    struct winsize ws = { .ws_row = 24, .ws_col = 80, .ws_xpixel = 0, .ws_ypixel = 0 };
    int master = -1;
    pid_t pid = forkpty(&master, NULL, NULL, &ws);
    if (pid < 0) { perror("forkpty"); return 1; }
    if (pid == 0) {
        setenv("TERM", "xterm-256color", 1);
        setenv("COLORTERM", "truecolor", 1);
        setenv("PAGER", "cat", 1);
        unsetenv("WAYLAND_DISPLAY");
        unsetenv("DISPLAY");
        execvp(argv[0], argv);
        _exit(127);
    }
    int fl = fcntl(master, F_GETFL, 0);
    if (fl >= 0) fcntl(master, F_SETFL, fl | O_NONBLOCK);

    char *buf = malloc(262144);
    size_t len = 0;
    buf[0] = '\0';

    if (!read_until(master, buf, 262144, &len, "\x1b[?2026l", 3000)) {
        fprintf(stderr, "smoke FAIL: did not receive initial sync frame\n");
        goto fail;
    }
    if (!strstr(buf, "\x1b[22;2t\x1b[?1049h") || !strstr(buf, "\x1b]2;")) {
        fprintf(stderr, "smoke FAIL: missing alt-screen entry or window title\n");
        goto fail;
    }
    if (!strstr(buf, "\x1b]7;file://") || !strstr(buf, "\x1b[>1u")) {
        fprintf(stderr, "smoke FAIL: missing OSC 7 cwd or Kitty keyboard entry sequence\n");
        goto fail;
    }
    if (!strstr(buf, "\xe2\x94\x83")) { /* prompt rail ┃ */
        fprintf(stderr, "smoke FAIL: the prompt is missing from the initial frame\n");
        goto fail;
    }
    if (!strstr(buf, "off the leash")) { /* an empty session shows the mark, with its line */
        fprintf(stderr, "smoke FAIL: the mark is missing from the initial frame\n");
        goto fail;
    }

    /* Resize via TIOCSWINSZ (triggers SIGWINCH) */
    ws.ws_col = 100;
    ws.ws_row = 30;
    ioctl(master, TIOCSWINSZ, &ws);
    len = 0; buf[0] = '\0';
    if (!read_until(master, buf, 262144, &len, "\x1b[?2026l", 2000)) {
        fprintf(stderr, "smoke FAIL: no redraw after SIGWINCH (got %zu bytes)\n", len);
        goto fail;
    }

    /* A change of height alone: the terminal has moved its rows, so every row is drawn again */
    ws.ws_row = 34;
    ioctl(master, TIOCSWINSZ, &ws);
    len = 0; buf[0] = '\0';
    if (!read_until(master, buf, 262144, &len, "\x1b[?2026l", 2000)) {
        fprintf(stderr, "smoke FAIL: no redraw after a change of height alone\n");
        goto fail;
    }
    for (int r = 1; r <= 34; r++) {
        char at[16];
        snprintf(at, sizeof at, "\x1b[%d;1H", r);
        if (!strstr(buf, at)) {
            fprintf(stderr, "smoke FAIL: row %d was not drawn again after a change of height alone\n", r);
            goto fail;
        }
    }

    /* Send /help to populate transcript with copyable Markdown text */
    len = 0; buf[0] = '\0';
    write_all(master, "/help\r");
    if (!read_until(master, buf, 262144, &len, "alt+enter", 2000)) {
        fprintf(stderr, "smoke FAIL: /help output not rendered (got %zu bytes)\n", len);
        for (size_t i = 0; i < len && i < 600; i++) {
            unsigned char c = (unsigned char)buf[i];
            if (c >= 32 && c < 127) fputc(c, stderr);
            else fprintf(stderr, "\\x%02x", c);
        }
        fputc('\n', stderr);
        goto fail;
    }

    /* Synthetic SGR mouse drag across row 4 cols 4..20 (help text), then release -> auto-copy OSC 52 + the note */
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b[<0;4;4M\x1b[<32;20;4M\x1b[<0;20;4m");
    if (!read_until(master, buf, 262144, &len, "copied", 2000)) {
        fprintf(stderr, "smoke FAIL: mouse selection auto-copy did not say copied\n");
        goto fail;
    }
    if (!strstr(buf, "\x1b]52;c;")) {
        fprintf(stderr, "smoke FAIL: missing OSC 52 clipboard sequence on auto-copy\n");
        goto fail;
    }

    /* Exercise Ctrl+T, Ctrl+O, and malformed Kitty CSI sequences without crashing */
    write_all(master, "\x14\x0f\x1b[116;5u\x1b[111;5u\x1b[:u\x1b[116;:u\x1b[116;5:3u");
    usleep(80000);

    /* Open tabbed /settings, verify tabs & background toggle, open spinner picker (row 4), close with Esc. */
    len = 0; buf[0] = '\0';
    write_all(master, "/settings\r");
    if (!read_until(master, buf, 262144, &len, "background", 2000) || !strstr(buf, "Agent & Safety")) {
        fprintf(stderr, "smoke FAIL: /settings did not render tabbed Appearance view\n");
        goto fail;
    }
    /* Tab switches to Transcript, Shift+Tab back to Appearance */
    len = 0; buf[0] = '\0';
    write_all(master, "\t");
    if (!read_until(master, buf, 262144, &len, "debug view", 2000)) {
        fprintf(stderr, "smoke FAIL: Tab in /settings did not switch to Transcript tab\n");
        goto fail;
    }
    write_all(master, "\x1b[Z");
    usleep(50000);
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b[B\x1b[B\x1b[B\x1b[B\r");
    if (!read_until(master, buf, 262144, &len, "shuffle", 2000)) {
        fprintf(stderr, "smoke FAIL: settings did not open the spinner picker\n");
        goto fail;
    }
    /* Esc returns from the spinner picker to /settings */
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b");
    if (!read_until(master, buf, 262144, &len, "Agent & Safety", 2000)) {
        fprintf(stderr, "smoke FAIL: Esc in spinner picker did not return to /settings\n");
        goto fail;
    }
    len = 0; buf[0] = '\0';
    write_all(master, "voice animation\r");
    if (!read_until(master, buf, 262144, &len, "ripple", 2000)) {
        fprintf(stderr, "smoke FAIL: voice animation picker\n");
        goto fail;
    }
    write_all(master, "\x1b[B\r\x1b[Z");
    len = 0; buf[0] = '\0';
    if (!read_until(master, buf, 262144, &len, "contextual vocabulary", 2000)) {
        fprintf(stderr, "smoke FAIL: Speech settings\n");
        goto fail;
    }
    len = 0; buf[0] = '\0';
    write_all(master, "\r");
    if (!read_until(master, buf, 262144, &len, "Desk mic", 2000)) {
        fprintf(stderr, "smoke FAIL: microphone picker\n");
        goto fail;
    }
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b[B\x12");
    if (!read_until(master, buf, 262144, &len, "||||", 2000)) {
        fprintf(stderr, "smoke FAIL: microphone meter\n");
        goto fail;
    }
    write_all(master, "\r\x1b");
    usleep(80000);
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b[114;5u");
    if (!read_until(master, buf, 262144, &len, "partial speech", 2000)) {
        fprintf(stderr, "smoke FAIL: dictation preview\n");
        goto fail;
    }
    write_all(master, "\x12");
    if (!read_until(master, buf, 262144, &len, "final speech", 2000)) {
        fprintf(stderr, "smoke FAIL: dictation result\n");
        goto fail;
    }
    write_all(master, "\x15");
    usleep(80000);

    /* Open the model picker with Ctrl+L, verify tabs (no 'sort' notice) + slider + save hint, close with Esc */
    len = 0; buf[0] = '\0';
    write_all(master, "\x0c");
    if (!read_until(master, buf, 262144, &len, "ctrl+s save as default", 2000)) {
        fprintf(stderr, "smoke FAIL: Ctrl+L did not open the model picker\n");
        goto fail;
    }
    if (!strstr(buf, "Custom") || !strstr(buf, "Recent") || strstr(buf, "sort")) {
        fprintf(stderr, "smoke FAIL: /models should use idiomatic tabs without 'sort' label\n");
        goto fail;
    }
    write_all(master, "\x1b");
    usleep(80000);

    /* Open /thinking panel, verify Faster/Smarter slider, close with Esc */
    len = 0; buf[0] = '\0';
    write_all(master, "/thinking\r");
    if (!read_until(master, buf, 262144, &len, "Smarter", 2000)) {
        fprintf(stderr, "smoke FAIL: /thinking panel did not open\n");
        goto fail;
    }
    write_all(master, "\x1b");
    usleep(80000);

    /* "/lo" lists the commands it could become, with what each does */
    len = 0; buf[0] = '\0';
    write_all(master, "/lo");
    if (!read_until(master, buf, 262144, &len, "sign out", 2000)) {
        fprintf(stderr, "smoke FAIL: typing /lo did not list /login and /logout\n");
        goto fail;
    }
    write_all(master, "\x15"); /* Ctrl+U: clear the prompt */
    usleep(80000);

    /* The start of a command and Enter runs the command the list points at */
    len = 0; buf[0] = '\0';
    write_all(master, "/mod\r");
    if (!read_until(master, buf, 262144, &len, "ctrl+s save as default", 2000)) {
        fprintf(stderr, "smoke FAIL: /mod + Enter did not open the model picker\n");
        goto fail;
    }
    write_all(master, "\x1b");
    usleep(80000);

    /* A name that is the start of no command is refused */
    len = 0; buf[0] = '\0';
    write_all(master, "/zzz\r");
    if (!read_until(master, buf, 262144, &len, "Unknown command", 2000)) {
        fprintf(stderr, "smoke FAIL: /zzz should be an unknown command\n");
        goto fail;
    }

    /* Shell mode: "! cmd" runs in your shell and shows what it printed */
    len = 0; buf[0] = '\0';
    write_all(master, "! printf 'smoke-%s\\n' shell\r");
    if (!read_until(master, buf, 262144, &len, "smoke-shell", 4000)) {
        fprintf(stderr, "smoke FAIL: shell mode did not run the command\n");
        goto fail;
    }
    usleep(300000);

    /* Alt+O lends the terminal to $PAGER (cat here) with all the command printed, and takes it back */
    len = 0; buf[0] = '\0';
    write_all(master, "\x1bo");
    if (!read_until(master, buf, 262144, &len, "\x1b[?1049h", 4000)) {
        fprintf(stderr, "smoke FAIL: the screen did not come back after the pager\n");
        goto fail;
    }
    if (!strstr(buf, "\x1b[?1049l") || !strstr(buf, "smoke-shell") || strstr(buf, "Continue: ")) {
        fprintf(stderr, "smoke FAIL: the pager did not get the terminal and the output\n");
        goto fail;
    }
    usleep(200000);

    len = 0; buf[0] = '\0';
    write_all(master, "/name test-session\r");
    if (!read_until(master, buf, 262144, &len, ": test-session\x1b\\", 2000)) {
        fprintf(stderr, "smoke FAIL: /name did not update the window title\n");
        goto fail;
    }

    /* Esc Esc on empty idle prompt opens /tree with All/Prompts/Branches tabs */
    len = 0; buf[0] = '\0';
    write_all(master, "\x1b[27u\x1b[27u");
    if (!read_until(master, buf, 262144, &len, "Branches", 2000) || !strstr(buf, "ctrl+f fork")) {
        fprintf(stderr, "smoke FAIL: Esc Esc did not open /tree panel\n");
        goto fail;
    }
    write_all(master, "\x1b[27u");
    usleep(80000);

    /* /resume opens Here/All tabs and Ctrl+N toggles named filter */
    len = 0; buf[0] = '\0';
    write_all(master, "/resume\r");
    if (!read_until(master, buf, 262144, &len, "test-session", 2000) ||
        !strstr(buf, "Here") || !strstr(buf, "All")) {
        fprintf(stderr, "smoke FAIL: /resume did not render Here/All tabs with test-session\n");
        goto fail;
    }
    len = 0; buf[0] = '\0';
    write_all(master, "\x0e");
    if (!read_until(master, buf, 262144, &len, "named only", 2000)) {
        fprintf(stderr, "smoke FAIL: Ctrl+N in /resume did not toggle named filter\n");
        goto fail;
    }
    write_all(master, "\x1b[27u");
    usleep(80000);

    /* Clean exit via /quit */
    len = 0; buf[0] = '\0';
    write_all(master, "/quit\r");
    if (!read_until(master, buf, 262144, &len, "\x1b[?1049l\x1b[23;2t", 2000) || !strstr(buf, "\x1b[<u")) {
        fprintf(stderr, "smoke FAIL: missing alt-screen exit, Kitty pop, or title restore on /quit\n");
        goto fail;
    }

    if (!read_until(master, buf, 262144, &len, "Continue: collar -c s-", 2000) ||
        !strstr(buf, "Transcript: ") || !strstr(buf, "/transcript.json")) {
        fprintf(stderr, "smoke FAIL: missing transcript path or continue command\n");
        goto fail;
    }

    int st = 0;
    double wd = now_ms() + 2000;
    while (waitpid(pid, &st, WNOHANG) == 0 && now_ms() < wd) usleep(5000);
    if (waitpid(pid, &st, WNOHANG) == 0) {
        fprintf(stderr, "smoke FAIL: process did not exit cleanly\n");
        goto fail;
    }
    close(master);
    free(buf);
    if (!WIFEXITED(st) || WEXITSTATUS(st) != 0) {
        fprintf(stderr, "smoke FAIL: non-zero exit status %d\n", WEXITSTATUS(st));
        return 1;
    }
    printf("tui-smoke PASS (%s)\n", argv[0]);
    return 0;

fail:
    kill(pid, SIGKILL);
    waitpid(pid, NULL, 0);
    close(master);
    free(buf);
    return 1;
}

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "usage: pty-harness bench <runs> <bin> ... | smoke <bin> ...\n");
        return 2;
    }
    if (strcmp(argv[1], "bench") == 0 && argc >= 4) {
        int runs = atoi(argv[2]);
        if (runs < 1) runs = 1;
        return run_bench(runs, argv + 3);
    }
    if (strcmp(argv[1], "smoke") == 0) {
        return run_smoke(argv + 2);
    }
    fprintf(stderr, "unknown mode: %s\n", argv[1]);
    return 2;
}
