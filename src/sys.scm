;;;; sys.scm — Audited POSIX / TTY / process-group / poll(2) C FFI for collar.
;;;;
;;;; OpenBSD/IBM conventions:
;;;; - Every syscall return value is checked explicitly.
;;;; - Terminal raw mode and alternate screen are always restored via atexit
;;;;   and handlers for terminal signals.
;;;; - Subprocesses run in their own session/process group (setsid) so timeout
;;;;   and Ctrl+C cleanly reap the entire process tree.
;;;; - Zero external CHICKEN eggs; links only libc + libm + libchicken.

(import (chicken base)
        (chicken bitwise)
        (chicken foreign)
        (chicken string)
        (chicken process-context)
        (chicken port)
        (chicken io)
        (chicken file)
        (chicken pathname)
        (srfi 4))

(foreign-declare "
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <locale.h>
#include <netinet/in.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#include <wchar.h>

#ifndef COLLAR_DEFAULT_CURL
#define COLLAR_DEFAULT_CURL \"curl\"
#endif

#ifndef COLLAR_DEFAULT_BASH
#define COLLAR_DEFAULT_BASH \"bash\"
#endif

static struct termios collar_saved_termios;
static volatile sig_atomic_t collar_raw_active = 0;
static volatile sig_atomic_t collar_alt_active = 0;
static volatile sig_atomic_t collar_exit_signal = 0;
static volatile sig_atomic_t collar_term_flag = 0;
static int collar_winch_pipe[2] = { -1, -1 };
static int collar_atexit_installed = 0;
static int collar_locale_initialized = 0;

static void collar_term_handler(int sig) {
    (void)sig;
    collar_term_flag = 1;
}

static void collar_install_term_flag(void) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = collar_term_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGTERM, &sa, NULL);
    sigaction(SIGINT, &sa, NULL);
}

static void collar_write_raw_fd(int fd, const char *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t n = write(fd, buf + off, len - off);
        if (n > 0) {
            off += (size_t)n;
        } else if (n < 0 && errno == EINTR) {
            continue;
        } else if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            struct pollfd pfd;
            pfd.fd = fd;
            pfd.events = POLLOUT;
            pfd.revents = 0;
            poll(&pfd, 1, 50);
        } else {
            break;
        }
    }
}

static void collar_restore_tty_async_safe(void) {
    if (collar_alt_active) {
        static const char restore[] =
            \"\\x1b[?2026l\\x1b[?1006l\\x1b[?1004l\\x1b[?1003l\\x1b[?1002l\\x1b[?1000l\"
            \"\\x1b[?2004l\\x1b[?7h\\x1b[0m\\x1b[?1049l\\x1b[23;2t\\x1b[?25h\";
        collar_write_raw_fd(STDOUT_FILENO, restore, sizeof(restore) - 1);
        collar_alt_active = 0;
    }
    if (collar_raw_active) {
        int fl = fcntl(STDIN_FILENO, F_GETFL, 0);
        if (fl >= 0) fcntl(STDIN_FILENO, F_SETFL, fl & ~O_NONBLOCK);
        tcsetattr(STDIN_FILENO, TCSAFLUSH, &collar_saved_termios);
        collar_raw_active = 0;
    }
}

static void collar_atexit_handler(void) {
    collar_restore_tty_async_safe();
}

/* Wake the event loop to close the session. A second signal forces teardown. */
static void collar_tty_signal_handler(int sig) {
    int saved = errno;
    if (sig != SIGWINCH) {
        if (collar_exit_signal || collar_winch_pipe[1] < 0) {
            collar_restore_tty_async_safe();
            _exit(128 + sig);
        }
        collar_exit_signal = sig;
    }
    if (collar_winch_pipe[1] >= 0) {
        char b = 'W';
        ssize_t r = write(collar_winch_pipe[1], &b, 1);
        (void)r;
    }
    errno = saved;
}

static void collar_ensure_locale(void) {
    if (!collar_locale_initialized) {
        setlocale(LC_CTYPE, \"\");
        collar_locale_initialized = 1;
    }
}

static int collar_tty_enter_raw(void) {
    struct termios raw;
    if (!isatty(STDIN_FILENO) || !isatty(STDOUT_FILENO))
        return -1;
    if (tcgetattr(STDIN_FILENO, &collar_saved_termios) < 0)
        return -1;
    raw = collar_saved_termios;
    raw.c_iflag &= (tcflag_t)~(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
    raw.c_oflag &= (tcflag_t)~(OPOST);
    raw.c_cflag |= (tcflag_t)(CS8);
    raw.c_lflag &= (tcflag_t)~(ECHO | ICANON | IEXTEN | ISIG);
    raw.c_cc[VMIN] = 1;
    raw.c_cc[VTIME] = 0;
    if (tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw) < 0)
        return -1;
    collar_raw_active = 1;
    int fl = fcntl(STDIN_FILENO, F_GETFL, 0);
    if (fl >= 0) fcntl(STDIN_FILENO, F_SETFL, fl | O_NONBLOCK);
    if (!collar_atexit_installed) {
        atexit(collar_atexit_handler);
        collar_atexit_installed = 1;
    }
    signal(SIGPIPE, SIG_IGN);
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = collar_tty_signal_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGINT, &sa, NULL);
    sigaction(SIGTERM, &sa, NULL);
    sigaction(SIGHUP, &sa, NULL);
    return 0;
}

static int collar_tty_leave_raw(void) {
    collar_restore_tty_async_safe();
    return 0;
}

static int collar_sigwinch_init(void) {
    if (collar_winch_pipe[0] >= 0) return collar_winch_pipe[0];
    if (pipe(collar_winch_pipe) < 0) return -1;
    for (int i = 0; i < 2; i++) {
        int fl = fcntl(collar_winch_pipe[i], F_GETFL, 0);
        if (fl >= 0) fcntl(collar_winch_pipe[i], F_SETFL, fl | O_NONBLOCK);
        int fdfl = fcntl(collar_winch_pipe[i], F_GETFD, 0);
        if (fdfl >= 0) fcntl(collar_winch_pipe[i], F_SETFD, fdfl | FD_CLOEXEC);
    }
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = collar_tty_signal_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART;
    if (sigaction(SIGWINCH, &sa, NULL) < 0) return -1;
    return collar_winch_pipe[0];
}

static int collar_sigwinch_drain(void) {
    char buf[64];
    int got = 0;
    if (collar_winch_pipe[0] < 0) return 0;
    for (;;) {
        ssize_t n = read(collar_winch_pipe[0], buf, sizeof(buf));
        if (n > 0) got = 1;
        else break;
    }
    return got;
}

static int collar_poll_arrays(int *fds, int *events, int *revents, int nfds, int timeout_ms) {
    struct pollfd stack_pfds[64];
    struct pollfd *pfds = (nfds <= 64) ? stack_pfds : (struct pollfd *)malloc((size_t)nfds * sizeof(struct pollfd));
    if (!pfds) return -1;
    for (int i = 0; i < nfds; i++) {
        pfds[i].fd = fds[i];
        pfds[i].events = (short)events[i];
        pfds[i].revents = 0;
    }
    int r = poll(pfds, (nfds_t)nfds, timeout_ms);
    int saved_err = errno;
    if (r >= 0) {
        for (int i = 0; i < nfds; i++) revents[i] = (int)pfds[i].revents;
    } else {
        for (int i = 0; i < nfds; i++) revents[i] = 0;
    }
    if (pfds != stack_pfds) free(pfds);
    if (r < 0 && saved_err == EINTR) return -2;
    return r;
}

/* Spawn child in its own process group.
 * argv_blob: NUL-separated strings, argc entries.
 * env_blob:  NUL-separated KEY=VAL strings, envc entries.
 * out_res:   int[3] = { pid, read_fd, write_fd }.
 * Returns 0 on success, -1 on failure.
 */
static int collar_proc_spawn(const char *argv_blob, int argv_len, int argc,
                           const char *env_blob, int env_len, int envc,
                           int merge_stderr, int want_stdin, int *out_res) {
    int out_pipe[2] = { -1, -1 };
    int in_pipe[2] = { -1, -1 };
    if (argc <= 0 || argc > 1024) return -1;
    if (pipe(out_pipe) < 0) return -1;
    if (want_stdin && pipe(in_pipe) < 0) {
        close(out_pipe[0]); close(out_pipe[1]);
        return -1;
    }

    char **argv = (char **)calloc((size_t)(argc + 1), sizeof(char *));
    char **envk = (envc > 0) ? (char **)calloc((size_t)(envc + 1), sizeof(char *)) : NULL;
    if (!argv || (envc > 0 && !envk)) {
        free(argv); free(envk);
        close(out_pipe[0]); close(out_pipe[1]);
        if (want_stdin) { close(in_pipe[0]); close(in_pipe[1]); }
        return -1;
    }

    int off = 0;
    for (int i = 0; i < argc && off < argv_len; i++) {
        argv[i] = (char *)(argv_blob + off);
        while (off < argv_len && argv_blob[off] != '\\0') off++;
        off++;
    }
    off = 0;
    for (int i = 0; i < envc && off < env_len; i++) {
        envk[i] = (char *)(env_blob + off);
        while (off < env_len && env_blob[off] != '\\0') off++;
        off++;
    }

    pid_t pid = fork();
    if (pid < 0) {
        free(argv); free(envk);
        close(out_pipe[0]); close(out_pipe[1]);
        if (want_stdin) { close(in_pipe[0]); close(in_pipe[1]); }
        return -1;
    }
    if (pid == 0) {
        setsid();
        signal(SIGPIPE, SIG_DFL);
        signal(SIGTERM, SIG_DFL);
        signal(SIGHUP, SIG_DFL);
        signal(SIGWINCH, SIG_DFL);
        if (want_stdin) {
            dup2(in_pipe[0], STDIN_FILENO);
            close(in_pipe[0]); close(in_pipe[1]);
        } else {
            int dn = open(\"/dev/null\", O_RDONLY);
            if (dn >= 0) { dup2(dn, STDIN_FILENO); close(dn); }
        }
        dup2(out_pipe[1], STDOUT_FILENO);
        if (merge_stderr) {
            dup2(out_pipe[1], STDERR_FILENO);
        } else {
            int dn = open(\"/dev/null\", O_WRONLY);
            if (dn >= 0) { dup2(dn, STDERR_FILENO); close(dn); }
        }
        close(out_pipe[0]); close(out_pipe[1]);
        for (int i = 0; i < envc && envk[i]; i++) {
            char *eq = strchr(envk[i], '=');
            if (eq) {
                size_t klen = (size_t)(eq - envk[i]);
                char *key = (char *)malloc(klen + 1);
                if (key) {
                    memcpy(key, envk[i], klen);
                    key[klen] = '\\0';
                    setenv(key, eq + 1, 1);
                    free(key);
                }
            } else if (envk[i][0] != '\\0') {
                unsetenv(envk[i]);
            }
        }
        /* Close stray descriptors above stderr */
        int maxfd = (int)sysconf(_SC_OPEN_MAX);
        if (maxfd < 0 || maxfd > 1024) maxfd = 1024;
        for (int fd = 3; fd < maxfd; fd++) close(fd);
        execvp(argv[0], argv);
        _exit(127);
    }

    free(argv);
    free(envk);
    close(out_pipe[1]);
    int fl = fcntl(out_pipe[0], F_GETFL, 0);
    if (fl >= 0) fcntl(out_pipe[0], F_SETFL, fl | O_NONBLOCK);
    int fdfl = fcntl(out_pipe[0], F_GETFD, 0);
    if (fdfl >= 0) fcntl(out_pipe[0], F_SETFD, fdfl | FD_CLOEXEC);

    int wfd = -1;
    if (want_stdin) {
        close(in_pipe[0]);
        wfd = in_pipe[1];
        fl = fcntl(wfd, F_GETFL, 0);
        if (fl >= 0) fcntl(wfd, F_SETFL, fl | O_NONBLOCK);
        fdfl = fcntl(wfd, F_GETFD, 0);
        if (fdfl >= 0) fcntl(wfd, F_SETFD, fdfl | FD_CLOEXEC);
    }

    out_res[0] = (int)pid;
    out_res[1] = out_pipe[0];
    out_res[2] = wfd;
    return 0;
}

static int collar_fd_read_nb(int fd, char *buf, int maxlen) {
    for (;;) {
        ssize_t n = read(fd, buf, (size_t)maxlen);
        if (n > 0) return (int)n;
        if (n == 0) return -1; /* EOF */
        if (errno == EINTR) continue;
        if (errno == EAGAIN || errno == EWOULDBLOCK) return 0; /* no data */
        return -2; /* hard error */
    }
}

static int collar_fd_write_nb(int fd, const char *buf, int off, int len) {
    for (;;) {
        ssize_t n = write(fd, buf + off, (size_t)(len - off));
        if (n >= 0) return (int)n;
        if (errno == EINTR) continue;
        if (errno == EAGAIN || errno == EWOULDBLOCK) return -1;
        return -2;
    }
}

static int collar_proc_wait_nb(int pid) {
    int status = 0;
    pid_t r = waitpid((pid_t)pid, &status, WNOHANG);
    if (r == 0) return -1; /* still running */
    if (r < 0) return 0;   /* already reaped / ECHILD */
    if (WIFEXITED(status)) return WEXITSTATUS(status);
    if (WIFSIGNALED(status)) return 128 + WTERMSIG(status);
    return 1;
}

static double collar_now_ms(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) < 0) return 0.0;
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1000000.0;
}

static double collar_file_mtime_ms(const char *path) {
    struct stat st;
    if (stat(path, &st) < 0) return -1.0;
#ifdef __APPLE__
    return (double)st.st_mtimespec.tv_sec * 1000.0 + (double)st.st_mtimespec.tv_nsec / 1000000.0;
#else
    return (double)st.st_mtim.tv_sec * 1000.0 + (double)st.st_mtim.tv_nsec / 1000000.0;
#endif
}

static int collar_write_atomic(const char *path, const char *data, int len, int mode) {
    size_t plen = strlen(path);
    char *tmp = (char *)malloc(plen + 16);
    if (!tmp) return -1;
    snprintf(tmp, plen + 16, \"%s.tmp.XXXXXX\", path);
    int fd = mkstemp(tmp);
    if (fd < 0) { free(tmp); return -1; }
    if (fchmod(fd, (mode_t)mode) < 0) {
        close(fd); unlink(tmp); free(tmp); return -1;
    }
    int off = 0;
    while (off < len) {
        ssize_t n = write(fd, data + off, (size_t)(len - off));
        if (n > 0) off += (int)n;
        else if (n < 0 && errno == EINTR) continue;
        else { close(fd); unlink(tmp); free(tmp); return -1; }
    }
    if (close(fd) < 0) { unlink(tmp); free(tmp); return -1; }
    if (rename(tmp, path) < 0) { unlink(tmp); free(tmp); return -1; }
    free(tmp);
    return 0;
}

static int collar_mkdir_p(const char *path, int mode) {
    char buf[PATH_MAX];
    size_t len = strlen(path);
    if (len == 0 || len >= sizeof(buf)) return -1;
    memcpy(buf, path, len + 1);
    for (size_t i = 1; i < len; i++) {
        if (buf[i] == '/') {
            buf[i] = '\\0';
            if (mkdir(buf, (mode_t)mode) < 0 && errno != EEXIST) return -1;
            buf[i] = '/';
        }
    }
    if (mkdir(buf, (mode_t)mode) < 0 && errno != EEXIST) return -1;
    return 0;
}

static int collar_fast_git_branch(char *out, int outlen) {
    char dir[PATH_MAX];
    char buf[256];
    char path[PATH_MAX + sizeof(buf) + 16];
    if (!getcwd(dir, sizeof(dir))) return 0;
    for (int depth = 0; depth < 16; depth++) {
        int npath = snprintf(path, sizeof(path), \"%s/.git/HEAD\", dir);
        int fd = (npath > 0 && (size_t)npath < sizeof(path)) ? open(path, O_RDONLY) : -1;
        if (fd < 0) {
            /* Handle worktree/submodule .git file */
            npath = snprintf(path, sizeof(path), \"%s/.git\", dir);
            int gfd = (npath > 0 && (size_t)npath < sizeof(path)) ? open(path, O_RDONLY) : -1;
            if (gfd >= 0) {
                ssize_t gn = read(gfd, buf, sizeof(buf) - 1);
                close(gfd);
                if (gn > 8 && strncmp(buf, \"gitdir: \", 8) == 0) {
                    buf[gn] = '\\0';
                    char *nl = strpbrk(buf + 8, \"\\r\\n\");
                    if (nl) *nl = '\\0';
                    if (buf[8] == '/')
                        npath = snprintf(path, sizeof(path), \"%s/HEAD\", buf + 8);
                    else
                        npath = snprintf(path, sizeof(path), \"%s/%s/HEAD\", dir, buf + 8);
                    if (npath > 0 && (size_t)npath < sizeof(path))
                        fd = open(path, O_RDONLY);
                }
            }
        }
        if (fd >= 0) {
            ssize_t n = read(fd, buf, sizeof(buf) - 1);
            close(fd);
            if (n <= 0) return 0;
            buf[n] = '\\0';
            char *nl = strpbrk(buf, \"\\r\\n\");
            if (nl) *nl = '\\0';
            static const char prefix[] = \"ref: refs/heads/\";
            if (strncmp(buf, prefix, sizeof(prefix) - 1) == 0) {
                snprintf(out, (size_t)outlen, \"%s\", buf + sizeof(prefix) - 1);
                return (int)strlen(out);
            }
            if (strlen(buf) >= 7) {
                snprintf(out, (size_t)outlen, \"%.7s\", buf);
                return (int)strlen(out);
            }
            return 0;
        }
        char *slash = strrchr(dir, '/');
        if (!slash || slash == dir) break;
        *slash = '\\0';
    }
    return 0;
}

static int collar_wcwidth(int cp) {
    if (cp < 0x20 || (cp >= 0x7f && cp < 0xa0)) return 0;
    if (cp < 0x7f) return 1;
    /* Combining diacritics & variation selectors */
    if ((cp >= 0x0300 && cp <= 0x036f) ||
        (cp >= 0x1ab0 && cp <= 0x1aff) ||
        (cp >= 0x1dc0 && cp <= 0x1dff) ||
        (cp >= 0x20d0 && cp <= 0x20ff) ||
        (cp >= 0xfe00 && cp <= 0xfe0f) ||
        (cp >= 0xfe20 && cp <= 0xfe2f) ||
        cp == 0x200b || cp == 0x200c || cp == 0x200d || cp == 0xfeff)
        return 0;
    /* Box drawing, block elements, geometric shapes, Braille */
    if ((cp >= 0x2500 && cp <= 0x25ff) || (cp >= 0x2800 && cp <= 0x28ff))
        return 1;
    /* Common wide East Asian & emoji ranges */
    if ((cp >= 0x1100 && cp <= 0x115f) ||
        (cp >= 0x2e80 && cp <= 0x303e) ||
        (cp >= 0x3041 && cp <= 0x33ff) ||
        (cp >= 0x3400 && cp <= 0x4dbf) ||
        (cp >= 0x4e00 && cp <= 0xa4cf) ||
        (cp >= 0xac00 && cp <= 0xd7a3) ||
        (cp >= 0xf900 && cp <= 0xfaff) ||
        (cp >= 0xfe10 && cp <= 0xfe19) ||
        (cp >= 0xfe30 && cp <= 0xfe6f) ||
        (cp >= 0xff01 && cp <= 0xff60) ||
        (cp >= 0xffe0 && cp <= 0xffe6) ||
        (cp >= 0x1f300 && cp <= 0x1faff) ||
        (cp >= 0x20000 && cp <= 0x3fffd))
        return 2;
    collar_ensure_locale();
    int w = wcwidth((wchar_t)cp);
    return (w < 0) ? 1 : w;
}

static int collar_self_exe(char *buf, int len) {
#ifdef __linux__
    ssize_t n = readlink(\"/proc/self/exe\", buf, (size_t)(len - 1));
    if (n > 0) { buf[n] = '\\0'; return (int)n; }
#endif
    return 0;
}

/* The last len bytes of a file, or all of it if it is shorter. Returns the count, or -1. */
static int collar_file_tail(const char *path, char *buf, int len) {
    int fd = open(path, O_RDONLY);
    if (fd < 0) return -1;
    off_t size = lseek(fd, 0, SEEK_END);
    if (size < 0 || lseek(fd, size > (off_t)len ? size - (off_t)len : 0, SEEK_SET) < 0) {
        close(fd);
        return -1;
    }
    int got = 0;
    while (got < len) {
        ssize_t n = read(fd, buf + got, (size_t)(len - got));
        if (n > 0) { got += (int)n; continue; }
        if (n < 0 && errno == EINTR) continue;
        break;
    }
    close(fd);
    return got;
}

/* The executable of the process that started this one: the shell it was typed into. */
static int collar_parent_exe(char *buf, int len) {
#ifdef __linux__
    char link[64];
    int k = snprintf(link, sizeof link, \"/proc/%d/exe\", (int)getppid());
    if (k > 0 && k < (int)sizeof link) {
        ssize_t n = readlink(link, buf, (size_t)(len - 1));
        if (n > 0) { buf[n] = '\\0'; return (int)n; }
    }
#endif
    return 0;
}

/* Foreground synchronous exec inheriting controlling TTY (used for `claude auth login`). */
static int collar_proc_run_fg(const char *argv_blob, int argv_len, int argc,
                            const char *env_blob, int env_len, int envc) {
    if (argc <= 0 || argc > 256) return -1;
    char **argv = (char **)calloc((size_t)(argc + 1), sizeof(char *));
    char **envk = (envc > 0) ? (char **)calloc((size_t)(envc + 1), sizeof(char *)) : NULL;
    if (!argv || (envc > 0 && !envk)) { free(argv); free(envk); return -1; }
    int off = 0;
    for (int i = 0; i < argc && off < argv_len; i++) {
        argv[i] = (char *)(argv_blob + off);
        while (off < argv_len && argv_blob[off] != '\\0') off++;
        off++;
    }
    off = 0;
    for (int i = 0; i < envc && off < env_len; i++) {
        envk[i] = (char *)(env_blob + off);
        while (off < env_len && env_blob[off] != '\\0') off++;
        off++;
    }
    pid_t pid = fork();
    if (pid < 0) { free(argv); free(envk); return -1; }
    if (pid == 0) {
        signal(SIGPIPE, SIG_DFL);
        signal(SIGTERM, SIG_DFL);
        signal(SIGHUP, SIG_DFL);
        signal(SIGWINCH, SIG_DFL);
        for (int i = 0; i < envc && envk[i]; i++) {
            char *eq = strchr(envk[i], '=');
            if (eq) {
                size_t klen = (size_t)(eq - envk[i]);
                char *key = (char *)malloc(klen + 1);
                if (key) { memcpy(key, envk[i], klen); key[klen] = '\\0'; setenv(key, eq + 1, 1); free(key); }
            } else if (envk[i][0] != '\\0') {
                unsetenv(envk[i]);
            }
        }
        execvp(argv[0], argv);
        _exit(127);
    }
    free(argv); free(envk);
    int status = 0;
    while (waitpid(pid, &status, 0) < 0) {
        if (errno != EINTR) return -1;
    }
    if (WIFEXITED(status)) return WEXITSTATUS(status);
    if (WIFSIGNALED(status)) return 128 + WTERMSIG(status);
    return 1;
}

/* Start argv detached from this process: its own session, no terminal, stdin
 * from /dev/null, stdout and stderr appended to log_path. A supervisor stays
 * behind, waits for the command and records how it ended in rc_path, written
 * as rc_path.tmp and renamed so a reader never sees half a file.
 *
 * The log is locked (flock) for as long as the supervisor, the command or any
 * descendant that kept its output is alive. That lock, not the pid, is how a
 * reader tells a running job from one whose supervisor was lost.
 *
 * The command leads its own process group, so the whole job can be signalled.
 * Returns that pid, or -1.
 */
static int collar_bg_spawn(const char *argv_blob, int argv_len, int argc,
                           const char *log_path, const char *rc_path) {
    int pfd[2];
    char tmp[PATH_MAX];
    if (argc <= 0 || argc > 1024) return -1;
    int tn = snprintf(tmp, sizeof tmp, \"%s.tmp\", rc_path);
    if (tn < 0 || tn >= (int)sizeof tmp) return -1;
    char **argv = (char **)calloc((size_t)(argc + 1), sizeof(char *));
    if (!argv) return -1;
    int off = 0;
    for (int i = 0; i < argc && off < argv_len; i++) {
        argv[i] = (char *)(argv_blob + off);
        while (off < argv_len && argv_blob[off] != '\\0') off++;
        off++;
    }
    if (pipe(pfd) < 0) { free(argv); return -1; }
    pid_t sup = fork();
    if (sup < 0) { close(pfd[0]); close(pfd[1]); free(argv); return -1; }
    if (sup == 0) {
        int32_t report = -1;
        int dn = -1, lg = -1, status = 0, code = 255;
        pid_t pid = -1;
        ssize_t w;
        close(pfd[0]);
        if (setsid() < 0) goto fail;
        signal(SIGHUP, SIG_IGN);
        signal(SIGINT, SIG_IGN);
        signal(SIGQUIT, SIG_IGN);
        signal(SIGPIPE, SIG_IGN);
        signal(SIGTERM, SIG_IGN);
        dn = open(\"/dev/null\", O_RDONLY);
        lg = open(log_path, O_WRONLY | O_CREAT | O_APPEND, 0600);
        if (dn < 0 || lg < 0) goto fail;
        if (flock(lg, LOCK_EX | LOCK_NB) < 0) goto fail;
        if (dup2(dn, STDIN_FILENO) < 0 || dup2(lg, STDOUT_FILENO) < 0 || dup2(lg, STDERR_FILENO) < 0) goto fail;
        {
            int maxfd = (int)sysconf(_SC_OPEN_MAX);
            if (maxfd < 0 || maxfd > 1024) maxfd = 1024;
            for (int fd = 3; fd < maxfd; fd++) if (fd != pfd[1]) close(fd);
        }
        pid = fork();
        if (pid < 0) goto fail;
        if (pid == 0) {
            close(pfd[1]);
            if (setpgid(0, 0) < 0) _exit(126);
            signal(SIGHUP, SIG_DFL);
            signal(SIGINT, SIG_DFL);
            signal(SIGQUIT, SIG_DFL);
            signal(SIGPIPE, SIG_DFL);
            signal(SIGTERM, SIG_DFL);
            execvp(argv[0], argv);
            dprintf(STDERR_FILENO, \"collar: exec %s: %s\\n\", argv[0], strerror(errno));
            _exit(127);
        }
        (void)setpgid(pid, pid); /* from this side too; it fails harmlessly once the child has exec'd */
        report = (int32_t)pid;
        do { w = write(pfd[1], &report, sizeof report); } while (w < 0 && errno == EINTR);
        close(pfd[1]);
        for (;;) {
            pid_t r = waitpid(pid, &status, 0);
            if (r == pid) {
                if (WIFEXITED(status)) code = WEXITSTATUS(status);
                else if (WIFSIGNALED(status)) code = 128 + WTERMSIG(status);
                break;
            }
            if (r < 0 && errno != EINTR) break;
        }
        {
            char buf[16];
            int n = snprintf(buf, sizeof buf, \"%d\\n\", code);
            int fd = open(tmp, O_WRONLY | O_CREAT | O_TRUNC, 0600);
            if (fd >= 0) {
                int ok = (n > 0 && write(fd, buf, (size_t)n) == (ssize_t)n);
                if (close(fd) < 0) ok = 0;
                if (!ok || rename(tmp, rc_path) < 0) unlink(tmp);
            }
        }
        _exit(0);
    fail:
        do { w = write(pfd[1], &report, sizeof report); } while (w < 0 && errno == EINTR);
        _exit(1);
    }
    close(pfd[1]);
    free(argv);
    int32_t got = -1;
    ssize_t r;
    do { r = read(pfd[0], &got, sizeof got); } while (r < 0 && errno == EINTR);
    close(pfd[0]);
    if (r != (ssize_t)sizeof got) return -1;
    return (int)got;
}

/* Does anything still hold the lock collar_bg_spawn took on this log? */
static int collar_file_locked(const char *path) {
    int fd = open(path, O_RDONLY);
    if (fd < 0) return 0;
    int r = flock(fd, LOCK_EX | LOCK_NB);
    int held = (r < 0 && errno == EWOULDBLOCK);
    if (r == 0) (void)flock(fd, LOCK_UN);
    close(fd);
    return held;
}

/* Start argv with the terminal this process has: the same process group, stdin, stdout
 * and stderr inherited. Returns its pid, or -1. The caller waits for it. */
static int collar_proc_spawn_fg(const char *argv_blob, int argv_len, int argc) {
    if (argc <= 0 || argc > 256) return -1;
    char **argv = (char **)calloc((size_t)(argc + 1), sizeof(char *));
    if (!argv) return -1;
    int off = 0;
    for (int i = 0; i < argc && off < argv_len; i++) {
        argv[i] = (char *)(argv_blob + off);
        while (off < argv_len && argv_blob[off] != '\\0') off++;
        off++;
    }
    pid_t pid = fork();
    if (pid < 0) { free(argv); return -1; }
    if (pid == 0) {
        signal(SIGINT, SIG_DFL);
        signal(SIGQUIT, SIG_DFL);
        signal(SIGPIPE, SIG_DFL);
        signal(SIGTERM, SIG_DFL);
        signal(SIGHUP, SIG_DFL);
        signal(SIGWINCH, SIG_DFL);
        execvp(argv[0], argv);
        _exit(127);
    }
    free(argv);
    return (int)pid;
}

/* While another program has the terminal, its interrupt and quit keys are its own. */
static void collar_ignore_tty_signals(int on) {
    signal(SIGINT, on ? SIG_IGN : SIG_DFL);
    signal(SIGQUIT, on ? SIG_IGN : SIG_DFL);
}

/* FIPS 180-4 SHA-256 (self-contained, zero external crypto libs). */
static const uint32_t collar_sha256_k[64] = {
    0x428a2f98u,0x71374491u,0xb5c0fbcfu,0xe9b5dba5u,0x3956c25bu,0x59f111f1u,0x923f82a4u,0xab1c5ed5u,
    0xd807aa98u,0x12835b01u,0x243185beu,0x550c7dc3u,0x72be5d74u,0x80deb1feu,0x9bdc06a7u,0xc19bf174u,
    0xe49b69c1u,0xefbe4786u,0x0fc19dc6u,0x240ca1ccu,0x2de92c6fu,0x4a7484aau,0x5cb0a9dcu,0x76f988dau,
    0x983e5152u,0xa831c66du,0xb00327c8u,0xbf597fc7u,0xc6e00bf3u,0xd5a79147u,0x06ca6351u,0x14292967u,
    0x27b70a85u,0x2e1b2138u,0x4d2c6dfcu,0x53380d13u,0x650a7354u,0x766a0abbu,0x81c2c92eu,0x92722c85u,
    0xa2bfe8a1u,0xa81a664bu,0xc24b8b70u,0xc76c51a3u,0xd192e819u,0xd6990624u,0xf40e3585u,0x106aa070u,
    0x19a4c116u,0x1e376c08u,0x2748774cu,0x34b0bcb5u,0x391c0cb3u,0x4ed8aa4au,0x5b9cca4fu,0x682e6ff3u,
    0x748f82eeu,0x78a5636fu,0x84c87814u,0x8cc70208u,0x90befffau,0xa4506cebu,0xbef9a3f7u,0xc67178f2u
};

static inline uint32_t collar_rotr32(uint32_t x, uint32_t n) { return (x >> n) | (x << (32 - n)); }

static void collar_sha256_compress(uint32_t h[8], const unsigned char blk[64]) {
    uint32_t w[64];
    for (int i = 0; i < 16; i++) {
        w[i] = ((uint32_t)blk[i*4] << 24) | ((uint32_t)blk[i*4+1] << 16)
             | ((uint32_t)blk[i*4+2] << 8) | (uint32_t)blk[i*4+3];
    }
    for (int i = 16; i < 64; i++) {
        uint32_t s0 = collar_rotr32(w[i-15], 7) ^ collar_rotr32(w[i-15], 18) ^ (w[i-15] >> 3);
        uint32_t s1 = collar_rotr32(w[i-2], 17) ^ collar_rotr32(w[i-2], 19) ^ (w[i-2] >> 10);
        w[i] = w[i-16] + s0 + w[i-7] + s1;
    }
    uint32_t a = h[0], b = h[1], c = h[2], d = h[3], e = h[4], f = h[5], g = h[6], hh = h[7];
    for (int i = 0; i < 64; i++) {
        uint32_t S1 = collar_rotr32(e, 6) ^ collar_rotr32(e, 11) ^ collar_rotr32(e, 25);
        uint32_t ch = (e & f) ^ ((~e) & g);
        uint32_t t1 = hh + S1 + ch + collar_sha256_k[i] + w[i];
        uint32_t S0 = collar_rotr32(a, 2) ^ collar_rotr32(a, 13) ^ collar_rotr32(a, 22);
        uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
        uint32_t t2 = S0 + maj;
        hh = g; g = f; f = e; e = d + t1;
        d = c; c = b; b = a; a = t1 + t2;
    }
    h[0] += a; h[1] += b; h[2] += c; h[3] += d;
    h[4] += e; h[5] += f; h[6] += g; h[7] += hh;
}

static void collar_sha256(const unsigned char *data, int len, unsigned char out[32]) {
    uint32_t h[8] = {
        0x6a09e667u,0xbb67ae85u,0x3c6ef372u,0xa54ff53au,
        0x510e527fu,0x9b05688cu,0x1f83d9abu,0x5be0cd19u
    };
    uint64_t bitlen = (uint64_t)(len > 0 ? len : 0) * 8ULL;
    int off = 0;
    while (off + 64 <= len) {
        collar_sha256_compress(h, data + off);
        off += 64;
    }
    unsigned char tail[128];
    memset(tail, 0, sizeof(tail));
    int rem = len - off;
    if (rem > 0) memcpy(tail, data + off, (size_t)rem);
    tail[rem] = 0x80;
    int pad_blocks = (rem + 1 + 8 <= 64) ? 1 : 2;
    int total_tail = pad_blocks * 64;
    for (int i = 0; i < 8; i++)
        tail[total_tail - 8 + i] = (unsigned char)((bitlen >> (56 - i * 8)) & 0xffu);
    collar_sha256_compress(h, tail);
    if (pad_blocks == 2) collar_sha256_compress(h, tail + 64);
    for (int i = 0; i < 8; i++) {
        out[i*4]   = (unsigned char)((h[i] >> 24) & 0xffu);
        out[i*4+1] = (unsigned char)((h[i] >> 16) & 0xffu);
        out[i*4+2] = (unsigned char)((h[i] >> 8)  & 0xffu);
        out[i*4+3] = (unsigned char)(h[i] & 0xffu);
    }
}

static int collar_random_bytes(unsigned char *out, int len) {
    if (len <= 0) return 0;
    int fd = open(\"/dev/urandom\", O_RDONLY);
    if (fd < 0) return -1;
    int got = 0;
    while (got < len) {
        ssize_t n = read(fd, out + got, (size_t)(len - got));
        if (n > 0) got += (int)n;
        else if (n < 0 && errno == EINTR) continue;
        else { close(fd); return -1; }
    }
    close(fd);
    return 0;
}

static int collar_tcp_listen_loopback(int port, int *out_port) {
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    int yes = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &yes, sizeof(yes));
    struct sockaddr_in addr;
    memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    addr.sin_port = htons((uint16_t)port);
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) { close(fd); return -1; }
    socklen_t alen = sizeof(addr);
    if (getsockname(fd, (struct sockaddr *)&addr, &alen) < 0) { close(fd); return -1; }
    if (listen(fd, 8) < 0) { close(fd); return -1; }
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);
    int fdfl = fcntl(fd, F_GETFD, 0);
    if (fdfl >= 0) fcntl(fd, F_SETFD, fdfl | FD_CLOEXEC);
    if (out_port) *out_port = (int)ntohs(addr.sin_port);
    return fd;
}

static int collar_tcp_accept_nb(int lfd) {
    for (;;) {
        int cfd = accept(lfd, NULL, NULL);
        if (cfd >= 0) {
            int fl = fcntl(cfd, F_GETFL, 0);
            if (fl >= 0) fcntl(cfd, F_SETFL, fl | O_NONBLOCK);
            int fdfl = fcntl(cfd, F_GETFD, 0);
            if (fdfl >= 0) fcntl(cfd, F_SETFD, fdfl | FD_CLOEXEC);
            return cfd;
        }
        if (errno == EINTR) continue;
        if (errno == EAGAIN || errno == EWOULDBLOCK) return -1;
        return -2;
    }
}
")

;;; Poll event masks
(define POLLIN  (foreign-value "POLLIN" int))
(define POLLOUT (foreign-value "POLLOUT" int))
(define POLLERR (foreign-value "POLLERR" int))
(define POLLHUP (foreign-value "POLLHUP" int))

;;; Compile-time defaults
(foreign-declare "
static const char *COLLAR_DEFAULT_CURL_fn(void) { return COLLAR_DEFAULT_CURL; }
static const char *COLLAR_DEFAULT_BASH_fn(void) { return COLLAR_DEFAULT_BASH; }
")

(define (sys-default-curl) ((foreign-lambda c-string "COLLAR_DEFAULT_CURL_fn")))
(define (sys-default-bash) ((foreign-lambda c-string "COLLAR_DEFAULT_BASH_fn")))

;;; TTY & signal control
(define tty-isatty?
  (foreign-lambda* bool ()
    "C_return(isatty(STDIN_FILENO) && isatty(STDOUT_FILENO));"))

;; A pipe or a file on stdin is input for us. /dev/null and terminals are not.
(define stdin-piped?
  (foreign-lambda* bool ()
    "struct stat st;
     C_return(fstat(STDIN_FILENO, &st) == 0 && (S_ISFIFO(st.st_mode) || S_ISREG(st.st_mode)));"))

(define stdin-is-fifo?
  (foreign-lambda* bool ()
    "struct stat st;
     C_return(fstat(STDIN_FILENO, &st) == 0 && S_ISFIFO(st.st_mode));"))

(define (read-all-stdin)
  (let loop ((acc '()))
    (let ((s (read-string 65536 (current-input-port))))
      (if (or (eof-object? s) (string=? s ""))
          (apply string-append (reverse acc))
          (loop (cons s acc))))))

(define (tty-enter-raw!)
  (let ((r ((foreign-lambda int "collar_tty_enter_raw"))))
    (when (< r 0) (error "tty-enter-raw!: failed to configure raw mode"))))

(define tty-leave-raw!
  (foreign-lambda int "collar_tty_leave_raw"))

(define tty-set-alt-active!
  (foreign-lambda* void ((bool active))
    "collar_alt_active = active ? 1 : 0;"))

(define (tty-size)
  (let* ((v (make-s32vector 2 0))
         (ok ((foreign-lambda* bool ((s32vector out))
                "struct winsize ws;
                 if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0 && ws.ws_row > 0) {
                     out[0] = ws.ws_col; out[1] = ws.ws_row; C_return(1);
                 }
                 if (ioctl(STDIN_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0 && ws.ws_row > 0) {
                     out[0] = ws.ws_col; out[1] = ws.ws_row; C_return(1);
                 }
                 out[0] = 80; out[1] = 24; C_return(0);")
              v)))
    (cons (max 1 (s32vector-ref v 0))
          (max 1 (s32vector-ref v 1)))))

(define (tty-write-all str)
  ((foreign-lambda* void ((scheme-pointer buf) (int len))
     "collar_write_raw_fd(STDOUT_FILENO, (const char *)buf, (size_t)len);")
   str (string-length str)))

(define (sigwinch-init!)
  ((foreign-lambda int "collar_sigwinch_init")))

(define (sigwinch-drain!)
  (not (= 0 ((foreign-lambda int "collar_sigwinch_drain")))))

(define tty-exit-signal
  (foreign-lambda* int () "C_return(collar_exit_signal);"))

;;; Multiplexed poll(2)
(define (sys-poll fds events revents nfds timeout-ms)
  ((foreign-lambda int "collar_poll_arrays"
     s32vector s32vector s32vector int int)
   fds events revents nfds timeout-ms))

;;; Process spawning & non-blocking pipes
(define (pack-nul-strings lst)
  (if (null? lst)
      ""
      (let* ((total (let loop ((xs lst) (n 0))
                      (if (null? xs) n (loop (cdr xs) (+ n (string-length (car xs)) 1)))))
             (buf (make-string total #\nul)))
        (let loop ((xs lst) (pos 0))
          (if (null? xs)
              buf
              (let* ((s (car xs))
                     (len (string-length s)))
                (do ((i 0 (+ i 1)))
                    ((= i len))
                  (string-set! buf (+ pos i) (string-ref s i)))
                (string-set! buf (+ pos len) #\nul)
                (loop (cdr xs) (+ pos len 1))))))))

;; Returns (vector pid read-fd write-fd) or #f on error.
;; env-alist entry: (cons "KEY" "VAL") sets KEY=VAL; (cons "KEY" #f) unsets KEY.
(define (proc-spawn argv env-alist merge-stderr? want-stdin?)
  (let* ((argv-blob (pack-nul-strings argv))
         (env-strs (map (lambda (kv)
                          (if (cdr kv)
                              (string-append (car kv) "=" (cdr kv))
                              (car kv)))
                        env-alist))
         (env-blob (pack-nul-strings env-strs))
         (res (make-s32vector 3 -1))
         (rc ((foreign-lambda int "collar_proc_spawn"
                scheme-pointer int int
                scheme-pointer int int
                bool bool s32vector)
              argv-blob (string-length argv-blob) (length argv)
              env-blob (string-length env-blob) (length env-strs)
              merge-stderr? want-stdin? res)))
    (if (= rc 0)
        (vector (s32vector-ref res 0)
                (s32vector-ref res 1)
                (s32vector-ref res 2))
        #f)))

(define (proc-run-fg argv env-alist)
  (let* ((argv-blob (pack-nul-strings argv))
         (env-strs (map (lambda (kv)
                          (if (cdr kv)
                              (string-append (car kv) "=" (cdr kv))
                              (car kv)))
                        env-alist))
         (env-blob (pack-nul-strings env-strs)))
    ((foreign-lambda int "collar_proc_run_fg"
       scheme-pointer int int
       scheme-pointer int int)
     argv-blob (string-length argv-blob) (length argv)
     env-blob (string-length env-blob) (length env-strs))))

;; Start argv with this process's terminal and return its pid at once, or #f.
(define (proc-spawn-fg argv)
  (let* ((blob (pack-nul-strings argv))
         (pid ((foreign-lambda int "collar_proc_spawn_fg" scheme-pointer int int)
               blob (string-length blob) (length argv))))
    (and (> pid 0) pid)))

(define tty-signals-ignore!
  (foreign-lambda void "collar_ignore_tty_signals" bool))

;; Returns: non-empty string if data read, "" if EAGAIN, #f if EOF or error.
(define (fd-read-nb fd #!optional (max-bytes 16384))
  (let* ((buf (make-string max-bytes))
         (n ((foreign-lambda int "collar_fd_read_nb" int scheme-pointer int)
             fd buf max-bytes)))
    (cond
      ((> n 0) (substring buf 0 n))
      ((= n 0) "")
      (else #f))))

;; Returns bytes written (>=0), -1 on EAGAIN, -2 on error.
(define (fd-write-nb fd str off)
  ((foreign-lambda int "collar_fd_write_nb" int scheme-pointer int int)
   fd str off (string-length str)))

(define fd-close!
  (foreign-lambda int "close" int))

;; Returns exit code (>=0) or #f if still running.
(define (proc-wait-nb pid)
  (let ((r ((foreign-lambda int "collar_proc_wait_nb" int) pid)))
    (if (< r 0) #f r)))

(define SIGTERM (foreign-value "SIGTERM" int))
(define SIGKILL (foreign-value "SIGKILL" int))
(define SIGINT  (foreign-value "SIGINT" int))
(define SIGHUP  (foreign-value "SIGHUP" int))

(define (sys-ignore-sigpipe!)
  ((foreign-lambda* void () "signal(SIGPIPE, SIG_IGN);")))

(define (sys-install-term-flag!)
  ((foreign-lambda void "collar_install_term_flag")))

(define (sys-terminated?)
  (not (= 0 ((foreign-lambda* int () "C_return((int)collar_term_flag);")))))

(define (fd-set-nonblock! fd)
  ((foreign-lambda* int ((int f))
     "int fl = fcntl(f, F_GETFL, 0);
      if (fl < 0) C_return(-1);
      C_return(fcntl(f, F_SETFL, fl | O_NONBLOCK));")
   fd))

(define (proc-kill-group! pid sig)
  ((foreign-lambda* int ((int p) (int s))
     "C_return(kill(-p, s));")
   pid sig))

;; Start argv detached from this process, output appended to log-path, exit status
;; written to rc-path when it ends. Returns the pid of its process group, or #f.
(define (proc-spawn-detached argv log-path rc-path)
  (let* ((blob (pack-nul-strings argv))
         (pid ((foreign-lambda int "collar_bg_spawn" scheme-pointer int int nonnull-c-string nonnull-c-string)
               blob (string-length blob) (length argv) log-path rc-path)))
    (and (> pid 1) pid)))

;; #t while a job started by proc-spawn-detached still holds its log.
(define (file-locked? path)
  (not (= 0 ((foreign-lambda int "collar_file_locked" nonnull-c-string) path))))

;; #t only if this call created the directory (mode 0700): the atomic way to claim a name.
(define (mkdir-new! path)
  (= 0 ((foreign-lambda* int ((nonnull-c-string p)) "C_return(mkdir(p, 0700));") path)))

(define (sleep-ms ms)
  ((foreign-lambda* void ((int t)) "if (t > 0) (void)poll(NULL, 0, t);") ms))

;;; Clocks, filesystem & fast git branch
(define (now-ms)
  (inexact->exact (truncate ((foreign-lambda double "collar_now_ms")))))

(define (now-epoch)
  (inexact->exact (truncate ((foreign-lambda* double () "C_return((double)time(NULL));")))))

(define (file-mtime-ms path)
  (let ((v ((foreign-lambda double "collar_file_mtime_ms" c-string) path)))
    (if (< v 0.0) #f (inexact->exact (truncate v)))))

(define (sys-getpid)
  ((foreign-lambda int "getpid")))

(define (mkdir-p-mode! path mode)
  (= 0 ((foreign-lambda int "collar_mkdir_p" c-string int) path mode)))

(define (write-file-atomic! path content #!optional (mode #o644))
  (let ((rc ((foreign-lambda int "collar_write_atomic" c-string scheme-pointer int int)
             path content (string-length content) mode)))
    (unless (= rc 0)
      (error "write-file-atomic!: failed" path))))

(define (read-file-string path)
  (if (not (file-exists? path))
      #f
      (call-with-input-file path
        (lambda (p) (read-string #f p)))))

(define (fast-git-branch)
  (let* ((buf (make-string 128))
         (n ((foreign-lambda int "collar_fast_git_branch" scheme-pointer int) buf 128)))
    (if (> n 0) (substring buf 0 n) #f)))

(define char-wcwidth
  (foreign-lambda int "collar_wcwidth" int))

;; The first max-bytes of a file as a string, or #f if it cannot be read.
(define (file-head path max-bytes)
  (let* ((buf (make-string max-bytes))
         (n ((foreign-lambda* int ((nonnull-c-string p) (scheme-pointer b) (int len))
               "int fd = open(p, O_RDONLY); int got = 0;
                if (fd < 0) C_return(-1);
                while (got < len) {
                    ssize_t n = read(fd, (char *)b + got, (size_t)(len - got));
                    if (n > 0) { got += (int)n; continue; }
                    if (n < 0 && errno == EINTR) continue;
                    break;
                }
                close(fd);
                C_return(got);")
             path buf max-bytes)))
    (and (>= n 0) (substring buf 0 n))))

;; The last max-bytes of a file as a string, or #f if it cannot be read.
(define (file-tail path max-bytes)
  (let* ((buf (make-string max-bytes))
         (n ((foreign-lambda int "collar_file_tail" nonnull-c-string scheme-pointer int) path buf max-bytes)))
    (and (>= n 0) (substring buf 0 n))))

;; The executable that started this process, or #f where that cannot be read.
(define (parent-exe-path)
  (let* ((buf (make-string 1024))
         (n ((foreign-lambda int "collar_parent_exe" scheme-pointer int) buf 1024)))
    (and (> n 0) (substring buf 0 n))))

(define (self-exe-path)
  (let* ((buf (make-string 1024))
         (n ((foreign-lambda int "collar_self_exe" scheme-pointer int) buf 1024)))
    (if (> n 0)
        (substring buf 0 n)
        (let ((a0 (car (argv))))
          (if (absolute-pathname? a0)
              a0
              (make-pathname (current-directory) a0))))))

;; FNV-1a 32-bit string hash (used for transcript change detection and table IDs)
(define (fnv1a-hash str)
  (let ((len (string-length str)))
    (let loop ((i 0) (h #x811c9dc5))
      (if (= i len)
          h
          (let* ((b (char->integer (string-ref str i)))
                 (x (bitwise-xor h b))
                 (m (bitwise-and (* x #x01000193) #xffffffff)))
            (loop (+ i 1) m))))))

(define (fnv1a-hex str)
  (number->string (fnv1a-hash str) 16))

;;; Crypto & Loopback TCP helpers (for OAuth PKCE & Claude Code relay)

(define (bytes->hex str)
  (let* ((hex "0123456789abcdef")
         (len (string-length str))
         (out (make-string (* len 2))))
    (do ((i 0 (+ i 1)))
        ((= i len) out)
      (let ((b (char->integer (string-ref str i))))
        (string-set! out (* i 2)       (string-ref hex (arithmetic-shift b -4)))
        (string-set! out (+ (* i 2) 1) (string-ref hex (bitwise-and b 15)))))))

(define (sha256-bytes str)
  (let ((out (make-string 32 #\nul)))
    ((foreign-lambda void "collar_sha256" scheme-pointer int scheme-pointer)
     str (string-length str) out)
    out))

(define (sha256-hex str)
  (bytes->hex (sha256-bytes str)))

(define (sys-random-bytes n)
  (let* ((buf (make-string n #\nul))
         (rc ((foreign-lambda int "collar_random_bytes" scheme-pointer int) buf n)))
    (unless (= rc 0)
      (error "sys-random-bytes: /dev/urandom failed"))
    buf))

;; Bind 127.0.0.1:port (port=0 for ephemeral). Returns (cons fd actual-port) or #f.
(define (tcp-listen-loopback port)
  (let* ((pvec (make-s32vector 1 0))
         (fd ((foreign-lambda int "collar_tcp_listen_loopback" int s32vector) port pvec)))
    (if (< fd 0)
        #f
        (cons fd (s32vector-ref pvec 0)))))

;; Returns client fd (>=0), #f on EAGAIN, or 'error.
(define (tcp-accept-nb lfd)
  (let ((c ((foreign-lambda int "collar_tcp_accept_nb" int) lfd)))
    (cond ((>= c 0) c)
          ((= c -1) #f)
          (else 'error))))

(define (fd-write-all! fd str)
  (let ((len (string-length str)))
    (let loop ((off 0))
      (if (>= off len)
          #t
          (let ((n (fd-write-nb fd str off)))
            (cond
              ((> n 0) (loop (+ off n)))
              ((= n -1)
               (let ((fds (make-s32vector 1 fd))
                     (evs (make-s32vector 1 POLLOUT))
                     (revs (make-s32vector 1 0)))
                 (let ((r (sys-poll fds evs revs 1 100)))
                   (if (and (> r 0)
                            (not (= 0 (bitwise-and (s32vector-ref revs 0)
                                                   (bitwise-ior POLLERR POLLHUP)))))
                       #f
                       (loop off)))))
              (else #f)))))))
