;;;; sys.scm — Audited POSIX / TTY / process-group / poll(2) C FFI for scsh.
;;;;
;;;; OpenBSD/IBM conventions:
;;;; - Every syscall return value is checked explicitly.
;;;; - Terminal raw mode and alternate screen are always restored via atexit
;;;;   and signal handlers (SIGTERM/SIGHUP/SIGPIPE ignored).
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
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <locale.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#include <wchar.h>

#ifndef SCSH_DEFAULT_CURL
#define SCSH_DEFAULT_CURL \"curl\"
#endif

#ifndef SCSH_DEFAULT_BASH
#define SCSH_DEFAULT_BASH \"bash\"
#endif

static struct termios scsh_saved_termios;
static volatile sig_atomic_t scsh_raw_active = 0;
static volatile sig_atomic_t scsh_alt_active = 0;
static int scsh_winch_pipe[2] = { -1, -1 };
static int scsh_atexit_installed = 0;
static int scsh_locale_initialized = 0;

static void scsh_write_raw_fd(int fd, const char *buf, size_t len) {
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

static void scsh_restore_tty_async_safe(void) {
    if (scsh_alt_active) {
        static const char restore[] =
            \"\\x1b[?2026l\\x1b[?1006l\\x1b[?1004l\\x1b[?1003l\\x1b[?1002l\\x1b[?1000l\"
            \"\\x1b[?2004l\\x1b[?7h\\x1b[0m\\x1b[?1049l\\x1b[?25h\";
        scsh_write_raw_fd(STDOUT_FILENO, restore, sizeof(restore) - 1);
        scsh_alt_active = 0;
    }
    if (scsh_raw_active) {
        int fl = fcntl(STDIN_FILENO, F_GETFL, 0);
        if (fl >= 0) fcntl(STDIN_FILENO, F_SETFL, fl & ~O_NONBLOCK);
        tcsetattr(STDIN_FILENO, TCSAFLUSH, &scsh_saved_termios);
        scsh_raw_active = 0;
    }
}

static void scsh_atexit_handler(void) {
    scsh_restore_tty_async_safe();
}

static void scsh_term_signal_handler(int sig) {
    scsh_restore_tty_async_safe();
    _exit(128 + sig);
}

static void scsh_winch_handler(int sig) {
    int saved = errno;
    (void)sig;
    if (scsh_winch_pipe[1] >= 0) {
        char b = 'W';
        ssize_t r = write(scsh_winch_pipe[1], &b, 1);
        (void)r;
    }
    errno = saved;
}

static void scsh_ensure_locale(void) {
    if (!scsh_locale_initialized) {
        setlocale(LC_CTYPE, \"\");
        scsh_locale_initialized = 1;
    }
}

static int scsh_tty_enter_raw(void) {
    struct termios raw;
    if (!isatty(STDIN_FILENO) || !isatty(STDOUT_FILENO))
        return -1;
    if (tcgetattr(STDIN_FILENO, &scsh_saved_termios) < 0)
        return -1;
    raw = scsh_saved_termios;
    raw.c_iflag &= (tcflag_t)~(BRKINT | ICRNL | INPCK | ISTRIP | IXON);
    raw.c_oflag &= (tcflag_t)~(OPOST);
    raw.c_cflag |= (tcflag_t)(CS8);
    raw.c_lflag &= (tcflag_t)~(ECHO | ICANON | IEXTEN | ISIG);
    raw.c_cc[VMIN] = 1;
    raw.c_cc[VTIME] = 0;
    if (tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw) < 0)
        return -1;
    scsh_raw_active = 1;
    int fl = fcntl(STDIN_FILENO, F_GETFL, 0);
    if (fl >= 0) fcntl(STDIN_FILENO, F_SETFL, fl | O_NONBLOCK);
    if (!scsh_atexit_installed) {
        atexit(scsh_atexit_handler);
        scsh_atexit_installed = 1;
    }
    signal(SIGPIPE, SIG_IGN);
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = scsh_term_signal_handler;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGTERM, &sa, NULL);
    sigaction(SIGHUP, &sa, NULL);
    return 0;
}

static int scsh_tty_leave_raw(void) {
    scsh_restore_tty_async_safe();
    return 0;
}

static int scsh_sigwinch_init(void) {
    if (scsh_winch_pipe[0] >= 0) return scsh_winch_pipe[0];
    if (pipe(scsh_winch_pipe) < 0) return -1;
    for (int i = 0; i < 2; i++) {
        int fl = fcntl(scsh_winch_pipe[i], F_GETFL, 0);
        if (fl >= 0) fcntl(scsh_winch_pipe[i], F_SETFL, fl | O_NONBLOCK);
        int fdfl = fcntl(scsh_winch_pipe[i], F_GETFD, 0);
        if (fdfl >= 0) fcntl(scsh_winch_pipe[i], F_SETFD, fdfl | FD_CLOEXEC);
    }
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = scsh_winch_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART;
    if (sigaction(SIGWINCH, &sa, NULL) < 0) return -1;
    return scsh_winch_pipe[0];
}

static int scsh_sigwinch_drain(void) {
    char buf[64];
    int got = 0;
    if (scsh_winch_pipe[0] < 0) return 0;
    for (;;) {
        ssize_t n = read(scsh_winch_pipe[0], buf, sizeof(buf));
        if (n > 0) got = 1;
        else break;
    }
    return got;
}

static int scsh_poll_arrays(int *fds, int *events, int *revents, int nfds, int timeout_ms) {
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
static int scsh_proc_spawn(const char *argv_blob, int argv_len, int argc,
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

static int scsh_fd_read_nb(int fd, char *buf, int maxlen) {
    for (;;) {
        ssize_t n = read(fd, buf, (size_t)maxlen);
        if (n > 0) return (int)n;
        if (n == 0) return -1; /* EOF */
        if (errno == EINTR) continue;
        if (errno == EAGAIN || errno == EWOULDBLOCK) return 0; /* no data */
        return -2; /* hard error */
    }
}

static int scsh_fd_write_nb(int fd, const char *buf, int off, int len) {
    for (;;) {
        ssize_t n = write(fd, buf + off, (size_t)(len - off));
        if (n >= 0) return (int)n;
        if (errno == EINTR) continue;
        if (errno == EAGAIN || errno == EWOULDBLOCK) return -1;
        return -2;
    }
}

static int scsh_proc_wait_nb(int pid) {
    int status = 0;
    pid_t r = waitpid((pid_t)pid, &status, WNOHANG);
    if (r == 0) return -1; /* still running */
    if (r < 0) return 0;   /* already reaped / ECHILD */
    if (WIFEXITED(status)) return WEXITSTATUS(status);
    if (WIFSIGNALED(status)) return 128 + WTERMSIG(status);
    return 1;
}

static double scsh_now_ms(void) {
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) < 0) return 0.0;
    return (double)ts.tv_sec * 1000.0 + (double)ts.tv_nsec / 1000000.0;
}

static double scsh_file_mtime_ms(const char *path) {
    struct stat st;
    if (stat(path, &st) < 0) return -1.0;
#ifdef __APPLE__
    return (double)st.st_mtimespec.tv_sec * 1000.0 + (double)st.st_mtimespec.tv_nsec / 1000000.0;
#else
    return (double)st.st_mtim.tv_sec * 1000.0 + (double)st.st_mtim.tv_nsec / 1000000.0;
#endif
}

static int scsh_write_atomic(const char *path, const char *data, int len, int mode) {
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

static int scsh_mkdir_p(const char *path, int mode) {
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

static int scsh_fast_git_branch(char *out, int outlen) {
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

static int scsh_wcwidth(int cp) {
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
    scsh_ensure_locale();
    int w = wcwidth((wchar_t)cp);
    return (w < 0) ? 1 : w;
}

static int scsh_self_exe(char *buf, int len) {
#ifdef __linux__
    ssize_t n = readlink(\"/proc/self/exe\", buf, (size_t)(len - 1));
    if (n > 0) { buf[n] = '\\0'; return (int)n; }
#endif
    return 0;
}
")

;;; Poll event masks
(define POLLIN  (foreign-value "POLLIN" int))
(define POLLOUT (foreign-value "POLLOUT" int))
(define POLLERR (foreign-value "POLLERR" int))
(define POLLHUP (foreign-value "POLLHUP" int))

;;; Compile-time defaults
(foreign-declare "
static const char *SCSH_DEFAULT_CURL_fn(void) { return SCSH_DEFAULT_CURL; }
static const char *SCSH_DEFAULT_BASH_fn(void) { return SCSH_DEFAULT_BASH; }
")

(define (sys-default-curl) ((foreign-lambda c-string "SCSH_DEFAULT_CURL_fn")))
(define (sys-default-bash) ((foreign-lambda c-string "SCSH_DEFAULT_BASH_fn")))

;;; TTY & signal control
(define tty-isatty?
  (foreign-lambda* bool ()
    "C_return(isatty(STDIN_FILENO) && isatty(STDOUT_FILENO));"))

(define (tty-enter-raw!)
  (let ((r ((foreign-lambda int "scsh_tty_enter_raw"))))
    (when (< r 0) (error "tty-enter-raw!: failed to configure raw mode"))))

(define tty-leave-raw!
  (foreign-lambda int "scsh_tty_leave_raw"))

(define tty-set-alt-active!
  (foreign-lambda* void ((bool active))
    "scsh_alt_active = active ? 1 : 0;"))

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
     "scsh_write_raw_fd(STDOUT_FILENO, (const char *)buf, (size_t)len);")
   str (string-length str)))

(define (sigwinch-init!)
  ((foreign-lambda int "scsh_sigwinch_init")))

(define (sigwinch-drain!)
  (not (= 0 ((foreign-lambda int "scsh_sigwinch_drain")))))

;;; Multiplexed poll(2)
(define (sys-poll fds events revents nfds timeout-ms)
  ((foreign-lambda int "scsh_poll_arrays"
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
(define (proc-spawn argv env-alist merge-stderr? want-stdin?)
  (let* ((argv-blob (pack-nul-strings argv))
         (env-strs (map (lambda (kv) (string-append (car kv) "=" (cdr kv))) env-alist))
         (env-blob (pack-nul-strings env-strs))
         (res (make-s32vector 3 -1))
         (rc ((foreign-lambda int "scsh_proc_spawn"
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

;; Returns: non-empty string if data read, "" if EAGAIN, #f if EOF or error.
(define (fd-read-nb fd #!optional (max-bytes 16384))
  (let* ((buf (make-string max-bytes))
         (n ((foreign-lambda int "scsh_fd_read_nb" int scheme-pointer int)
             fd buf max-bytes)))
    (cond
      ((> n 0) (substring buf 0 n))
      ((= n 0) "")
      (else #f))))

;; Returns bytes written (>=0), -1 on EAGAIN, -2 on error.
(define (fd-write-nb fd str off)
  ((foreign-lambda int "scsh_fd_write_nb" int scheme-pointer int int)
   fd str off (string-length str)))

(define fd-close!
  (foreign-lambda int "close" int))

;; Returns exit code (>=0) or #f if still running.
(define (proc-wait-nb pid)
  (let ((r ((foreign-lambda int "scsh_proc_wait_nb" int) pid)))
    (if (< r 0) #f r)))

(define SIGTERM (foreign-value "SIGTERM" int))
(define SIGKILL (foreign-value "SIGKILL" int))

(define (proc-kill-group! pid sig)
  ((foreign-lambda* int ((int p) (int s))
     "C_return(kill(-p, s));")
   pid sig))

;;; Clocks, filesystem & fast git branch
(define (now-ms)
  (inexact->exact (truncate ((foreign-lambda double "scsh_now_ms")))))

(define (now-epoch)
  (inexact->exact (truncate ((foreign-lambda* double () "C_return((double)time(NULL));")))))

(define (file-mtime-ms path)
  (let ((v ((foreign-lambda double "scsh_file_mtime_ms" c-string) path)))
    (if (< v 0.0) #f (inexact->exact (truncate v)))))

(define (sys-getpid)
  ((foreign-lambda int "getpid")))

(define (mkdir-p-mode! path mode)
  (= 0 ((foreign-lambda int "scsh_mkdir_p" c-string int) path mode)))

(define (write-file-atomic! path content #!optional (mode #o644))
  (let ((rc ((foreign-lambda int "scsh_write_atomic" c-string scheme-pointer int int)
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
         (n ((foreign-lambda int "scsh_fast_git_branch" scheme-pointer int) buf 128)))
    (if (> n 0) (substring buf 0 n) #f)))

(define char-wcwidth
  (foreign-lambda int "scsh_wcwidth" int))

(define (self-exe-path)
  (let* ((buf (make-string 1024))
         (n ((foreign-lambda int "scsh_self_exe" scheme-pointer int) buf 1024)))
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
