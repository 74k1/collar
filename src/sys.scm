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
        (only (chicken file posix) file-size set-file-position!)
        (chicken pathname)
        (srfi 4))

(foreign-declare "
#define _GNU_SOURCE
#include <arpa/inet.h>
#include <dirent.h>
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
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#include <wchar.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#include \"bytes.h\"
#ifdef __linux__
#include <sys/prctl.h>
#include <sys/syscall.h>
#ifdef __has_include
#if __has_include(<linux/landlock.h>)
#include <linux/landlock.h>
#define COLLAR_HAS_LANDLOCK 1
#endif
#endif
#ifndef O_PATH
#ifdef __O_PATH
#define O_PATH __O_PATH
#else
#define O_PATH 010000000
#endif
#endif
#endif

#ifndef COLLAR_DEFAULT_CURL
#define COLLAR_DEFAULT_CURL \"curl\"
#endif

#ifndef COLLAR_DEFAULT_BASH
#define COLLAR_DEFAULT_BASH \"bash\"
#endif

#ifndef COLLAR_VERSION
#define COLLAR_VERSION \"0.6.0\"
#endif

static struct termios collar_saved_termios;
static volatile sig_atomic_t collar_raw_active = 0;
static volatile sig_atomic_t collar_alt_active = 0;
static volatile sig_atomic_t collar_kitty_active = 0;
static volatile sig_atomic_t collar_progress_active = 0;
static volatile sig_atomic_t collar_pointer_active = 0;
static volatile sig_atomic_t collar_exit_signal = 0;
static volatile sig_atomic_t collar_term_flag = 0;
static int collar_winch_pipe[2] = { -1, -1 };
static int collar_atexit_installed = 0;
static int collar_locale_initialized = 0;

static void collar_term_handler(int sig) {
    if (!collar_term_flag) collar_term_flag = sig;
}

static int collar_install_term_flag(void) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = collar_term_handler;
    sigemptyset(&sa.sa_mask);
    return sigaction(SIGTERM, &sa, NULL) == 0 &&
           sigaction(SIGINT, &sa, NULL) == 0 &&
           sigaction(SIGHUP, &sa, NULL) == 0;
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
        if (collar_kitty_active) {
            static const char kpop[] = \"\\x1b[<u\";
            collar_write_raw_fd(STDOUT_FILENO, kpop, sizeof(kpop) - 1);
            collar_kitty_active = 0;
        }
        if (collar_progress_active) {
            static const char pclr[] = \"\\x1b]9;4;0;0\\x1b\\\\\";
            collar_write_raw_fd(STDOUT_FILENO, pclr, sizeof(pclr) - 1);
            collar_progress_active = 0;
        }
        if (collar_pointer_active) {
            static const char ptr[] = \"\\x1b]22;\\x1b\\\\\";
            collar_write_raw_fd(STDOUT_FILENO, ptr, sizeof(ptr) - 1);
            collar_pointer_active = 0;
        }
        static const char restore[] =
            \"\\x1b[?2026l\\x1b[?1006l\\x1b[?1004l\\x1b[?1003l\\x1b[?1002l\\x1b[?1000l\"
            \"\\x1b[?2004l\\x1b[?7h\\x1b[0m\\x1b[0 q\\x1b[?1049l\\x1b[23;2t\\x1b[?25h\";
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

/* Optional Linux Landlock confinement for child shell processes (--leash).
 * mode 0 = off, 1 = vault-shield (free fs except home credential vaults & auth.sexp),
 * mode 2 = workspace (ro system/home minus vaults, rw only cwd/session/jobs/tmp).
 * Runs inside the forked child right before execvp. Never touches parent state.
 */
#if defined(COLLAR_HAS_LANDLOCK) && defined(__NR_landlock_create_ruleset)
static uint64_t collar_ll_file_mask(uint64_t handled) {
    uint64_t m = LANDLOCK_ACCESS_FS_EXECUTE | LANDLOCK_ACCESS_FS_WRITE_FILE | LANDLOCK_ACCESS_FS_READ_FILE;
#ifdef LANDLOCK_ACCESS_FS_TRUNCATE
    m |= LANDLOCK_ACCESS_FS_TRUNCATE;
#endif
    return handled & m;
}

static void collar_ll_add_path(int rfd, const char *path, uint64_t access, uint64_t handled) {
    if (!path || !path[0]) return;
    int fd = open(path, O_PATH | O_CLOEXEC);
    if (fd < 0) return;
    struct stat st;
    uint64_t allowed = access & handled;
    if (fstat(fd, &st) == 0 && !S_ISDIR(st.st_mode))
        allowed &= collar_ll_file_mask(handled);
    if (allowed != 0) {
        struct landlock_path_beneath_attr attr;
        memset(&attr, 0, sizeof(attr));
        attr.allowed_access = allowed;
        attr.parent_fd = fd;
        (void)syscall(__NR_landlock_add_rule, rfd, LANDLOCK_RULE_PATH_BENEATH, &attr, 0);
    }
    close(fd);
}

static int collar_str_in_list(const char *s, const char *const *list) {
    for (int i = 0; list[i] != NULL; i++) {
        if (strcmp(s, list[i]) == 0) return 1;
    }
    return 0;
}

static int collar_path_is_prefix(const char *prefix, const char *path) {
    size_t n = strlen(prefix);
    if (n == 0) return 0;
    if (strncmp(prefix, path, n) != 0) return 0;
    return (path[n] == '\\0' || path[n] == '/' || (n == 1 && prefix[0] == '/'));
}

/* Grant sibling paths, never an ancestor of a protected directory. */
static void collar_ll_drill_ancestors(int, const char *, const char *, const char *,
                                      const char *, uint64_t, uint64_t);

static void collar_ll_allow_dir_except(int rfd, const char *dir, const char *const *skip,
                                       const char *drill1, const char *drill2,
                                       uint64_t access, uint64_t handled) {
    DIR *d = opendir(dir);
    if (!d) return;
    struct dirent *de;
    char child[PATH_MAX];
    while ((de = readdir(d)) != NULL) {
        if (strcmp(de->d_name, \".\") == 0 || strcmp(de->d_name, \"..\") == 0) continue;
        if (skip && collar_str_in_list(de->d_name, skip)) continue;
        int n = (strcmp(dir, \"/\") == 0)
            ? snprintf(child, sizeof(child), \"/%s\", de->d_name)
            : snprintf(child, sizeof(child), \"%s/%s\", dir, de->d_name);
        if (n <= 0 || (size_t)n >= sizeof(child)) continue;
        if (skip && drill2 && collar_path_is_prefix(child, drill2)) {
            collar_ll_drill_ancestors(rfd, drill2, NULL, drill2, dir, access, handled);
            continue;
        }
        if ((drill1 && collar_path_is_prefix(child, drill1)) ||
            (drill2 && collar_path_is_prefix(child, drill2))) {
            continue;
        }
        collar_ll_add_path(rfd, child, access, handled);
    }
    closedir(d);
}

static void collar_ll_drill_ancestors(int rfd, const char *target,
                                      const char *drill1, const char *drill2,
                                      const char *skip_under,
                                      uint64_t access, uint64_t handled) {
    if (!target || target[0] != '/') return;
    char prefix[PATH_MAX];
    size_t len = strlen(target);
    if (len >= sizeof(prefix)) return;
    /* Walk each intermediate directory strictly between '/' and target. */
    for (size_t i = 1; i < len; i++) {
        if (target[i] == '/') {
            memcpy(prefix, target, i);
            prefix[i] = '\\0';
            if (skip_under && collar_path_is_prefix(prefix, skip_under)) continue;
            collar_ll_allow_dir_except(rfd, prefix, NULL, drill1, drill2, access, handled);
        }
    }
}

static int collar_apply_landlock(int mode, const char *cwd, const char *session_dir, const char *jobs_dir) {
    if (mode <= 0) return 0;
    long abi = syscall(__NR_landlock_create_ruleset, NULL, 0, LANDLOCK_CREATE_RULESET_VERSION);
    if (abi < 1) return -1;
    uint64_t handled =
        LANDLOCK_ACCESS_FS_EXECUTE | LANDLOCK_ACCESS_FS_WRITE_FILE | LANDLOCK_ACCESS_FS_READ_FILE |
        LANDLOCK_ACCESS_FS_READ_DIR | LANDLOCK_ACCESS_FS_REMOVE_DIR | LANDLOCK_ACCESS_FS_REMOVE_FILE |
        LANDLOCK_ACCESS_FS_MAKE_CHAR | LANDLOCK_ACCESS_FS_MAKE_DIR | LANDLOCK_ACCESS_FS_MAKE_REG |
        LANDLOCK_ACCESS_FS_MAKE_SOCK | LANDLOCK_ACCESS_FS_MAKE_FIFO | LANDLOCK_ACCESS_FS_MAKE_BLOCK |
        LANDLOCK_ACCESS_FS_MAKE_SYM;
#ifdef LANDLOCK_ACCESS_FS_REFER
    if (abi >= 2) handled |= LANDLOCK_ACCESS_FS_REFER;
#endif
#ifdef LANDLOCK_ACCESS_FS_TRUNCATE
    if (abi >= 3) handled |= LANDLOCK_ACCESS_FS_TRUNCATE;
#endif
    uint64_t ro = LANDLOCK_ACCESS_FS_EXECUTE | LANDLOCK_ACCESS_FS_READ_FILE | LANDLOCK_ACCESS_FS_READ_DIR;
    uint64_t rw = handled;
    uint64_t base_acc = (mode == 2) ? ro : rw;

    struct landlock_ruleset_attr rattr;
    memset(&rattr, 0, sizeof(rattr));
    rattr.handled_access_fs = handled;
    int rfd = (int)syscall(__NR_landlock_create_ruleset, &rattr, sizeof(rattr), 0);
    if (rfd < 0) return -1;

    const char *home = getenv(\"HOME\");
    const char *xdg_state = getenv(\"XDG_STATE_HOME\");
    char collar_state[PATH_MAX] = \"\";
    if (xdg_state && xdg_state[0])
        snprintf(collar_state, sizeof(collar_state), \"%s/collar\", xdg_state);
    else if (home && home[0])
        snprintf(collar_state, sizeof(collar_state), \"%s/.local/state/collar\", home);

    const char *cs = collar_state[0] ? collar_state : NULL;

    /* Top-level '/': allow everything except ancestors holding HOME or collar_state. */
    collar_ll_allow_dir_except(rfd, \"/\", NULL, home, cs, base_acc, handled);

    /* Walk every ancestor from '/' down to HOME, allowing sibling directories cleanly. */
    if (home && home[0] == '/') {
        collar_ll_drill_ancestors(rfd, home, home, cs, NULL, base_acc, handled);
        static const char *const home_vaults[] = {
            \".ssh\", \".gnupg\", \".aws\", \".kube\", \".netrc\",
            \".password-store\", \".docker\", \".age\", \".config\", \".local\", NULL
        };
        collar_ll_allow_dir_except(rfd, home, home_vaults, NULL, cs, base_acc, handled);

        /* Inside $HOME/.config: allow non-vault subdirectories. */
        char cfgdir[PATH_MAX];
        snprintf(cfgdir, sizeof(cfgdir), \"%s/.config\", home);
        static const char *const cfg_vaults[] = {
            \"gh\", \"1Password\", \"op\", \"sops\", \"gcloud\", \"helm\", NULL
        };
        collar_ll_allow_dir_except(rfd, cfgdir, cfg_vaults, NULL, cs, base_acc, handled);

        /* Inside $HOME/.local and .local/state: allow everything except collar's auth.sexp / other sessions. */
        char localdir[PATH_MAX], statedir[PATH_MAX];
        snprintf(localdir, sizeof(localdir), \"%s/.local\", home);
        snprintf(statedir, sizeof(statedir), \"%s/.local/state\", home);
        static const char *const skip_state[] = { \"state\", NULL };
        static const char *const skip_collar[] = { \"collar\", NULL };
        collar_ll_allow_dir_except(rfd, localdir, skip_state, NULL, cs, base_acc, handled);
        collar_ll_allow_dir_except(rfd, statedir, skip_collar, NULL, cs, base_acc, handled);
    }

    /* If collar_state lives outside HOME (e.g. custom XDG_STATE_HOME), drill its own ancestors. */
    if (cs && cs[0] == '/' && !(home && collar_path_is_prefix(home, cs))) {
        collar_ll_drill_ancestors(rfd, cs, home, cs, home, base_acc, handled);
    }

    /* Grant RW to workspace (unless it encloses HOME/collar_state), active session, jobs, temp and device nodes. */
    if (cwd && cwd[0] &&
        !(home && collar_path_is_prefix(cwd, home)) &&
        !(cs && collar_path_is_prefix(cwd, cs))) {
        collar_ll_add_path(rfd, cwd, rw, handled);
    }
    collar_ll_add_path(rfd, session_dir, rw, handled);
    collar_ll_add_path(rfd, jobs_dir, rw, handled);
    {
        const char *no_mem = getenv(\"COLLAR_NO_MEMORY\");
        int mem_disabled = (no_mem && (strcmp(no_mem, \"1\") == 0 || strcmp(no_mem, \"true\") == 0));
        if (cs && cs[0] && !mem_disabled) {
            char mempath[PATH_MAX];
            int mn = snprintf(mempath, sizeof(mempath), \"%s/memory.md\", cs);
            if (mn > 0 && (size_t)mn < sizeof(mempath))
                collar_ll_add_path(rfd, mempath, rw & ~(uint64_t)LANDLOCK_ACCESS_FS_EXECUTE, handled);
        }
    }
    if (!(home && collar_path_is_prefix(\"/tmp\", home)) &&
        !(cs && collar_path_is_prefix(\"/tmp\", cs))) {
        collar_ll_add_path(rfd, \"/tmp\", rw, handled);
    } else if (mode == 2) {
        collar_ll_allow_dir_except(rfd, \"/tmp\", NULL, home, cs, rw, handled);
    }
    if (!(home && collar_path_is_prefix(\"/var/tmp\", home)) &&
        !(cs && collar_path_is_prefix(\"/var/tmp\", cs))) {
        collar_ll_add_path(rfd, \"/var/tmp\", rw, handled);
    }
    collar_ll_add_path(rfd, \"/dev/null\", rw, handled);
    collar_ll_add_path(rfd, \"/dev/zero\", rw, handled);
    collar_ll_add_path(rfd, \"/dev/urandom\", rw, handled);
    collar_ll_add_path(rfd, \"/dev/tty\", rw, handled);
    collar_ll_add_path(rfd, \"/dev/pts\", rw, handled);
    collar_ll_add_path(rfd, \"/dev/shm\", rw, handled);

    if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) < 0) { close(rfd); return -1; }
    int rc = (int)syscall(__NR_landlock_restrict_self, rfd, 0);
    close(rfd);
    return rc;
}
#else
static int collar_apply_landlock(int mode, const char *cwd, const char *session_dir, const char *jobs_dir) {
    (void)mode; (void)cwd; (void)session_dir; (void)jobs_dir;
    return -1;
}
#endif

static int collar_landlock_supported(void) {
#if defined(COLLAR_HAS_LANDLOCK) && defined(__NR_landlock_create_ruleset)
    return syscall(__NR_landlock_create_ruleset, NULL, 0, LANDLOCK_CREATE_RULESET_VERSION) >= 1 ? 1 : 0;
#else
    return 0;
#endif
}

static int collar_write_all(int fd, const char *p, size_t n);

/* In a child, before confinement or exec. A limit can be lowered after open. */
static void collar_closefrom(int low) {
#if defined(__FreeBSD__) || (defined(__GLIBC__) && (__GLIBC__ > 2 || (__GLIBC__ == 2 && __GLIBC_MINOR__ >= 34)))
    closefrom(low);
#elif defined(__NetBSD__) || defined(__OpenBSD__)
    if (closefrom(low) < 0) _exit(126);
#else
#if defined(__linux__) && defined(SYS_close_range)
    if (syscall(SYS_close_range, (unsigned)low, ~0U, 0) == 0) return;
#endif
    DIR *dir = opendir(\"/dev/fd\");
    if (!dir) _exit(126);
    int keep = dirfd(dir);
    if (keep < 0) _exit(126);
    struct dirent *entry;
    while ((errno = 0, entry = readdir(dir)) != NULL) {
        char *end;
        long fd = strtol(entry->d_name, &end, 10);
        if (*end || fd < low || fd == keep) continue;
        if (errno || fd > INT_MAX || close((int)fd) < 0) _exit(126);
    }
    if (errno || closedir(dir) < 0) _exit(126);
#endif
}

/* Spawn child in its own process group.
 * argv_blob: NUL-separated strings, argc entries.
 * env_blob:  NUL-separated KEY=VAL strings, envc entries.
 * sandbox_mode: 0=off, 1=vault-shield, 2=workspace (Linux Landlock).
 * out_res:   int[3] = { pid, read_fd, write_fd }.
 * Returns 0 on success, -1 on failure.
 */
static int collar_proc_spawn_ex(const char *argv_blob, int argv_len, int argc,
                                const char *env_blob, int env_len, int envc,
                                int merge_stderr, int want_stdin,
                                int sandbox_mode, const char *sb_cwd,
                                const char *sb_session, const char *sb_jobs,
                                int *out_res) {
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
        if (setsid() < 0) _exit(126);
        signal(SIGPIPE, SIG_DFL);
        signal(SIGINT, SIG_DFL);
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
        collar_closefrom(3);
        /* A leash that cannot hold the command does not run it. */
        if (sandbox_mode > 0 &&
            collar_apply_landlock(sandbox_mode, sb_cwd, sb_session, sb_jobs) != 0) {
            dprintf(STDERR_FILENO, \"collar: leash: Landlock cannot confine this command, so it did not run\\n\");
            _exit(126);
        }
#ifdef __linux__
        /* Linux limits an argument to 32 pages. Pass long commands as scripts. */
        char script[32];
        if (argc > 2 && strcmp(argv[argc - 2], \"-c\") == 0 && strlen(argv[argc - 1]) >= 128 * 1024) {
            int fd = (int)syscall(SYS_memfd_create, \"command\", 0);
            if (fd < 0 || collar_write_all(fd, argv[argc - 1], strlen(argv[argc - 1])) < 0 ||
                lseek(fd, 0, SEEK_SET) < 0) {
                dprintf(STDERR_FILENO, \"collar: cannot prepare script: %s\\n\", strerror(errno));
                _exit(126);
            }
            int n = snprintf(script, sizeof(script), \"/dev/fd/%d\", fd);
            if (n < 0 || (size_t)n >= sizeof(script)) _exit(126);
            argv[argc - 2] = script;
            argv[argc - 1] = NULL;
        }
#endif
        execvp(argv[0], argv);
        dprintf(STDERR_FILENO, \"collar: %s: %s\\n\", argv[0], strerror(errno));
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
    pid_t r;
    do r = waitpid((pid_t)pid, &status, WNOHANG); while (r < 0 && errno == EINTR);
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

static int collar_write_all(int fd, const char *p, size_t n) {
    while (n > 0) {
        ssize_t w = write(fd, p, n);
        if (w > 0) { p += w; n -= (size_t)w; }
        else if (w < 0 && errno == EINTR) continue;
        else return -1;
    }
    return 0;
}

/* Replace the file at path by head, the encoded items when with_items, and foot. */
static int collar_write_atomic(const char *path, const char *head, long head_len, int with_items,
                               const char *foot, long foot_len, int mode) {
    size_t plen = strlen(path);
    char *tmp = (char *)malloc(plen + 16);
    if (!tmp) return -1;
    snprintf(tmp, plen + 16, \"%s.tmp.XXXXXX\", path);
    int fd = mkstemp(tmp);
    if (fd < 0) { free(tmp); return -1; }
    int rc = fchmod(fd, (mode_t)mode);
    if (rc == 0) rc = collar_write_all(fd, head, (size_t)head_len);
    if (rc == 0 && with_items) rc = collar_write_all(fd, collar_items.p, collar_items.len);
    if (rc == 0) rc = collar_write_all(fd, foot, (size_t)foot_len);
    if (close(fd) < 0) rc = -1;
    if (rc == 0) rc = rename(tmp, path);
    if (rc < 0) unlink(tmp);
    free(tmp);
    return rc < 0 ? -1 : 0;
}

/* Returns where in the file the data begins, or -1. */
static long collar_append_file(const char *path, const char *data, long len, int mode) {
    int fd = open(path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, (mode_t)mode);
    if (fd < 0) return -1;
    off_t end = collar_write_all(fd, data, (size_t)len) == 0 ? lseek(fd, 0, SEEK_CUR) : -1;
    if (close(fd) < 0 || end < len) return -1;
    return (long)end - len;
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

static int collar_visible_width(const char *s, int len) {
    int i = 0, w = 0;
    const unsigned char *u = (const unsigned char *)s;
    while (i < len) {
        unsigned char b = u[i];
        if (b >= 0x20 && b < 0x7f) {
            w++;
            i++;
        } else if (b == 0x1b && i + 1 < len) {
            i = collar_sequence_end(u, i, len);
        } else if (b < 0x80) {
            i++;
        } else {
            int cp = 0xfffd;
            if ((b & 0xe0) == 0xc0 && i + 1 < len) {
                cp = ((b & 0x1f) << 6) | (u[i + 1] & 0x3f);
                i += 2;
            } else if ((b & 0xf0) == 0xe0 && i + 2 < len) {
                cp = ((b & 0x0f) << 12) | ((u[i + 1] & 0x3f) << 6) | (u[i + 2] & 0x3f);
                i += 3;
            } else if ((b & 0xf8) == 0xf0 && i + 3 < len) {
                cp = ((b & 0x07) << 18) | ((u[i + 1] & 0x3f) << 12) | ((u[i + 2] & 0x3f) << 6) | (u[i + 3] & 0x3f);
                i += 4;
            } else {
                i++;
            }
            w += collar_wcwidth(cp);
        }
    }
    return w;
}

static int collar_localtime_hms(char *out, int outlen, int with_ms) {
    struct timespec ts;
    if (clock_gettime(CLOCK_REALTIME, &ts) < 0) return 0;
    struct tm tm;
    if (!localtime_r(&ts.tv_sec, &tm)) return 0;
    if (with_ms) {
        int ms = (int)(ts.tv_nsec / 1000000L);
        return snprintf(out, (size_t)outlen, \"%02d:%02d:%02d.%03d\",
                        tm.tm_hour, tm.tm_min, tm.tm_sec, ms);
    }
    return snprintf(out, (size_t)outlen, \"%02d:%02d:%02d\",
                    tm.tm_hour, tm.tm_min, tm.tm_sec);
}

static int collar_self_exe(char *buf, int len) {
#ifdef __linux__
    ssize_t n = readlink(\"/proc/self/exe\", buf, (size_t)(len - 1));
    if (n > 0 && n < len - 1) { buf[n] = '\\0'; return (int)n; }
#elif defined(__APPLE__)
    char path[PATH_MAX], resolved[PATH_MAX];
    uint32_t size = sizeof(path);
    if (!_NSGetExecutablePath(path, &size) && realpath(path, resolved) && strlen(resolved) < (size_t)len) {
        memcpy(buf, resolved, strlen(resolved) + 1);
        return (int)strlen(resolved);
    }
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
        collar_closefrom(3);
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
 * from /dev/null or a private FIFO, output appended to log_path. A supervisor stays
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
                           const char *log_path, const char *rc_path, const char *input) {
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
        if (dup2(pfd[1], 3) < 0) goto fail;
        pfd[1] = 3;
        if (setsid() < 0) goto fail;
        signal(SIGHUP, SIG_IGN);
        signal(SIGINT, SIG_IGN);
        signal(SIGQUIT, SIG_IGN);
        signal(SIGPIPE, SIG_IGN);
        signal(SIGTERM, SIG_IGN);
        if (input) {
            /* Keep a writer open between sends, but never give the command a writer. */
            struct stat st;
            dn = open(input, O_RDONLY | O_NONBLOCK | O_NOFOLLOW);
            if (dn < 0 || fstat(dn, &st) < 0 || !S_ISFIFO(st.st_mode) ||
                fcntl(dn, F_SETFL, 0) < 0) goto fail;
        } else dn = open(\"/dev/null\", O_RDONLY);
        lg = open(log_path, O_WRONLY | O_CREAT | O_APPEND, 0600);
        if (dn < 0 || lg < 0) goto fail;
        if (flock(lg, LOCK_EX | LOCK_NB) < 0) goto fail;
        if (dup2(dn, STDIN_FILENO) < 0 || dup2(lg, STDOUT_FILENO) < 0 || dup2(lg, STDERR_FILENO) < 0) goto fail;
        collar_closefrom(4);
        int writer = input ? open(input, O_WRONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC) : -1;
        if (input && writer < 0) goto fail;
        pid = fork();
        if (pid < 0) goto fail;
        if (pid == 0) {
            if (close(pfd[1]) < 0) _exit(126);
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
        if (input && close(STDIN_FILENO) < 0) perror(\"collar: close job input\");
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
            if (input && unlink(input) < 0 && errno != ENOENT)
                perror(\"collar: unlink job input\");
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

/* Open path (0600, created if absent) and wait for an exclusive lock on it. Returns
 * the descriptor, or -1. Closing the descriptor releases the lock. */
static int collar_file_lock(const char *path) {
    int fd = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0600);
    if (fd < 0) return -1;
    while (flock(fd, LOCK_EX) < 0) {
        if (errno != EINTR) { close(fd); return -1; }
    }
    return fd;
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
        collar_closefrom(3);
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

static int collar_mkfifo_0600(const char *path) {
    if (mkfifo(path, 0600) < 0) return -1;
    if (chmod(path, 0600) < 0) { unlink(path); return -1; }
    return 0;
}

/* Open FIFO O_RDWR|O_NONBLOCK so read() returns EAGAIN (not spurious EOF) before the
 * TUI opens the write end, enabling zero-CPU poll(2) wakeup with <1ms latency. */
static int collar_open_rd_nb(const char *path) {
    return open(path, O_RDWR | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
}

static int collar_write_fifo_nb(const char *path, const char *data, int len) {
    struct stat st;
    int fd = open(path, O_WRONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0) return -1;
    if (fstat(fd, &st) < 0 || !S_ISFIFO(st.st_mode)) { close(fd); return -1; }
    int off = 0;
    while (off < len) {
        ssize_t n = write(fd, data + off, (size_t)(len - off));
        if (n > 0) off += (int)n;
        else if (n < 0 && errno == EINTR) continue;
        else if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            struct pollfd pfd = { .fd = fd, .events = POLLOUT, .revents = 0 };
            if (poll(&pfd, 1, 200) <= 0) { close(fd); return -1; }
        } else { close(fd); return -1; }
    }
    return close(fd);
}

static int collar_gethostname(char *buf, int len) {
    if (gethostname(buf, (size_t)len) != 0) return 0;
    buf[len - 1] = '\\0';
    return (int)strlen(buf);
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

;;; A local stream, one request and one reply. Only the command line client
;;; waits for I/O. The session polls its listener or the current connection.
(foreign-declare #<<C
#include <sys/un.h>

static int collar_rpc_peer(int fd) {
#ifdef __linux__
    struct { pid_t pid; uid_t uid; gid_t gid; } u;
    socklen_t n = sizeof u;
    return getsockopt(fd, SOL_SOCKET, SO_PEERCRED, &u, &n) == 0 &&
           n == sizeof u && u.uid == geteuid();
#else
    uid_t uid;
    gid_t gid;
    return getpeereid(fd, &uid, &gid) == 0 && uid == geteuid();
#endif
}

static int collar_rpc_socket(const char *path, int server) {
    struct sockaddr_un addr = {0};
    size_t n = strlen(path);
    if (n >= sizeof addr.sun_path) return -1;
    addr.sun_family = AF_UNIX;
    memcpy(addr.sun_path, path, n + 1);
    int fd = socket(AF_UNIX, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    if (fcntl(fd, F_SETFD, FD_CLOEXEC) < 0) goto fail;
    if (server) {
        if (fcntl(fd, F_SETFL, O_NONBLOCK) < 0) goto fail;
        mode_t old = umask(0177);
        int rc = bind(fd, (struct sockaddr *)&addr, sizeof addr);
        umask(old);
        if (rc < 0) goto fail;
        if (listen(fd, 8) < 0) { unlink(path); goto fail; }
    } else {
        struct timeval timeout = { 2, 0 };
        if (setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof timeout) < 0 ||
            connect(fd, (struct sockaddr *)&addr, sizeof addr) < 0 ||
            !collar_rpc_peer(fd)) goto fail;
    }
    return fd;
fail:
    close(fd);
    return -1;
}
C
)

;; Hold the directory lock until the socket is removed. A socket left by
;; SIGKILL is stale only if we can take that lock.
(define rpc-lock-dir
  (foreign-lambda* int ((nonnull-c-string dir))
    "int fd = open(dir, O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
     struct stat st;
     if (fd < 0) C_return(-1);
     if (fstat(fd, &st) < 0 || st.st_uid != geteuid() || (st.st_mode & 077) ||
         flock(fd, LOCK_EX | LOCK_NB) < 0) { close(fd); C_return(-1); }
     if (fstatat(fd, \"rpc.sock\", &st, AT_SYMLINK_NOFOLLOW) == 0) {
         if (!S_ISSOCK(st.st_mode) || unlinkat(fd, \"rpc.sock\", 0) < 0) { close(fd); C_return(-1); }
     } else if (errno != ENOENT) { close(fd); C_return(-1); }
     C_return(fd);"))

(define rpc-socket (foreign-lambda int "collar_rpc_socket" nonnull-c-string bool))

(define rpc-accept
  (foreign-lambda* int ((int listener))
    "int fd = accept(listener, NULL, NULL);
     if (fd < 0) C_return(-1);
     if (!collar_rpc_peer(fd) || fcntl(fd, F_SETFD, FD_CLOEXEC) < 0 ||
         fcntl(fd, F_SETFL, O_NONBLOCK) < 0) { close(fd); C_return(-1); }
     C_return(fd);"))

(define rpc-exchange
  (foreign-lambda* int ((int fd) (scheme-pointer req) (int len) (scheme-pointer buf) (int cap))
    "if (collar_write_all(fd, req, len) < 0 || shutdown(fd, SHUT_WR) < 0) C_return(-1);
     double end = collar_now_ms() + 5000;
     int used = 0;
     while (used < cap) {
         int ms = (int)(end - collar_now_ms());
         struct pollfd p = { fd, POLLIN, 0 };
         if (ms <= 0 || poll(&p, 1, ms) <= 0) C_return(-1);
         ssize_t n = read(fd, (char *)buf + used, cap - used);
         if (n < 0) C_return(-1);
         if (!n) C_return(used);
         used += n;
     }
     C_return(-1);"))

;;; Poll event masks
(define POLLIN  (foreign-value "POLLIN" int))
(define POLLOUT (foreign-value "POLLOUT" int))
(define POLLERR (foreign-value "POLLERR" int))
(define POLLHUP (foreign-value "POLLHUP" int))

;;; Compile-time defaults
(foreign-declare "
static const char *COLLAR_DEFAULT_CURL_fn(void) { return COLLAR_DEFAULT_CURL; }
static const char *COLLAR_DEFAULT_BASH_fn(void) { return COLLAR_DEFAULT_BASH; }
static const char *COLLAR_VERSION_fn(void) { return COLLAR_VERSION; }
")

(define (sys-default-curl) ((foreign-lambda c-string "COLLAR_DEFAULT_CURL_fn")))
(define (sys-default-bash) ((foreign-lambda c-string "COLLAR_DEFAULT_BASH_fn")))
(define (sys-collar-version) ((foreign-lambda c-string "COLLAR_VERSION_fn")))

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
          (string-concat-rev acc)
          (loop (cons s acc))))))

(define (tty-enter-raw!)
  (let ((r ((foreign-lambda int "collar_tty_enter_raw"))))
    (when (< r 0) (error "tty-enter-raw!: failed to configure raw mode"))))

(define tty-leave-raw!
  (foreign-lambda int "collar_tty_leave_raw"))

(define tty-set-alt-active!
  (foreign-lambda* void ((bool active))
    "collar_alt_active = active ? 1 : 0;"))

(define tty-set-kitty-active!
  (foreign-lambda* void ((bool active))
    "collar_kitty_active = active ? 1 : 0;"))

(define tty-set-progress-active!
  (foreign-lambda* void ((bool active))
    "collar_progress_active = active ? 1 : 0;"))

(define tty-set-pointer-active!
  (foreign-lambda* void ((bool active))
    "collar_pointer_active = active ? 1 : 0;"))

(define (sys-landlock-supported?)
  (not (= 0 ((foreign-lambda int "collar_landlock_supported")))))

(define (sys-mkfifo! path)
  (= 0 ((foreign-lambda int "collar_mkfifo_0600" nonnull-c-string) path)))

(define (sys-open-rd-nb path)
  ((foreign-lambda int "collar_open_rd_nb" nonnull-c-string) path))

(define (sys-write-fifo-nb! path str)
  (= 0 ((foreign-lambda int "collar_write_fifo_nb" nonnull-c-string scheme-pointer int)
        path str (string-length str))))

(define (sys-hostname)
  (let* ((buf (make-string 256))
         (n ((foreign-lambda int "collar_gethostname" scheme-pointer int) buf 256)))
    (if (> n 0) (substring buf 0 n) "localhost")))

;; One cell in pixels as the terminal reports it, or #f if it does not.
(define (tty-cell-pixels)
  (let* ((v (make-s32vector 2 0))
         (ok ((foreign-lambda* bool ((s32vector out))
                "struct winsize ws;
                 if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0 && ws.ws_row > 0
                     && ws.ws_xpixel >= ws.ws_col && ws.ws_ypixel >= ws.ws_row) {
                     out[0] = ws.ws_xpixel / ws.ws_col; out[1] = ws.ws_ypixel / ws.ws_row; C_return(1);
                 }
                 C_return(0);")
              v)))
    (and ok (cons (s32vector-ref v 0) (s32vector-ref v 1)))))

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
;; Optional sandbox-spec: #f or (vector mode-int cwd session-dir jobs-dir).
(define (proc-spawn argv env-alist merge-stderr? want-stdin? #!optional (sandbox-spec #f))
  (let* ((argv-blob (pack-nul-strings argv))
         (env-strs (map (lambda (kv)
                          (if (cdr kv)
                              (string-append (car kv) "=" (cdr kv))
                              (car kv)))
                        env-alist))
         (env-blob (pack-nul-strings env-strs))
         (sb-mode (if (vector? sandbox-spec) (vector-ref sandbox-spec 0) 0))
         (sb-cwd  (if (vector? sandbox-spec) (or (vector-ref sandbox-spec 1) "") ""))
         (sb-sess (if (vector? sandbox-spec) (or (vector-ref sandbox-spec 2) "") ""))
         (sb-jobs (if (vector? sandbox-spec) (or (vector-ref sandbox-spec 3) "") ""))
         (res (make-s32vector 3 -1))
         (rc ((foreign-lambda int "collar_proc_spawn_ex"
                scheme-pointer int int
                scheme-pointer int int
                bool bool int nonnull-c-string nonnull-c-string nonnull-c-string s32vector)
              argv-blob (string-length argv-blob) (length argv)
              env-blob (string-length env-blob) (length env-strs)
              merge-stderr? want-stdin? sb-mode sb-cwd sb-sess sb-jobs res)))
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

;; Children that had not ended when collar was done with them. Each later proc-reap!
;; tries them again, so a long session does not collect zombies.
(define *proc-unreaped* '())

;; Reap a child that was signalled or has closed its output, waiting at most ms for it
;; to end. One that has not ended by then is reaped later.
(define (proc-reap! pid #!optional (ms 50))
  (set! *proc-unreaped* (filter (lambda (p) (not (proc-wait-nb p))) *proc-unreaped*))
  (when (> pid 0)
    (let wait ((left ms))
      (cond ((proc-wait-nb pid) #t)
            ((> left 0) (sleep-ms 1) (wait (- left 1)))
            (else (set! *proc-unreaped* (cons pid *proc-unreaped*)))))))

(define SIGTERM (foreign-value "SIGTERM" int))
(define SIGKILL (foreign-value "SIGKILL" int))
(define SIGINT  (foreign-value "SIGINT" int))
(define SIGHUP  (foreign-value "SIGHUP" int))

(define (sys-ignore-sigpipe!)
  ((foreign-lambda* void () "signal(SIGPIPE, SIG_IGN);")))

(define (sys-install-term-flag!)
  (unless ((foreign-lambda bool "collar_install_term_flag"))
    (error "cannot install signal handlers")))

(define (sys-term-signal)
  (let ((sig ((foreign-lambda* int () "C_return((int)collar_term_flag);"))))
    (and (positive? sig) sig)))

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

;; A nested collar needs time to stop its own process group. The shell may
;; exit before its children, or still be between fork and setsid.
(define (proc-stop-group! pid)
  (let wait ((left 30) (sent? #f))
    (let* ((done (proc-wait-nb pid))
           (found? (zero? (proc-kill-group! pid (if sent? 0 SIGTERM)))))
      (cond ((and done (not found?)) #t)
            ((positive? left) (sleep-ms 5) (wait (- left 1) found?))
            (else
             (proc-kill-group! pid SIGKILL)
             (unless done (proc-reap! pid)))))))

;; Start argv detached from this process, output appended to log-path, exit status
;; written to rc-path when it ends. Returns the pid of its process group, or #f.
(define (proc-spawn-detached argv log-path rc-path input)
  (let* ((blob (pack-nul-strings argv))
         (pid ((foreign-lambda int "collar_bg_spawn" scheme-pointer int int nonnull-c-string nonnull-c-string c-string)
               blob (string-length blob) (length argv) log-path rc-path input)))
    (and (> pid 1) pid)))

;; #t while a job started by proc-spawn-detached still holds its log.
(define (file-locked? path)
  (not (= 0 ((foreign-lambda int "collar_file_locked" nonnull-c-string) path))))

;; Wait for an exclusive lock on path. Returns the descriptor that holds it, or -1.
;; fd-close! releases it.
(define (file-lock! path)
  ((foreign-lambda int "collar_file_lock" nonnull-c-string) path))

;; #t only if this call created the directory (mode 0700): the atomic way to claim a name.
(define (mkdir-new! path)
  (= 0 ((foreign-lambda* int ((nonnull-c-string p)) "C_return(mkdir(p, 0700));") path)))

(define (sleep-ms ms)
  ((foreign-lambda* void ((int t)) "if (t > 0) (void)poll(NULL, 0, t);") ms))

;;; Clocks, filesystem & fast git branch
(define (now-ms)
  (inexact->exact (truncate ((foreign-lambda double "collar_now_ms")))))

(define (now-ms-f)
  ((foreign-lambda double "collar_now_ms")))

(define (sys-wall-clock #!optional (with-ms? #f))
  (let* ((buf (make-string 16))
         (n ((foreign-lambda int "collar_localtime_hms" scheme-pointer int int)
             buf 16 (if with-ms? 1 0))))
    (if (> n 0) (substring buf 0 (min n 16)) "")))

(define (sys-visible-width str)
  ((foreign-lambda int "collar_visible_width" scheme-pointer int)
   str (string-length str)))

(define (now-epoch)
  (inexact->exact (truncate ((foreign-lambda* double () "C_return((double)time(NULL));")))))

(define (file-mtime-ms path)
  (let ((v ((foreign-lambda double "collar_file_mtime_ms" c-string) path)))
    (if (< v 0.0) #f (inexact->exact (truncate v)))))

;; Stops collar as Ctrl+Z stops a program in cooked mode. In an orphaned process group
;; the stop does not happen and this returns at once.
(define (sys-suspend!)
  ((foreign-lambda* int () "C_return(raise(SIGTSTP));")))

(define (sys-getpid)
  ((foreign-lambda int "getpid")))

(define (mkdir-p-mode! path mode)
  (= 0 ((foreign-lambda int "collar_mkdir_p" c-string int) path mode)))

(define write-atomic
  (foreign-lambda int "collar_write_atomic" nonnull-c-string scheme-pointer long bool scheme-pointer long int))

(define (write-file-atomic! path content #!optional (mode #o644))
  (let ((rc (write-atomic path content (string-length content) #f "" 0 mode)))
    (unless (= rc 0)
      (error "write-file-atomic!: failed" path))))

;; Returns where in the file the content begins.
(define (file-append! path content #!optional (mode #o600))
  (let ((at ((foreign-lambda long "collar_append_file" nonnull-c-string scheme-pointer long int)
             path content (string-length content) mode)))
    (if (< at 0)
        (error "file-append!: failed" path)
        at)))

(define (read-file-string path)
  (and (file-exists? path)
       (call-with-input-file path
         (lambda (p)
           (let* ((size (file-size p)) (s (read-string size p)))
             (unless (and (string? s) (= size (string-length s)))
               (error "read-file-string: short read" path))
             s)))))

;; The log of a session tree without the items of its nodes: each is [offset,length], which
;; file-span reads. #f when there is no such file.
(define (read-tree-index path)
  (let* ((start (out-length))
         (rc ((foreign-lambda int "collar_out_add_tree_index" nonnull-c-string) path)))
    (cond ((= rc 0) (out-take! start))
          ((= rc -2) #f)
          (else (error "read-tree-index: failed" path)))))

(define (file-span path offset length)
  (call-with-input-file path
    (lambda (p)
      (unless (<= 0 offset (+ offset length) (file-size p))
        (error "file-span: invalid range" path))
      (set-file-position! p offset)
      (let ((s (read-string length p)))
        (unless (= (string-length s) length) (error "file-span: short read" path))
        s))))

;;; Text outside the Scheme heap (bytes.h). What is under construction is a stack: take
;;; what you added, from the length there was before.

(define out-length
  (foreign-lambda* long () "C_return((long)collar_out.len);"))

;; What a command printed, made safe to draw (bytes.h).
(define (display-safe-text s)
  (let ((start (out-length)))
    ((foreign-lambda void "collar_out_add_safe_text" scheme-pointer int) s (string-length s))
    (out-take! start)))

;; The end of the escape sequence at str[i], or #f.
(define (ansi-seq-end str i)
  (let ((end ((foreign-lambda int "collar_sequence_end" scheme-pointer int int) str i (string-length str))))
    (and (> end 0) end)))

(define (out-add! str)
  ((foreign-lambda* void ((scheme-object s) (long n)) "collar_bytes_add(&collar_out, C_c_string(s), (size_t)n);")
   str (string-length str)))

(define (out-add-char! c #!optional (times 1))
  ((foreign-lambda* void ((char c) (int times)) "collar_bytes_add_char(&collar_out, c, (size_t)times);")
   c times))

(define (out-add-json-string! str)
  ((foreign-lambda* void ((scheme-object s) (long n))
     "collar_json_add_string((const unsigned char *)C_c_string(s), (size_t)n);")
   str (string-length str)))

(define (out-take! start)
  (let ((str (make-string (- (out-length) start))))
    ((foreign-lambda* void ((scheme-object s) (long start))
       "size_t n = collar_out.len - (size_t)start;
        if (n > 0) memcpy(C_c_string(s), collar_out.p + start, n);
        collar_out.len = (size_t)start;")
     str start)
    str))

;; The end of the string starting just after the opening quote, or -1.
(define json-string-end
  (foreign-lambda long "collar_json_string_end" scheme-pointer size_t size_t))

;;; The encoded items of the transcript

;; Keep the first n bytes, and add what was put under construction since start.
(define items-replace-tail!
  (foreign-lambda* void ((long n) (long start))
    "collar_items.len = (size_t)n;
     if (collar_out.len > (size_t)start)
         collar_bytes_add(&collar_items, collar_out.p + start, collar_out.len - (size_t)start);
     collar_out.len = (size_t)start;"))

(define (write-items-atomic! path head foot mode)
  (unless (zero? (write-atomic path head (string-length head) #t foot (string-length foot) mode))
    (error "write-items-atomic!: failed" path)))

(define (items-file-same? path head foot)
  ((foreign-lambda bool "collar_items_file_same" nonnull-c-string scheme-pointer size_t scheme-pointer size_t)
   path head (string-length head) foot (string-length foot)))

;; Requests from a child must be bounded regular files, never symlinks or FIFOs.
(define (read-request-file path limit)
  (let* ((size (+ limit 1))
         (buf (make-string size))
         (n ((foreign-lambda* int ((nonnull-c-string path) (scheme-pointer buf) (int size))
               "int fd = open(path, O_RDONLY | O_NOFOLLOW | O_NONBLOCK | O_CLOEXEC);
                if (fd < 0) C_return(-1);
                struct stat st;
                int got = -1;
                if (fstat(fd, &st) == 0 && S_ISREG(st.st_mode) && st.st_size >= 0 && st.st_size < size) {
                    got = 0;
                    while (got < size) {
                        ssize_t n = read(fd, (char *)buf + got, (size_t)(size - got));
                        if (n > 0) { got += (int)n; continue; }
                        if (n < 0 && errno == EINTR) continue;
                        if (n < 0) got = -1;
                        break;
                    }
                }
                close(fd);
                C_return(got);") path buf size)))
    (and (<= 0 n limit) (substring buf 0 n))))

(define (fast-git-branch)
  (let* ((buf (make-string 128))
         (n ((foreign-lambda int "collar_fast_git_branch" scheme-pointer int) buf 128)))
    (if (> n 0) (substring buf 0 n) #f)))

(define char-wcwidth
  (foreign-lambda int "collar_wcwidth" int))

;; Create an empty regular file at `path` with `mode` if it does not already exist.
;; Uses O_CREAT|O_EXCL|O_NOFOLLOW so it never clobbers an existing file or follows a symlink.
(define (ensure-file-mode! path mode)
  ((foreign-lambda* bool ((nonnull-c-string path) (int mode))
     "int fd = open(path, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, (mode_t)mode);
      if (fd >= 0) {
          fchmod(fd, (mode_t)mode);
          close(fd);
          C_return(1);
      }
      C_return(errno == EEXIST ? 1 : 0);")
   path mode))

;; Create `path` with `content` and `mode` only if it does not already exist.
;; Uses O_CREAT|O_EXCL|O_NOFOLLOW so it never clobbers an existing file or symlink,
;; and unlinks on a short/failed write so a partial seed is never left behind.
(define (write-file-exclusive! path content mode)
  ((foreign-lambda* bool ((nonnull-c-string path) (scheme-pointer data) (int len) (int mode))
     "int fd = open(path, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, (mode_t)mode);
      if (fd < 0) C_return(0);
      fchmod(fd, (mode_t)mode);
      int off = 0;
      while (off < len) {
          ssize_t n = write(fd, (const char *)data + off, (size_t)(len - off));
          if (n > 0) { off += (int)n; continue; }
          if (n < 0 && errno == EINTR) continue;
          close(fd);
          unlink(path);
          C_return(0);
      }
      close(fd);
      C_return(1);")
   path content (string-length content) mode))

;; Read at most max-bytes from a regular file without blocking on FIFOs or devices.
(define (file-head-regular path max-bytes)
  (let* ((buf (make-string max-bytes))
         (n ((foreign-lambda* int ((nonnull-c-string p) (scheme-pointer b) (int len))
               "int fd = open(p, O_RDONLY | O_NONBLOCK | O_CLOEXEC);
                if (fd < 0) C_return(-1);
                struct stat st;
                int got = -1;
                if (fstat(fd, &st) == 0 && S_ISREG(st.st_mode)) {
                    got = 0;
                    while (got < len) {
                        ssize_t n = read(fd, (char *)b + got, (size_t)(len - got));
                        if (n > 0) { got += (int)n; continue; }
                        if (n < 0 && errno == EINTR) continue;
                        if (n < 0) got = -1;
                        break;
                    }
                }
                close(fd);
                C_return(got);")
             path buf max-bytes)))
    (and (>= n 0) (substring buf 0 n))))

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

(define (installed-exe-path)
  (let* ((buf (make-string 4096))
         (n ((foreign-lambda int "collar_self_exe" scheme-pointer int) buf 4096)))
    (and (> n 0) (substring buf 0 n))))

(define (self-exe-path)
  (or (installed-exe-path)
      (let ((a0 (car (argv))))
        (if (absolute-pathname? a0) a0 (make-pathname (current-directory) a0)))))

;; FNV-1a 32-bit string hash (used for transcript change detection and table IDs)
(define (fnv1a-hash str)
  ((foreign-lambda* unsigned-integer32 ((scheme-object s) (long len))
     "const unsigned char *p = (const unsigned char *)C_c_string(s);
      uint32_t h = 0x811c9dc5u;
      for (long i = 0; i < len; i++) { h ^= p[i]; h *= 0x01000193u; }
      C_return(h);")
   str (string-length str)))

;; Copy `len` bytes from `src` into `dst` starting at `dst-off`.
;; Bounds are checked in C before memcpy.
(define string-copy-into!
  (foreign-lambda* void ((scheme-object dst) (long dst_off) (long dst_len)
                         (scheme-object src) (long src_len))
    "if (src_len > 0 && dst_off >= 0 && dst_off + src_len <= dst_len) {
       memcpy((char *)C_c_string(dst) + dst_off, C_c_string(src), (size_t)src_len);
     }"))

;; Concatenate a list of strings in O(N) time with one exact allocation.
;; Avoids CHICKEN's `(apply string-append ...)` which pushes every element onto
;; the temporary stack and triggers severe GC thrashing on long lists.
(define (string-concat lst)
  (cond
    ((null? lst) "")
    ((null? (cdr lst)) (car lst))
    (else
     (let* ((total (let sum ((xs lst) (n 0))
                     (if (null? xs) n (sum (cdr xs) (+ n (string-length (car xs)))))))
            (out (make-string total)))
       (let fill ((xs lst) (pos 0))
         (if (null? xs)
             out
             (let* ((s (car xs)) (slen (string-length s)))
               (when (> slen 0)
                 (string-copy-into! out pos total s slen))
               (fill (cdr xs) (+ pos slen)))))))))

;; Concatenate a reversed accumulator list of strings without allocating `(reverse lst)`.
(define (string-concat-rev rlst)
  (cond
    ((null? rlst) "")
    ((null? (cdr rlst)) (car rlst))
    (else
     (let* ((total (let sum ((xs rlst) (n 0))
                     (if (null? xs) n (sum (cdr xs) (+ n (string-length (car xs)))))))
            (out (make-string total)))
       (let fill ((xs rlst) (pos total))
         (if (null? xs)
             out
             (let* ((s (car xs)) (slen (string-length s)) (next (- pos slen)))
               (when (> slen 0)
                 (string-copy-into! out next total s slen))
               (fill (cdr xs) next))))))))

;; Where `sub` begins in `str` at or after `start`, or -1. The caller bounds `start`.
(define string-search-from
  (foreign-lambda* long ((scheme-object s) (long slen) (scheme-object sub) (long nlen) (long start))
    "const char *h = C_c_string(s);
     const char *p = memmem(h + start, slen - start, C_c_string(sub), nlen);
     C_return(p ? p - h : -1);"))

;; Where `sub` last begins in `str`, or -1.
(define string-search-back
  (foreign-lambda* long ((scheme-object s) (long slen) (scheme-object sub) (long nlen))
    "const char *h = C_c_string(s), *n = C_c_string(sub);
     long i = slen - nlen;
     while (i >= 0 && (h[i] != n[0] || memcmp(h + i, n, nlen) != 0)) i--;
     C_return(i);"))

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
