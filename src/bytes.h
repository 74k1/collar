/* bytes.h: text that is built or kept outside the Scheme heap, and JSON strings.
   A copying collector moves every live string at each major collection; a transcript of
   some megabytes is kept here instead, encoded once. */

struct collar_bytes {
    char *p;
    size_t len, cap;
};

/* Text under construction, used as a stack: who adds to it takes what it added. */
static struct collar_bytes collar_out;
/* The items of the transcript as transcript.json and a request hold them. */
static struct collar_bytes collar_items;

static void collar_restore_tty_async_safe(void);

/* Room for n more bytes. Without memory the process ends, as when the heap is full. */
static void collar_bytes_room(struct collar_bytes *b, size_t n) {
    if (n <= b->cap - b->len) return;
    size_t cap = b->cap ? b->cap : 4096;
    while (cap - b->len < n && cap <= SIZE_MAX / 2) cap *= 2;
    char *p = cap - b->len < n ? NULL : (char *)realloc(b->p, cap);
    if (!p) {
        collar_restore_tty_async_safe();
        fputs("collar: out of memory\n", stderr);
        exit(70);
    }
    b->p = p;
    b->cap = cap;
}

static void collar_bytes_add(struct collar_bytes *b, const void *s, size_t n) {
    collar_bytes_room(b, n);
    if (n > 0) memcpy(b->p + b->len, s, n);
    b->len += n;
}

static void collar_bytes_add_char(struct collar_bytes *b, int c, size_t times) {
    collar_bytes_room(b, times);
    if (times > 0) memset(b->p + b->len, c, times);
    b->len += times;
}

/* Nonzero when one of the 8 bytes at p is a control character, a quote or a backslash. */
static uint64_t collar_json_special8(uint64_t w) {
    const uint64_t one = 0x0101010101010101u, top = 0x8080808080808080u;
    uint64_t quote = w ^ (one * '"'), slash = w ^ (one * '\\');
    return (((w - one * 0x20) & ~w) | ((quote - one) & ~quote) | ((slash - one) & ~slash)) & top;
}

/* The first control character, quote or backslash of s at or after i, or n. */
static size_t collar_json_run_end(const unsigned char *s, size_t i, size_t n) {
    uint64_t w;
    while (n - i >= 8 && (memcpy(&w, s + i, 8), collar_json_special8(w) == 0)) i += 8;
    while (i < n && s[i] >= 0x20 && s[i] != '"' && s[i] != '\\') i++;
    return i;
}

/* The same, or the first byte that is not part of valid UTF-8 (RFC 3629). */
static size_t collar_json_plain_end(const unsigned char *s, size_t i, size_t n) {
    uint64_t w;
    while (i < n) {
        while (n - i >= 8 &&
               (memcpy(&w, s + i, 8), ((w & 0x8080808080808080u) | collar_json_special8(w)) == 0)) i += 8;
        if (i >= n) break;
        unsigned char b = s[i];
        size_t left = n - i;
        if (b < 0x80) {
            if (b < 0x20 || b == '"' || b == '\\') break;
            i++;
        } else if (b >= 0xc2 && b <= 0xdf) {
            if (left < 2 || (s[i + 1] & 0xc0) != 0x80) break;
            i += 2;
        } else if (b >= 0xe0 && b <= 0xef) {
            if (left < 3 || (s[i + 1] & 0xc0) != 0x80 || (s[i + 2] & 0xc0) != 0x80) break;
            if ((b == 0xe0 && s[i + 1] < 0xa0) || (b == 0xed && s[i + 1] >= 0xa0)) break;
            i += 3;
        } else if (b >= 0xf0 && b <= 0xf4) {
            if (left < 4 || (s[i + 1] & 0xc0) != 0x80 || (s[i + 2] & 0xc0) != 0x80 ||
                (s[i + 3] & 0xc0) != 0x80) break;
            if ((b == 0xf0 && s[i + 1] < 0x90) || (b == 0xf4 && s[i + 1] > 0x8f)) break;
            i += 4;
        } else {
            break;
        }
    }
    return i;
}

/* Add the n bytes at s to collar_out as a JSON string. Each byte that is not part of
   valid UTF-8 becomes U+FFFD. */
static void collar_json_add_string(const unsigned char *s, size_t n) {
    collar_bytes_room(&collar_out, n + 2);
    collar_bytes_add_char(&collar_out, '"', 1);
    size_t i = 0;
    for (;;) {
        size_t j = collar_json_plain_end(s, i, n);
        collar_bytes_add(&collar_out, s + i, j - i);
        if (j >= n) break;
        unsigned char b = s[j];
        char esc[8];
        const char *t = esc;
        switch (b) {
        case '"':  t = "\\\""; break;
        case '\\': t = "\\\\"; break;
        case '\b': t = "\\b"; break;
        case '\f': t = "\\f"; break;
        case '\n': t = "\\n"; break;
        case '\r': t = "\\r"; break;
        case '\t': t = "\\t"; break;
        default:
            if (b >= 0x80) t = "\xef\xbf\xbd";
            else snprintf(esc, sizeof(esc), "\\u%04x", b);
        }
        collar_bytes_add(&collar_out, t, strlen(t));
        i = j + 1;
    }
    collar_bytes_add_char(&collar_out, '"', 1);
}

static long collar_hex4(const unsigned char *s, size_t i, size_t n) {
    long v = 0;
    if (n - i < 4) return -1;
    for (size_t k = i; k < i + 4; k++) {
        int c = s[k];
        int d = c >= '0' && c <= '9' ? c - '0' : (c | 32) >= 'a' && (c | 32) <= 'f' ? (c | 32) - 'a' + 10 : -1;
        if (d < 0) return -1;
        v = v * 16 + d;
    }
    return v;
}

static void collar_out_add_code_point(long u) {
    char t[4];
    size_t n;
    if (u >= 0xd800 && u <= 0xdfff) u = 0xfffd;
    if (u < 0x80) { t[0] = (char)u; n = 1; }
    else if (u < 0x800) { t[0] = (char)(0xc0 | u >> 6); n = 2; }
    else if (u < 0x10000) { t[0] = (char)(0xe0 | u >> 12); n = 3; }
    else { t[0] = (char)(0xf0 | u >> 18); n = 4; }
    for (size_t k = 1; k < n; k++) t[k] = (char)(0x80 | ((u >> 6 * (n - 1 - k)) & 0x3f));
    collar_bytes_add(&collar_out, t, n);
}

/* Return the position after the closing quote. Only strings with escapes need
   decoding into collar_out. On error leave the buffer unchanged and return -1. */
static long collar_json_string_end(const unsigned char *s, size_t i, size_t n) {
    size_t start = collar_out.len;
    size_t j = collar_json_run_end(s, i, n);
    if (j < n && s[j] == '"') return (long)(j + 1);
    for (;;) {
        if (j >= n || s[j] < 0x20) break;
        collar_bytes_add(&collar_out, s + i, j - i);
        if (s[j] == '"') return (long)(j + 1);
        if (n - j < 2) break;
        int e = s[j + 1];
        i = j + 2;
        if (e == 'u') {
            long u = collar_hex4(s, i, n), v;
            if (u < 0) break;
            i += 4;
            if (u >= 0xd800 && u <= 0xdbff && n - i >= 6 && s[i] == '\\' && s[i + 1] == 'u') {
                if ((v = collar_hex4(s, i + 2, n)) < 0) break;
                if (v >= 0xdc00 && v <= 0xdfff) {
                    u = 0x10000 + ((u - 0xd800) << 10) + (v - 0xdc00);
                    i += 6;
                }
            }
            collar_out_add_code_point(u);
        } else {
            const char *from = "\"\\/bfnrt", *to = "\"\\/\b\f\n\r\t";
            const char *at = e ? strchr(from, e) : NULL;
            if (!at) break;
            collar_bytes_add_char(&collar_out, to[at - from], 1);
        }
        j = collar_json_run_end(s, i, n);
    }
    collar_out.len = start;
    return -1;
}

/* The end of the escape sequence that begins at s[i], or 0 when none does. */
static int collar_sequence_end(const unsigned char *s, int i, int n) {
    if (i + 1 >= n || s[i] != 0x1b) return 0;
    int c = s[i + 1], j = i + 2;
    if (c == '[') { /* CSI: up to a final byte */
        while (j < n && !(s[j] >= 0x40 && s[j] <= 0x7e)) j++;
        return j < n ? j + 1 : n;
    }
    if (c == ']' || c == '_') { /* OSC, APC: up to BEL or ESC \ */
        for (; j < n; j++) {
            if (s[j] == 0x07) return j + 1;
            if (s[j] == 0x1b && j + 1 < n && s[j + 1] == '\\') return j + 2;
        }
        return n;
    }
    return j;
}

/* Add what a command printed, made safe to draw. Colour (SGR) stays; every other escape
   sequence and control byte goes; a carriage return does what it does on a terminal, so of
   a progress bar only its last state is left. */
static void collar_out_add_safe_text(const unsigned char *s, int n) {
    size_t line = collar_out.len;
    for (int i = 0; i < n;) {
        int start = i, c = s[i++];
        if (c == '\n') {
            collar_bytes_add_char(&collar_out, c, 1);
            line = collar_out.len;
        } else if (c == '\r') {
            if (i >= n || s[i] != '\n') collar_out.len = line;
        } else if (c == 0x1b) {
            int end = collar_sequence_end(s, start, n);
            if (end) i = end;
            if (i - start >= 3 && s[start + 1] == '[' && s[i - 1] == 'm')
                collar_bytes_add(&collar_out, s + start, (size_t)(i - start));
        } else if (c == '\t') {
            collar_bytes_add_char(&collar_out, ' ', 3);
        } else if (c >= 0x20 && c != 0x7f) {
            while (i < n && s[i] >= 0x20 && s[i] != 0x7f) i++;
            collar_bytes_add(&collar_out, s + start, (size_t)(i - start));
        }
    }
}

/* Compare the file with the three parts of a transcript without copying it to the heap. */
static int collar_items_file_same(const char *path, const char *head, size_t head_len,
                                  const char *foot, size_t foot_len) {
    const char *part[] = { head, collar_items.p, foot };
    size_t len[] = { head_len, collar_items.len, foot_len };
    static char buf[65536];
    FILE *fp = fopen(path, "rb");
    if (!fp) return 0;
    int same = 0;
    for (int i = 0; i < 3; i++) {
        for (size_t off = 0; off < len[i]; ) {
            size_t n = len[i] - off;
            if (n > sizeof(buf)) n = sizeof(buf);
            if (fread(buf, 1, n, fp) != n || memcmp(buf, part[i] + off, n)) goto done;
            off += n;
        }
    }
    same = fgetc(fp) == EOF && !ferror(fp);
done:
    return fclose(fp) == 0 && same;
}

/* Where the JSON value at i ends, or 0 when it does not end before n. Brackets are
   counted and not matched. */
static size_t collar_json_value_end(const unsigned char *s, size_t i, size_t n) {
    size_t depth = 0;
    while (i < n) {
        int c = s[i++];
        if (c == '"') {
            for (;;) {
                if (i >= n || (i = collar_json_run_end(s, i, n)) >= n) return 0;
                if (s[i] == '"') break;
                i += s[i] == '\\' ? 2 : 1;
            }
            i++;
            if (depth == 0) return i;
        } else if (c == '[' || c == '{') {
            depth++;
        } else if (c == ']' || c == '}') {
            if (depth == 0) return i - 1;
            if (--depth == 0) return i;
        } else if (c == ',' && depth == 0) {
            return i - 1;
        }
    }
    return 0;
}

/* Where the value of the member "items" of the object at i begins, or 0; *end is where it
   ends. The object is as json->string writes it, without spaces. */
static size_t collar_json_items(const unsigned char *s, size_t i, size_t n, size_t *end) {
    while (i < n && (s[i] == '{' || s[i] == ',')) {
        size_t key = i + 1, colon = collar_json_value_end(s, key, n);
        if (colon == 0 || colon >= n || s[colon] != ':') return 0;
        i = collar_json_value_end(s, colon + 1, n);
        if (i == 0) return 0;
        if (colon - key == 7 && memcmp(s + key, "\"items\"", 7) == 0 &&
            i > colon + 2 && s[colon + 1] == '[' && s[i - 1] == ']') {
            *end = i;
            return colon + 1;
        }
    }
    return 0;
}

/* Add the lines of the file at path to collar_out, with [offset,length] in the file in
   place of each "items" array. Return -2 for a missing log and -1 for other errors. */
static int collar_out_add_tree_index(const char *path) {
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return errno == ENOENT || errno == ENOTDIR ? -2 : -1;
    struct stat st;
    if (fstat(fd, &st) < 0 || !S_ISREG(st.st_mode) || st.st_size < 0 || (uintmax_t)st.st_size > SIZE_MAX) {
        close(fd);
        return -1;
    }
    size_t n = (size_t)st.st_size;
    const unsigned char *s = n ? mmap(NULL, n, PROT_READ, MAP_PRIVATE, fd, 0) : NULL;
    if (close(fd) < 0 || s == MAP_FAILED) {
        if (n && s != MAP_FAILED) munmap((void *)s, n);
        return -1;
    }
    for (size_t i = 0; i < n; ) {
        const unsigned char *newline = memchr(s + i, '\n', n - i);
        size_t line_end = newline ? (size_t)(newline - s) + 1 : n, end = 0;
        size_t items = newline ? collar_json_items(s, i, line_end - 1, &end) : 0;
        if (items) {
            char span[48];
            int len = snprintf(span, sizeof(span), "[%zu,%zu]", items, end - items);
            if (len < 0 || (size_t)len >= sizeof(span)) {
                munmap((void *)s, n);
                return -1;
            }
            collar_bytes_add(&collar_out, s + i, items - i);
            collar_bytes_add(&collar_out, span, (size_t)len);
            i = end;
        }
        collar_bytes_add(&collar_out, s + i, line_end - i);
        i = line_end;
    }
    return n ? munmap((void *)s, n) : 0;
}
