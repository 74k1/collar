/* Fenced code. Classify bytes without changing the source. */
#include <string.h>
#include <ctype.h>

/* Indices into code-styler's colour vector. */
enum { PLAIN, NOTE, VALUE, BINDING, WRITE_TARGET, PUNCT };
enum { SLASH = 1, HASH = 2, SEMI = 4, DASH = 8, BLOCK = 16, SINGLE = 32,
       TICK = 64, TRIPLE = 128, CASELESS = 256, ASSIGN = 512, UPDATE = 1024,
       GO = 2048, C_TYPE = 4096, PYTHON = 8192, NIX = 16384, HASKELL = 32768,
       SHELL = 65536, RUST = 131072, VIM = 262144, QUERY = 524288, WAT = 1048576,
       JS = 2097152, LISP_SET = 4194304 };

static const struct {
    const char *tags;
    int flags;
    const char *bindings, *literals;
} syntax_languages[] = {
    {" c h cpp c++ cxx cc hpp java ", SLASH|BLOCK|SINGLE|ASSIGN|UPDATE|C_TYPE,
     " auto bool char class double enum float int long short struct union void var ", " false true nullptr NULL null "},
    {" js jsx javascript ts tsx typescript ", SLASH|BLOCK|SINGLE|TICK|ASSIGN|UPDATE|JS,
     " class const enum function interface let type var ", " false null true undefined "},
    {" go golang ", SLASH|BLOCK|SINGLE|TICK|ASSIGN|UPDATE|GO,
     " const func type var ", " false nil true "},
    {" rs rust ", SLASH|BLOCK|ASSIGN|RUST,
     " const enum fn let mod static struct trait type ", " false true "},
    {" py python python3 ", HASH|SINGLE|TRIPLE|ASSIGN|PYTHON, " class def ", " False None True "},
    {" sh bash zsh shell ", HASH|SINGLE|TICK|ASSIGN|SHELL, " function local ", ""},
    {" scm scheme racket rkt elisp emacs-lisp clj cljs cljc clojure bass yuck ", SEMI,
     " define define-values define-syntax define-syntax-rule define-macro define/contract lambda λ def defvar defparameter defconstant defpoll deflisten ",
     " #t #f #true #false nil true false "},
    {" fennel fnl janet janet_simple ", SEMI|LISP_SET, " def var macro ", " nil true false "},
    {" lisp common-lisp commonlisp ", SEMI|CASELESS, " defvar defparameter defconstant lambda ", " nil t "},
    {" wat wast ", SEMI|WAT, " func local param global memory table type ", ""},
    {" query ", SEMI|QUERY, "", ""},
    {" vim vimscript ", SINGLE|ASSIGN|VIM, " function def ", ""},
    {" nix ", HASH|BLOCK|NIX, "", " false null true "},
    {" json jsonc ", SLASH|BLOCK, "", " false null true "},
    {" yaml yml toml ", HASH|SINGLE, "", " false null true "},
    {" sql ", DASH|BLOCK|SINGLE|CASELESS, "", " false null true "},
    {" lua ", DASH|SINGLE|ASSIGN, " function local ", " false nil true "},
    {" hs haskell ", DASH|HASKELL, " class data newtype type ", " False True "}
};

static int syntax_language(const char *tag) {
    for (size_t i = 0; i < sizeof syntax_languages / sizeof syntax_languages[0]; i++)
        if (strstr(syntax_languages[i].tags, tag)) return (int)i;
    return -1;
}

/* One byte per open delimiter. At excessive depth stop inferring bindings
 * for this fence rather than lose track of a quoted form. */
enum { BODY, HEAD, QUOTED, DEFINE, FUNCTION, PARAMS, LET, PAIRS, NAME, SET,
       ARGS, VECTOR_NAME, VECTOR_VALUE, PREDICATE };
struct syntax_state {
    unsigned char quote, depth, quoted, frames[64];
};

/* Only the head of a form can introduce bindings. A definition's value
 * is an expression, not another parameter list. */
static int list_word(int lang, unsigned char *frame, const char *word) {
    int flags = syntax_languages[lang].flags;
    if (*frame == QUOTED) return PLAIN;
    if (flags & QUERY) {
        if (*frame == HEAD && word[1] == '#') *frame = PREDICATE;
        return word[1] == '@' && *frame != PREDICATE ? BINDING : PLAIN;
    }
    if (flags & WAT) {
        int role = *frame;
        if (strstr(" local.set local.tee global.set ", word)) *frame = SET;
        else if (role == HEAD && strstr(syntax_languages[lang].bindings, word)) *frame = DEFINE;
        else *frame = BODY;
        if (word[1] != '$') return PLAIN;
        return role == SET ? WRITE_TARGET : role == DEFINE ? BINDING : PLAIN;
    }
    switch (*frame) {
    case HEAD:
        if (strstr(" quote quasiquote ", word)) *frame = QUOTED;
        else if (strstr(" let let* letrec letrec* ", word)) *frame = LET;
        else if (strstr(" set! setq setf incf decf ", word) ||
                 ((flags & LISP_SET) && !strcmp(word, " set "))) *frame = SET;
        else if (strstr(" defn defn- defun defmacro defwidget fn ", word)) *frame = FUNCTION;
        else if (strstr(syntax_languages[lang].bindings, word)) *frame = DEFINE;
        else *frame = BODY;
        break;
    case VECTOR_NAME: *frame = VECTOR_VALUE; return BINDING;
    case VECTOR_VALUE: *frame = VECTOR_NAME; break;
    case LET: case PARAMS: return BINDING;
    case FUNCTION: *frame = DEFINE; return BINDING;
    case DEFINE: case NAME: *frame = BODY; return BINDING;
    case SET: *frame = BODY; return WRITE_TARGET;
    }
    return PLAIN;
}

/* A simple Haskell equation starts with a name and zero or more names.
 * Do not treat ==, => or an expression containing = as an equation. */
static int equation(const unsigned char *s, int n) {
    int i = 0;
    while (i < n) {
        if (s[i] == '=') return i + 1 == n || (s[i+1] != '=' && s[i+1] != '>');
        if (!islower(s[i]) && s[i] != '_') return 0;
        while (i < n && (isalnum(s[i]) || s[i] == '_' || s[i] == '\'')) i++;
        while (i < n && isspace(s[i])) i++;
    }
    return 0;
}

static int assignment(const unsigned char *s, int n, int flags) {
    if (!n) return 0;
    if (s[0] == '=') return n == 1 || (s[1] != '=' && s[1] != '>');
    if (n < 2) return 0;
    if ((flags & UPDATE) && (s[0] == '+' || s[0] == '-') && s[1] == s[0]) return 1;
    if ((flags & PYTHON) && s[0] == ':' && s[1] == '=') return 1;
    return s[0] && strchr("+-*/%&|^", s[0]) && s[1] == '=';
}

static void syntax_line(int lang, struct syntax_state *ctx, const unsigned char *s, int n, char *out) {
    int f = syntax_languages[lang].flags, state = ctx->quote;
    int bind = 0, params = 0, prev = 0, lhs = 0;
    for (int i = 0; i < n;) {
        int start = i, kind = PLAIN, c = s[i], next = i+1 < n ? s[i+1] : 0;
        int depth = ctx->depth;
        unsigned char *frame = depth < (int)sizeof ctx->frames ? &ctx->frames[depth] : NULL;
        if (state == '/' || (!state && (f & BLOCK) && c == '/' && next == '*')) {
            if (!state) i += 2;
            while (i+1 < n && !(s[i] == '*' && s[i+1] == '/')) i++;
            state = i+1 < n ? 0 : '/';
            i = state ? n : i+2;
            kind = NOTE;
        } else if (!state && (((f & SLASH) && c == '/' && next == '/') ||
                              ((f & DASH) && c == '-' && next == '-') ||
                              ((f & HASH) && c == '#') || ((f & SEMI) && c == ';') ||
                              ((f & VIM) && !prev && c == '"'))) {
            kind = NOTE;
            i = n;
        } else if (state || c == '"' || ((f & SINGLE) && c == '\'') || ((f & TICK) && c == '`') ||
                   ((f & (RUST|HASKELL)) && c == '\'' && (next == '\\' || (i+2 < n && s[i+2] == '\'')))) {
            int quote = state ? state : c;
            int triple = state ? quote != '`' : (f & TRIPLE) && next == c && i+2 < n && s[i+2] == c;
            if (!state) i += triple ? 3 : 1;
            state = triple || quote == '`' ? quote : 0;
            while (i < n) {
                int b = s[i++];
                if (b == '\\' && i < n) i++;
                else if (b == quote) {
                    if (triple && !(i+1 < n && s[i] == quote && s[i+1] == quote)) continue;
                    if (triple) i += 2;
                    state = 0;
                    break;
                }
            }
            kind = VALUE;
        } else if (isspace(c)) {
            out[i++] = PLAIN;
            continue;
        } else if (isdigit(c)) {
            while (i < n && (isalnum(s[i]) || s[i] == '_')) i++;
            if (i+1 < n && s[i] == '.' && isdigit(s[i+1])) {
                i++;
                while (i < n && isdigit(s[i])) i++;
            }
            kind = VALUE;
        } else if (isalpha(c) || c == '_' || c >= 128 ||
                   ((f & QUERY) && c == '@') ||
                   ((f & SEMI) && c && strchr("#$!?+-*/:", c))) {
            char word[32] = " ";
            while (i < n && (isalnum(s[i]) || s[i] == '_' || s[i] >= 128 ||
                   ((f & QUERY) && s[i] == '@') ||
                   ((f & HASKELL) && s[i] == '\'') ||
                   ((f & SEMI) && s[i] && strchr("-!*?+/:#$.<>=", s[i])))) i++;
            int len = i - start, j = i;
            while (j < n && isspace(s[j])) j++;
            if (len <= (int)sizeof word - 3) {
                for (int k = 0; k < len; k++) word[1+k] = (f & CASELESS) ? tolower(s[start+k]) : s[start+k];
                word[1+len] = ' ';
            } else word[1] = '\1';
            if (strstr(syntax_languages[lang].literals, word)) kind = VALUE;
            else if (frame && (f & SEMI)) {
                if (!ctx->quoted) kind = list_word(lang, frame, word);
                ctx->quoted = 0;
            } else if (frame && !((f & (GO|RUST)) && !strcmp(word, " _ "))) {
                int arg = *frame == ARGS && (prev == '(' || prev == ',' || !prev);
                int modifier = (f & RUST) && (bind || arg) && !strcmp(word, " mut ");
                int declaration = prev != '.' && strstr(syntax_languages[lang].bindings, word);
                if ((f & HASKELL) && !prev && !declaration && !strstr(" let in if import module ", word))
                    lhs = equation(s+start, n-start);
                if ((bind || lhs || arg) && !modifier && !declaration) kind = BINDING;
                else if ((f & JS) && j+1 < n && s[j] == '=' && s[j+1] == '>') kind = BINDING;
                else if ((f & SHELL) && !prev && j+1 < n && s[j] == '(' && s[j+1] == ')') kind = BINDING;
                else if ((f & GO) && j+1 < n && s[j] == ':' && s[j+1] == '=') kind = BINDING;
                else if ((f & NIX) && j < n && s[j] == '=' && assignment(s+j, n-j, f)) kind = BINDING;
                else if ((f & ASSIGN) && (!(f & PYTHON) || !depth || (j < n && s[j] == ':')) &&
                         (!(f & SHELL) || i == j) && assignment(s+j, n-j, f)) kind = WRITE_TARGET;
                params = j < n && s[j] == '(' && !(f & (NIX|SHELL|C_TYPE)) &&
                         (kind == BINDING || !strcmp(word, " function "));
                bind = declaration || modifier;
                prev = 'w';
                memset(out + start, kind, len);
                continue;
            }
        } else {
            i++;
            if (c && strchr("()[]{}.,;", c)) kind = PUNCT;
            if (frame && c && strchr("([{", c)) {
                int child = BODY;
                if (f & SEMI) {
                    child = HEAD;
                    if (ctx->quoted || *frame == QUOTED) child = QUOTED;
                    else if (*frame == DEFINE || *frame == FUNCTION) child = PARAMS;
                    else if (*frame == LET) child = c == '[' ? VECTOR_NAME : PAIRS;
                    else if (*frame == VECTOR_VALUE) *frame = VECTOR_NAME;
                    else if (*frame == PAIRS || (*frame == PARAMS && c == '[')) child = NAME;
                    if (*frame != PAIRS && *frame != PARAMS && *frame != QUOTED && *frame != VECTOR_NAME) *frame = BODY;
                    ctx->quoted = 0;
                } else if (c == '(' && params) child = ARGS;
                if (++ctx->depth < sizeof ctx->frames) ctx->frames[ctx->depth] = child;
            } else if (frame && depth && c && strchr(")]}", c)) ctx->depth--;
            else if ((f & SEMI) && (c == '\'' || c == '`')) ctx->quoted = 1;
        }
        memset(out + start, kind, i - start);
        if (kind != NOTE) {
            if (kind == VALUE) ctx->quoted = 0;
            if (frame && *frame == VECTOR_VALUE && kind == VALUE) *frame = VECTOR_NAME;
            if (c == '=') lhs = 0;
            bind = bind && (f & VIM) && c == '!';
            params = 0;
            prev = c;
        }
    }
    ctx->quote = state;
}
