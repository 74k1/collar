/* Fenced code. Classify bytes, never edit them. Only a block comment or a
 * multiline string carries state across lines of the same fence. */
#include <string.h>
#include <ctype.h>

enum { SLASH = 1, HASH = 2, SEMI = 4, DASH = 8, BLOCK = 16, SINGLE = 32,
       TICK = 64, TRIPLE = 128, SQL = 256 };

static const struct {
    const char *tags;
    int flags;
    const char *words;
} syntax_languages[] = {
    {" c h cpp c++ cxx cc hpp ", SLASH|BLOCK|SINGLE,
     " auto bool break case char class const constexpr continue default do double else enum extern false float for if inline int long namespace nullptr private protected public return short signed sizeof static struct switch template this true typedef union unsigned using virtual void volatile while "},
    {" js jsx javascript ts tsx typescript ", SLASH|BLOCK|SINGLE|TICK,
     " as async await break case catch class const continue default delete do else enum export extends false finally for from function if implements import in instanceof interface let new null of private public return static switch this throw true try type typeof undefined var void while yield "},
    {" go golang ", SLASH|BLOCK|SINGLE|TICK,
     " break case chan const continue default defer else fallthrough false for func go goto if import interface map nil package range return select struct switch true type var "},
    {" rs rust ", SLASH|BLOCK|SINGLE,
     " as async await break const continue crate dyn else enum extern false fn for if impl in let loop match mod move mut pub ref return self Self static struct super trait true type unsafe use where while "},
    {" py python python3 ", HASH|SINGLE|TRIPLE,
     " False None True and as assert async await break case class continue def del elif else except finally for from global if import in is lambda match nonlocal not or pass raise return try while with yield "},
    {" sh bash zsh shell ", HASH|SINGLE|TICK,
     " break case continue do done elif else esac exit export fi for function if in local return then until while "},
    {" scm scheme lisp elisp ", SEMI,
     " and begin case cond define define-syntax do else if import include lambda let let* letrec or quote set! unless when "},
    {" nix ", HASH|BLOCK, " assert else false if in inherit let null or rec then true with "},
    {" json ", 0, " false null true "},
    {" yaml yml toml ", HASH|SINGLE, " false null true "},
    {" sql ", DASH|BLOCK|SINGLE|SQL,
     " all alter and as asc by case create delete desc distinct drop else end false from group having in index inner insert into is join left limit not null on or order right select set table then true union update values when where with "},
    {" lua ", DASH|SINGLE,
     " and break do else elseif end false for function goto if in local nil not or repeat return then true until while "}
};

static int syntax_language(const char *tag) {
    for (size_t i = 0; i < sizeof syntax_languages / sizeof syntax_languages[0]; i++)
        if (strstr(syntax_languages[i].tags, tag)) return (int)i;
    return -1;
}

/* The result for each byte is an index into the renderer's palette. */
static int syntax_line(int lang, int state, const unsigned char *s, int n, char *out) {
    int f = syntax_languages[lang].flags;
    for (int i = 0; i < n;) {
        int start = i, kind = 0, c = s[i], next = i+1 < n ? s[i+1] : 0;
        if (state == '/' || (!state && (f & BLOCK) && c == '/' && next == '*')) {
            if (!state) i += 2;
            while (i+1 < n && !(s[i] == '*' && s[i+1] == '/')) i++;
            state = i+1 < n ? 0 : '/';
            i = state ? n : i+2;
            kind = 1;
        } else if (!state && (((f & SLASH) && c == '/' && next == '/') ||
                              ((f & DASH) && c == '-' && next == '-') ||
                              ((f & HASH) && c == '#') || ((f & SEMI) && c == ';'))) {
            kind = 1;
            i = n;
        } else if (state || c == '"' || ((f & SINGLE) && c == '\'') || ((f & TICK) && c == '`')) {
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
            kind = 2;
        } else if (isdigit(c)) {
            while (i < n && (isalnum(s[i]) || s[i] == '_' || s[i] == '.')) i++;
            kind = 3;
        } else if (isalpha(c) || c == '_' || c >= 128) {
            char word[32] = " ";
            while (i < n && (isalnum(s[i]) || s[i] == '_' || s[i] >= 128 ||
                   ((f & SEMI) && s[i] && strchr("-!*?", s[i])))) i++;
            int len = i - start;
            if (len <= (int)sizeof word - 3) {
                for (int j = 0; j < len; j++) word[1+j] = (f & SQL) ? tolower(s[start+j]) : s[start+j];
                word[1+len] = ' ';
                if (strstr(syntax_languages[lang].words, word)) kind = 4;
            }
        } else i++;
        memset(out + start, kind, i - start);
    }
    return state;
}
