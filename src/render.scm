;;;; render.scm — Base16 truecolor & ANSI-16 themes, ANSI mark,
;;;; thinking slider, Markdown renderer (with OSC-8 links), clean-copy markers,
;;;; and cell-aware box-table selection/extraction.
;;;;
;;;; Co-located by design so emitted clean-copy markers and selection extraction
;;;; stay permanently in lockstep. Fenced code blocks use `lines` style only.

(import (chicken base)
        (chicken foreign)
        (chicken port)
        (chicken sort)
        (chicken string))

;;; ---------------------------------------------------------------------------
;;; Base16 16-slot palette architecture (Stylix-compatible) & ANSI-16 terminal
;;; ---------------------------------------------------------------------------

(define *base16-slot-names*
  '("base00" "base01" "base02" "base03" "base04" "base05" "base06" "base07"
    "base08" "base09" "base0A" "base0B" "base0C" "base0D" "base0E" "base0F"))

;; Explicit Base16 slot -> UI role map (16 entries matching *base16-slot-names*).
;; base00 bg        base01 bg-alt    base02 sel/off   base03 dim/thought
;; base04 muted     base05 text      base06 strong    base07 bright
;; base08 error/max base09 warning   base0A change    base0B success/literal
;; base0C teal/med  base0D definition/lo base0E purple/xh base0F comment/high
(define *palette-roles*
  '((bg) (bg-alt user-bg) (bg-dim sel-bg thinking-off) (dim thinking thinking-minimal)
    (muted tool-out) (text) (strong tool-title) (bright)
    (error thinking-max) (warning) (change) (success literal)
    (teal thinking-medium) (definition thinking-low) (purple thinking-xhigh) (comment thinking-high)))

(define *velvet-steel-hexes*
  '(#x07060b #x1c1b28 #x323246 #x4c4b69 #x72708e #xbfbdca #xebe9f1 #xf5f3fa
    #xfe587c #xff837c #xfce66f #x62ff90 #x58e7e2 #x7285fe #x8c6bff #xb967ff))

(define *leather-brass-hexes*
  '(#x110e0c #x1f1a16 #x312821 #x5e5043 #x948373 #xd4c5b5 #xefe5d8 #xfcf6ee
    #xe05555 #xde8844 #xd8a95b #x7db878 #x63b2a6 #xc99a5b #xb07ca8 #x9a6d5c))

(define *ink-crimson-hexes*
  '(#x0c0a0d #x18131a #x2c2230 #x5c4f61 #x918398 #xd8d0dc #xf2ecf5 #xffffff
    #xe83a5b #xf07b54 #xeac35a #x65cf8a #x54b8c8 #xe83a5b #xb46be8 #xd45a8b))

(define *obsidian-orchid-hexes*
  '(#x050507 #x121218 #x252532 #x54546b #x8989a4 #xd0d0df #xf3f3f8 #xffffff
    #xff2a6d #xff7a00 #xffe600 #xb6ff00 #x00e5ff #x00e5ff #xc77dff #xff4fd8))

(define (hex24->rgb hex)
  (vector (quotient hex 65536) (modulo (quotient hex 256) 256) (modulo hex 256)))

(define (base16-ints->palette hexes)
  (let loop ((rs *palette-roles*) (hs hexes) (acc '()))
    (if (or (null? rs) (null? hs))
        (reverse acc)
        (let ((rgb (hex24->rgb (car hs))))
          (let push ((roles (car rs)) (a acc))
            (if (null? roles)
                (loop (cdr rs) (cdr hs) a)
                (push (cdr roles) (cons (cons (car roles) rgb) a))))))))

(define (base16-hex->int s)
  (and (string? s)
       (let* ((t (str-trim s))
              (h (if (and (> (string-length t) 0) (char=? (string-ref t 0) #\#))
                     (substring t 1)
                     t)))
         (and (= (string-length h) 6)
              (let ((n (string->number h 16)))
                (and (integer? n) (>= n 0) (<= n #xffffff) n))))))

(define *palettes*
  `(("default")
    ("terminal")
    ("snqn"             #x0c0a0d #x18131a #x2c2230 #x887a8f #x918398 #xd8d0dc #xf2ecf5 #xffffff
                        #xe83a5b #xff8c6d #xfeda6b #x58d49c #x8fbde5 #x7777ff #xa67df1 #xf282bc)
    ("snqn OLED"        #x000000 #x100d12 #x231b27 #x84768b #x8f8196 #xd1c9d6 #xefe9f2 #xfaf6fc
                        #xe83a5b #xff8c6d #xfeda6b #x58d49c #x8fbde5 #x7777ff #xa67df1 #xf282bc)
    ("snqn Light"       #xfffbff #xf9f5fa #xe9dfec #x796c7f #x695b70 #x4c3f52 #x2c2230 #x18131a
                        #xbf2848 #xb8520c #x906b01 #x006647 #x2c6b9b #x6356ff #x8a57ae #xb53d81)
    ("Velvet & Steel"    . ,*velvet-steel-hexes*)
    ("Leather & Brass"   . ,*leather-brass-hexes*)
    ("Ink & Crimson"     . ,*ink-crimson-hexes*)
    ("Obsidian & Orchid" . ,*obsidian-orchid-hexes*)
    ("Nord"             #x2e3440 #x3b4252 #x434c5e #x78869e #xa3b1c6 #xd8dee9 #xe5e9f0 #xeceff4
                        #xbf616a #xd08770 #xebcb8b #xa3be8c #x8fbcbb #x88c0d0 #xb48ead #x81a1c1)
    ("Gruvbox Dark"     #x282828 #x3c3836 #x504945 #x928374 #xbdae93 #xebdbb2 #xfbf1c7 #xfdf4c1
                        #xfb4934 #xfe8019 #xfabd2f #xb8bb26 #x8ec07c #x83a598 #xd3869b #xd5c4a1)
    ("Catppuccin Mocha" #x1e1e2e #x313244 #x45475a #x7f849c #xa6adc8 #xcdd6f4 #xf5e0dc #xeff1f5
                        #xf38ba8 #xfab387 #xf9e2af #xa6e3a1 #x94e2d5 #x89b4fa #xcba6f7 #xf5c2e7)
    ("Tokyo Night Dark" #x1a1b26 #x16161e #x2f3549 #x444b6a #x787c99 #xa9b1d6 #xcbccd1 #xd5d6db
                        #xc0caf5 #xa9b1d6 #x0db9d7 #x9ece6a #xb4f9f8 #x2ac3de #xbb9af7 #xf7768e)
    ("Tokyo Night Storm" #x24283b #x16161e #x343a52 #x444b6a #x787c99 #xa9b1d6 #xcbccd1 #xd5d6db
                        #xc0caf5 #xa9b1d6 #x0db9d7 #x9ece6a #xb4f9f8 #x2ac3de #xbb9af7 #xf7768e)
    ("Catppuccin Macchiato" #x24273a #x1e2030 #x363a4f #x494d64 #x5b6078 #xcad3f5 #xf4dbd6 #xb7bdf8
                        #xed8796 #xf5a97f #xeed49f #xa6da95 #x8bd5ca #x8aadf4 #xc6a0f6 #xf0c6c6)
    ("Catppuccin Frappe" #x303446 #x292c3c #x414559 #x51576d #x626880 #xc6d0f5 #xf2d5cf #xbabbf1
                        #xe78284 #xef9f76 #xe5c890 #xa6d189 #x81c8be #x8caaee #xca9ee6 #xeebebe)
    ("Rosé Pine"        #x191724 #x1f1d2e #x26233a #x6e6a86 #x908caa #xe0def4 #xe0def4 #x524f67
                        #xeb6f92 #xf6c177 #xebbcba #x31748f #x9ccfd8 #xc4a7e7 #xf6c177 #x524f67)
    ("Rosé Pine Moon"   #x232136 #x2a273f #x393552 #x6e6a86 #x908caa #xe0def4 #xe0def4 #x56526e
                        #xeb6f92 #xf6c177 #xea9a97 #x3e8fb0 #x9ccfd8 #xc4a7e7 #xf6c177 #x56526e)
    ("Kanagawa"         #x1f1f28 #x16161d #x223249 #x54546d #x727169 #xdcd7ba #xc8c093 #x717c7c
                        #xc34043 #xffa066 #xc0a36e #x76946a #x6a9589 #x7e9cd8 #x957fb8 #xd27e99)
    ("Dracula"          #x282a36 #x21222c #x44475a #x6272a4 #x9ea8c7 #xf8f8f2 #xf8f8f2 #xffffff
                        #xff5555 #xffb86c #xf1fa8c #x50fa7b #x8be9fd #xbd93f9 #xff79c6 #x993333)
    ("One Dark"         #x282c34 #x353b45 #x3e4451 #x545862 #x565c64 #xabb2bf #xb6bdca #xc8ccd4
                        #xe06c75 #xd19a66 #xe5c07b #x98c379 #x56b6c2 #x61afef #xc678dd #xbe5046)
    ("Everforest Dark Hard" #x272e33 #x2e383c #x414b50 #x859289 #x9da9a0 #xd3c6aa #xedeada #xfffbef
                        #xe67e80 #xe69875 #xdbbc7f #xa7c080 #x83c092 #x7fbbb3 #xd699b6 #x9da9a0)
    ("Gruvbox Material Hard" #x202020 #x2a2827 #x504945 #x5a524c #xbdae93 #xddc7a1 #xebdbb2 #xfbf1c7
                        #xea6962 #xe78a4e #xd8a657 #xa9b665 #x89b482 #x7daea3 #xd3869b #xbd6f3e)
    ("Tomorrow Night"   #x1d1f21 #x282a2e #x373b41 #x969896 #xb4b7b4 #xc5c8c6 #xe0e0e0 #xffffff
                        #xcc6666 #xde935f #xf0c674 #xb5bd68 #x8abeb7 #x81a2be #xb294bb #xa3685a)
    ("Ayu Dark"         #x0b0e14 #x131721 #x202229 #x3e4b59 #xbfbdb6 #xe6e1cf #xece8db #xf2f0e7
                        #xf07178 #xff8f40 #xffb454 #xaad94c #x95e6cb #x59c2ff #xd2a6ff #xe6b450)
    ("Horizon Dark"     #x1c1e26 #x232530 #x2e303e #x6f6f70 #x9da0a2 #xcbced0 #xdcdfe4 #xe3e6ee
                        #xe93c58 #xe58d7d #xefb993 #xefaf8e #x24a8b4 #xdf5273 #xb072d1 #xe4a382)
    ("Oxocarbon Dark"   #x161616 #x262626 #x393939 #x525252 #xdde1e6 #xf2f4f8 #xffffff #x08bdba
                        #xee5396 #xff7eb6 #xff6f00 #x42be65 #x3ddbd9 #x33b1ff #xbe95ff #x82cfff)
    ("Solarized Dark"   #x002b36 #x073642 #x586e75 #x657b83 #x839496 #x93a1a1 #xeee8d5 #xfdf6e3
                        #xdc322f #xcb4b16 #xb58900 #x859900 #x2aa198 #x268bd2 #x6c71c4 #xd33682)
    ("Catppuccin Latte" #xeff1f5 #xe6e9ef #xccd0da #xbcc0cc #xacb0be #x4c4f69 #xdc8a78 #x7287fd
                        #xd20f39 #xfe640b #xdf8e1d #x40a02b #x179299 #x1e66f5 #x8839ef #xdd7878)
    ("Solarized Light"  #xfdf6e3 #xeee8d5 #xd5ceb9 #x839496 #x657b83 #x586e75 #x073642 #x002b36
                        #xdc322f #xcb4b16 #xb58900 #x859900 #x2aa198 #x268bd2 #x6c71c4 #xd33682)))

(define *custom-base16-palette* #f)
(define *palette-name* "default")
(define *palette* (base16-ints->palette *velvet-steel-hexes*))
(define *accent-slots* (drop *base16-slot-names* 8))
(define *accent-roles* (map cons *accent-slots* (map car (drop *palette-roles* 8))))
(define *accent* (assoc "base0D" *accent-roles*))

(define (set-accent! name)
  (let ((entry (assoc name *accent-roles*)))
    (when entry
      (set! *accent* entry)
      (set! *startup-header-cache* #f))))

(define (apply-base16-alist! alist)
  (when (and (list? alist) (pair? alist))
    (let ((hexes
           (map (lambda (slot fallback)
                  (let* ((p (or (assoc slot alist)
                                (assoc (string-downcase slot) alist)
                                (assoc (string->symbol slot) alist)))
                         (v (and p (cdr p))))
                    (or (and (integer? v) (>= v 0) (<= v #xffffff) v)
                        (base16-hex->int v)
                        fallback)))
                *base16-slot-names*
                *velvet-steel-hexes*)))
      (set! *custom-base16-palette* (base16-ints->palette hexes))
      (when (string=? *palette-name* "custom")
        (set! *palette* *custom-base16-palette*)
        (set! *startup-header-cache* #f)))))

(define (available-palette-names)
  (append (map car *palettes*)
          (if *custom-base16-palette* '("custom") '())))

(define (set-palette! name)
  (cond
    ((and (string? name) (string=? name "custom") *custom-base16-palette*)
     (set! *palette-name* "custom")
     (set! *palette* *custom-base16-palette*)
     (set! *startup-header-cache* #f))
    (else
     (let ((entry (assoc name *palettes*)))
       (when entry
         (set! *palette-name* (car entry))
         (set! *palette*
           (if (null? (cdr entry))
               (base16-ints->palette *velvet-steel-hexes*)
               (base16-ints->palette (cdr entry))))
         (set! *startup-header-cache* #f))))))

;; A palette's colours as a row of blocks: background, dim, text, then the eight accents.
;; The terminal palette shows the terminal's own colours.
(define (palette-swatches name)
  (let ((pal (cond ((string=? name "custom") *custom-base16-palette*)
                   ((string=? name "terminal") #f)
                   ((assoc name *palettes*)
                    => (lambda (e) (base16-ints->palette (if (null? (cdr e)) *velvet-steel-hexes* (cdr e)))))
                   (else #f)))
        (block (lambda (code) (string-append "\x1b[" code "m█"))))
    (string-append
     (string-concat
            (cond (pal (map (lambda (role)
                              (let ((c (cdr (assq role pal))))
                                (block (string-append "38;2;" (number->string (vector-ref c 0)) ";"
                                                      (number->string (vector-ref c 1)) ";"
                                                      (number->string (vector-ref c 2))))))
                            '(bg dim text error warning change success teal definition purple comment)))
                  ((string=? name "terminal") (map (lambda (c) (block (number->string c))) '(30 90 39 31 33 33 32 36 34 35 35)))
                  (else '())))
     "\x1b[39m")))

(define (theme-role slot)
  (if (eq? slot 'accent) (cdr *accent*) slot))

(define (palette-rgb slot)
  (let ((p (assq (theme-role slot) *palette*)))
    (if p (cdr p) #(191 189 202))))

(define (rgb-fg-code rgb)
  (string-append "\x1b[38;2;"
                 (number->string (vector-ref rgb 0)) ";"
                 (number->string (vector-ref rgb 1)) ";"
                 (number->string (vector-ref rgb 2)) "m"))

(define (rgb-bg-code rgb)
  (string-append "\x1b[48;2;"
                 (number->string (vector-ref rgb 0)) ";"
                 (number->string (vector-ref rgb 1)) ";"
                 (number->string (vector-ref rgb 2)) "m"))

;; Terminal ANSI-16 mode uses terminal defaults (39/49) for text/bg so both light
;; and dark terminals remain legible and transparent, emitting zero RGB escapes.
(define (theme-code slot background?)
  (if (string=? *palette-name* "terminal")
      (if background?
          (let ((bg (case (theme-role slot)
                      ((bg bg-alt user-bg) 49)
                      ((bg-dim sel-bg) 100)
                      ((error thinking-max) 41)
                      ((success literal) 42)
                      ((warning change thinking-high) 43)
                      ((definition thinking-low) 44)
                      ((purple comment thinking-xhigh) 45)
                      ((teal thinking-medium) 46)
                      (else 49))))
            (string-append "\x1b[" (number->string bg) "m"))
          (let ((fg (case (theme-role slot)
                      ((bg text strong tool-title bright) 39)
                      ((bg-alt user-bg bg-dim sel-bg dim muted tool-out
                        thinking thinking-off thinking-minimal) 90)
                      ((error thinking-max) 31)
                      ((success literal) 32)
                      ((warning change thinking-high) 33)
                      ((definition thinking-low) 34)
                      ((purple comment thinking-xhigh) 35)
                      ((teal thinking-medium) 36)
                      (else 39))))
            (string-append "\x1b[" (number->string fg) "m")))
      ((if background? rgb-bg-code rgb-fg-code) (palette-rgb slot))))

;; btop-style screen background: "" when transparent (default) or terminal palette,
;; or theme base00 background SGR when *theme-bg?* is enabled.
(define (theme-screen-bg-code)
  (if (and *theme-bg?* (not (string=? *palette-name* "terminal")))
      (theme-code 'bg #t)
      ""))

(define (theme-panel-bg-code)
  (cond
    ((string=? *palette-name* "terminal") "")
    ((eq? *panel-style* 'recessed) (theme-code 'bg-alt #t))
    (else (theme-screen-bg-code))))

;; Paint a full-row background code across `line`, re-applying `bg-code` after any
;; full SGR reset (\x1b[0m / \x1b[m) or background reset (\x1b[49m) so solid theme
;; backgrounds never develop dark gaps after nested ANSI resets.
(define (apply-row-bg line bg-code)
  (if (or (not (string? bg-code)) (string=? bg-code ""))
      line
      (let ((len (string-length line)))
        (let loop ((i 0) (start 0) (acc (list bg-code)))
          (if (>= i len)
              (string-concat-rev (if (< start len) (cons (substring line start len) acc) acc))
              (if (= (char->integer (string-ref line i)) 27)
                  (let ((esc-end (ansi-seq-end line i)))
                    (if esc-end
                        (let ((seq (substring line i esc-end)))
                          (if (or (string=? seq "\x1b[0m")
                                  (string=? seq "\x1b[m")
                                  (string=? seq "\x1b[49m"))
                              (let ((acc1 (if (< start i) (cons (substring line start i) acc) acc)))
                                (loop esc-end esc-end (cons bg-code (cons seq acc1))))
                              (loop esc-end start acc)))
                        (loop (+ i 1) start acc)))
                  (loop (+ i 1) start acc)))))))

;; Reset foreground only (\x1b[39m) so outer bold / background stays intact.
(define (theme-fg slot text)
  (if (string=? text "")
      ""
      (string-append (theme-code slot #f) text "\x1b[39m")))

(define (theme-bg slot text)
  (let ((restore (let ((sb (theme-screen-bg-code)))
                   (if (string=? sb "") "\x1b[49m" sb))))
    (string-append (theme-code slot #t) text restore)))

(define (theme-bold text)      (string-append "\x1b[1m" text "\x1b[22m"))
(define (theme-italic text)    (string-append "\x1b[3m" text "\x1b[23m"))
(define (theme-underline text) (string-append "\x1b[4m" text "\x1b[24m"))
(define (theme-strike text)    (string-append "\x1b[9m" text "\x1b[29m"))

;;; ---------------------------------------------------------------------------
;;; RGB gradient & ANSI Shadow startup logo (from ../pi-agent/extensions/startup-header)
;;; ---------------------------------------------------------------------------

(define (clamp-byte x)
  (max 0 (min 255 (inexact->exact (round x)))))

(define (mix-rgb a b factor)
  (vector (clamp-byte (+ (vector-ref a 0) (* (- (vector-ref b 0) (vector-ref a 0)) factor)))
          (clamp-byte (+ (vector-ref a 1) (* (- (vector-ref b 1) (vector-ref a 1)) factor)))
          (clamp-byte (+ (vector-ref a 2) (* (- (vector-ref b 2) (vector-ref a 2)) factor)))))

(define (lighten-rgb rgb amount)
  (mix-rgb rgb #(255 255 255) (max 0.0 (min 1.0 amount))))

(define (hsl-rgb hue sat light)
  (let* ((h (let ((m (- hue (* 360.0 (floor (/ hue 360.0))))))
              (if (< m 0.0) (+ m 360.0) m)))
         (chroma (* (- 1.0 (abs (- (* 2.0 light) 1.0))) sat))
         (hp (/ h 60.0))
         (hmod (- hp (* 2.0 (floor (/ hp 2.0)))))
         (x (* chroma (- 1.0 (abs (- hmod 1.0)))))
         (m (- light (/ chroma 2.0))))
    (receive (r g b)
        (cond
          ((< h 60.0)  (values chroma x 0.0))
          ((< h 120.0) (values x chroma 0.0))
          ((< h 180.0) (values 0.0 chroma x))
          ((< h 240.0) (values 0.0 x chroma))
          ((< h 300.0) (values x 0.0 chroma))
          (else        (values chroma 0.0 x)))
      (vector (clamp-byte (* (+ r m) 255.0))
              (clamp-byte (* (+ g m) 255.0))
              (clamp-byte (* (+ b m) 255.0))))))

;;; ---------------------------------------------------------------------------
;;; Thinking slider (ported from ../pi-agent/extensions/lib/ui/thinking-slider.ts)
;;; ---------------------------------------------------------------------------

(define (thinking-level-slot level)
  (cond
    ((not (string? level))       'thinking-off)
    ((string=? level "minimal")  'thinking-minimal)
    ((string=? level "low")      'thinking-low)
    ((string=? level "medium")   'thinking-medium)
    ((string=? level "high")     'thinking-high)
    ((string=? level "xhigh")    'thinking-xhigh)
    ((string=? level "max")      'thinking-max)
    (else                        'thinking-off)))

(define (thinking-slider-moving? level)
  (and (string? level)
       (or (string=? level "high")
           (string=? level "xhigh")
           (string=? level "max"))))

(define (slider-breathe now period)
  (- 0.5 (* 0.5 (cos (/ (* 6.283185307179586 now) period)))))

(define (slider-sweep now period delay-ms dur-ms span spread)
  (let ((at (- (modulo now period) delay-ms)))
    (if (or (< at 0) (>= at dur-ms))
        #f
        (- (* (/ at dur-ms) (+ span (* 2.0 spread))) spread))))

(define (slider-glow at center spread strength)
  (if (not center)
      0.0
      (* (max 0.0 (- 1.0 (/ (abs (- at center)) spread))) strength)))

;; Renders 3 lines:
;;   Faster         <note>         Smarter
;;   ┍━━━━━━━━┯━━━━━━━━━╉─────────┬────────┐
;;                    medium
(define (render-thinking-slider width levels level note now-ms-val)
  (let* ((track (max 24 (min 48 width)))
         (lvec (list->vector levels))
         (cnt (vector-length lvec))
         (stop-at (lambda (idx)
                    (if (> cnt 1)
                        (inexact->exact (round (/ (* idx (- track 1)) (- cnt 1))))
                        0)))
         (stops (let loop ((i 0) (acc '()))
                  (if (= i cnt) acc (loop (+ i 1) (cons (stop-at i) acc)))))
         (at (let loop ((i 0))
               (cond ((>= i cnt) -1)
                     ((and (string? level) (string=? (vector-ref lvec i) level)) i)
                     (else (loop (+ i 1))))))
         (active-level (and (>= at 0) level))
         (marker (if active-level (stop-at at) -1))
         (own (and active-level (palette-rgb (thinking-level-slot active-level))))
         (effect (and active-level (thinking-slider-moving? active-level) active-level))
         (level-rgbs (let ((v (make-vector cnt)))
                       (do ((i 0 (+ i 1))) ((= i cnt) v)
                         (vector-set! v i (palette-rgb (thinking-level-slot (vector-ref lvec i)))))))
         (start-rgb (palette-rgb 'dim))
         (rainbow (lambda (col #!optional (light 0.68))
                    (hsl-rgb (- (* col 11.0) (* now-ms-val 0.25)) 0.9 light)))
         (segment (lambda (col)
                    (let loop ((i 0))
                      (cond ((>= i cnt) (max 1 (- cnt 1)))
                            ((>= (stop-at i) col) (max 1 i))
                            (else (loop (+ i 1)))))))
         (gradient (lambda (col)
                     (if (< cnt 2)
                         #f
                         (let* ((idx (segment col))
                                (low (if (= idx 1) start-rgb (vector-ref level-rgbs (- idx 1))))
                                (high (vector-ref level-rgbs idx))
                                (left (stop-at (- idx 1)))
                                (denom (max 1 (- (stop-at idx) left))))
                           (mix-rgb low high (/ (- col left) denom))))))
         (track-light (lambda (col)
                        (cond
                          ((not effect) 0.0)
                          ((string=? effect "high")
                           (slider-glow col (slider-sweep now-ms-val 3200 0 1500 marker 2.0) 2.0 0.35))
                          ((string=? effect "xhigh")
                           (slider-glow col (slider-sweep now-ms-val 1800 0 650 marker 3.0) 3.0 0.6))
                          ((string=? effect "max")
                           (max (slider-glow col (slider-sweep now-ms-val 1300 0 1300 marker 3.0) 3.0 0.55)
                                (slider-glow col (slider-sweep (+ now-ms-val 650) 1300 0 1300 marker 3.0) 3.0 0.55)))
                          (else 0.0))))
         (pulse (if (and effect (string=? effect "xhigh"))
                    (* 0.25 (slider-breathe now-ms-val 1400.0))
                    0.0))
         (name-center (if (and effect (string=? effect "xhigh") active-level)
                          (slider-sweep now-ms-val 1800 600 450 (string-length active-level) 2.0)
                          #f))
         (paint (lambda (rgb col text)
                  (if (string=? *palette-name* "terminal")
                      (theme-fg (if (> (track-light col) 0) 'bright (thinking-level-slot active-level)) text)
                      (string-append (rgb-fg-code rgb) text "\x1b[39m"))))
         ;; Row 1: Faster ... note ... Smarter
         (nstr (or note ""))
         (room (- track 6 7)) ;; "Faster"=6, "Smarter"=7
         (nleft (if (and (> (string-length nstr) 0) (>= room (+ (string-length nstr) 4)))
                    (- (quotient (- track (string-length nstr)) 2) 6)
                    -1))
         (middle (if (>= nleft 0)
                     (string-append (make-string nleft #\space)
                                    nstr
                                    (make-string (max 0 (- room nleft (string-length nstr))) #\space))
                     (make-string (max 1 room) #\space)))
         (smarter (if (and effect (string=? effect "max"))
                      (let ((s "Smarter"))
                        (let loop ((i 0) (acc '()))
                          (if (= i (string-length s))
                              (string-concat-rev acc)
                              (loop (+ i 1)
                                    (cons (paint (rainbow (+ (- track 7) i)) (+ (- track 7) i) (string (string-ref s i))) acc)))))
                      (theme-fg 'dim "Smarter")))
         (header (string-append (theme-fg 'dim (string-append "Faster" middle)) smarter))
         ;; Row 2: Track rail
         (rail
          (let loop ((col 0) (acc '()) (rest '()))
            (if (= col track)
                (string-concat-rev
                 (if (null? rest)
                     acc
                     (cons (theme-fg 'dim (string-concat-rev rest)) acc)))
                (let ((is-stop? (if (memv col stops) #t #f))
                      (is-last? (= col (- track 1))))
                  (cond
                    ((= col marker)
                     (let* ((rgb (if (and effect (string=? effect "max"))
                                     (rainbow col)
                                     (and own (lighten-rgb own pulse))))
                            (glyph (cond ((= col 0) "┠") (is-last? "┫") (else "╉")))
                            (piece (if rgb (paint rgb col glyph) (theme-fg (thinking-level-slot active-level) glyph))))
                       (loop (+ col 1) (cons piece acc) rest)))
                    ((and (> marker 0) (< col marker))
                     (let* ((glyph (cond ((= col 0) "┍") (is-stop? "┯") (else "━")))
                            (rgb (if (and effect (string=? effect "max"))
                                     (rainbow col)
                                     (gradient col)))
                            (piece (if rgb
                                       (paint (lighten-rgb rgb (track-light col)) col glyph)
                                       (theme-fg (thinking-level-slot active-level) glyph))))
                       (loop (+ col 1) (cons piece acc) rest)))
                    (else
                     (let ((glyph (cond ((= col 0) "┌") (is-last? "┐") (is-stop? "┬") (else "─"))))
                       (loop (+ col 1) acc (cons glyph rest))))))))))
    ;; Row 3: Active level label under needle
    (if (not active-level)
        (let* ((msg (if (= cnt 0) "no levels for this model" ""))
               (pad (make-string (max 0 (quotient (- track (string-length msg)) 2)) #\space)))
          (list header rail (if (> (string-length msg) 0) (string-append pad (theme-fg 'dim msg)) "")))
        (let* ((llen (string-length active-level))
               (start (max 0 (min (- track llen) (- marker (quotient llen 2)))))
               (styled-name
                (if effect
                    (let loop ((i 0) (acc '()))
                      (if (= i llen)
                          (string-concat-rev acc)
                          (let* ((ch (string (string-ref active-level i)))
                                 (rgb (if (string=? effect "max")
                                          (rainbow (+ start i) 0.72)
                                          (lighten-rgb own (min 0.8 (+ pulse (slider-glow i name-center 2.0 0.7)))))))
                            (loop (+ i 1) (cons (paint rgb (+ start i) ch) acc)))))
                    (theme-fg (thinking-level-slot active-level) active-level))))
          (list header rail (string-append (make-string start #\space) (theme-bold styled-name)))))))

;;; ---------------------------------------------------------------------------
;;; The mark, shown while a session is empty: a collar, its ring, and the leash that
;;; runs from it under the name. A terminal too narrow for the leash gets the collar.
;;; Each row is its characters and, cell for cell, what they are: 1 leather, 2 the far
;;; side and the underside, 3 metal, 4 the name, 5 the line. Drawn once and cached.
;;; ---------------------------------------------------------------------------

(define *collar-mark-wide*
  '(("   ⢀⣀⣤⣤⣤⠤⠤⠤⠤⣤⣤⣤⣀⡀" . "00022222222222222")
    (" ⢰⠟⢉⠅ ⠐⠂ ⠐⠂ ⠐⠂ ⠨⡉⠻⡆" . "0222202202202202222")
    ("⣠⣾⣷⣦⣤⣄⣀⣀⢀⣀⣀⡀⣀⣀⣠⣤⣴⣾⣷⣄           █ █" . "1111111133331111111100000000000444")
    ("⠈⢻⡁⢊⣿⢟⡻⣿⢸⡿⢿⡇⣿⢟⡻⣿⡑⢈⡟⠁   ▄▀▀ ▄▀▄ █ █ ▄▀█ █▀" . "11111111333311111111000444444444444444444")
    (" ⠈⠻⢿⣿⣷⣾⣿⢸⣿⣿⡇⣿⣷⣾⣿⡿⠟⠁    ▀▄▄ ▀▄▀ █ █ ▀▄█ █" . "0111111133331111111000044444444444444444")
    ("     ⠈⠉⢩⣾⠟⠻⣷⡍⠉⠁" . "000001133333311")
    ("       ⢿⣇ ⢀⣸⡿" . "0000000330033")
    ("       ⠈⠻⢿⣿⣿⠁       let your agent off the leash. ⢠⡴⠖⠛⠳⢦⡄" . "000000033333300000005555555555555555555555555555501111111")
    ("           ⠙⠛⠻⠶⠶⢶⣤⣤⣤⣤⣤⣄⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣀⣤⣤⣤⣤⣤⣤⣤⣤⣤⣼⣦⣀⣀⣀⣤⠏" . "000000000001111111111111111111111111111111111111111111111")
    ("                      ⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉⠉          ⠉⠉⠉" . "0000000000000000000000111111111111111111110000000000111")))

(define *collar-mark-narrow*
  '(("   ⢀⣀⣤⣤⣤⠤⠤⠤⠤⣤⣤⣤⣀⡀" . "00022222222222222")
    (" ⢰⠟⢉⠅ ⠐⠂ ⠐⠂ ⠐⠂ ⠨⡉⠻⡆" . "0222202202202202222")
    ("⣠⣾⣷⣦⣤⣄⣀⣀⢀⣀⣀⡀⣀⣀⣠⣤⣴⣾⣷⣄" . "11111111333311111111")
    ("⠈⢻⡁⢊⣿⢟⡿⣿⢸⡿⢿⡇⣿⣟⣻⣿⡑⢈⡟⠁" . "11111111333311111111")
    (" ⠈⠻⢿⣿⣷⣿⣿⢸⣿⣿⡇⣿⣿⣿⣿⡿⠟⠁" . "0111111133331111111")
    ("     ⠈⠉⢩⣾⠟⠻⣷⡍⠉⠁" . "000001133333311")
    ("       ⢿⣇  ⣸⡿" . "0000000330033")
    ("       ⠈⠻⠷⠾⠟⠁" . "0000000333333")))

(define *startup-header-cache* #f)

(define (render-mark-row row)
  (let* ((s (car row)) (cls (cdr row)) (n (string-length cls)))
    (let loop ((i 0) (bi 0) (run-start 0) (cur #\0) (acc '()))
      (define (flush end-bi acc)
        (if (= run-start end-bi)
            acc
            (let ((seg (substring s run-start end-bi)))
              (cons (if (char=? cur #\0)
                        seg
                        (theme-fg (case cur
                                    ((#\1) 'accent)
                                    ((#\2) 'dim)
                                    ((#\5) 'muted)
                                    (else 'strong))
                                  seg))
                    acc))))
      (if (= i n)
          (string-concat-rev (flush bi acc))
          (receive (_ next) (utf8-decode-at s bi)
            (let ((c (string-ref cls i)))
              (if (char=? c cur)
                  (loop (+ i 1) next run-start cur acc)
                  (loop (+ i 1) next bi c (flush bi acc)))))))))

(define (mark-width rows)
  (list-max (map (lambda (r) (string-length (cdr r))) rows) 0))

(define (render-startup-header name width)
  (if (and *startup-header-cache* (= (car *startup-header-cache*) width))
      (cdr *startup-header-cache*)
      (let* ((rows (cond ((>= width (+ 2 (mark-width *collar-mark-wide*))) *collar-mark-wide*)
                         ((>= width (+ 2 (mark-width *collar-mark-narrow*))) *collar-mark-narrow*)
                         (else '())))
             (lines (if (null? rows)
                        '()
                        (append (list "")
                                (map (lambda (r) (string-append " " (render-mark-row r))) rows)
                                (list "")))))
        (set! *startup-header-cache* (cons width lines))
        lines)))

;;; ---------------------------------------------------------------------------
;;; Clean-copy zero-width OSC-8 markers (verbatim semantics from clean-copy.ts)
;;; ---------------------------------------------------------------------------

(define CC-MARK "\x1b]8;id=pcc;\x07")
(define CC-END  "\x1b]8;id=pce;\x07")
(define CC-SKIP "\x1b]8;id=pcs;\x07")
(define CC-JOIN "\x1b]8;id=pcj;\x07")
(define CC-WRAP "\x1b]8;id=pcw;\x07")
(define CC-WORD "\x1b]8;id=pcb;\x07")
;; Private intra-wrap markers; never leave cc-wrap-prose.
(define CC-SPACE "\x1b]7377;pcs\x07")
(define CC-LINE  "\x1b]7377;pcl\x07")

(define (cc-table-mark id line-idx)
  (string-append "\x1b]8;id=pct" id "." (number->string line-idx) ";\x07"))

;; Parse \x1b]8;id=pct<id>.<idx>;\x07 from line.
;; Returns (vector table-id line-index table-left-col) or #f.
(define (cc-parse-table-mark line)
  (let ((pos (str-index-of line "\x1b]8;id=pct")))
    (if (not pos)
        #f
        (let* ((start (+ pos 10))
               (semi (str-index-of line ";\x07" start)))
          (if (not semi)
              #f
              (let* ((payload (substring line start semi))
                     (dot (str-index-of payload ".")))
                (if (not dot)
                    #f
                    (let ((tid (substring payload 0 dot))
                          (idx (string->number (substring payload (+ dot 1)))))
                      (if (not idx)
                          #f
                          (vector tid idx (visible-width (substring line 0 pos))))))))))))

(define (cc-has-table-mark? line)
  (str-contains? line "\x1b]8;id=pct"))

;; Mark runs of spaces between visible text and line starts for cc-wrap-prose.
(define (cc-mark-spaces line)
  (let ((len (string-length line)))
    (let loop ((i 0) (start 0) (seen-vis? #f) (acc (list CC-LINE)))
      (define (flush end a)
        (if (< start end) (cons (substring line start end) a) a))
      (if (>= i len)
          (string-concat-rev (flush len acc))
          (let ((b (char->integer (string-ref line i))))
            (cond
              ((= b 27)
               (let ((esc-end (ansi-seq-end line i)))
                 (if esc-end
                     (loop esc-end start seen-vis? acc)
                     (loop (+ i 1) start #t acc))))
              ((= b 32)
               (let scan ((j (+ i 1)))
                 (if (and (< j len) (= (char->integer (string-ref line j)) 32))
                     (scan (+ j 1))
                     (let ((has-next? (and (< j len)
                                           (not (char=? (string-ref line j) #\newline))
                                           (not (char=? (string-ref line j) #\return)))))
                       (if (and seen-vis? has-next?)
                           (loop j i seen-vis? (cons CC-SPACE (flush i acc)))
                           (loop j start seen-vis? acc))))))
              ((= b 10)
               (loop (+ i 1) (+ i 1) #f (cons CC-LINE (cons "\n" (flush i acc)))))
              (else
               (loop (+ i 1) start #t acc))))))))

;; Does row end with CC-SPACE followed only by ANSI sequences / spaces?
(define (cc-wrapped-end? row)
  (let ((pos (str-last-index-of row CC-SPACE)))
    (if (not pos)
        #f
        (let ((tail (substring row (+ pos (string-length CC-SPACE)))))
          (string=? (str-trim (strip-terminal-sequences tail)) "")))))

(define (cc-wrap-prose line width)
  (let ((wrapped (wrap-text-with-ansi (cc-mark-spaces line) (max 1 width))))
    (let loop ((rows wrapped) (prev "") (acc '()))
      (if (null? rows)
          (reverse acc)
          (let* ((row (car rows))
                 (clean (str-replace-all (str-replace-all row CC-SPACE "") CC-LINE ""))
                 (has-line? (str-contains? row CC-LINE))
                 (blank? (string=? (str-trim (strip-terminal-sequences clean)) ""))
                 (marked (if (or has-line? blank?)
                             clean
                             (string-append (if (cc-wrapped-end? prev) CC-WRAP CC-WORD) clean))))
            (loop (cdr rows) row (cons marked acc)))))))

;; Hard-wrap code line in O(N) using byte-range slices, keeping every character
;; and carrying active SGR across wrapped rows.
(define (cc-hard-wrap line width)
  (if (or (<= width 0) (<= (visible-width line) width))
      (list line)
      (let ((len (string-length line)))
        (let loop ((i 0) (seg-start 0) (prefix "") (cells 0) (active "") (rows '()))
          (if (>= i len)
              (let ((tail (if (< seg-start len) (substring line seg-start len) "")))
                (reverse (cons (if (string=? prefix "") tail (string-append prefix tail)) rows)))
              (let ((b (char->integer (string-ref line i))))
                (cond
                  ((= b 27)
                   (let* ((esc-end (or (ansi-seq-end line i) (+ i 1)))
                          (seq (substring line i esc-end))
                          (next-active (if (ansi-sgr? seq)
                                           (if (string=? seq "\x1b[39m") "" (sgr-accumulate active seq))
                                           active)))
                     (loop esc-end seg-start prefix cells next-active rows)))
                  ((and (>= b 32) (< b 127))
                   (if (and (> (+ cells 1) width) (> cells 0))
                       (let ((closed (string-append prefix
                                                    (substring line seg-start i)
                                                    (if (string=? active "") "" "\x1b[0m"))))
                         (loop (+ i 1) i active 1 active (cons closed rows)))
                       (loop (+ i 1) seg-start prefix (+ cells 1) active rows)))
                  (else
                   (receive (cp next) (utf8-decode-at line i)
                     (let ((w (char-wcwidth cp)))
                       (if (and (> (+ cells w) width) (> cells 0))
                           (let ((closed (string-append prefix
                                                        (substring line seg-start i)
                                                        (if (string=? active "") "" "\x1b[0m"))))
                             (loop next i active w active (cons closed rows)))
                           (loop next seg-start prefix (+ cells w) active rows))))))))))))

;; Insert CC-MARK after leading `col` margin spaces (or at start when col=0).
(define (cc-mark-margin line col)
  (if (<= col 0)
      (string-append CC-MARK line)
      (let ((len (string-length line)))
        (let loop ((i 0) (cells 0))
          (cond
            ((>= cells col)
             (string-append (substring line 0 i) CC-MARK (substring line i)))
            ((>= i len) line)
            (else
             (let ((esc-end (ansi-seq-end line i)))
               (if esc-end
                   (loop esc-end cells)
                   (if (char=? (string-ref line i) #\space)
                       (loop (+ i 1) (+ cells 1))
                       line)))))))))

;;; ---------------------------------------------------------------------------
;;; Box-drawn Markdown table registry & cell-aware selection (table-selection.ts)
;;; ---------------------------------------------------------------------------

(define-record-type table-source
  (make-table-source id markdown rows plain-rows align-cells align-row
                     line-row last-border-line borders)
  table-source?
  (id               tbl-id)
  (markdown         tbl-markdown)
  (rows             tbl-rows)             ;; vector of vectors of markdown-escaped strings
  (plain-rows       tbl-plain-rows)       ;; vector of vectors of plain rendered cell strings
  (align-cells      tbl-align-cells)      ;; vector of "---" | ":---" | ":---:" | "---:"
  (align-row        tbl-align-row)        ;; "| :--- | ... |"
  (line-row         tbl-line-row)         ;; vector: logical row idx (0=hdr, 1..N=body, -1=border)
  (last-border-line tbl-last-border-line)
  (borders          tbl-borders))         ;; vector of table-relative column indices of ┌/┬/┐

(define *max-tables* 256)
(define *table-map* (make-hash-table equal?))
(define *table-order* '())

(define (tbl-lookup id)
  (hash-table-ref/default *table-map* id #f))

(define (tbl-register! src)
  (let ((id (tbl-id src)))
    (hash-table-set! *table-map* id src)
    (set! *table-order* (cons id (filter (lambda (x) (not (string=? x id))) *table-order*)))
    (when (> (length *table-order*) *max-tables*)
      (let* ((rev (reverse *table-order*))
             (evict (car rev)))
        (hash-table-delete! *table-map* evict)
        (set! *table-order* (reverse (cdr rev)))))
    id))

(define (tbl-format-pipe-row cells-list)
  (string-append "| " (str-join cells-list " | ") " |"))

(define (tbl-align-spec align)
  (case align
    ((left)   ":---")
    ((center) ":---:")
    ((right)  "---:")
    (else     "---")))

(define (tbl-align-cell text width align)
  (let* ((space (max 0 (- width (visible-width text))))
         (left (case align
                 ((right)  space)
                 ((center) (quotient space 2))
                 (else     0))))
    (string-append (make-string left #\space) text (make-string (- space left) #\space))))

(define (tbl-escape-md-cell s)
  (let* ((t (str-trim (str-replace-all (str-replace-all s "\r\n" " ") "\n" " ")))
         (len (string-length t)))
    (let loop ((i 0) (start 0) (acc '()))
      (if (>= i len)
          (if (null? acc)
              t
              (string-concat-rev (if (< start len) (cons (substring t start len) acc) acc)))
          (if (and (char=? (string-ref t i) #\|)
                   (not (and (> i 0) (char=? (string-ref t (- i 1)) #\\))))
              (loop (+ i 1) (+ i 1)
                    (cons "\\|" (if (< start i) (cons (substring t start i) acc) acc)))
              (loop (+ i 1) start acc))))))

(define (tbl-unescape-pipe s)
  (str-replace-all s "\\|" "|"))

(define (tbl-col-at-left-edge borders rel-col)
  (let ((ncols (- (vector-length borders) 1)))
    (cond
      ((>= rel-col (vector-ref borders ncols)) ncols)
      ((<= rel-col (vector-ref borders 0)) 0)
      (else
       (let loop ((c 0))
         (cond
           ((= c ncols) ncols)
           ((< rel-col (vector-ref borders (+ c 1))) c)
           (else (loop (+ c 1)))))))))

(define (tbl-col-at-right-edge borders rel-col)
  (let ((ncols (- (vector-length borders) 1)))
    (cond
      ((<= rel-col (vector-ref borders 0)) -1)
      ((>= rel-col (vector-ref borders ncols)) (- ncols 1))
      (else
       (let loop ((c 0))
         (cond
           ((= c ncols) (- ncols 1))
           ((<= rel-col (vector-ref borders (+ c 1))) c)
           (else (loop (+ c 1)))))))))

;; Selection point: (vector row col boundary? scroll?)
(define (sel-pt row col #!optional (boundary? #f))
  (vector row col boundary?))
(define (sel-pt-row p) (vector-ref p 0))
(define (sel-pt-col p) (vector-ref p 1))
(define (sel-pt-boundary? p) (vector-ref p 2))

(define (sel-normalize a b)
  (if (or (< (sel-pt-row a) (sel-pt-row b))
          (and (= (sel-pt-row a) (sel-pt-row b))
               (< (sel-pt-col a) (sel-pt-col b))))
      (cons a b)
      (cons b a)))

(define (sel-columns line row sel-start sel-end min-col max-col)
  (let* ((lw (visible-width line))
         (s0 (max 0 min-col))
         (e0 (min lw max-col))
         (start (if (= row (sel-pt-row sel-start))
                    (min (sel-pt-col sel-start) lw)
                    s0))
         (end (if (= row (sel-pt-row sel-end))
                  (if (sel-pt-boundary? sel-end)
                      (min (sel-pt-col sel-end) lw)
                      (min (+ (sel-pt-col sel-end) 1) lw))
                  e0)))
    (cons (max min-col start) (min max-col end))))

;; Resolve selection inside one box-drawn table.
;; source-vec: vector of lines.
;; Returns: #f | 'empty
;;        | (vector 'substring table-top src line-idx cell-min cell-max)
;;        | (vector 'cells table-top table-left src row-from row-to col-from col-to full-table?)
(define (resolve-table-selection source-vec sel-start sel-end)
  (let ((n (vector-length source-vec))
        (sr (sel-pt-row sel-start))
        (er (sel-pt-row sel-end)))
    (if (or (< sr 0) (>= sr n) (< er 0) (>= er n))
        #f
        (let ((sm (cc-parse-table-mark (vector-ref source-vec sr)))
              (em (cc-parse-table-mark (vector-ref source-vec er))))
          (if (or (not sm) (not em) (not (string=? (vector-ref sm 0) (vector-ref em 0))))
              #f
              (let* ((tid (vector-ref sm 0))
                     (sli (vector-ref sm 1))
                     (eli (vector-ref em 1))
                     (table-top (- sr sli))
                     (src (tbl-lookup tid)))
                (if (or (not (= (- er eli) table-top))
                        (not src)
                        (< (vector-length (tbl-borders src)) 2)
                        (= (vector-length (tbl-rows src)) 0)
                        (> sli eli))
                    #f
                    (if (and (= sr er)
                             (sel-pt-boundary? sel-end)
                             (<= (sel-pt-col sel-end) (sel-pt-col sel-start)))
                        'empty
                        (let* ((lrow (tbl-line-row src))
                               (lrow-len (vector-length lrow))
                               (bounds
                                (let loop ((i sli) (rf 1000000) (rt -1))
                                  (if (> i eli)
                                      (cons rf rt)
                                      (let ((r (if (and (>= i 0) (< i lrow-len))
                                                   (vector-ref lrow i) -1)))
                                        (if (>= r 0)
                                            (loop (+ i 1) (min rf r) (max rt r))
                                            (loop (+ i 1) rf rt))))))
                               (row-from (car bounds))
                               (row-to (cdr bounds)))
                          (if (< row-to 0)
                              'empty
                              (let* ((borders (tbl-borders src))
                                     (ncols (- (vector-length borders) 1))
                                     (last-col (- ncols 1))
                                     (table-left (vector-ref sm 2))
                                     (rel-start (- (sel-pt-col sel-start) table-left))
                                     (end-scol (if (sel-pt-boundary? sel-end)
                                                   (- (sel-pt-col sel-end) 1)
                                                   (sel-pt-col sel-end)))
                                     (rel-end (- end-scol table-left))
                                     (left-rel (if (= sli eli) rel-start (min rel-start rel-end)))
                                     (right-rel (if (= sli eli) rel-end (max rel-start rel-end)))
                                     (col-from (tbl-col-at-left-edge borders left-rel))
                                     (col-to (tbl-col-at-right-edge borders right-rel))
                                     (valid-cols (and (<= col-from col-to) (>= col-from 0) (< col-to ncols)))
                                     (full-table?
                                      (and (= sli 0)
                                           (>= eli (tbl-last-border-line src))
                                           (>= (tbl-last-border-line src) 0)
                                           (not (and valid-cols (= col-from col-to) (> ncols 1))))))
                                (cond
                                  ((< row-from row-to)
                                   (if (and valid-cols (= col-from col-to))
                                       (vector 'cells table-top table-left src row-from row-to col-from col-to #f)
                                       (vector 'cells table-top table-left src row-from row-to 0 last-col full-table?)))
                                  (full-table?
                                   (vector 'cells table-top table-left src row-from row-to 0 last-col #t))
                                  ((not valid-cols) 'empty)
                                  (else
                                   (let ((full-line-1col?
                                          (and (= ncols 1)
                                               (sel-pt-boundary? sel-end)
                                               (<= left-rel (vector-ref borders 0))
                                               (>= right-rel (vector-ref borders 1)))))
                                     (if (and (= sli eli) (= col-from col-to) (not full-line-1col?))
                                         (vector 'substring table-top src sli
                                                 (+ table-left (vector-ref borders col-from) 1)
                                                 (+ table-left (vector-ref borders (+ col-from 1))))
                                         (vector 'cells table-top table-left src row-from row-to col-from col-to #f))))))))))))))))

(define (tbl-format-selection plan)
  (let* ((src (vector-ref plan 3))
         (row-from (vector-ref plan 4))
         (row-to (vector-ref plan 5))
         (col-from (vector-ref plan 6))
         (col-to (vector-ref plan 7))
         (full? (vector-ref plan 8))
         (rows (tbl-rows src))
         (plain (tbl-plain-rows src))
         (nrows (vector-length rows))
         (ncols (- (vector-length (tbl-borders src)) 1))
         (all-cols? (and (= col-from 0) (= col-to (- ncols 1))))
         (every-row? (and (> nrows 1) (= row-from 0) (= row-to (- nrows 1)))))
    (define (row-slice r c1 c2)
      (let ((rv (vector-ref rows r)))
        (let loop ((c c1) (acc '()))
          (if (> c c2) (reverse acc) (loop (+ c 1) (cons (vector-ref rv c) acc))))))
    (cond
      ((or full? (and all-cols? every-row?)) (tbl-markdown src))
      ((= row-from row-to)
       (if (= col-from col-to)
           (vector-ref (vector-ref plain row-from) col-from)
           (tbl-format-pipe-row (row-slice row-from col-from col-to))))
      ((= col-from col-to)
       (if (> row-from 0)
           (str-join
            (let loop ((r row-from) (acc '()))
              (if (> r row-to)
                  (reverse acc)
                  (loop (+ r 1) (cons (vector-ref (vector-ref plain r) col-from) acc))))
            "\n")
           (let ((hdr (tbl-format-pipe-row (list (vector-ref (vector-ref rows 0) col-from))))
                 (aln (tbl-format-pipe-row (list (vector-ref (tbl-align-cells src) col-from)))))
             (str-join
              (cons hdr
                    (cons aln
                          (let loop ((r 1) (acc '()))
                            (if (> r row-to)
                                (reverse acc)
                                (loop (+ r 1)
                                      (cons (tbl-format-pipe-row
                                             (list (vector-ref (vector-ref rows r) col-from)))
                                            acc))))))
              "\n"))))
      (else
       (let ((body
              (let loop ((r row-from) (acc '()))
                (if (> r row-to)
                    (reverse acc)
                    (loop (+ r 1)
                          (cons (tbl-format-pipe-row (vector->list (vector-ref rows r))) acc))))))
         (str-join (if (= row-from 0)
                       (cons (car body) (cons (tbl-align-row src) (cdr body)))
                       body)
                   "\n"))))))

;; Format a table run encountered inside a cross-block selection.
;; run: list of (vector line from-col to-col line-index)
(define (tbl-extract-run src run)
  (let* ((borders (tbl-borders src))
         (ncols (- (vector-length borders) 1))
         (lrow (tbl-line-row src))
         (covered (make-hash-table =)))
    (for-each
     (lambda (item)
       (let* ((line (vector-ref item 0))
              (from (vector-ref item 1))
              (to (vector-ref item 2))
              (idx (vector-ref item 3))
              (r (if (and (>= idx 0) (< idx (vector-length lrow))) (vector-ref lrow idx) -1)))
         (when (>= r 0)
           (let* ((m (cc-parse-table-mark line))
                  (tleft (if m (vector-ref m 2) 0)))
             (do ((c 0 (+ c 1)))
                 ((= c ncols))
               (let ((cf (max from (+ tleft (vector-ref borders c) 1)))
                     (ct (min to (+ tleft (vector-ref borders (+ c 1))))))
                 (when (> ct cf)
                   (let ((sl (strip-terminal-sequences (slice-by-column line cf (- ct cf) #t))))
                     (when (> (string-length (str-trim sl)) 0)
                       (let ((prev (hash-table-ref/default covered r '())))
                         (unless (memv c prev)
                           (hash-table-set! covered r (cons c prev)))))))))))))
     run)
    (let ((rkeys (sort (hash-table-keys covered) <)))
      (if (null? rkeys)
          ""
          (let* ((first-idx (vector-ref (car run) 3))
                 (last-idx (vector-ref (last run) 3))
                 (full? (and (= first-idx 0)
                             (>= last-idx (tbl-last-border-line src))
                             (>= (tbl-last-border-line src) 0)))
                 (nrows (vector-length (tbl-rows src)))
                 (every-row? (and (> nrows 1) (= (car rkeys) 0) (= (last rkeys) (- nrows 1)))))
            (cond
              ((or full? every-row?) (tbl-markdown src))
              ((= (length rkeys) 1)
               (let* ((r (car rkeys))
                      (cols (sort (hash-table-ref covered r) <)))
                 (if (> (length cols) 1)
                     (let ((rv (vector-ref (tbl-rows src) r)))
                       (tbl-format-pipe-row (map (lambda (c) (vector-ref rv c)) cols)))
                     (let* ((c (car cols))
                            (row-run (filter (lambda (it)
                                               (let ((i (vector-ref it 3)))
                                                 (and (>= i 0) (< i (vector-length lrow))
                                                      (= (vector-ref lrow i) r))))
                                             run)))
                       (if (= (length row-run) 1)
                           (let* ((it (car row-run))
                                  (line (vector-ref it 0))
                                  (m (cc-parse-table-mark line))
                                  (tleft (if m (vector-ref m 2) 0))
                                  (cf (max (vector-ref it 1) (+ tleft (vector-ref borders c) 1)))
                                  (ct (min (vector-ref it 2) (+ tleft (vector-ref borders (+ c 1))))))
                             (if (<= ct cf)
                                 ""
                                 (str-trim (strip-terminal-sequences (slice-by-column line cf (- ct cf) #t)))))
                           (vector-ref (vector-ref (tbl-plain-rows src) r) c))))))
              (else
               (let ((out (map (lambda (r) (tbl-format-pipe-row (vector->list (vector-ref (tbl-rows src) r))))
                               rkeys)))
                 (str-join (if (= (car rkeys) 0)
                               (cons (car out) (cons (tbl-align-row src) (cdr out)))
                               out)
                           "\n")))))))))

;;; ---------------------------------------------------------------------------
;;; Visual selection highlighting & clean-copy extraction
;;; ---------------------------------------------------------------------------

;; Wrap visible spans in reverse video, or in what the SGR sequences `on` and `off` stand for,
;; re-applying `on` after any nested SGR sequence so highlighting survives inner color resets.
(define (apply-selection-highlight text #!optional (on "\x1b[7m") (off "\x1b[27m"))
  (let ((len (string-length text)))
    (let loop ((i 0) (start 0) (acc (list on)))
      (if (>= i len)
          (string-concat-rev (cons off (if (< start len) (cons (substring text start len) acc) acc)))
          (if (= (char->integer (string-ref text i)) 27)
              (let ((esc-end (ansi-seq-end text i)))
                (if esc-end
                    (let ((seq (substring text i esc-end)))
                      (if (ansi-sgr? seq)
                          (let ((acc1 (if (< start i) (cons (substring text start i) acc) acc)))
                            (loop esc-end esc-end (cons on (cons seq acc1))))
                          (loop esc-end start acc)))
                    (loop (+ i 1) start acc)))
              (loop (+ i 1) start acc))))))

(define (highlight-line-range line start-col end-col #!optional (on "\x1b[7m") (off "\x1b[27m"))
  (let* ((lw (visible-width line))
         (sc (max 0 (min start-col lw)))
         (ec (max sc (min end-col lw))))
    (if (<= ec sc)
        line
        (string-append
         (slice-by-column line 0 sc #t)
         (apply-selection-highlight (slice-by-column line sc (- ec sc) #t) on off)
         (slice-by-column line ec (max 0 (- lw ec)) #t)))))

;; Apply selection highlight to viewport lines (vector of strings).
;; source-vec: full scroll content vector; scroll-top: top content row of viewport;
;; box-x, box-y: viewport offset on screen.
(define (apply-selection-to-screen screen-vec source-vec sel-start sel-end
                                   scroll-top box-x box-y min-row max-row min-col max-col)
  (let* ((plan (resolve-table-selection source-vec sel-start sel-end))
         (n (vector-length screen-vec))
         (out (vector-copy screen-vec)))
    (cond
      ((eq? plan 'empty) out)
      ((and (vector? plan) (eq? (vector-ref plan 0) 'substring))
       (let* ((table-top (vector-ref plan 1))
              (line-idx (vector-ref plan 3))
              (cell-min (max min-col (+ box-x (vector-ref plan 4))))
              (cell-max (min max-col (+ box-x (vector-ref plan 5))))
              (content-row (+ table-top line-idx))
              (srow (+ box-y (- content-row scroll-top))))
         (when (and (>= srow min-row) (<= srow max-row) (< srow n) (> cell-max cell-min))
           (let* ((line (vector-ref out srow))
                  (ss (sel-pt (+ box-y (- (sel-pt-row sel-start) scroll-top))
                              (+ box-x (sel-pt-col sel-start))
                              (sel-pt-boundary? sel-start)))
                  (se (sel-pt (+ box-y (- (sel-pt-row sel-end) scroll-top))
                              (+ box-x (sel-pt-col sel-end))
                              (sel-pt-boundary? sel-end)))
                  (cols (sel-columns line srow ss se cell-min cell-max)))
             (vector-set! out srow (highlight-line-range line (car cols) (cdr cols)))))
         out))
      ((and (vector? plan) (eq? (vector-ref plan 0) 'cells))
       (let* ((table-top (vector-ref plan 1))
              (table-left (vector-ref plan 2))
              (src (vector-ref plan 3))
              (row-from (vector-ref plan 4))
              (row-to (vector-ref plan 5))
              (col-from (vector-ref plan 6))
              (col-to (vector-ref plan 7))
              (borders (tbl-borders src))
              (lrow (tbl-line-row src))
              (lrow-len (vector-length lrow))
              (sc (max min-col (+ box-x table-left (vector-ref borders col-from) 1)))
              (ec (min max-col (+ box-x table-left (vector-ref borders (+ col-to 1))))))
         (do ((srow min-row (+ srow 1)))
             ((or (> srow max-row) (>= srow n)) out)
           (let* ((crow (+ scroll-top (- srow box-y)))
                  (li (- crow table-top)))
             (when (and (>= li 0) (< li lrow-len))
               (let ((lr (vector-ref lrow li)))
                 (when (and (>= lr row-from) (<= lr row-to))
                   (vector-set! out srow (highlight-line-range (vector-ref out srow) sc ec)))))))))
      (else
       ;; Standard linear selection
       (let ((ss (sel-pt (+ box-y (- (sel-pt-row sel-start) scroll-top))
                         (+ box-x (sel-pt-col sel-start))
                         (sel-pt-boundary? sel-start)))
             (se (sel-pt (+ box-y (- (sel-pt-row sel-end) scroll-top))
                         (+ box-x (sel-pt-col sel-end))
                         (sel-pt-boundary? sel-end))))
         (do ((srow (max min-row (sel-pt-row ss)) (+ srow 1)))
             ((or (> srow max-row) (> srow (sel-pt-row se)) (>= srow n)) out)
           (let* ((line (vector-ref out srow))
                  (cols (sel-columns line srow ss se min-col max-col)))
             (vector-set! out srow (highlight-line-range line (car cols) (cdr cols))))))))))

;; Extract clean-copied text from `source-vec` given normalized `sel-start`..`sel-end`.
;; Returns string or #f if selection is empty.
(define (extract-clean-selection source-vec sel-start sel-end)
  (let ((n (vector-length source-vec))
        (sr (sel-pt-row sel-start))
        (er (sel-pt-row sel-end)))
    (if (or (< sr 0) (>= sr n) (< er 0) (>= er n)
            ;; both ends on one cell: a click, which the screen shows as no selection
            (and (= sr er) (= (sel-pt-col sel-start) (sel-pt-col sel-end))))
        #f
        (let ((plan (resolve-table-selection source-vec sel-start sel-end)))
          (cond
            ((eq? plan 'empty) #f)
            ((and (vector? plan) (eq? (vector-ref plan 0) 'substring))
             (let* ((line (vector-ref source-vec sr))
                    (cmin (vector-ref plan 4))
                    (cmax (vector-ref plan 5))
                    (cols (sel-columns line sr sel-start sel-end cmin cmax)))
               (if (<= (cdr cols) (car cols))
                   #f
                   (let ((txt (str-trim (strip-terminal-sequences
                                         (slice-by-column line (car cols) (- (cdr cols) (car cols)) #t)))))
                     (if (> (string-length txt) 0) txt #f)))))
            ((and (vector? plan) (eq? (vector-ref plan 0) 'cells))
             (let ((txt (tbl-format-selection plan)))
               (if (> (string-length txt) 0) txt #f)))
            (else
             ;; General clean-copy extraction over rows [sr..er]
             (let* ((raw-rows
                     (let loop ((r sr) (acc '()))
                       (if (> r er)
                           (reverse acc)
                           (let* ((line (vector-ref source-vec r))
                                  (cols (sel-columns line r sel-start sel-end 0 (visible-width line))))
                             (loop (+ r 1) (cons (vector line (car cols) (cdr cols)) acc))))))
                    (kept (filter (lambda (it) (not (str-contains? (vector-ref it 0) CC-SKIP))) raw-rows))
                    ;; Map each row to (vector text join? wrap? word? table-id cut-vec)
                    (parsed
                     (map (lambda (it)
                            (let* ((line (vector-ref it 0))
                                   (s (vector-ref it 1))
                                   (e (vector-ref it 2))
                                   (mpos (str-last-index-of line CC-MARK))
                                   (epos (str-index-of line CC-END))
                                   (from (max s (if mpos (visible-width (substring line 0 mpos)) 0)))
                                   (to (if epos (min e (visible-width (substring line 0 epos))) e))
                                   (tm (cc-parse-table-mark line))
                                   (txt (copy-columns line from (max from to))))
                              (vector txt
                                      (str-contains? line CC-JOIN)
                                      (str-contains? line CC-WRAP)
                                      (str-contains? line CC-WORD)
                                      (and tm (vector-ref tm 0))
                                      (vector line from to (if tm (vector-ref tm 1) -1)))))
                          kept))
                    ;; Collapse contiguous runs belonging to the same table
                    (collapsed
                     (let loop ((xs parsed) (acc '()))
                       (if (null? xs)
                           (reverse acc)
                           (let ((cur (car xs)))
                             (if (not (vector-ref cur 4))
                                 (loop (cdr xs) (cons cur acc))
                                 (let ((tid (vector-ref cur 4)))
                                   (let gather ((ys (cdr xs))
                                                (prev-idx (vector-ref (vector-ref cur 5) 3))
                                                (run (list (vector-ref cur 5))))
                                     (if (and (pair? ys)
                                              (equal? (vector-ref (car ys) 4) tid)
                                              (> (vector-ref (vector-ref (car ys) 5) 3) prev-idx))
                                         (gather (cdr ys)
                                                 (vector-ref (vector-ref (car ys) 5) 3)
                                                 (cons (vector-ref (car ys) 5) run))
                                         (let* ((src (tbl-lookup tid))
                                                (cuts (reverse run))
                                                (fmt (cond
                                                       (src (tbl-extract-run src cuts))
                                                       ((drawing-copy tid))
                                                       (else
                                                        (str-join (map (lambda (c)
                                                                         (strip-terminal-sequences
                                                                          (slice-by-column (vector-ref c 0)
                                                                                           (vector-ref c 1)
                                                                                           (max 0 (- (vector-ref c 2) (vector-ref c 1)))
                                                                                           #t)))
                                                                       cuts)
                                                                  "\n")))))
                                           (loop ys
                                                 (if (> (string-length fmt) 0)
                                                     (cons (vector fmt #f #f #f #f #f) acc)
                                                     acc)))))))))))
                    ;; Rejoin wrapped prose & hard-wrapped code lines
                    (result
                     (let loop ((xs collapsed) (first? #t) (acc '()))
                       (if (null? xs)
                           (string-concat-rev acc)
                           (let* ((row (car xs))
                                  (next-join? (and (pair? (cdr xs)) (vector-ref (cadr xs) 1)))
                                  (raw-txt (vector-ref row 0))
                                  (txt (if next-join? raw-txt (str-trim-right raw-txt)))
                                  (join? (vector-ref row 1))
                                  (wrap? (vector-ref row 2))
                                  (word? (vector-ref row 3)))
                             (cond
                               (first? (loop (cdr xs) #f (list txt)))
                               ((or wrap? word?)
                                (let* ((t2 (str-trim-left txt))
                                       (acc1 (let trim-acc ((a acc))
                                               (if (null? a)
                                                   '()
                                                   (let ((h (str-trim-right (car a))))
                                                     (if (string=? h "")
                                                         (trim-acc (cdr a))
                                                         (cons h (cdr a)))))))
                                       (acc2 (if (and wrap? (pair? acc1) (> (string-length t2) 0))
                                                 (cons t2 (cons " " acc1))
                                                 (cons t2 acc1))))
                                  (loop (cdr xs) #f acc2)))
                               (else
                                (loop (cdr xs) #f
                                      (if join?
                                          (cons txt acc)
                                          (cons txt (cons "\n" acc)))))))))))
               (if (> (string-length result) 0) result #f))))))))

;;; ---------------------------------------------------------------------------
;;; Markdown inline & block parser + renderer (`lines` fenced code blocks)
;;; ---------------------------------------------------------------------------

;; A URL a click may open: http(s) or file, printable ASCII only. A Markdown link
;; prints its URL beside its label, so the target of a file link is always seen.
(define (safe-link-url? url)
  (and (string? url)
       (or (str-prefix? "https://" url) (str-prefix? "http://" url) (str-prefix? "file://" url))
       (> (string-length url) 8)
       (let loop ((i 0))
         (or (= i (string-length url))
             (let ((b (char->integer (string-ref url i))))
               (and (> b 32) (< b 127) (loop (+ i 1))))))))

;; Emit an OSC-8 clickable hyperlink (empty params so it never collides with
;; clean-copy id=pc* markers). Only safe URLs are emitted.
(define (osc8-link url label)
  (if (safe-link-url? url)
      (string-append "\x1b]8;;" url "\x07" label "\x1b]8;;\x07")
      label))

(define (md-scan-bare-url text start)
  (let ((len (string-length text)))
    (if (not (or (and (<= (+ start 8) len) (string=? (substring text start (+ start 8)) "https://"))
                 (and (<= (+ start 7) len) (string=? (substring text start (+ start 7)) "http://"))))
        #f
        (let loop ((j start))
          (if (or (>= j len)
                  (let ((c (string-ref text j)))
                    (or (char-whitespace? c) (memv c '(#\< #\> #\" #\' #\` #\] #\) #\escape)))))
              ;; Trim trailing sentence punctuation
              (let trim ((e j))
                (if (and (> e start)
                         (memv (string-ref text (- e 1)) '(#\. #\, #\; #\: #\! #\?)))
                    (trim (- e 1))
                    (and (> e (+ start 8)) e)))
              (loop (+ j 1)))))))

;; How many backticks begin s.
(define (md-backtick-run s)
  (let loop ((i 0))
    (if (and (< i (string-length s)) (char=? (string-ref s i) #\`)) (loop (+ i 1)) i)))

;; A line that is only an image, ![alt](target), the target perhaps in <> or with a
;; "title" after it. -> (alt . target) or #f
(define (md-image-line trimmed)
  (let ((n (string-length trimmed))
        (mid (and (str-prefix? "![" trimmed) (str-index-of trimmed "](" 2))))
    (and mid
         (char=? (string-ref trimmed (- n 1)) #\))
         (let* ((dest (str-trim (substring trimmed (+ mid 2) (- n 1))))
                (dn (string-length dest))
                (target (cond ((and (> dn 1) (char=? (string-ref dest 0) #\<))
                               (let ((close (str-index-of dest ">" 1)))
                                 (and close (substring dest 1 close))))
                              ((str-index-of dest " " 0) => (lambda (sp) (substring dest 0 sp)))
                              (else dest))))
           (and target (> (string-length target) 0)
                (not (str-index-of (substring trimmed 2 mid) "]" 0))
                (cons (substring trimmed 2 mid) target))))))

;; A line of command output with its bare http(s) URLs as OSC-8 links.
(define (linkify-bare-urls line)
  (if (not (str-contains? line "://"))
      line
      (let ((len (string-length line)))
        (let loop ((i 0) (from 0) (acc '()))
          (cond ((>= i len)
                 (if (null? acc)
                     line
                     (string-concat-rev (cons (substring line from len) acc))))
                ((and (char=? (string-ref line i) #\h) (md-scan-bare-url line i))
                 => (lambda (end)
                      (let ((url (substring line i end)))
                        (loop end end (cons (osc8-link url url) (cons (substring line from i) acc))))))
                (else (loop (+ i 1) from acc)))))))

;; A formula at i, \(...\) or $...$ -> (source . end) or #f. A dollar sign is a delimiter only
;; with no space inside it and no letter or digit after it: $5 and $HOME are not formulas.
(define (md-inline-math text i)
  (define n (string-length text))
  (define (at? j chars) (and (< j n) (memv (string-ref text j) chars)))
  (define (word-at? j)
    (and (< j n) (let ((c (string-ref text j))) (or (char-alphabetic? c) (char-numeric? c)))))
  (define (closed-by delimiter from)
    (let ((end (str-index-of text delimiter from)))
      (and end (> end from) (cons (substring text from end) (+ end (string-length delimiter))))))
  (cond
    ((and (at? i '(#\\)) (at? (+ i 1) '(#\())) (closed-by "\\)" (+ i 2)))
    ((not (at? i '(#\$))) #f)
    ((at? (+ i 1) '(#\$)) (closed-by "$$" (+ i 2)))
    ((or (>= (+ i 1) n) (at? (+ i 1) '(#\space))) #f)
    (else
     (let ((m (closed-by "$" (+ i 1))))
       (and m
            (not (char=? (string-ref text (- (cdr m) 2)) #\space))
            (not (word-at? (cdr m)))
            m)))))

(define (render-inline-md text)
  (let ((len (string-length text)))
    (let loop ((i 0) (start 0) (acc '()))
      (define (flush end a)
        (if (< start end) (cons (substring text start end) a) a))
      (if (>= i len)
          (if (null? acc)
              text
              (string-concat-rev (flush len acc)))
          (let ((c (string-ref text i)))
            (cond
              ;; Formula
              ((and (or (char=? c #\$) (char=? c #\\)) (md-inline-math text i))
               => (lambda (m)
                    (loop (cdr m) (cdr m)
                          (cons (or (drawing-in-line (car m)) (theme-fg 'literal (car m))) (flush i acc)))))
              ;; Escaped character
              ((and (char=? c #\\) (< (+ i 1) len))
               (loop (+ i 2) (+ i 2)
                     (cons (substring text (+ i 1) (+ i 2)) (flush i acc))))
              ;; Inline code `...`
              ((char=? c #\`)
               (let ((close (str-index-of text "`" (+ i 1))))
                 (if close
                     (loop (+ close 1) (+ close 1)
                           (cons (theme-fg 'literal (substring text (+ i 1) close)) (flush i acc)))
                     (loop (+ i 1) start acc))))
              ;; Bold **...**
              ((and (char=? c #\*) (< (+ i 1) len) (char=? (string-ref text (+ i 1)) #\*))
               (let ((close (str-index-of text "**" (+ i 2))))
                 (if (and close (> close (+ i 2)))
                     (loop (+ close 2) (+ close 2)
                           (cons (theme-bold (render-inline-md (substring text (+ i 2) close))) (flush i acc)))
                     (loop (+ i 2) start acc))))
              ;; Strikethrough ~~...~~
              ((and (char=? c #\~) (< (+ i 1) len) (char=? (string-ref text (+ i 1)) #\~))
               (let ((close (str-index-of text "~~" (+ i 2))))
                 (if (and close (> close (+ i 2)))
                     (loop (+ close 2) (+ close 2)
                           (cons (theme-strike (render-inline-md (substring text (+ i 2) close))) (flush i acc)))
                     (loop (+ i 2) start acc))))
              ;; Italic *...*
              ((char=? c #\*)
               (let ((close (str-index-of text "*" (+ i 1))))
                 (if (and close (> close (+ i 1))
                          (not (char=? (string-ref text (+ i 1)) #\space)))
                     (loop (+ close 1) (+ close 1)
                           (cons (theme-italic (render-inline-md (substring text (+ i 1) close))) (flush i acc)))
                     (loop (+ i 1) start acc))))
              ;; Link [label](url) with OSC-8 hyperlink
              ((char=? c #\[)
               (let ((rb (str-index-of text "](" (+ i 1))))
                 (if rb
                     (let ((rp (str-index-of text ")" (+ rb 2))))
                       (if rp
                           (let* ((lbl (substring text (+ i 1) rb))
                                  (url (substring text (+ rb 2) rp))
                                  (label (osc8-link url (theme-fg 'accent (theme-underline lbl)))))
                             (loop (+ rp 1) (+ rp 1)
                                   (cons (if (string=? lbl url) label
                                             (string-append label (theme-fg 'dim " (")
                                                            (osc8-link url (theme-fg 'accent url))
                                                            (theme-fg 'dim ")")))
                                         (flush i acc))))
                           (loop (+ i 1) start acc)))
                     (loop (+ i 1) start acc))))
              ;; Bare http:// or https:// URL with OSC-8 hyperlink
              ((and (char=? c #\h) (md-scan-bare-url text i))
               => (lambda (end)
                    (let ((url (substring text i end)))
                      (loop end end
                            (cons (osc8-link url (theme-fg 'accent (theme-underline url))) (flush i acc))))))
              (else
               (loop (+ i 1) start acc))))))))

;; Split a Markdown pipe-table row respecting escaped `\|`.
(define (md-split-table-row line)
  (let* ((t (str-trim line))
         (t1 (if (str-prefix? "|" t) (substring t 1) t))
         (t2 (if (and (str-suffix? "|" t1)
                      (not (str-suffix? "\\|" t1)))
                 (substring t1 0 (- (string-length t1) 1))
                 t1))
         (len (string-length t2)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond
        ((>= i len)
         (reverse (cons (str-trim (substring t2 start len)) acc)))
        ((and (char=? (string-ref t2 i) #\|)
              (not (and (> i 0) (char=? (string-ref t2 (- i 1)) #\\))))
         (loop (+ i 1) (+ i 1) (cons (str-trim (substring t2 start i)) acc)))
        (else (loop (+ i 1) start acc))))))

(define (md-table-sep-aligns line)
  (if (not (str-contains? line "|"))
      #f
      (let ((cells (md-split-table-row line)))
        (if (null? cells)
            #f
            (let loop ((cs cells) (acc '()))
              (if (null? cs)
                  (reverse acc)
                  (let ((c (str-trim (car cs))))
                    (if (or (< (string-length c) 3)
                            (not (str-contains? c "-"))
                            (not (let chk ((i 0))
                                   (or (= i (string-length c))
                                       (let ((ch (string-ref c i)))
                                         (and (or (char=? ch #\-) (char=? ch #\:))
                                              (chk (+ i 1))))))))
                        #f
                        (let* ((l? (char=? (string-ref c 0) #\:))
                               (r? (char=? (string-ref c (- (string-length c) 1)) #\:))
                               (al (cond ((and l? r?) 'center)
                                         (l? 'left)
                                         (r? 'right)
                                         (else 'none))))
                          (loop (cdr cs) (cons al acc)))))))))))

(define (md-normalize-row row ncols pad-val)
  (let loop ((xs row) (k ncols) (acc '()))
    (cond
      ((= k 0) (reverse acc))
      ((null? xs) (loop '() (- k 1) (cons pad-val acc)))
      (else (loop (cdr xs) (- k 1) (cons (car xs) acc))))))

(define (md-render-table header-cells aligns body-rows width)
  (let ((ncols (length header-cells)))
    (if (= ncols 0)
        '()
        (let* ((norm-aligns (md-normalize-row aligns ncols 'none))
               (all-raw (cons header-cells
                              (map (lambda (r) (md-normalize-row r ncols "")) body-rows)))
               (md-rows (list->vector (map (lambda (r) (list->vector (map tbl-escape-md-cell r))) all-raw)))
               (styled-rows (map (lambda (r) (map (lambda (c) (render-inline-md (tbl-unescape-pipe c))) r)) all-raw))
               (plain-rows (list->vector (map (lambda (r) (list->vector (map (lambda (s) (str-trim (strip-terminal-sequences s))) r))) styled-rows)))
               (align-vec (list->vector norm-aligns))
               (align-specs (list->vector (map tbl-align-spec norm-aligns)))
         (align-row (tbl-format-pipe-row (vector->list align-specs)))
         (markdown (str-join
                    (cons (tbl-format-pipe-row (vector->list (vector-ref md-rows 0)))
                          (cons align-row
                                (let loop ((r 1) (acc '()))
                                  (if (= r (vector-length md-rows))
                                      (reverse acc)
                                      (loop (+ r 1)
                                            (cons (tbl-format-pipe-row (vector->list (vector-ref md-rows r))) acc))))))
                    "\n"))
         ;; Minimum width for box drawing: 1 border + 3 per col (space + 1 char + space + border)
         (min-box-w (+ 1 (* ncols 4))))
    (if (< width min-box-w)
        ;; Narrow fallback: plain Markdown lines
        (map (lambda (l) (theme-fg 'text l)) (str-split-lines markdown))
        (let* ((natural
                (let ((ws (make-vector ncols 1)))
                  (for-each
                   (lambda (row)
                     (let loop ((cs row) (c 0))
                       (when (and (pair? cs) (< c ncols))
                         (vector-set! ws c (max (vector-ref ws c) (visible-width (car cs))))
                         (loop (cdr cs) (+ c 1)))))
                   styled-rows)
                  ws))
               (avail (- width (+ 1 (* ncols 3))))
               ;; Shrink widest columns until sum <= avail
               (col-ws
                (let ((ws (vector-copy natural)))
                  (let loop ()
                    (let ((tot (let s ((c 0) (acc 0))
                                 (if (= c ncols) acc (s (+ c 1) (+ acc (vector-ref ws c)))))))
                      (if (<= tot avail)
                          ws
                          (let ((best (let f ((c 1) (b 0))
                                        (if (= c ncols) b
                                            (f (+ c 1) (if (> (vector-ref ws c) (vector-ref ws b)) c b))))))
                            (if (<= (vector-ref ws best) 1)
                                ws
                                (begin (vector-set! ws best (- (vector-ref ws best) 1))
                                       (loop)))))))))
               ;; Border column positions (relative to table start)
               (borders
                (let ((bv (make-vector (+ ncols 1) 0)))
                  (let loop ((c 0) (pos 0))
                    (vector-set! bv c pos)
                    (when (< c ncols)
                      (loop (+ c 1) (+ pos (vector-ref col-ws c) 3))))
                  bv))
               (dim (lambda (s) (theme-fg 'dim s)))
               (make-rule
                (lambda (l mid r)
                  (dim (string-append
                        l
                        (str-join
                         (let loop ((c 0) (acc '()))
                           (if (= c ncols)
                               (reverse acc)
                               (loop (+ c 1) (cons (str-repeat "─" (+ (vector-ref col-ws c) 2)) acc))))
                         mid)
                        r))))
               ;; Wrap every cell of every row
               (wrapped-rows
                (map (lambda (row row-idx)
                       (let loop ((cs row) (c 0) (acc '()))
                         (if (= c ncols)
                             (reverse acc)
                             (let* ((cw (vector-ref col-ws c))
                                    (cell (if (= row-idx 0) (theme-bold (car cs)) (car cs)))
                                    (parts (wrap-text-with-ansi cell cw))
                                    (al (vector-ref align-vec c))
                                    (aligned (map (lambda (p) (tbl-align-cell p cw al))
                                                  (if (null? parts) (list "") parts))))
                               (loop (cdr cs) (+ c 1) (cons aligned acc))))))
                     styled-rows
                     (let iota ((i 0) (n (length styled-rows)))
                       (if (= i n) '() (cons i (iota (+ i 1) n))))))
               (body-wraps? (any (lambda (wr) (any (lambda (cell-ls) (> (length cell-ls) 1)) wr))
                                 (cdr wrapped-rows)))
               (emit-row-lines
                (lambda (wr)
                  (let ((h (list-max (map length wr) 0)))
                    (let loop ((k 0) (acc '()))
                      (if (= k h)
                          (reverse acc)
                          (let ((cells
                                 (let cloop ((cs wr) (c 0) (cacc '()))
                                   (if (null? cs)
                                       (reverse cacc)
                                       (let* ((ls (car cs))
                                              (txt (if (< k (length ls))
                                                       (list-ref ls k)
                                                       (make-string (vector-ref col-ws c) #\space))))
                                         (cloop (cdr cs) (+ c 1) (cons (string-append " " txt " ") cacc)))))))
                            (loop (+ k 1)
                                  (cons (string-append (dim "│") (str-join cells (dim "│")) (dim "│"))
                                        acc))))))))
               ;; Build lines + parallel line-row classification
               (built
                (let ((top (make-rule "┌" "┬" "┐"))
                      (mid (make-rule "├" "┼" "┤"))
                      (bot (make-rule "└" "┴" "┘"))
                      (hdr-ls (emit-row-lines (car wrapped-rows))))
                  (let loop ((brows (cdr wrapped-rows)) (ridx 1)
                             (lacc (append (list mid) (reverse hdr-ls) (list top)))
                             (racc (append (list -1) (make-list (length hdr-ls) 0) (list -1))))
                    (if (null? brows)
                        (cons (reverse (cons bot lacc))
                              (list->vector (reverse (cons -1 racc))))
                        (let ((rls (emit-row-lines (car brows)))
                              (has-more? (pair? (cdr brows))))
                          (loop (cdr brows) (+ ridx 1)
                                (append (if (and body-wraps? has-more?) (list mid) '())
                                        (reverse rls) lacc)
                                (append (if (and body-wraps? has-more?) (list -1) '())
                                        (make-list (length rls) ridx) racc)))))))
               (lines (car built))
               (line-row (cdr built))
               (last-border (- (length lines) 1))
               (id (fnv1a-hex (string-append (number->string width) "\n"
                                             (number->string (length lines)) "\n"
                                             markdown)))
               (src (make-table-source id markdown md-rows plain-rows
                                       align-specs align-row line-row last-border borders)))
          (tbl-register! src)
          (let loop ((ls lines) (idx 0) (acc '()))
            (if (null? ls)
                (reverse acc)
                (loop (cdr ls) (+ idx 1)
                      (cons (string-append (cc-table-mark id idx) (car ls)) acc))))))))))

(foreign-declare "#include \"syntax.h\"")
(define syntax-language (foreign-lambda int "syntax_language" nonnull-c-string))
(define syntax-line! (foreign-lambda void "syntax_line" int scheme-pointer scheme-pointer int scheme-pointer))

;; -> a procedure that colours a line of code, and its state: what the lines before it left
;; open. A copy of the state, given to it with a line, takes the place of its own.
(define (make-code-state)
  (make-string (foreign-value "sizeof(struct syntax_state)" int) #\nul))

(define (code-styler lang)
  (let* ((tag (and lang (not (string=? lang "")) (<= (string-length lang) 32)
                   (substring lang 0 (or (str-index-of lang " ") (string-length lang)))))
         (id (if tag (syntax-language (string-append " " (string-downcase tag) " ")) -1)))
    (if (< id 0)
        (lambda (s #!optional state) (theme-fg 'text s))
        (let ((colours (list->vector (map (lambda (slot) (theme-code slot #f))
                                          '(text comment literal definition change muted))))
              (own (make-code-state)))
          (lambda (s #!optional (state own))
            (let* ((n (string-length s)) (classes (make-string n)) (out (open-output-string)))
              (syntax-line! id state s n classes)
              (let loop ((start 0))
                (if (= start n)
                    (get-output-string out)
                    (let* ((kind (string-ref classes start))
                           (end (let scan ((i (+ start 1)))
                                  (if (and (< i n) (char=? kind (string-ref classes i)))
                                      (scan (+ i 1)) i))))
                      (display (vector-ref colours (char->integer kind)) out)
                      (display (substring s start end) out)
                      (display "\x1b[39m" out)
                      (loop end))))))))))

;; The rows of a fenced code block (`lines` style ONLY per user decision): the rule above
;; it, a line of it, the rule below it.
(define (md-code-top lang width)
  (let ((label (if (string=? lang "") "" (string-append "─ " lang " "))))
    (list (string-append CC-SKIP (theme-fg 'dim (string-append label (str-repeat "─" (max 0 (- width (visible-width label)))))))
          CC-SKIP)))
(define (md-code-line styled width)
  (let ((parts (cc-hard-wrap styled width)))
    (cons (string-append CC-MARK (car parts) CC-END)
          (map (lambda (p) (string-append CC-MARK CC-JOIN p CC-END)) (cdr parts)))))
(define (md-code-bottom width)
  (list CC-SKIP (string-append CC-SKIP (theme-fg 'dim (str-repeat "─" width)))))

;; The formula or diagram that begins at line i, or #f: ```mermaid, ```math, $$...$$ or \[...\].
;; -> #(kind source open? next-line). A formula in $$ or \[ has no blank line in it.
(define (md-drawing lines i)
  (let* ((n (vector-length lines))
         (line (str-trim (vector-ref lines i)))
         (ticks (md-backtick-run line))
         (fence (and (>= ticks 3)
                     (assoc (substring line ticks (string-length line)) '(("mermaid" . mermaid) ("math" . math)))))
         (closer (cond ((str-prefix? "$$" line) "$$") ((str-prefix? "\\[" line) "\\]") (else #f))))
    (define (block acc open? next)
      (vector (if fence (cdr fence) 'math) (str-join (reverse acc) "\n") open? next))
    (define (closed-text l)
      (and (str-suffix? closer l) (substring l 0 (- (string-length l) 2))))
    (define (scan j acc)
      (if (>= j n)
          (block acc #t n)
          (let ((l (str-trim (vector-ref lines j))))
            (cond
              (fence
               (if (and (>= (string-length l) ticks) (= (md-backtick-run l) (string-length l)))
                   (block acc #f (+ j 1))
                   (scan (+ j 1) (cons (vector-ref lines j) acc))))
              ((closed-text l) => (lambda (last) (block (cons last acc) #f (+ j 1))))
              ((or (str-contains? l closer) (and (string=? l "") (< j (- n 1)))) #f)
              (else (scan (+ j 1) (cons l acc)))))))
    (cond
      (fence (scan (+ i 1) '()))
      (closer
       (let ((head (substring line 2 (string-length line))))
         (cond ((closed-text head) => (lambda (text) (block (list text) #f (+ i 1))))
               ((str-contains? head closer) #f)
               (else (scan (+ i 1) (list head))))))
      (else #f))))

;; The rows of a formula or diagram: drawn, or its source as a code block.
(define (md-drawing-rows b width)
  (let ((kind (vector-ref b 0)) (source (vector-ref b 1)))
    (or (drawing-rows kind source (vector-ref b 2) width)
        (append (md-code-top (symbol->string kind) width)
                (append-map (lambda (l) (md-code-line (theme-fg 'text l) width)) (str-split-lines source))
                (md-code-bottom width)))))

;; Can what draws this text change while the text does not?
(define (md-draws? text)
  (any (lambda (mark) (str-contains? text mark)) '("![" "```m" "$" "\\(" "\\[")))

(define (md-hr-line? line)
  (let ((t (str-trim line)))
    (and (>= (string-length t) 3)
         (let ((ch (string-ref t 0)))
           (and (or (char=? ch #\-) (char=? ch #\*) (char=? ch #\_))
                (let loop ((i 0) (cnt 0))
                  (if (= i (string-length t))
                      (>= cnt 3)
                      (let ((c (string-ref t i)))
                        (cond
                          ((char=? c ch) (loop (+ i 1) (+ cnt 1)))
                          ((char=? c #\space) (loop (+ i 1) cnt))
                          (else #f))))))))))

(define (md-heading-parse line)
  (let ((len (string-length line)))
    (let loop ((i 0))
      (if (and (< i len) (< i 6) (char=? (string-ref line i) #\#))
          (loop (+ i 1))
          (if (and (> i 0) (< i len) (char=? (string-ref line i) #\space))
              (cons i (str-trim (substring line (+ i 1))))
              #f)))))

(define (md-list-prefix line)
  ;; Returns (cons bullet-str rest-str) or #f
  (let* ((len (string-length line))
         (indent (let loop ((i 0))
                   (if (and (< i len) (char=? (string-ref line i) #\space))
                       (loop (+ i 1)) i)))
         (rem (substring line indent)))
    (cond
      ((and (>= (string-length rem) 2)
            (or (char=? (string-ref rem 0) #\-)
                (char=? (string-ref rem 0) #\*)
                (char=? (string-ref rem 0) #\+))
            (char=? (string-ref rem 1) #\space))
       (cons (string-append (make-string indent #\space) (string (string-ref rem 0)) " ")
             (substring rem 2)))
      (else
       ;; Ordered list "1. "
       (let loop ((i 0))
         (cond
           ((and (< i (string-length rem)) (char-numeric? (string-ref rem i)))
            (loop (+ i 1)))
           ((and (> i 0) (< (+ i 1) (string-length rem))
                 (char=? (string-ref rem i) #\.)
                 (char=? (string-ref rem (+ i 1)) #\space))
            (cons (string-append (make-string indent #\space) (substring rem 0 (+ i 2)))
                  (substring rem (+ i 2))))
           (else #f)))))))

;; `> text`, `>>` and a bare `>` are a block quote; `>text` is greentext.
(define (md-quote-line? line)
  (let ((t (str-trim-left line)))
    (and (str-prefix? ">" t)
         (or (= (string-length t) 1)
             (char=? (string-ref t 1) #\space)
             (char=? (string-ref t 1) #\>)))))

;; Render Markdown text at `width` with horizontal `padding-x` margin (default 1).
;; Returns list of styled lines with clean-copy markers attached.
(define (render-markdown text width #!optional (padding-x 1))
  (receive (rows _) (markdown-rows text width padding-x #f) rows))

;; An answer grows at its end. markdown-rows gives the rows of text, and a mark: the line up
;; to which more text changes nothing, as #(offset rows-before fence). Given the mark of a
;; shorter text that text begins with, it gives only the rows after those.
;; fence is the code block that is open there, or #f: #(backticks styler state line?).
(define (markdown-rows text width padding-x mark)
  (let* ((inner (max 4 (- width (* 2 padding-x))))
         (pad (make-string (max 0 padding-x) #\space))
         (from (if mark (vector-ref mark 0) 0))
         (lines (list->vector (str-split-lines (substring text from))))
         (n (vector-length lines))
         (finish-line
          (lambda (l)
            (cond
              ((or (str-contains? l CC-MARK) (str-contains? l CC-SKIP) (cc-has-table-mark? l))
               (string-append pad l))
              ((= padding-x 0)
               (cc-mark-margin l 0))
              (else
               (cc-mark-margin (string-append pad l) padding-x))))))
    (define (blank-line? i) (string=? (str-trim (vector-ref lines i)) ""))
    (define (line-offset i)
      (let next ((at from) (i i))
        (if (= i 0) at (next (+ 1 (str-index-of text "\n" at)) (- i 1)))))
    ;; settled: the last line this loop came to that has another one after it. What a block
    ;; before a line looks like can depend on that line, and on nothing after it.
    (let loop ((i 0) (acc '()) (fence (and mark (vector-ref mark 2))) (settled #f))
      (define settled* (if (< i (- n 1)) (vector i acc fence) settled))
      (define (go i acc #!optional fence) (loop i acc fence settled*))
      (cond
        ;; Code block, closed by a line of at least as many backticks, or by the end
        ((and fence
              (or (>= i n)
                  (let ((c (str-trim (vector-ref lines i))))
                    (and (>= (string-length c) (vector-ref fence 0)) (= (md-backtick-run c) (string-length c))))))
         (let ((acc (append (reverse (md-code-bottom inner))
                            (if (vector-ref fence 3) '() (md-code-line "" inner))
                            acc))
               (next (+ i 1)))
           (go next (if (and (< next n) (not (blank-line? next))) (cons "" acc) acc))))
        (fence
         (let* ((state (string-copy (vector-ref fence 2)))
                (styled ((vector-ref fence 1) (vector-ref lines i) state)))
           (go (+ i 1)
               (append (reverse (md-code-line styled inner)) acc)
               (vector (vector-ref fence 0) (vector-ref fence 1) state #t))))
        ((>= i n)
         (values (map finish-line (reverse acc))
                 (if settled
                     (vector (line-offset (vector-ref settled 0))
                             (+ (if mark (vector-ref mark 1) 0) (length (vector-ref settled 1)))
                             (vector-ref settled 2))
                     mark)))
        (else
          (let* ((line (vector-ref lines i))
                 (trimmed (str-trim line)))
            (cond
              ;; Blank line
              ((string=? trimmed "")
               (go (+ i 1) (cons "" acc)))
              ;; Formula or diagram. While it is open, the lines after this one belong to it.
              ((and (memv (string-ref trimmed 0) '(#\` #\$ #\\)) (md-drawing lines i))
               => (lambda (b)
                    (let* ((next (vector-ref b 3))
                           (acc (append (reverse (md-drawing-rows b inner)) acc)))
                      (go next (if (and (< next n) (not (blank-line? next))) (cons "" acc) acc)))))
              ;; Fenced code block ```lang
              ((str-prefix? "```" (str-trim-left line))
               (let* ((tl (str-trim-left line))
                      (k (md-backtick-run tl))
                      (lang (str-trim (substring tl k))))
                 (go (+ i 1) (append (reverse (md-code-top lang inner)) acc)
                     (vector k (code-styler lang) (make-code-state) #f))))
              ;; Heading
              ((md-heading-parse line)
               => (lambda (h)
                    (let* ((styled (string-append (theme-fg 'dim (string-append (make-string (car h) #\#) " "))
                                                  (theme-fg 'accent (theme-bold (render-inline-md (cdr h))))))
                           (wrapped (cc-wrap-prose styled inner)))
                      (go (+ i 1) (append (reverse wrapped) acc)))))
              ;; Horizontal rule
              ((md-hr-line? line)
               (go (+ i 1) (cons (string-append CC-SKIP (theme-fg 'dim (str-repeat "─" inner))) acc)))
              ;; Box-drawn Markdown table (GFM: separator column count must match header)
              ((and (str-contains? line "|")
                    (< (+ i 1) n)
                    (let ((aligns (md-table-sep-aligns (vector-ref lines (+ i 1))))
                          (hdr (md-split-table-row line)))
                      (and aligns (pair? hdr) (= (length hdr) (length aligns))
                           (cons hdr aligns))))
               => (lambda (tbl-hdr)
                    (let ((hdr (car tbl-hdr))
                          (aligns (cdr tbl-hdr)))
                      (let scan ((j (+ i 2)) (bacc '()))
                        (if (and (< j n)
                                 (not (string=? (str-trim (vector-ref lines j)) ""))
                                 (str-contains? (vector-ref lines j) "|"))
                            (scan (+ j 1) (cons (md-split-table-row (vector-ref lines j)) bacc))
                            (let ((rendered (md-render-table hdr aligns (reverse bacc) inner)))
                              (go j (append (reverse rendered) acc))))))))
              ;; Blockquote > ...
              ((md-quote-line? line)
               (let scan ((j i) (qacc '()))
                 (if (and (< j n) (md-quote-line? (vector-ref lines j)))
                     (let* ((ql (str-trim-left (vector-ref lines j)))
                            (rest (if (and (> (string-length ql) 1) (char=? (string-ref ql 1) #\space))
                                      (substring ql 2)
                                      (substring ql 1))))
                       (scan (+ j 1) (cons rest qacc)))
                     (let* ((inner-q (render-markdown (str-join (reverse qacc) "\n") (max 4 (- inner 2)) 0))
                            (bar (string-append (theme-fg 'dim "┃ ") CC-MARK))
                            (prefixed (map (lambda (ql)
                                             (if (cc-has-table-mark? ql)
                                                 (string-append (theme-fg 'dim "┃ ") ql)
                                                 (string-append bar (theme-fg 'comment ql))))
                                           inner-q)))
                       (go j (append (reverse prefixed) acc))))))
              ;; Greentext >... or a reply <..., coloured again after each inline span that resets the
              ;; colour. A line with < and > is not a reply: it is a tag, a comment or a <link>.
              ((or (and (str-prefix? ">" trimmed) 'success)
                   (and (str-prefix? "<" trimmed) (> (string-length trimmed) 1)
                        (not (str-prefix? "< " trimmed)) (not (str-contains? trimmed ">"))
                        'warning))
               => (lambda (slot)
                    (let ((styled (theme-fg slot (str-replace-all (render-inline-md line) "\x1b[39m"
                                                                  (theme-code slot #f)))))
                      (go (+ i 1) (append (reverse (cc-wrap-prose styled inner)) acc)))))
              ;; List item
              ((md-list-prefix line)
               => (lambda (lp)
                    (let* ((bullet (car lp))
                           (bw (visible-width bullet))
                           (hang (make-string bw #\space))
                           (content-w (max 4 (- inner bw)))
                           (styled (render-inline-md (cdr lp)))
                           (wrapped (cc-wrap-prose styled content-w))
                           (rows
                            (let rloop ((rs wrapped) (first? #t) (racc '()))
                              (if (null? rs)
                                  (reverse racc)
                                  (let ((r (car rs)))
                                    (if first?
                                        (rloop (cdr rs) #f
                                               (cons (string-append (theme-fg 'dim bullet) r) racc))
                                        ;; Keep CC-WRAP/CC-WORD before hanging indent
                                        (let* ((wmark (cond ((str-prefix? CC-WRAP r) CC-WRAP)
                                                            ((str-prefix? CC-WORD r) CC-WORD)
                                                            (else "")))
                                               (body (substring r (string-length wmark))))
                                          (rloop (cdr rs) #f
                                                 (cons (string-append wmark hang body) racc)))))))))
                      (go (+ i 1) (append (reverse rows) acc)))))
              ;; An image on a line of its own
              ((md-image-line trimmed)
               => (lambda (img)
                    (go (+ i 1) (append (reverse (image-rows (car img) (cdr img) inner)) acc))))
              ;; Normal paragraph (collect consecutive non-block lines; preserve explicit line breaks)
              (else
               (let* ((styled (theme-fg 'text (render-inline-md line)))
                      (wrapped (cc-wrap-prose styled inner)))
                 (go (+ i 1) (append (reverse wrapped) acc)))))))))))
