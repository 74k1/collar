;;;; panels.scm — Filterable choice lists and /models, /thinking, /resume, /tree, /jobs, /usage docks.

(import (chicken base)
        (chicken file)
        (chicken format)
        (chicken pathname)
        (chicken port)
        (chicken process-context)
        (chicken string)
        (srfi 4))

;;; ---------------------------------------------------------------------------
;;; Filterable choice lists
;;; ---------------------------------------------------------------------------

(define (fuzzy-score query text)
  (let ((q (string-downcase query))
        (t (string-downcase text)))
    (let ((qlen (string-length q))
          (tlen (string-length t)))
      (if (= qlen 0)
          100
          (let ((sub (str-index-of t q)))
            (if sub
                (+ 1000 (- 500 (min 500 sub)) (- 100 (min 100 (- tlen qlen))))
                (let loop ((qi 0) (ti 0) (score 0) (streak 0))
                  (cond
                    ((= qi qlen) score)
                    ((= ti tlen) #f)
                    ((char=? (string-ref q qi) (string-ref t ti))
                     (loop (+ qi 1) (+ ti 1) (+ score 10 (* streak 5)) (+ streak 1)))
                    (else (loop qi (+ ti 1) score 0))))))))))

(define (fuzzy-filter-choices choices query)
  (if (string=? (str-trim query) "")
      choices
      (let ((scored (filter-map (lambda (c)
                                  (let ((sc (fuzzy-score query (vector-ref c 1))))
                                    (and sc (cons sc c))))
                                choices)))
        (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))

;; Picker record: choices = list of (vector value label description-or-#f spinner-idx-or-#f)
;; tabs-spec: #f | (cons tab-labels active-idx)
;; on-move: #f | (lambda (value)) told the choice under the cursor after each key
(define-record-type picker-state
  (make-picker-state title all-choices shown current index query on-done other-tab tabs-spec on-move)
  picker-state?
  (title       pk-title)
  (all-choices pk-all)
  (shown       pk-shown      pk-shown-set!)
  (current     pk-current)
  (index       pk-index      pk-index-set!)
  (query       pk-query      pk-query-set!)
  (on-done     pk-on-done)
  (other-tab   pk-other-tab  pk-other-tab-set!)
  (tabs-spec   pk-tabs-spec  pk-tabs-spec-set!)
  (on-move     pk-on-move))

(define (picker-open title choices current on-done #!optional (tabs-spec #f) (on-move #f))
  (let ((idx (let loop ((cs choices) (i 0))
               (cond ((null? cs) 0)
                     ((equal? (vector-ref (car cs) 0) current) i)
                     (else (loop (cdr cs) (+ i 1)))))))
    (make-picker-state title choices choices current idx "" on-done #f tabs-spec on-move)))

(define (picker-update-filter! pk new-q)
  (pk-query-set! pk new-q)
  (let ((s (fuzzy-filter-choices (pk-all pk) new-q)))
    (pk-shown-set! pk s)
    (pk-index-set! pk 0)))

(define (picker-render pk width max-height tick-ms)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 8 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 6))))
         (shown (pk-shown pk))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (pk-index pk) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (lbl-w (min (max 12 (if (null? vis) 12 (list-max (map (lambda (c) (visible-width (vector-ref c 1))) vis) 12)))
                     (max 10 (quotient inner 2))))
         (q (pk-query pk))
         (qline (string-append " " (acc "┃ ")
                               (if (= (string-length q) 0)
                                   (string-append "\x1b[7m \x1b[27m" (dim "Filter…"))
                                   (string-append q "\x1b[7m \x1b[27m"))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matches")))
              (let loop ((cs vis) (i start) (out '()))
                (if (null? cs)
                    (reverse out)
                    (let* ((c (car cs))
                           (sel? (= i idx))
                           (cur? (equal? (vector-ref c 0) (pk-current pk)))
                           (ptr (if sel? (acc "› ") "  "))
                           (mk (if cur? (acc "✓ ") "  "))
                           (lbl (truncate-to-width (vector-ref c 1) lbl-w "…"))
                           (pad (make-string (max 0 (- lbl-w (visible-width lbl))) #\space))
                           (sp-idx (vector-ref c 3))
                           (desc (cond
                                   ((and sp-idx (>= inner 36))
                                    (let ((live (spinner-frame-at-ms sp-idx tick-ms)))
                                      (string-append pad "   " (acc live) "  " (dim (spinner-preview sp-idx 5)))))
                                   ((and (vector-ref c 2) (>= inner 32))
                                    (string-append pad "   " (dim (vector-ref c 2))))
                                   (else ""))))
                      (loop (cdr cs) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " ptr mk (if sel? (acc lbl) lbl) desc)
                                   width "…")
                                  out))))))))
    (wrap-panel-chrome
     (append
      (if (pk-tabs-spec pk)
          (append (list "") (render-tab-bar (pk-title pk) (car (pk-tabs-spec pk)) (cdr (pk-tabs-spec pk)) width) (list qline ""))
          (list "" (truncate-to-width (string-append " " (theme-fg 'strong (theme-bold (pk-title pk)))) width "…") "" qline ""))
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '()))
     width)))

;;; ---------------------------------------------------------------------------
;;; ModelPanel (/models, Ctrl+L) & ThinkingPanel (/thinking)
;;; ---------------------------------------------------------------------------

(define-record-type model-panel-state
  (make-model-panel all shown index query
                    cur-prov cur-model saved-prov saved-model default-thinking
                    cur-thinking chosen-thinking
                    catalog-jobs status-text status-color
                    sort-by used)
  model-panel-state?
  (all             mp-all             mp-all-set!)
  (shown           mp-shown           mp-shown-set!)
  (index           mp-index           mp-index-set!)
  (query           mp-query           mp-query-set!)
  (cur-prov        mp-cur-prov)
  (cur-model       mp-cur-model)
  (saved-prov      mp-saved-prov)
  (saved-model     mp-saved-model)
  (default-thinking mp-default-thinking)                     ; the level configuration names
  (cur-thinking    mp-cur-thinking)
  (chosen-thinking mp-chosen-thinking mp-chosen-thinking-set!) ; (provider/id . level) set here, or #f
  (catalog-jobs    mp-catalog-jobs    mp-catalog-jobs-set!)
  (status-text     mp-status-text     mp-status-text-set!)
  (status-color    mp-status-color    mp-status-color-set!)
  (sort-by         mp-sort-by         mp-sort-by-set!)       ; 'custom | 'recent | 'name | 'provider
  (used            mp-used mp-used-set!))                    ; ((provider/id epoch [level]) ...)

(define (mp-same-model? m prov id)
  (and m (string? prov) (string? id)
       (string=? (me-provider m) prov)
       (string=? (me-id m) id)))

;; Your favourites: the models you starred, in an order of your own.
(define (favourite-slot key)                ; counted from 0, or #f
  (let loop ((fs *favourites*) (i 0))
    (cond ((null? fs) #f)
          ((string=? (car fs) key) i)
          (else (loop (cdr fs) (+ i 1))))))

(define (favourites-set! keys)
  (set! *favourites* keys)
  (handle-exceptions _ #f (save-user-setting! "favourites" keys)))

(define (favourite-toggle! key)
  (favourites-set! (if (favourite-slot key)
                       (filter (lambda (k) (not (string=? k key))) *favourites*)
                       (append *favourites* (list key)))))

(define (favourite-move! key delta)         ; one place up (-1) or down (1)
  (let* ((i (favourite-slot key))
         (j (and i (+ i delta))))
    (when (and j (>= j 0) (< j (length *favourites*)))
      (let ((v (list->vector *favourites*)))
        (vector-set! v i (vector-ref v j))
        (vector-set! v j key)
        (favourites-set! (vector->list v))))))

;; The providers open in the Provider tab, for as long as collar runs. #f until the
;; picker first opens, which opens the provider in use.
(define *open-providers* #f)

;; How long ago, in one unit: 5 m, 2 h, 3 d, 9 w.
(define (fmt-ago secs)
  (cond ((< secs 3600)    (string-append (number->string (max 1 (quotient secs 60))) " m"))
        ((< secs 86400)   (string-append (number->string (quotient secs 3600)) " h"))
        ((< secs 1209600) (string-append (number->string (quotient secs 86400)) " d"))
        (else             (string-append (number->string (quotient secs 604800)) " w"))))

;; The order of the list. custom: your favourites in their order, then the rest by when
;; each was last used. recent: all of them by that. name: by name.
(define (mp-order models sort-by used)
  (let* ((key (lambda (m) (model-key (me-provider m) (me-id m))))
         (last-used (lambda (m) (let ((p (assoc (key m) used))) (if p (cadr p) 0))))
         (by-name (lambda (a b)
                    (if (string=? (me-id a) (me-id b))
                        (string<? (me-provider a) (me-provider b))
                        (string<? (me-id a) (me-id b)))))
         (by-recent (lambda (a b)
                      (let ((ua (last-used a)) (ub (last-used b)))
                        (if (= ua ub) (by-name a b) (> ua ub))))))
    (case sort-by
      ((name) (sort models by-name))
      ((recent) (sort models by-recent))
      (else
       (let ((slot (lambda (m) (favourite-slot (key m)))))
         (append (sort (filter slot models) (lambda (a b) (< (slot a) (slot b))))
                 (sort (filter (lambda (m) (not (slot m))) models) by-recent)))))))

;; The Provider tab: a row (provider . count) before each provider's models, providers
;; by name. A folded provider shows its row only. open lists the open providers, or
;; is #f for all of them.
(define (mp-group models open)
  (append-map
   (lambda (p)
     (let ((ms (filter (lambda (m) (string=? (me-provider m) p)) models)))
       (cons (cons p (length ms))
             (if (or (not open) (member p open)) ms '()))))
   (sort (delete-duplicates (map me-provider models)) string<?)))

;; Where a row is now: the model itself, else the first row of its provider.
(define (mp-row-index rows row)
  (let ((find (lambda (ok?)
                (let loop ((xs rows) (i 0))
                  (cond ((null? xs) #f)
                        ((ok? (car xs)) i)
                        (else (loop (cdr xs) (+ i 1))))))))
    (or (and (vector? row)
             (find (lambda (x) (and (vector? x) (mp-same-model? x (me-provider row) (me-id row))))))
        (let ((p (if (vector? row) (me-provider row) (car row))))
          (find (lambda (x) (string=? (if (vector? x) (me-provider x) (car x)) p)))))))

(define (mp-refilter! mp #!optional (preferred #f))
  (let* ((q (str-trim (mp-query mp)))
         (all (mp-all mp))
         (sp (mp-saved-prov mp))
         (sm (mp-saved-model mp))
         (models
          (if (= (string-length q) 0)
              (mp-order all (mp-sort-by mp) (mp-used mp))
              (let ((scored
                     (filter-map
                      (lambda (m)
                        (let* ((hay (string-append (me-id m) " " (me-provider m) " "
                                                   (me-provider m) "/" (me-id m) " "
                                                   (me-name m)
                                                   (if (mp-same-model? m sp sm) " default" "")))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc m))))
                      all)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))
         (filtered (if (eq? (mp-sort-by mp) 'provider)
                       (mp-group models (and (= (string-length q) 0) (or *open-providers* '())))
                       models))
         (kept (and preferred (mp-row-index filtered preferred))))
    (mp-shown-set! mp filtered)
    (mp-index-set! mp (cond (kept kept)
                            ((> (string-length q) 0) 0)
                            (else (min (mp-index mp) (max 0 (- (length filtered) 1))))))))

(define (mp-selected-row mp)
  (let ((sh (mp-shown mp)))
    (and (pair? sh)
         (list-ref sh (max 0 (min (mp-index mp) (- (length sh) 1)))))))

;; The selected model, or #f on a provider's row
(define (mp-selected-model mp)
  (let ((row (mp-selected-row mp)))
    (and (vector? row) row)))

;; The level set for this model here, or #f
(define (mp-chosen-for mp m)
  (let ((ch (mp-chosen-thinking mp)))
    (and ch (string=? (car ch) (model-key (me-provider m) (me-id m))) (cdr ch))))

(define (mp-level-for mp m)
  (let ((row (assoc (model-key (me-provider m) (me-id m)) (mp-used mp))))
    (entry-resolve-thinking
     m
     (or (mp-chosen-for mp m)
         (and (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)) (mp-cur-thinking mp)))
     (and row (pair? (cddr row)) (caddr row))
     (mp-default-thinking mp))))

(define (mp-shift-thinking! mp delta)
  (let ((m (mp-selected-model mp)))
    (when m
      (let* ((levels (me-levels m))
             (cur (mp-level-for mp m))
             (idx (let loop ((xs levels) (i 0))
                    (cond ((null? xs) 0)
                          ((string=? (car xs) cur) i)
                          (else (loop (cdr xs) (+ i 1))))))
             (next-idx (max 0 (min (- (length levels) 1) (+ idx delta)))))
        (mp-chosen-thinking-set! mp (cons (model-key (me-provider m) (me-id m))
                                          (list-ref levels next-idx)))))))

(define (mp-dispose! mp)
  (when mp
    (for-each catalog-job-abort! (mp-catalog-jobs mp))
    (mp-catalog-jobs-set! mp '())))

(define (mp-slider-moving? mp)
  (and mp
       (let ((m (mp-selected-model mp)))
         (and m (thinking-slider-moving? (mp-level-for mp m))))))

(define (mp-render mp width max-height now-ms-val)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 10 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 13))))
         (shown (mp-shown mp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (mp-index mp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (key (lambda (m) (model-key (me-provider m) (me-id m))))
         (vis-models (filter vector? vis))
         (id-w (min (max 12 (if (null? vis-models) 12 (list-max (map (lambda (m) (visible-width (me-id m))) vis-models) 12)))
                    (max 10 (quotient inner 2))))
         (prov-w (if (null? vis-models) 4 (list-max (map (lambda (m) (visible-width (me-provider m))) vis-models) 4)))
         (grouped? (eq? (mp-sort-by mp) 'provider))
         (now-s (now-epoch))
         (ago (lambda (m)
                (cond ((mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)) "now")
                      ((assoc (key m) (mp-used mp)) => (lambda (p) (fmt-ago (max 0 (- now-s (cadr p))))))
                      (else "—"))))
         (tab-idx (case (mp-sort-by mp) ((custom) 0) ((recent) 1) ((name) 2) (else 3)))
         (tab-rows (render-tab-bar "Models" '("Custom" "Recent" "Name" "Provider") tab-idx width))
         (q (mp-query mp))
         (qline (string-append " " (acc "┃ ")
                               (if (= (string-length q) 0)
                                   (string-append "\x1b[7m \x1b[27m" (dim "type to search"))
                                   (string-append q "\x1b[7m \x1b[27m"))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matching models (try /login or configure config.sexp)")))
              (let loop ((ms vis) (i start) (out '()))
                (if (null? ms)
                    (reverse out)
                    (if (pair? (car ms))
                    (let* ((p (caar ms))
                           (sel? (= i idx))
                           (open? (or (> (string-length (str-trim q)) 0)
                                      (member p (or *open-providers* '())))))
                      (loop (cdr ms) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ")
                                                  (dim (if open? "- " "+ "))
                                                  (if sel? (acc (theme-bold p)) (theme-fg 'strong p))
                                                  "  " (dim (number->string (cdar ms))))
                                   width "…")
                                  out)))
                    (let* ((m (car ms))
                           (sel? (= i idx))
                           (cur? (mp-same-model? m (mp-cur-prov mp) (mp-cur-model mp)))
                           (def? (mp-same-model? m (mp-saved-prov mp) (mp-saved-model mp)))
                           (star (if (favourite-slot (key m)) (theme-fg 'accent "♥ ") "  "))
                           (id (truncate-to-width (me-id m) id-w "…"))
                           (pad (make-string (max 0 (- id-w (visible-width id))) #\space))
                           (prov (me-provider m))
                           (ppad (make-string (max 0 (- prov-w (visible-width prov))) #\space))
                           (a (ago m))
                           (apad (make-string (max 0 (- 4 (visible-width a))) #\space))
                           (notes (append (if cur? (list (theme-fg 'success "in use")) '())
                                          (if def? (list (dim "default")) '()))))
                      (loop (cdr ms) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ") star
                                                  (if sel? (acc (theme-bold id)) id) pad
                                                  (if grouped? "" (string-append "   " (theme-fg 'muted prov) ppad))
                                                  "   " apad (dim a)
                                                  (if (null? notes) "" (string-append "   " (str-join notes (dim " · ")))))
                                   width "…")
                                  out))))))))
         (sel-m (mp-selected-model mp))
         (sl-levels (if sel-m (me-levels sel-m) '()))
         (sl-level (and sel-m (mp-level-for mp sel-m)))
         (sl-note "thinking")
         (slider-rows (map (lambda (r) (truncate-to-width (string-append " " r) width ""))
                           (render-thinking-slider inner sl-levels sl-level sl-note now-ms-val)))
         (status-row (if (mp-status-text mp)
                         (list "" (truncate-to-width
                                   (string-append " " (theme-fg (mp-status-color mp) (mp-status-text mp)))
                                   width "…"))
                         '()))
         (help (list "ctrl+f favourite · alt+↑↓ reorder · alt+r refresh"
                     "←→ thinking · del forget thinking · ctrl+s save as default")))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "       " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "       " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "")
      slider-rows
      status-row
      (cons "" (map (lambda (h) (truncate-to-width (string-append " " (dim h)) width "…")) help)))
     width)))

(define-record-type thinking-panel-state
  (make-thinking-panel levels index current saved)
  thinking-panel-state?
  (levels  tp-levels)
  (index   tp-index   tp-index-set!)
  (current tp-current)
  (saved   tp-saved))

(define (tp-selected-level tp)
  (let ((ls (tp-levels tp)))
    (if (null? ls) "off" (list-ref ls (max 0 (min (tp-index tp) (- (length ls) 1)))))))

(define (tp-slider-moving? tp)
  (and tp (thinking-slider-moving? (tp-selected-level tp))))

(define (tp-render tp width now-ms-val)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (inner (max 10 (- width 2)))
         (levels (tp-levels tp))
         (cnt (length levels))
         (lvl (tp-selected-level tp))
         (note (str-join
                (filter identity
                        (list (and (equal? lvl (tp-current tp)) "in use")
                              (and (equal? lvl (tp-saved tp)) "default")))
                " · "))
         (slider-rows (map (lambda (r) (truncate-to-width (string-append " " r) width ""))
                           (render-thinking-slider inner levels lvl note now-ms-val)))
         (help (string-append "1–" (number->string (min 9 cnt)) " choose · del reset")))
    (wrap-panel-chrome
     (append
      (list "" (string-append " " (theme-fg 'strong (theme-bold "Thinking"))) "")
      slider-rows
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))


;;; ---------------------------------------------------------------------------
;;; /resume panel: Here / All tabs, Ctrl+N named toggle, path + name search,
;;; and cross-directory resume / fork dock.
;;; ---------------------------------------------------------------------------

(define-record-type resume-panel-state
  (make-resume-panel entries scope named-mode shown index query cwd)
  resume-panel-state?
  (entries    rp-entries)
  (scope      rp-scope      rp-scope-set!)      ; 'here | 'all
  (named-mode rp-named-mode rp-named-mode-set!) ; 'all | 'named | 'unnamed
  (shown      rp-shown      rp-shown-set!)
  (index      rp-index      rp-index-set!)
  (query      rp-query      rp-query-set!)
  (cwd        rp-cwd))

(define (rp-refilter! rp)
  (let* ((cwd (rp-cwd rp))
         (scope (rp-scope rp))
         (nmode (rp-named-mode rp))
         (q (str-trim (rp-query rp)))
         (by-scope (filter (lambda (e)
                             (let* ((m (cdr e))
                                    (ecwd (meta-str m "cwd"))
                                    (named? (eq? (json-alist-ref m "named" #f) #t)))
                               (and (or (eq? scope 'all) (string=? ecwd cwd))
                                    (case nmode
                                      ((named)   named?)
                                      ((unnamed) (not named?))
                                      (else      #t)))))
                           (rp-entries rp)))
         (filtered
          (if (= (string-length q) 0)
              by-scope
              (let ((scored
                     (filter-map
                      (lambda (e)
                        (let* ((m (cdr e))
                               (ecwd (meta-str m "cwd"))
                               (hay (string-append (meta-str m "name") " "
                                                   (meta-str m "id") " "
                                                   ecwd " " (shorten-home ecwd)))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc e))))
                      by-scope)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b)))))))))
    (rp-shown-set! rp filtered)
    (rp-index-set! rp (if (null? filtered) 0 (min (rp-index rp) (- (length filtered) 1))))))

(define (tui-open-resume-picker! ts)
  (tui-close-panels! ts)
  (let ((entries (sessions-list))
        (cwd (current-directory)))
    (if (null? entries)
        (tui-append-item! ts (vector 'notice "No sessions yet." #f))
        (let* ((has-here? (and (any (lambda (e) (string=? (meta-str (cdr e) "cwd") cwd)) entries) #t))
               (rp (make-resume-panel entries (if has-here? 'here 'all) 'all '() 0 "" cwd)))
          (rp-refilter! rp)
          (ts-resume-panel-set! ts rp)
          (ts-dirty?-set! ts #t)))))

(define (rp-render rp width max-height)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (inner (max 10 (- width 2)))
         (max-vis (max 1 (min 10 (- max-height 8))))
         (shown (rp-shown rp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (rp-index rp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (now (now-epoch))
         (scope (rp-scope rp))
         (nmode (rp-named-mode rp))
         (tab-idx (if (eq? scope 'here) 0 1))
         (tab-rows (render-tab-bar "Sessions" '("Here" "All") tab-idx width))
         (q (rp-query rp))
         (badge (case nmode
                  ((named)   (string-append "   " (theme-fg 'accent "named only")))
                  ((unnamed) (string-append "   " (theme-fg 'muted "unnamed only")))
                  (else      "")))
         (qline (truncate-to-width
                 (string-append " " (acc "┃ ")
                                (if (= (string-length q) 0)
                                    (string-append "\x1b[7m \x1b[27m" (dim "Filter name or path…"))
                                    (string-append q "\x1b[7m \x1b[27m"))
                                badge)
                 width "…"))
         (label-of (lambda (m)
                     (let ((nm (meta-str m "name")))
                       (terminal-label (if (string=? nm "") (meta-str m "id") nm)))))
         (lbl-w (min (max 14 (if (null? vis) 14 (list-max (map (lambda (e) (visible-width (label-of (cdr e)))) vis) 14)))
                     (max 12 (quotient inner 2))))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim (if (and (eq? scope 'here) (= (string-length (str-trim q)) 0) (eq? nmode 'all))
                                                  "No sessions in this directory (press tab for All)"
                                                  "No matching sessions"))))
              (let loop ((es vis) (i start) (out '()))
                (if (null? es)
                    (reverse out)
                    (let* ((e (car es))
                           (m (cdr e))
                           (sel? (= i idx))
                           (named? (eq? (json-alist-ref m "named" #f) #t))
                           (ecwd (meta-str m "cwd"))
                           (here? (string=? ecwd (rp-cwd rp)))
                           (lbl (truncate-to-width (label-of m) lbl-w "…"))
                           (pad (make-string (max 0 (- lbl-w (visible-width lbl))) #\space))
                           (meta-parts
                            (filter identity
                                    (list (dim (age-string (- now (meta-int m "updated" now))))
                                          (dim (string-append (number->string (meta-int m "turns" 0)) "t"))
                                          (and named? (eq? nmode 'all) (theme-fg 'change "named"))
                                          (and (eq? scope 'all)
                                               (if here?
                                                   (theme-fg 'success "here")
                                                   (dim (terminal-label (shorten-home ecwd))))))))
                           (desc (if (>= inner 32)
                                     (string-append pad "   " (str-join meta-parts (dim " · ")))
                                     "")))
                      (loop (cdr es) (+ i 1)
                            (cons (truncate-to-width
                                   (string-append " " (if sel? (acc "› ") "  ")
                                                  (if sel? (acc (theme-bold lbl)) lbl) desc)
                                   width "…")
                                  out)))))))
         (n-hint (case nmode ((named) "named") ((unnamed) "unnamed") (else "all")))
         (help (string-append "ctrl+n " n-hint)))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))

(define (tui-handle-resume-panel-key! ts key)
  (let* ((rp (ts-resume-panel ts))
         (cnt (length (rp-shown rp))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-resume-panel-set! ts #f))
      ((or (eq? key 'tab) (eq? key 'shift-tab))
       (rp-scope-set! rp (if (eq? (rp-scope rp) 'here) 'all 'here))
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'ctrl-n)
       (rp-named-mode-set! rp (case (rp-named-mode rp)
                                ((all) 'named)
                                ((named) 'unnamed)
                                (else 'all)))
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'enter)
       (if (> cnt 0)
           (let ((dir (car (list-ref (rp-shown rp) (rp-index rp)))))
             (ts-resume-panel-set! ts #f)
             (tui-resume-or-ask-dir! ts dir))
           (ts-resume-panel-set! ts #f)))
      ((eq? key 'up)
       (when (> cnt 0) (rp-index-set! rp (modulo (- (rp-index rp) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (rp-index-set! rp (modulo (+ (rp-index rp) 1) cnt))))
      ((eq? key 'page-up)
       (when (> cnt 0) (rp-index-set! rp (max 0 (- (rp-index rp) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (rp-index-set! rp (min (- cnt 1) (+ (rp-index rp) 10)))))
      ((eq? key 'ctrl-u)
       (rp-query-set! rp "")
       (rp-index-set! rp 0)
       (rp-refilter! rp))
      ((eq? key 'backspace)
       (let ((q (rp-query rp)))
         (when (> (string-length q) 0)
           (rp-query-set! rp (substring q 0 (utf8-prev-index q (string-length q))))
           (rp-index-set! rp 0)
           (rp-refilter! rp))))
      ((string? key)
       (rp-query-set! rp (string-append (rp-query rp) key))
       (rp-index-set! rp 0)
       (rp-refilter! rp)))
    (ts-dirty?-set! ts #t)))

(define (dir-prompt-render ts width)
  (let* ((dp (ts-dir-prompt ts))
         (scwd (terminal-label (vector-ref dp 1)))
         (exists? (vector-ref dp 2))
         (idx (vector-ref dp 3))
         (cur (terminal-label (current-directory)))
         (dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (row0 (string-append " " (if (= idx 0) (acc "› ") "  ")
                              (cond
                                ((not exists?) (dim (string-append "Session directory: " scwd " (missing)")))
                                ((= idx 0) (acc (string-append "Session directory: " scwd)))
                                (else (theme-fg 'text (string-append "Session directory: " scwd))))))
         (row1 (string-append " " (if (= idx 1) (acc "› ") "  ")
                              (if (= idx 1)
                                  (acc (string-append "Current directory: " cur))
                                  (theme-fg 'text (string-append "Current directory: " cur)))
                              (dim " (fork: new session ID, original kept)"))))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (list ""
                (string-append " " (theme-fg 'strong (theme-bold "Resume in which directory?")))
                ""
                row0
                row1))
     width)))

(define (tui-handle-dir-prompt-key! ts key)
  (let* ((dp (ts-dir-prompt ts))
         (dir (vector-ref dp 0))
         (scwd (vector-ref dp 1))
         (exists? (vector-ref dp 2))
         (idx (vector-ref dp 3)))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-dir-prompt-set! ts #f))
      ((or (eq? key 'up) (eq? key 'down) (eq? key 'tab))
       (vector-set! dp 3 (if (= idx 0) 1 0)))
      ((eq? key 'enter)
       (if (= idx 0)
           (if (not exists?)
               (tui-flash! ts "directory no longer exists" 1800 #t)
               (let ((ok? (handle-exceptions _ #f (change-directory scwd) #t)))
                 (if (not ok?)
                     (tui-flash! ts "could not enter directory" 1800 #t)
                     (begin
                       (ts-dir-prompt-set! ts #f)
                       (ts-branch-set! ts (fast-git-branch))
                       (ts-vcs-set! ts 'unknown)
                       (when (tty-isatty?) (tty-write-all (tui-osc7-seq)))
                       (tui-resume! ts dir)
                       (tui-flash! ts (string-append "resumed · " (shorten-home scwd)) 1800)))))
           (begin
             (ts-dir-prompt-set! ts #f)
             (tui-fork-from-dir! ts dir)))))
    (ts-dirty?-set! ts #t)))

;;; ---------------------------------------------------------------------------
;;; /tree panel (Esc Esc on empty idle prompt): non-destructive branch & fork
;;; ---------------------------------------------------------------------------

(define-record-type tree-panel-state
  (make-tree-panel filter rows shown index query)
  tree-panel-state?
  (filter trp-filter trp-filter-set!)  ; 'all | 'prompts | 'branches
  (rows   trp-rows   trp-rows-set!)    ; list of #(node prefix active? head? leaf? branch-here?)
  (shown  trp-shown  trp-shown-set!)
  (index  trp-index  trp-index-set!)
  (query  trp-query  trp-query-set!))

(define (tree-build-rows nodes head filter-mode)
  (let ((kids-ht (make-hash-table =)))
    (for-each (lambda (n)
                (let ((p (tn-parent n)))
                  (hash-table-set! kids-ht p (cons n (hash-table-ref/default kids-ht p '())))))
              nodes)
    (define (children-of id) (reverse (hash-table-ref/default kids-ht id '())))
    (let* ((roots (children-of 0))
           (active-chain (or (tree-chain nodes head #f) '()))
           (active-ids (map tn-id active-chain))
           (has-branches? (or (> (length roots) 1)
                              (and (any (lambda (n) (> (length (children-of (tn-id n))) 1)) nodes) #t)))
           (out '()))
      (define (walk kids guides)
        (let ((len (length kids)))
          (let loop ((ks kids) (i 0))
            (when (pair? ks)
              (let* ((n (car ks))
                     (id (tn-id n))
                     (last? (= i (- len 1)))
                     (branch-here? (> len 1))
                     (prefix (cond
                               ((not has-branches?) "")
                               (branch-here? (string-append guides (if last? "└─ " "├─ ")))
                               (else guides)))
                     (next-guides (cond
                                    ((not has-branches?) "")
                                    (branch-here? (string-append guides (if last? "   " "│  ")))
                                    (else guides)))
                     (sub (children-of id))
                     (leaf? (null? sub))
                     (head? (= id head))
                     (active? (and (memv id active-ids) #t))
                     (branch-point? (> (length sub) 1))
                     (keep? (case filter-mode
                              ((prompts)  (or (eq? (tn-kind n) 'user) branch-point? head? leaf?))
                              ((branches) (or branch-point? branch-here? head? leaf?))
                              (else #t))))
                (when keep?
                  (set! out (cons (vector n prefix active? head? leaf? branch-here?) out)))
                (walk sub next-guides)
                (loop (cdr ks) (+ i 1)))))))
      (walk roots "")
      (reverse out))))

(define (trp-refilter! tp ss #!optional (prefer-id #f))
  (let* ((rows (tree-build-rows (ss-tree-nodes ss) (ss-tree-head ss) (trp-filter tp)))
         (q (str-trim (trp-query tp)))
         (filtered
          (if (= (string-length q) 0)
              rows
              (let ((scored
                     (filter-map
                      (lambda (r)
                        (let* ((n (vector-ref r 0))
                               (hay (string-append (symbol->string (tn-kind n)) " " (tn-label n)))
                               (sc (fuzzy-score q hay)))
                          (and sc (cons sc r))))
                      rows)))
                (map cdr (sort scored (lambda (a b) (> (car a) (car b))))))))
         (find-id (lambda (target)
                    (and target
                         (let loop ((xs filtered) (i 0))
                           (cond ((null? xs) #f)
                                 ((= (tn-id (vector-ref (car xs) 0)) target) i)
                                 (else (loop (cdr xs) (+ i 1)))))))))
    (trp-rows-set! tp rows)
    (trp-shown-set! tp filtered)
    (trp-index-set! tp (or (find-id prefer-id)
                           (and (= (string-length q) 0) (find-id (ss-tree-head ss)))
                           (if (null? filtered) 0 (min (trp-index tp) (- (length filtered) 1)))))))

(define (tui-open-tree-panel! ts)
  (let ((ss (ts-session ts)))
    (cond
      ((not (eq? (ts-phase ts) 'idle))
       (tui-flash! ts "wait for the run to finish" 1400))
      ((not ss)
       (tui-flash! ts "no turns yet" 1400))
      (else
       (tui-take-up-edit! ts ss)
       (session-tree-sync! ss)
       (if (null? (ss-tree-nodes ss))
           (tui-flash! ts "no turns yet" 1400)
           (begin
             (tui-close-panels! ts)
             (let ((tp (make-tree-panel 'all '() '() 0 "")))
               (trp-refilter! tp ss (ss-tree-head ss))
               (ts-tree-panel-set! ts tp)
               (ts-dirty?-set! ts #t))))))))

(define (trp-render tp width max-height)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (acc (lambda (s) (theme-fg 'accent s)))
         (max-vis (max 1 (min 12 (- max-height 8))))
         (shown (trp-shown tp))
         (cnt (length shown))
         (idx (if (= cnt 0) 0 (max 0 (min (trp-index tp) (- cnt 1)))))
         (start (max 0 (min (- idx (quotient max-vis 2)) (max 0 (- cnt max-vis)))))
         (end (min cnt (+ start max-vis)))
         (vis (take (drop shown start) (max 0 (- end start))))
         (tab-idx (case (trp-filter tp) ((all) 0) ((prompts) 1) (else 2)))
         (tab-rows (render-tab-bar "Tree" '("All" "Prompts" "Branches") tab-idx width))
         (q (trp-query tp))
         (pos-str (if (> cnt 0)
                      (string-append "   " (dim (string-append "(" (number->string (+ idx 1)) "/" (number->string cnt) ")")))
                      ""))
         (qline (truncate-to-width
                 (string-append " " (acc "┃ ")
                                (if (= (string-length q) 0)
                                    (string-append "\x1b[7m \x1b[27m" (dim "Search…"))
                                    (string-append q "\x1b[7m \x1b[27m"))
                                pos-str)
                 width "…"))
         (rows
          (if (= cnt 0)
              (list (string-append "   " (dim "No matching turns")))
              (let loop ((rs vis) (i start) (out '()))
                (if (null? rs)
                    (reverse out)
                    (let* ((r (car rs))
                           (n (vector-ref r 0))
                           (pfx (vector-ref r 1))
                           (head? (vector-ref r 3))
                           (leaf? (vector-ref r 4))
                           (sel? (= i idx))
                           (kind (tn-kind n))
                           (lbl (terminal-label (tn-label n)))
                           (glyph (case kind
                                    ((user)      (theme-fg 'accent "┃ "))
                                    ((tool)      (theme-fg (if (tn-err? n) 'error 'success) "$ "))
                                    ((edit)      (theme-fg 'change "✎ "))
                                    (else        (dim "· "))))
                           (tag (cond
                                  (head? (theme-fg 'success "current"))
                                  (leaf? (theme-fg 'change "branch"))
                                  (else  "")))
                           (tag-w (visible-width tag))
                           (lead (string-append " " (if sel? (acc "› ") "  ") (dim pfx) glyph))
                           (lead-w (visible-width lead))
                           (room (max 6 (- width lead-w (if (> tag-w 0) (+ tag-w 3) 1))))
                           (body-txt (truncate-to-width (if (string=? lbl "") (symbol->string kind) lbl) room "…"))
                           (styled-body (cond
                                          (sel? (acc (theme-bold body-txt)))
                                          ((eq? kind 'user) (theme-fg 'strong body-txt))
                                          ((eq? kind 'tool) (theme-fg (if (tn-err? n) 'strong 'tool-title) body-txt))
                                          ((eq? kind 'edit) (theme-fg 'change body-txt))
                                          (else (theme-fg 'muted body-txt))))
                           (left (string-append lead styled-body))
                           (full (if (> tag-w 0)
                                     (string-append left
                                                    (make-string (max 2 (- width 1 tag-w (visible-width left))) #\space)
                                                    tag)
                                     left)))
                      (loop (cdr rs) (+ i 1)
                            (cons (truncate-to-width full width "…") out)))))))
         (help "←→ branch · ctrl+f fork"))
    (wrap-panel-chrome
     (append
      (cons "" tab-rows)
      (list qline "")
      (if (> start 0) (list (string-append "     " (dim (string-append "↑ " (number->string start) " more")))) '())
      rows
      (if (< end cnt) (list (string-append "     " (dim (string-append "↓ " (number->string (- cnt end)) " more")))) '())
      (list "" (truncate-to-width (string-append " " (dim help)) width "…")))
     width)))

;; Preserve the old files as a branch only after a verified restore.
(define (tui-preview-rewind! ts node target changed?)
  (let* ((ss (ts-session ts)) (vcs (tui-ensure-vcs! ts)) (dir (tui-snap-dir ts))
         (before (tui-capture-snapshot! ts))
         (plan (and before (vcs-restore-plan vcs dir before target))))
    (define (confirm idx)
      (when (= idx 1)
        (cond
          ((not (equal? before (tui-capture-snapshot! ts)))
           (tui-preview-rewind! ts node target #t))
          (else
           (case (vcs-restore-tree! vcs dir before target)
             ((ok)
              (let* ((nodes (ss-tree-nodes ss)) (head (tree-node-find nodes (ss-tree-head ss))))
                (unless (equal? before (session-tree-node-snapshot nodes head))
                  (session-tree-push! ss 'edit "working tree before rewind" #f #f #t (ss-items-vec ss) before)))
              (tui-tree-checkout! ts node (+ (length (car plan)) (length (cdr plan)))))
             ((failed)
              (tui-append-item! ts (vector 'notice "Rewind failed. Files and conversation unchanged." #t)))
             (else
              (tui-append-item! ts (vector 'notice (string-append "Rewind and rollback failed. Check files. Original tree: " before
                                                                 " in " dir) #t))))))))
    (if (not plan)
        (tui-append-item! ts (vector 'notice "Cannot preview rewind. Files and conversation unchanged." #t))
        (let ((lines (append (map (lambda (p) (string-append "   delete   " (json->string p))) (car plan))
                             (map (lambda (p) (string-append "   restore  " (json->string p))) (cdr plan)))))
          (ts-choice-prompt-set!
           ts (vector (if changed? "Files changed. Check the new preview." "Rewind files")
                      '(("Cancel" . "") ("Restore files and conversation" . "")) 0 confirm
                      (if (null? lines) '("   Files already match.") lines) 0))))))

(define (tui-tree-checkout! ts node restored)
  (let* ((ss (ts-session ts)) (ed (ts-editor ts))
         (is-user? (eq? (tn-kind node) 'user))
         (target-id (if is-user? (tn-parent node) (tn-id node)))
         (prefill (and is-user? (or (tn-text node) (tn-label node)))))
    (cond
      ((and (not restored) (not is-user?) (= target-id (ss-tree-head ss)))
       (ts-dirty?-set! ts #t))
      ((not (handle-exceptions _ #f (session-tree-checkout! ss target-id (not restored))))
       (tui-append-item! ts (vector 'notice "Could not switch to that turn." #t)))
      (else
       (ed-hist-idx-set! ed -1)
       (ts-flips-set! ts '())
       (ts-items-set! ts (transcript->display-items (ss-items-vec ss) (ss-shell-name ss) (ts-cfg ts)))
       (tui-clear-selection! ts)
       (ts-follow-end?-set! ts #t)
       (when prefill
         (ed-text-set! ed prefill)
         (ed-cursor-set! ed (string-length prefill))
         (tui-absorb-shell-prefix! ts))
       (cond
         (restored
          (ts-branch-set! ts (fast-git-branch))
          (tui-flash! ts (if (zero? restored) "tree · files already matched"
                             (string-append "tree · restored " (number->string restored)
                                            (if (= restored 1) " file" " files"))) 1800))
         (prefill (tui-flash! ts "tree · rewound to prompt" 1600))
         (else (tui-flash! ts "tree · branched" 1600)))))))

(define (tui-tree-apply! ts node fork?)
  (let* ((ss (ts-session ts))
         (ed (ts-editor ts))
         (is-user? (eq? (tn-kind node) 'user))
         (target-id (if is-user? (tn-parent node) (tn-id node)))
         (prefill (and is-user? (or (tn-text node) (tn-label node)))))
    (ts-tree-panel-set! ts #f)
    (if fork?
        (let ((new-ss (handle-exceptions _ #f (session-fork-at-node! (ts-cfg ts) ss target-id #t))))
          (if (not new-ss)
              (tui-append-item! ts (vector 'notice "Could not fork from that turn." #t))
              (begin
                (tui-install-session! ts new-ss)
                (when prefill
                  (ed-text-set! ed prefill)
                  (ed-cursor-set! ed (string-length prefill))
                  (tui-absorb-shell-prefix! ts))
                (tui-flash! ts (string-append "forked · " (session-id new-ss)) 1800))))
        (let ((snap (session-tree-node-snapshot (ss-tree-nodes ss) node)))
          (if (and snap (vector? (tui-ensure-vcs! ts)))
              (begin
                (ts-choice-prompt-set!
                 ts (vector "Rewind to turn"
                            '(("Conversation only" . " (files on disk unchanged)")
                              ("Conversation and files" . " (preview changes)"))
                            0 (lambda (idx) (if (= idx 1) (tui-preview-rewind! ts node snap #f)
                                                (tui-tree-checkout! ts node #f)))))
                (ts-dirty?-set! ts #t))
              (tui-tree-checkout! ts node #f))))))

(define (tui-handle-tree-panel-key! ts key)
  (let* ((tp (ts-tree-panel ts))
         (ss (ts-session ts))
         (shown (trp-shown tp))
         (cnt (length shown))
         (sel-id (and (> cnt 0) (tn-id (vector-ref (list-ref shown (trp-index tp)) 0)))))
    (define (jump-branch! dir)
      (when (> cnt 0)
        (let* ((cur (trp-index tp))
               (tip? (lambda (i)
                       (let ((r (list-ref shown i)))
                         (or (vector-ref r 3) (vector-ref r 4))))))
          (let loop ((step 1))
            (when (< step cnt)
              (let ((j (modulo (+ cur (* dir step)) cnt)))
                (if (tip? j)
                    (trp-index-set! tp j)
                    (loop (+ step 1)))))))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c))
       (ts-tree-panel-set! ts #f))
      ((eq? key 'tab)
       (trp-filter-set! tp (case (trp-filter tp) ((all) 'prompts) ((prompts) 'branches) (else 'all)))
       (trp-refilter! tp ss sel-id))
      ((eq? key 'shift-tab)
       (trp-filter-set! tp (case (trp-filter tp) ((all) 'branches) ((branches) 'prompts) (else 'all)))
       (trp-refilter! tp ss sel-id))
      ((or (eq? key 'enter) (eq? key 'ctrl-f))
       (if (> cnt 0)
           (tui-tree-apply! ts (vector-ref (list-ref shown (trp-index tp)) 0) (eq? key 'ctrl-f))
           (ts-tree-panel-set! ts #f)))
      ((eq? key 'up)
       (when (> cnt 0) (trp-index-set! tp (modulo (- (trp-index tp) 1) cnt))))
      ((eq? key 'down)
       (when (> cnt 0) (trp-index-set! tp (modulo (+ (trp-index tp) 1) cnt))))
      ((eq? key 'left)  (jump-branch! -1))
      ((eq? key 'right) (jump-branch! 1))
      ((eq? key 'page-up)
       (when (> cnt 0) (trp-index-set! tp (max 0 (- (trp-index tp) 10)))))
      ((eq? key 'page-down)
       (when (> cnt 0) (trp-index-set! tp (min (- cnt 1) (+ (trp-index tp) 10)))))
      ((eq? key 'ctrl-u)
       (trp-query-set! tp "")
       (trp-refilter! tp ss sel-id))
      ((eq? key 'backspace)
       (let ((q (trp-query tp)))
         (when (> (string-length q) 0)
           (trp-query-set! tp (substring q 0 (utf8-prev-index q (string-length q))))
           (trp-refilter! tp ss sel-id))))
      ((string? key)
       (trp-query-set! tp (string-append (trp-query tp) key))
       (trp-refilter! tp ss)))
    (ts-dirty?-set! ts #t)))

(define (tui-ensure-session! ts)
  (or (ts-session ts)
      (let ((ss (session-create! (ts-cfg ts) #t)))
        (ts-session-set! ts ss)
        ss)))

(define (choice-preview-lines p width)
  (if (= (vector-length p) 6)
      (append-map (lambda (line) (wrap-text-with-ansi (display-safe-text line) width)) (vector-ref p 4))
      '()))

(define (choice-prompt-render ts width)
  (let* ((p (ts-choice-prompt ts))
         (rows (vector-ref p 1))
         (lines (choice-preview-lines p width))
         (page (max 1 (- (ts-rows ts) 12)))
         (top (if (null? lines) 0 (min (vector-ref p 5) (max 0 (- (length lines) page)))))
         (idx (vector-ref p 2)))
    (define (row i)
      (let ((item (list-ref rows i)))
        (string-append (if (= idx i)
                           (theme-fg 'accent (string-append " › " (car item)))
                           (string-append "   " (theme-fg 'text (car item))))
                       (theme-fg 'dim (cdr item)))))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append (list "" (string-append " " (theme-fg 'strong (theme-bold (vector-ref p 0)))) "")
                  (take (drop lines top) page)
                  (list (row 0) (row 1) ""
                        (theme-fg 'dim (if (> (length lines) page)
                                           "   pgup/pgdn scroll · enter confirm · esc cancel"
                                           "   enter confirm · esc cancel")))))
     width)))

(define (tui-handle-choice-prompt-key! ts key)
  (let* ((p (ts-choice-prompt ts))
         (idx (vector-ref p 2)))
    (case key
      ((esc ctrl-c) (ts-choice-prompt-set! ts #f))
      ((up down tab) (vector-set! p 2 (- 1 idx)))
      ((page-up page-down)
       (when (= (vector-length p) 6)
         (let ((page (max 1 (- (ts-rows ts) 12)))
               (n (length (choice-preview-lines p (tui-text-width (ts-cols ts))))))
           (vector-set! p 5 (max 0 (min (- n page) (+ (vector-ref p 5) (if (eq? key 'page-up) (- page) page))))))))
      ((enter)
       (ts-choice-prompt-set! ts #f)
       ((vector-ref p 3) idx)))
    (ts-dirty?-set! ts #t)))

(define (tui-any-panel-open? ts)
  (or (ts-question ts) (ts-picker ts) (ts-model-panel ts) (ts-thinking-panel ts)
      (ts-jobs-panel ts) (ts-settings ts)
      (ts-resume-panel ts) (ts-dir-prompt ts) (ts-tree-panel ts) (ts-choice-prompt ts) (ts-usage-panel ts)))

(define (tui-close-panels! ts)
  (voice-stop!)
  (when (ts-model-panel ts)
    (mp-dispose! (ts-model-panel ts))
    (ts-model-panel-set! ts #f))
  (ts-thinking-panel-set! ts #f)
  (ts-jobs-panel-set! ts #f)
  (ts-settings-set! ts #f)
  (ts-picker-set! ts #f)
  (ts-resume-panel-set! ts #f)
  (ts-dir-prompt-set! ts #f)
  (ts-tree-panel-set! ts #f)
  (ts-choice-prompt-set! ts #f)
  (when (ts-usage-panel ts)
    (usage-abort! (ts-usage-panel ts))
    (ts-usage-panel-set! ts #f)))

;; A message you typed is queued. The output of your ! commands waits in the same queues
;; and does not count: it is not shown.
(define (tui-has-queued? ts)
  (or (any vector? (ts-steer-queue ts)) (any vector? (ts-followup-queue ts))))

;; The model works, or a command of yours runs: the spinner turns.
(define (tui-working? ts)
  (or (memq (ts-phase ts) '(streaming tool)) (ts-user-job ts)))

;; Pull queued messages back into the editor for editing (Up in empty editor / Alt+Up / Esc).
;; The output of your ! commands stays queued.
(define (tui-dequeue-to-editor! ts)
  (when (and (tui-has-queued? ts) (not (ws-in-flight? (ts-stream ts))))
    (let* ((ed (ts-editor ts))
           (all (filter vector? (append (ts-steer-queue ts) (ts-followup-queue ts))))
           (joined (str-join (map (lambda (m) (vector-ref m 0)) all) "\n"))
           (cur (ed-text ed))
           (combined (if (> (string-length (str-trim cur)) 0)
                         (string-append joined "\n" cur)
                         joined)))
      (ts-steer-queue-set! ts (filter pair? (ts-steer-queue ts)))
      (ts-followup-queue-set! ts (filter pair? (ts-followup-queue ts)))
      (ed-text-set! ed combined)
      (ed-cursor-set! ed (string-length combined))
      (ts-dirty?-set! ts #t))))


;;; ---------------------------------------------------------------------------
;;; Background jobs, as far as the screen is concerned
;;; ---------------------------------------------------------------------------

(define (tui-jobs-session ts)
  (and (ts-session ts) (ss-dir (ts-session ts))))

(define (tui-request-quit! ts)
  (let* ((session (tui-jobs-session ts))
         (running (if session (filter (lambda (j) (eq? (job-state j) 'running)) (tui-jobs-list ts)) '()))
         (n (length running)))
    (define (confirm idx)
      (let ((failed? #f))
        (when (= idx 1)
          (for-each
           (lambda (old)
             (let ((j (job-read (job-id old))))
               (when (and (eq? (job-state j) 'running)
                          (equal? (job-session j) session)
                          (equal? (job-pid j) (job-pid old))
                          (not (job-signal! j SIGTERM)))
                 (set! failed? #t)
                 (tui-flash! ts (format "Could not stop job #~A." (job-id j)) 3000 #t))))
           running)
          ;; Give supervisors time to record exits before the final count, even if some jobs ignore TERM.
          (let wait ((left 10))
            (when (and (> left 0) (any (lambda (j) (file-locked? (job-path (job-id j) "log"))) running))
              (sleep-ms 10)
              (wait (- left 1)))))
        (unless failed? (ts-quit?-set! ts #t))))
    (if (zero? n)
        (ts-quit?-set! ts #t)
        (begin
          (ts-key-prefix-set! ts #f)
          (tui-flash! ts "ctrl+c again to quit" 0)
          (ts-choice-prompt-set!
           ts (vector (if (= n 1) "1 background job still running" (format "~A background jobs still running" n))
                      '(("Leave running" . "") ("Stop and quit" . ""))
                      0 confirm))
          (ts-dirty?-set! ts #t)))))

;; A command may have started a job as its last act, and after it the interface may sit
;; still with nothing to wake it: look when a command ends, not a second later.
(define (tui-jobs-look-now! ts)
  (ts-jobs-set! ts (cons 0 (cdr (ts-jobs ts)))))

;; Build a redacted wake message when a job that wakes its session exits.
;; Always scrubs session secrets and collar's own API keys, and on remote URLs
;; scrubs high-confidence secret patterns so unattended wakeups fail closed.
(define (tui-build-job-wake-message ts ss j)
  (let* ((cfg (ts-cfg ts))
         (id (job-id j))
         (log-path (job-path id "log"))
         (raw-tail (or (file-tail log-path 4096) ""))
         (body (drop-trailing-blank (display-safe-text raw-tail)))
         (note (or (job-wake j) ""))
         (dur (fmt-duration (job-seconds j (now-epoch))))
         (header (string-append "[job #" (number->string id) " " (job-state-string j) " · " dur "] `"
                                (one-line-summary (job-command j) 120) "`"))
         (meta (str-join (filter identity
                                 (list header
                                       (and (> (string-length note) 0) (string-append "note: " note))
                                       (string-append "log: " log-path)))
                         "\n"))
         (full (if (> (string-length body) 0)
                   (string-append meta "\n\n" body)
                   meta))
         (clean1 (let ((secs (secrets-read (ss-dir ss))))
                   (if (pair? secs) (secrets-redact full secs) full)))
         (own (egress-scan-own clean1 (cfg-own-secrets cfg)))
         (clean2 (if (pair? own) (egress-redact clean1 own) clean1)))
    (if (and (not (local-url? (ss-base-url ss)))
             (not (string=? (cfg-egress-gate cfg) "off")))
        (let ((pats (egress-scan-patterns clean2 (ts-egress-allowed ts))))
          (if (pair? pats) (egress-redact clean2 pats) clean2))
        clean2)))

(define (tui-can-wake-now? ts)
  (and (eq? (ts-phase ts) 'idle)
       (not (ts-login-session ts))
       (not (ts-question ts))
       (not (ts-askpass ts))
       (not (ts-secret ts))
       (not (ts-egress-gate ts))))

(define (tui-deliver-wake-list! ts msgs)
  (let ((ss (ts-session ts))
        (combined (str-join msgs "\n\n")))
    (when (and ss (> (string-length combined) 0))
      (tui-take-up-edit! ts ss)
      (tui-append-item! ts (vector 'user combined #t))
      (session-append-user! ss combined #t '())
      (tui-start-llm-turn! ts))))

(define (tui-deliver-wakes! ts)
  (let ((msgs (ts-wake-queue ts)))
    (ts-wake-queue-set! ts '())
    (when (pair? msgs)
      (tui-deliver-wake-list! ts msgs))))

(define (tui-deliver-wake-after! ts)
  (let ((msgs (ts-wake-after-queue ts)))
    (ts-wake-after-queue-set! ts '())
    (when (pair? msgs)
      (tui-deliver-wake-list! ts msgs))))

;; Once a second: how many of this session's jobs run, a row for each that ended,
;; and wake the session for each of them that has a wake file (see jobs.scm).
(define (tui-jobs-tick! ts now)
  (let ((session (tui-jobs-session ts)))
    (when (and session (not (ts-choice-prompt ts)) (>= (- now (car (ts-jobs ts))) 1000))
      (let ((st (handle-exceptions _ (cons 0 '()) (jobs-status session 'screen))))
        (unless (= (car st) (cdr (ts-jobs ts))) (ts-dirty?-set! ts #t))
        (ts-jobs-set! ts (cons now (car st)))
        (let ((now-wakes '())
              (after-wakes '()))
          (for-each
           (lambda (j)
             (let ((w? (and (job-wake j) #t))
                   (a? (job-wake-after? j)))
               (tui-append-item! ts (vector 'notice
                                            (string-append "job " (number->string (job-id j))
                                                           (cond (a? " · wake(after) · ")
                                                                 (w? " · wake · ")
                                                                 (else " · "))
                                                           (job-state-string j)
                                                           " · `" (one-line-summary (job-command j) 60) "`")
                                            (not (eqv? (job-rc j) 0))))
               (when w?
                 (if a?
                     (set! after-wakes (cons j after-wakes))
                     (set! now-wakes (cons j now-wakes))))))
           (cdr st))
          (let ((ss (ts-session ts)))
            (when (and ss (pair? now-wakes))
              (let ((msgs (map (lambda (j) (tui-build-job-wake-message ts ss j)) (reverse now-wakes))))
                (ts-wake-queue-set! ts (append (ts-wake-queue ts) msgs))))
            (when (and ss (pair? after-wakes))
              (let ((msgs (map (lambda (j) (tui-build-job-wake-message ts ss j)) (reverse after-wakes))))
                (ts-wake-after-queue-set! ts (append (ts-wake-after-queue ts) msgs))))
            (when (tui-can-wake-now? ts)
              (cond
                ((pair? (ts-wake-queue ts))       (tui-deliver-wakes! ts))
                ((pair? (ts-wake-after-queue ts)) (tui-deliver-wake-after! ts))))))))))

;;; ---------------------------------------------------------------------------
;;; The jobs panel: the session's jobs, the picked one's whole command, and the end of its log
;;; ---------------------------------------------------------------------------

(define (tui-jobs-list ts)
  (handle-exceptions _ '() (jobs-list (tui-jobs-session ts))))

(define (tui-open-jobs-panel! ts)
  (let ((js (tui-jobs-list ts)))
    (tui-close-panels! ts)
    (if (null? js)
        (tui-append-item! ts (vector 'notice "No jobs." #f))
        (ts-jobs-panel-set! ts (vector (- (length js) 1) #f)))
    (ts-dirty?-set! ts #t)))

(define (jp-render ts width max-height)
  (let* ((jp (ts-jobs-panel ts))
         (js (tui-jobs-list ts))
         (n (length js))
         (idx (max 0 (min (vector-ref jp 0) (- n 1))))
         (now (now-epoch))
         (dim (lambda (s) (theme-fg 'dim s)))
         (max-list (max 1 (min 6 n)))
         (start (max 0 (min (- idx (quotient max-list 2)) (- n max-list))))
         (visible (take (drop js start) (min max-list (- n start))))
         (flag (lambda (j) (cond ((job-wake-after? j) "wake(after)") ((job-wake j) "wake") (else ""))))
         (ran (lambda (j) (fmt-duration (job-seconds j now))))
         ;; Each column as wide as its widest cell, the run time at least as wide as "59m 59s":
         ;; a running job's growing time does not move the commands.
         (col-w (lambda (cell least) (list-max (map (lambda (j) (string-length (cell j))) visible) least)))
         (id-w (col-w (lambda (j) (number->string (job-id j))) 0))
         (state-w (col-w job-state-string 0))
         (flag-w (col-w flag 0))
         (ran-w (col-w ran 7))
         (pad (lambda (s w) (string-append s (make-string (- w (string-length s)) #\space))))
         ;; The picked job's command, wrapped, gets the rows left by the other jobs, 6 of log and the panel's 7.
         (cmd-max (max 1 (- max-height 12 max-list)))
         (rows
          (let loop ((xs visible) (i start) (acc '()))
            (if (null? xs)
                (reverse acc)
                (let* ((j (car xs))
                       (st (job-state j))
                       (head (string-append " " (if (= i idx) (theme-fg 'accent "›") " ") " "
                                            (theme-fg 'strong (pad (number->string (job-id j)) id-w)) "  "
                                            (theme-fg (cond ((eq? st 'running) 'accent)
                                                            ((eqv? (job-rc j) 0) 'dim)
                                                            (else 'error))
                                                      (pad (job-state-string j) state-w))
                                            (if (> flag-w 0) (string-append " " (theme-fg 'accent (pad (flag j) flag-w))) "")
                                            "  " (theme-fg 'muted (pad (ran j) ran-w)) "  "))
                       (hw (visible-width head))
                       (inner (max 8 (- width hw)))
                       (cmd-rows
                        (if (= i idx)
                            (let* ((wrapped (wrap-text-with-ansi (display-safe-text (job-command j)) inner))
                                   (kept (if (> (length wrapped) cmd-max)
                                             (append (take wrapped (- cmd-max 1))
                                                     (list (string-append (list-ref wrapped (- cmd-max 1)) "…")))
                                             wrapped)))
                              (cons (string-append head (car kept))
                                    (map (lambda (l) (string-append (make-string hw #\space) l)) (cdr kept))))
                            (list (string-append head (one-line-summary (job-command j) inner))))))
                  (loop (cdr xs) (+ i 1)
                        (append (reverse (map (lambda (l) (truncate-to-width l width "…")) cmd-rows)) acc))))))
         (sel (and (> n 0) (list-ref js idx)))
         (log-n (if (vector-ref jp 1) (max 6 (- max-height (+ (length rows) 7))) 6))
         (text (and sel (file-tail (job-path (job-id sel) "log") 16384)))
         (lines (if text
                    (let ((ls (str-split-lines (drop-trailing-blank (display-safe-text text)))))
                      (if (equal? ls '("")) '() ls))
                    '()))
         (shown (if (> (length lines) log-n) (drop lines (- (length lines) log-n)) lines))
         (rail (string-append " " (dim "│") " ")))
    (wrap-panel-chrome
     (append
      (list "" (string-append " " (theme-fg 'strong (theme-bold "Jobs"))) "")
      rows
      (list "")
      (if (null? shown)
          (list (string-append rail (dim "(nothing printed yet)")))
          (map (lambda (l) (truncate-to-width (string-append rail (theme-fg 'tool-out (close-sgr l))) width "…")) shown))
      (list "" (truncate-to-width
                (string-append "   " (dim "enter more of the log · k kill"))
                width "…")))
     width)))

(define (tui-handle-jobs-panel-key! ts key)
  (let* ((jp (ts-jobs-panel ts))
         (js (tui-jobs-list ts))
         (n (length js))
         (idx (max 0 (min (vector-ref jp 0) (- n 1)))))
    (cond
      ((or (eq? key 'esc) (eq? key 'ctrl-c) (= n 0))
       (ts-jobs-panel-set! ts #f))
      ((eq? key 'up) (vector-set! jp 0 (max 0 (- idx 1))))
      ((eq? key 'down) (vector-set! jp 0 (min (- n 1) (+ idx 1))))
      ((eq? key 'enter) (vector-set! jp 1 (not (vector-ref jp 1))))
      ((equal? key "k")
       (let ((j (list-ref js idx)))
         (when (and (eq? (job-state j) 'running) (not (job-signal! j SIGTERM)))
           (tui-flash! ts "Could not stop job." 2000 #t)))))
    (ts-dirty?-set! ts #t)))

(define (tui-open-usage-panel! ts)
  (let ((es (usage-start (ts-cfg ts))))
    (tui-close-panels! ts)
    (if (null? es)
        (tui-append-item! ts (vector 'notice "No signed-in provider reports usage." #f))
        (ts-usage-panel-set! ts es))
    (ts-dirty?-set! ts #t)))

;; Per provider: its name, then per row a bar (label, bar and amount, detail) or a line.
(define (up-render ts width)
  (let* ((dim (lambda (s) (theme-fg 'dim s)))
         (pad "   ")
         (row-lines
          (lambda (r)
            (if (string? r)
                (list (string-append pad (dim r)))
                (let* ((pct (max 0 (min 100 (vector-ref r 1))))
                       (right (vector-ref r 2))
                       (bw (max 10 (- width (string-length pad) (visible-width right) 3)))
                       (fill (inexact->exact (round (* bw (/ pct 100))))))
                  (append
                   (list (string-append pad (theme-fg 'text (vector-ref r 0)))
                         (string-append pad
                                        (theme-fg (if (>= pct 100) 'error 'accent) (str-repeat "━" fill))
                                        (dim (str-repeat "─" (- bw fill)))
                                        "  " right))
                   (if (string=? (vector-ref r 3) "") '() (list (string-append pad (dim (vector-ref r 3)))))
                   (list ""))))))
         (block
          (lambda (e)
            (let* ((rows (vector-ref e 2))
                   (body (if rows (append-map row-lines rows) (list (string-append pad (dim "…"))))))
              (append (list (string-append " " (theme-fg 'strong (vector-ref e 0))))
                      body
                      (if (and (pair? body) (string=? (last body) "")) '() (list "")))))))
    (wrap-panel-chrome
     (map (lambda (l) (truncate-to-width l width "…"))
          (append (list "" (string-append " " (theme-fg 'strong (theme-bold "Usage"))) "")
                  (append-map block (ts-usage-panel ts))))
     width)))

(define (tui-handle-usage-panel-key! ts key)
  (when (or (eq? key 'esc) (eq? key 'ctrl-c) (eq? key 'enter) (equal? key "q"))
    (tui-close-panels! ts))
  (ts-dirty?-set! ts #t))

;; /btw is a side conversation above the prompt. While it is open, what you send goes to it.
;; The model gets the main conversation as it is at that moment, up to the last complete
;; exchange, and then the side conversation, which is kept nowhere.
;; The panel: #(stream origin exchanges top follow? total-rows), the last exchange first.
;; An exchange: #(shown-question question images answer error?).
(define (tui-btw-stream ts)
  (let ((p (ts-btw-panel ts))) (and p (vector-ref p 0))))

(define (tui-btw-open! ts)
  (unless (ts-btw-panel ts)
    (ts-btw-panel-set! ts (vector #f #f '() 0 #t 0))
    (ts-dirty?-set! ts #t)))

(define (tui-btw-ask! ts question)
  (if (tui-btw-stream ts)
      (tui-flash! ts "/btw is still answering" 1400)
      (handle-exceptions exn
        (tui-append-item! ts (vector 'notice (string-append "Request error: " (condition->message exn)) #t))
        (let ((ss (tui-ensure-session! ts)))
          (session-ingest-child-costs! ss)
          (when (session-over-budget? ss) (error "Session budget reached."))
          (session-renew-oauth! ss (ts-cfg ts))
          (let* ((proto (ss-proto ss))
                 (items (ss-items-vec ss))
                 (pending (ss-tree-pending ss))
                 (history (if pending (subvector items 0 (- (vector-length items) (length (car pending)))) items))
                 (earlier (if (ts-btw-panel ts) (vector-ref (ts-btw-panel ts) 2) '()))
                 (exchange (vector (str-trim (tui-pills-expand ts question 'display)) (tui-pills-expand ts question 'model)
                                   (tui-take-images! ts ss question) "" #f))
                 (said (append-map (lambda (x)
                                     (if (vector-ref x 4)
                                         '()
                                         (cons (user-item proto (vector-ref x 1) (vector-ref x 2))
                                               (assistant-items proto (vector-ref x 3) '() '()))))
                                   (reverse earlier)))
                 (item (user-item proto (vector-ref exchange 1) (vector-ref exchange 2)))
                 (sys (string-append "Answer only the last user question. The earlier conversation is context. You have no tools."
                                     (session-prompt-files! ss (ts-cfg ts))))
                 (req (prov-build-request proto (ss-model ss) sys (vec-append-list history (append said (list item)))
                                          (ss-shell-name ss) provider: (ss-provider ss) thinking: (ss-thinking ss)
                                          session-id: (session-id ss) no-tools?: #t))
                 (ps (prov-start-stream! proto (ss-base-url ss) (ss-api-key ss) req (ss-dir ss)
                                         extra-headers: (ss-extra-headers ss) idle-s: (cfg-idle-s (ts-cfg ts))
                                         on-text: (lambda (d) (ts-dirty?-set! ts #t)))))
            (ts-btw-panel-set! ts (vector ps (list (ss-provider ss) (ss-model ss) (ss-thinking ss))
                                          (cons exchange earlier) 0 #t 0))
            (ts-dirty?-set! ts #t))))))

(define (tui-pump-btw! ts)
  (let* ((p (ts-btw-panel ts)) (ps (vector-ref p 0)))
    (when (and ps (prov-pump! ps))
      (let* ((res (prov-stream-result ps))
             (exchange (car (vector-ref p 2)))
             (text (cdr (assoc 'text res)))
             (err (or (cdr (assoc 'error res))
                      (and (pair? (cdr (assoc 'tool-calls res))) "Commands are not available in /btw.")
                      (and (string=? (str-trim text) "") "The model gave no answer."))))
        (session-record-usage! (ts-session ts) res (vector-ref p 1))
        (vector-set! p 0 #f)
        (vector-set! exchange 3 (or err text))
        (vector-set! exchange 4 (and err #t))
        (ts-dirty?-set! ts #t)))))

(define (tui-btw-close! ts)
  (when (tui-btw-stream ts) (prov-abort! (tui-btw-stream ts)))
  (ts-btw-panel-set! ts #f)
  (ts-sb-drag?-set! ts #f)
  (ts-dirty?-set! ts #t))

;; Esc stops the answer and keeps what there is of it. With no answer to stop it closes /btw.
(define (tui-btw-esc! ts)
  (let* ((p (ts-btw-panel ts)) (ps (vector-ref p 0)) (exchanges (vector-ref p 2))
         (text (if ps (string-concat-rev (ps-text-acc ps)) ""))
         (left (if (and ps (string=? (str-trim text) "")) (cdr exchanges) exchanges)))
    (if (or (not ps) (null? left))
        (tui-btw-close! ts)
        (begin
          (prov-abort! ps)
          (vector-set! p 0 #f)
          (vector-set! (car exchanges) 3 text)
          (vector-set! p 2 left)
          (ts-dirty?-set! ts #t)))))

(define (tui-btw-scroll! ts delta)
  (let ((p (ts-btw-panel ts)))
    (vector-set! p 3 (max 0 (+ (vector-ref p 3) delta)))
    (vector-set! p 4 #f)
    (ts-dirty?-set! ts #t)))

(define (btw-page-size rows)
  (max 1 (- (quotient rows 2) 2)))

;; The rows above the prompt, drawn as the transcript draws them, with a scroll bar at the
;; right edge when they do not all fit.
(define (btw-rows ts width rows)
  (let* ((p (ts-btw-panel ts)) (ps (vector-ref p 0)) (exchanges (vector-ref p 2)) (page (btw-page-size rows))
         (text-w (- width 1))
         (body (drop (append-map
                     (lambda (x)
                       (let ((text (strip-terminal-sequences
                                    (if (and ps (eq? x (car exchanges))) (string-concat-rev (ps-text-acc ps)) (vector-ref x 3)))))
                         (append (render-user-item (vector-ref x 0) #f text-w)
                                 (cond ((string=? text "") '())
                                       ((vector-ref x 4) (render-notice-item text #t text-w))
                                       (else (receive (rs _) (markdown-rows text text-w (gutter-width) #f)
                                               (cons "" (drop-blank-tail rs))))))))
                     (reverse exchanges))
                     1))
         (limit (max 0 (- (length body) page)))
         (top (if (vector-ref p 4) limit (min (vector-ref p 3) limit)))
         (sb (tui-scrollbar-geom (length body) page top))
         (shown (take (drop body top) page)))
    (vector-set! p 3 top)
    (vector-set! p 4 (= top limit))
    (vector-set! p 5 (length body))
    (append (list (string-append (if ps (tui-spinner-mark ts) (gutter-pad)) (theme-fg 'muted "/btw")))
            (if sb
                (let loop ((ls shown) (r 0))
                  (if (null? ls)
                      '()
                      (let ((line (truncate-to-width (car ls) text-w "")))
                        (cons (string-append line (make-string (max 0 (- text-w (visible-width line))) #\space)
                                             (tui-scrollbar-cell ts 'btw sb r))
                              (loop (cdr ls) (+ r 1))))))
                shown)
            (list ""))))

;; The keys that are not the prompt's while /btw is open. #f for one that is.
(define (tui-btw-key! ts key)
  (let ((page (btw-page-size (ts-rows ts))) (empty? (string=? (ed-text (ts-editor ts)) "")))
    (case key
      ((esc ctrl-c) (tui-btw-esc! ts) #t)
      ((page-up)    (tui-btw-scroll! ts (- page)) #t)
      ((page-down)  (tui-btw-scroll! ts page) #t)
      ((up)         (and empty? (begin (tui-btw-scroll! ts -1) #t)))
      ((down)       (and empty? (begin (tui-btw-scroll! ts 1) #t)))
      (else #f))))
