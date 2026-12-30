;;;; completion.scm — Tab in shell mode: bash completes the line with its own readline.

(import (chicken base)
        (chicken string))

;; An interactive bash reads your bashrc, takes the line from its environment and gets the
;; keys below on stdin. The line is never typed, so nothing in it can run. bash prints
;; \x02, the matches when Tab adds nothing and there are several, then
;; \x01 line-to-cursor \x01 rest-of-line \x01.
;; FreeBSD pipes answer TIOCGPGRP. Start bash with stderr on /dev/null so it
;; does not stop itself with SIGTTIN. Send readline output to the pipe here.
(define *bash-setup* #<<END
exec 2>&1
unset HISTFILE PROMPT_COMMAND COLLAR_SETUP
PS1=
set -o emacs
bind 'set completion-query-items 0'
bind 'set page-completions off'
bind 'set show-all-if-unmodified on'
bind 'set horizontal-scroll-mode on'
bind 'set colored-stats off'
bind 'set colored-completion-prefix off'
_collar_load() {
  READLINE_LINE=$COLLAR_HEAD$COLLAR_TAIL READLINE_POINT=${#COLLAR_HEAD}
  unset COLLAR_HEAD COLLAR_TAIL
  printf '\2'
}
_collar_done() {
  printf '\1%s\1%s\1' "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"
  exit
}
bind -x '"\C-xl": _collar_load'
bind '"\C-xc": complete'
bind -x '"\C-xd": _collar_done'
END
)

(define *bash-keys* "eval \"$COLLAR_SETUP\"\n\x18l\x18c\x18d")
(define *bash-completion-ms* 5000)
(define *bash-completion-bytes* 1048576)

;; What bash printed -> #(head tail rows), or #f if it did not get to the end.
(define (parse-bash-completion out)
  (let* ((from (str-index-of out "\x02"))
         (parts (and from (string-split (substring out (+ from 1)) "\x01" #t))))
    (and parts (= (length parts) 4)
         ;; the first line and the last are readline drawing the line itself
         (let ((lines (str-split-lines (strip-terminal-sequences (car parts)))))
           (vector (cadr parts) (caddr parts)
                   (if (< (length lines) 3)
                       '()
                       (filter (lambda (l) (> (string-length l) 0))
                               (map (lambda (l) (str-trim-right (display-safe-text l)))
                                    (take (cdr lines) (- (length lines) 2))))))))))

;; The completion that runs: #(text cursor pid fd chunks bytes deadline-ms), or #f.
(define *bash-completion* #f)
;; The matches of the last one, (text . rows), while the prompt is text.
(define *bash-matches* #f)

(define (tui-bash-prompt? ts)
  (and (ts-shell-mode ts) (string=? (cfg-shell (ts-cfg ts)) "bash")))

(define (tui-bash-match-rows ts)
  (if (and *bash-matches* (string=? (car *bash-matches*) (ed-text (ts-editor ts))))
      (cdr *bash-matches*)
      '()))

(define (bash-completion-stop! kill?)
  (when *bash-completion*
    (let ((pid (vector-ref *bash-completion* 2)))
      (fd-close! (vector-ref *bash-completion* 3))
      (when kill? (proc-kill-child! pid))
      (proc-reap! pid)
      (set! *bash-completion* #f))))

;; Complete the line the cursor is on. The answer comes to tui-bash-completion-pump!.
(define (tui-bash-complete! ts)
  (bash-completion-stop! #t)
  (let* ((ed (ts-editor ts))
         (text (ed-text ed))
         (cur (ed-cursor ed))
         (cfg (ts-cfg ts))
         (proc (proc-spawn (list (car (shell-command-argv "bash" "")) "-i")
                           (append (map (lambda (v) (cons v #f)) (cfg-api-env-names cfg))
                                   `(("COLLAR_SETUP" . ,*bash-setup*)
                                     ("COLLAR_HEAD" . ,(substring text (editor-line-start ed) cur))
                                     ("COLLAR_TAIL" . ,(substring text cur (editor-line-end ed)))
                                     ("COLUMNS" . ,(number->string (max 20 (- (ts-cols ts) (gutter-width)))))))
                           #f #t (session-sandbox-spec cfg (ts-session ts)))))
    (if (not proc)
        (tui-complete-path! ts 1)
        (let ((sent (fd-write-nb (vector-ref proc 2) *bash-keys* 0)))
          (fd-close! (vector-ref proc 2))
          (set! *bash-completion*
            (vector text cur (vector-ref proc 0) (vector-ref proc 1) '() 0
                    (+ (now-ms) *bash-completion-ms*)))
          (unless (= sent (string-length *bash-keys*))
            (bash-completion-stop! #t)
            (tui-complete-path! ts 1))))))

;; Read what bash has printed so far. If the prompt changed since Tab, the answer is
;; dropped. If bash gave none (it has no readline, or the bashrc left), Tab completes a path.
(define (tui-bash-completion-pump! ts)
  (let* ((bc *bash-completion*)
         (ed (ts-editor ts))
         (text (vector-ref bc 0))
         (cur (vector-ref bc 1))
         (chunk (fd-read-nb (vector-ref bc 3))))
    (when (and chunk (> (string-length chunk) 0))
      (vector-set! bc 4 (cons chunk (vector-ref bc 4)))
      (vector-set! bc 5 (+ (vector-ref bc 5) (string-length chunk))))
    (let ((answer (and (or (not chunk) (> (string-length chunk) 0))
                       (parse-bash-completion (string-concat-rev (vector-ref bc 4))))))
      (cond
        ((not (and (ts-shell-mode ts) (string=? text (ed-text ed)) (= cur (ed-cursor ed))))
         (bash-completion-stop! #t))
        (answer
         (bash-completion-stop! #f)
         (let* ((start (editor-line-start ed))
                (head (string-append (substring text 0 start) (vector-ref answer 0)))
                (new (string-append head (vector-ref answer 1)
                                    (substring text (editor-line-end ed) (string-length text)))))
           (ed-text-set! ed new)
           (ed-cursor-set! ed (string-length head))
           (editor-note-change! ed 'tab text cur)
           (set! *bash-matches* (and (string=? new text) (cons new (vector-ref answer 2))))
           (ts-dirty?-set! ts #t)))
        ((not chunk)
         (bash-completion-stop! #t)
         (tui-complete-path! ts 1))
        ((or (>= (now-ms) (vector-ref bc 6)) (> (vector-ref bc 5) *bash-completion-bytes*))
         (bash-completion-stop! #t)
         (tui-flash! ts "bash did not complete the line in time" 1800))))))

;; The matches as bash lays them out, as many rows as there is room for.
(define (render-bash-matches rows width max-rows)
  (let* ((over? (> (length rows) max-rows))
         (shown (if over? (take rows (- max-rows 1)) rows))
         (row (lambda (colour s) (truncate-to-width (string-append (gutter-pad) (theme-fg colour s)) width "…"))))
    (append (map (lambda (r) (row 'text r)) shown)
            (if over?
                (list (row 'dim (string-append "↓ " (number->string (- (length rows) (length shown))) " more rows")))
                '()))))
