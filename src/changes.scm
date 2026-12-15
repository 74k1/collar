;;;; changes.scm — read-only Git object-store overlay for zero-GPG, zero-jj-mutation
;;;; working-copy snapshots, per-file +/- line stats, and difftastic/unified patches.
;;;;
;;;; Never runs `jj` and never writes a single byte into `.git` or `.jj`.
;;;; All temporary index/object state lives inside `$COLLAR_SESSION/snap/`.

(import (chicken base)
        (chicken file)
        (chicken pathname)
        (chicken string))

(define (vcs-resolve-rel base rel)
  (if (and (string? rel) (> (string-length rel) 0) (char=? (string-ref rel 0) #\/))
      rel
      (normalize-pathname (make-pathname base rel))))

(define (vcs-git-objects-dir git-dir)
  (let* ((cd-file (make-pathname git-dir "commondir"))
         (cd-raw (and (file-exists? cd-file) (not (directory-exists? cd-file))
                      (read-file-string cd-file)))
         (common (if (and cd-raw (> (string-length (str-trim cd-raw)) 0))
                     (vcs-resolve-rel git-dir (str-trim cd-raw))
                     git-dir)))
    (make-pathname common "objects")))

(define (vcs-resolve-git-at dir)
  (let ((dot-git (make-pathname dir ".git")))
    (cond
      ((directory-exists? dot-git)
       (vector dir dot-git (vcs-git-objects-dir dot-git)))
      ((file-exists? dot-git)
       ;; Git worktree or submodule pointer: "gitdir: <path>"
       (let ((raw (read-file-string dot-git)))
         (and raw
              (let ((line (str-trim (car (str-split-lines raw)))))
                (and (str-prefix? "gitdir:" line)
                     (let ((gd (vcs-resolve-rel dir (str-trim (substring line 7)))))
                       (and (directory-exists? gd)
                            (vector dir gd (vcs-git-objects-dir gd)))))))))
      (else #f))))

(define (vcs-resolve-jj-git-at dir)
  (let ((dot-jj (make-pathname dir ".jj")))
    (and (directory-exists? dot-jj)
         (let* ((repo-entry (make-pathname dot-jj "repo"))
                (repo-dir (cond
                            ((directory-exists? repo-entry) repo-entry)
                            ((file-exists? repo-entry)
                             (let ((raw (read-file-string repo-entry)))
                               (and raw (> (string-length (str-trim raw)) 0)
                                    (vcs-resolve-rel dot-jj (str-trim raw)))))
                            (else #f))))
           (and repo-dir (directory-exists? repo-dir)
                (let* ((store (make-pathname repo-dir "store"))
                       (gt-file (make-pathname store "git_target"))
                       (gt-raw (and (file-exists? gt-file) (not (directory-exists? gt-file))
                                    (read-file-string gt-file)))
                       (cand (if (and gt-raw (> (string-length (str-trim gt-raw)) 0))
                                 (vcs-resolve-rel store (str-trim gt-raw))
                                 (make-pathname store "git"))))
                  (and (directory-exists? cand)
                       (vector dir cand (vcs-git-objects-dir cand)))))))))

;; Detect the nearest Git or Jujutsu-backed Git repository enclosing `dir`.
;; Returns #(work-tree-root git-dir objects-dir) or #f. Never executes `jj` or `git`.
(define (vcs-detect dir)
  (let loop ((d dir) (depth 0))
    (cond
      ((or (not d) (> depth 64)) #f)
      ((vcs-resolve-git-at d) => identity)
      ((vcs-resolve-jj-git-at d) => identity)
      (else
       (let ((up (pathname-directory (if (and (> (string-length d) 1) (str-suffix? "/" d))
                                         (substring d 0 (- (string-length d) 1))
                                         d))))
         (if (or (not up) (string=? up d) (string=? d "/"))
             #f
             (loop up (+ depth 1))))))))

(define (vcs-root vcs)        (and (vector? vcs) (vector-ref vcs 0)))
(define (vcs-git-dir vcs)     (and (vector? vcs) (vector-ref vcs 1)))
(define (vcs-objects-dir vcs) (and (vector? vcs) (vector-ref vcs 2)))

;; A commit or tree id (SHA-1 or SHA-256 hex), safe to interpolate without quoting.
(define (vcs-id? s)
  (and (string? s)
       (>= (string-length s) 40)
       (<= (string-length s) 64)
       (let loop ((i 0))
         (or (= i (string-length s))
             (let ((c (string-ref s i)))
               (and (or (char-numeric? c) (and (char>=? c #\a) (char<=? c #\f)))
                    (loop (+ i 1))))))))

;; Shell prelude establishing a strictly read-only overlay over the repo's Git object store.
;; All writes go strictly inside `snap-dir`; `.git` and `.jj` are never mutated and GPG is never run.
(define (vcs-overlay-prelude vcs snap-dir)
  (let ((root (vcs-root vcs))
        (gdir (vcs-git-dir vcs))
        (odir (vcs-objects-dir vcs)))
    (string-append
     "set -e; "
     "s=" (shell-word snap-dir) "; "
     "rg=" (shell-word gdir) "; "
     "mkdir -p \"$s/git/objects\" \"$s/git/refs\" \"$s/git/info\"; "
     "if [ ! -f \"$s/git/HEAD\" ]; then printf 'ref: refs/heads/collar\\n' > \"$s/git/HEAD\"; fi; "
     "if [ ! -f \"$s/git/info/exclude\" ]; then "
     "  printf '.jj/\\n.git/\\n' > \"$s/git/info/exclude\"; "
     "  if [ -f \"$rg/info/exclude\" ]; then cat \"$rg/info/exclude\" >> \"$s/git/info/exclude\"; fi; "
     "fi; "
     "export GIT_DIR=\"$s/git\" "
     "GIT_WORK_TREE=" (shell-word root) " "
     "GIT_OBJECT_DIRECTORY=\"$s/git/objects\" "
     "GIT_ALTERNATE_OBJECT_DIRECTORIES=" (shell-word odir) " "
     "GIT_INDEX_FILE=\"$s/index\" "
     "GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null; ")))

;; Snapshot working tree into `$snap-dir` and print its Git tree object ID.
;; Copies real `.git/index` once into `$snap-dir/index` (read-only) to warm the stat cache.
(define (vcs-snapshot-command vcs snap-dir)
  (string-append
   (vcs-overlay-prelude vcs snap-dir)
   "if [ ! -f \"$s/index\" ] && [ -f \"$rg/index\" ]; then cp \"$rg/index\" \"$s/index\" 2>/dev/null || true; fi; "
   "git add -A >/dev/null 2>&1; "
   "git write-tree 2>/dev/null"))

;; Emit NUL-delimited `--name-status -z`, an ASCII SOH (\001) separator, and `--numstat -z`.
(define (vcs-names-command vcs snap-dir from to)
  (string-append
   (vcs-overlay-prelude vcs snap-dir)
   "git --no-pager diff --no-ext-diff --find-renames --name-status -z " from " " to " 2>/dev/null; "
   "printf '\\001'; "
   "git --no-pager diff --no-ext-diff --find-renames --numstat -z " from " " to " 2>/dev/null"))

(define-record-type file-change
  (make-file-change mark paths from to added deleted patch)
  file-change?
  (mark    change-mark)
  (paths   change-paths)
  (from    change-from)
  (to      change-to)
  (added   change-added)       ;; exact integer or #f (binary)
  (deleted change-deleted)     ;; exact integer or #f (binary)
  (patch   change-patch change-patch-set!))

;; Split `s` on NUL bytes preserving empty fields; drops the single trailing empty
;; field produced by a final NUL terminator.
(define (vcs-split-nul s)
  (let ((len (string-length s)))
    (if (= len 0)
        '()
        (let loop ((i 0) (start 0) (acc '()))
          (cond
            ((= i len)
             (let ((rev (if (= start len) acc (cons (substring s start len) acc))))
               (reverse rev)))
            ((char=? (string-ref s i) #\nul)
             (loop (+ i 1) (+ i 1) (cons (substring s start i) acc)))
            (else (loop (+ i 1) start acc)))))))

;; Parse `--numstat -z` into alist of (dest-path . (added . deleted)).
(define (vcs-parse-numstat raw)
  (let loop ((toks (vcs-split-nul raw)) (acc '()))
    (if (null? toks)
        acc
        (let* ((tok (car toks))
               (t1 (str-index-of tok "\t"))
               (t2 (and t1 (str-index-of tok "\t" (+ t1 1)))))
          (if (not t2)
              (loop (cdr toks) acc)
              (let* ((a-str (substring tok 0 t1))
                     (d-str (substring tok (+ t1 1) t2))
                     (rest  (substring tok (+ t2 1)))
                     (a (string->number a-str))
                     (d (string->number d-str))
                     (pair-val (cons (and (integer? a) a) (and (integer? d) d))))
                (if (string=? rest "")
                    ;; Rename/copy under -z: next two tokens are old-path, new-path
                    (if (and (pair? (cdr toks)) (pair? (cddr toks)))
                        (let ((new-path (caddr toks)))
                          (loop (cdddr toks) (cons (cons new-path pair-val) acc)))
                        acc)
                    (loop (cdr toks) (cons (cons rest pair-val) acc)))))))))

;; Parse combined `--name-status -z` [SOH `--numstat -z`] output into list of `file-change`.
(define (vcs-files out from to)
  (let* ((sep (str-index-of out "\x01"))
         (ns-part (if sep (substring out 0 sep) out))
         (st-part (if sep (substring out (+ sep 1)) ""))
         (stats (if (> (string-length st-part) 0) (vcs-parse-numstat st-part) '())))
    (let loop ((fields (vcs-split-nul ns-part)) (files '()))
      (if (null? fields)
          (reverse files)
          (let ((st (car fields)))
            (if (= (string-length st) 0)
                (loop (cdr fields) files)
                (let* ((status (string-ref st 0))
                       (mark (case status ((#\A) "+") ((#\D) "-") (else "±")))
                       (n (if (memv status '(#\R #\C)) 2 1))
                       (rest (cdr fields)))
                  (if (< (length rest) n)
                      #f
                      (let* ((paths (take rest n))
                             (key (last paths))
                             (hit (assoc key stats))
                             (added (and hit (cadr hit)))
                             (deleted (and hit (cddr hit))))
                        (loop (drop rest n)
                              (cons (make-file-change mark paths from to added deleted #f)
                                    files)))))))))))

(define (vcs-totals files)
  (let loop ((xs files) (add 0) (del 0))
    (if (null? xs)
        (values add del)
        (let ((a (change-added (car xs)))
              (d (change-deleted (car xs))))
          (loop (cdr xs)
                (+ add (if (integer? a) a 0))
                (+ del (if (integer? d) d 0)))))))

;; Render a single file's patch using the read-only Git overlay.
;; Uses `difft` (Difftastic) when `difft?` is true and `difft` is on PATH,
;; automatically falling back to colorized unified diff otherwise.
(define (vcs-diff-command vcs snap-dir file difft?)
  (let ((from (change-from file))
        (to (change-to file))
        (path-args (str-join (map (lambda (path)
                                    (shell-word (string-append ":(top,literal)" path)))
                                  (change-paths file))
                             " ")))
    (string-append
     (vcs-overlay-prelude vcs snap-dir)
     (if difft?
         (string-append
          "if command -v difft >/dev/null 2>&1; then "
          "  GIT_EXTERNAL_DIFF='difft --color=always --display=inline' git --no-pager diff --find-renames "
          from " " to " -- " path-args " 2>/dev/null; "
          "else "
          "  git --no-pager diff --no-ext-diff --color=always --find-renames "
          from " " to " -- " path-args " 2>/dev/null; "
          "fi")
         (string-append
          "git --no-pager diff --no-ext-diff --color=always --find-renames "
          from " " to " -- " path-args " 2>/dev/null")))))
