;;;; changes.scm — read-only Git object-store overlay for zero-GPG, zero-jj-mutation
;;;; working-copy snapshots and reversible /tree working-tree restores.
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

;; /diff: what is not committed in the repository at $1, new files too, in $PAGER. It exits
;; 3 if that is nothing. An error of jj or git is shown in place of the difference.
(define *diff-script*
  (string-append
   "cd \"$1\" || exit 1\n"
   "if [ -e .jj ]; then d=$(jj diff --color=always 2>&1)\n"
   "else d=$(git diff --color=always HEAD 2>&1\n"
   "         git ls-files -zo --exclude-standard | xargs -0 -r -n1 git diff --color=always --no-index -- /dev/null 2>&1)\n"
   "fi\n"
   "[ -n \"$d\" ] || exit 3\n"
   ;; a short difference stays on screen too: -+F takes back the F of a LESS=FRX
   "export LESS=\"${LESS:-} -R -+F\"\n"
   "printf '%s\\n' \"$d\" | ${PAGER:-less}\n"))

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

;; Run a short overlay shell command synchronously, returning (cons ok? output).
(define (vcs-run-cmd cmd #!optional (timeout-s 5))
  (let ((sj (shell-job-start! "vcs" "sh" cmd timeout-s '())))
    (let loop ()
      (if (shell-job-pump! sj)
          (cons (and (eqv? (sj-exit-code sj) 0)
                     (not (sj-timed-out? sj))
                     (<= (sj-total-bytes sj) *shell-max-mem-bytes*))
                (shell-job-output-string sj))
          (begin (sleep-ms 5) (loop))))))

;; Snapshot the working tree via the read-only Git overlay; returns tree SHA or #f.
(define (vcs-capture-snapshot vcs snap-dir)
  (and (vector? vcs)
       (let ((res (vcs-run-cmd (vcs-snapshot-command vcs snap-dir) 5)))
         (and (car res)
              (let ((id (str-trim (cdr res))))
                (and (vcs-id? id) id))))))

;; Reject empty, absolute, NUL-bearing, traversal, or VCS metadata paths before touching disk.
(define (vcs-safe-rel-path? p)
  (and (string? p)
       (> (string-length p) 0)
       (not (char=? (string-ref p 0) #\/))
       (not (str-contains? p "\x00"))
       (not (any (lambda (seg) (or (string=? seg "") (string=? seg ".") (string=? seg "..")
                                   (string=? seg ".git") (string=? seg ".jj")))
                 (string-split p "/" #t)))))

;; Remove empty parent directories strictly below `root` after deleting `rel-path`.
(define (vcs-prune-empty-parents! root rel-path)
  (let ((norm-root (normalize-pathname root)))
    (let loop ((dir (pathname-directory (make-pathname norm-root rel-path))))
      (when (and dir
                 (not (string=? (normalize-pathname dir) norm-root))
                 (str-prefix? (string-append norm-root "/") (string-append (normalize-pathname dir) "/")))
        (when (handle-exceptions _ #f (begin (delete-directory dir) #t))
          (loop (pathname-directory dir)))))))

;; Parse `git diff --no-renames --name-status -z cur target` into (cons to-delete to-checkout),
;; or #f if any path fails safety validation.
(define (vcs-parse-restore-diff out)
  (let loop ((fields (vcs-split-nul out)) (del '()) (chk '()))
    (cond
      ((null? fields) (cons (reverse del) (reverse chk)))
      ((string=? (car fields) "") (loop (cdr fields) del chk))
      ((null? (cdr fields)) #f)
      (else
       (let ((st (car fields))
             (path (cadr fields)))
         (if (not (vcs-safe-rel-path? path))
             #f
             (if (char=? (string-ref st 0) #\D)
                 (loop (cddr fields) (cons path del) chk)
                 (loop (cddr fields) del (cons path chk)))))))))

;; Restore the working tree from `cur-tree` to `target-tree` using only the read-only overlay.
;; Touches only paths that differ between the two trees: never touches .git/, .jj/, or gitignored files.
;; Returns (cons deleted-count restored-count), or #f on error.
(define (vcs-restore-tree! vcs snap-dir cur-tree target-tree)
  (and (vector? vcs)
       (vcs-id? cur-tree)
       (vcs-id? target-tree)
       (if (string=? cur-tree target-tree)
           (cons 0 0)
           (let* ((diff-cmd (string-append
                             (vcs-overlay-prelude vcs snap-dir)
                             "git --no-pager diff --no-ext-diff --no-renames --name-status -z "
                             cur-tree " " target-tree " 2>/dev/null"))
                  (dres (vcs-run-cmd diff-cmd 10))
                  (parsed (and (car dres) (vcs-parse-restore-diff (cdr dres)))))
             (and parsed
                  (let* ((root (vcs-root vcs))
                         (to-del (car parsed))
                         (to-chk (cdr parsed)))
                    (for-each (lambda (rel)
                                (let ((full (make-pathname root rel)))
                                  (handle-exceptions _ #f (delete-file* full))
                                  (vcs-prune-empty-parents! root rel)))
                              to-del)
                    (if (null? to-chk)
                        (cons (length to-del) 0)
                        (let ((rt (vcs-run-cmd
                                   (string-append (vcs-overlay-prelude vcs snap-dir)
                                                  "git read-tree " target-tree " 2>/dev/null")
                                   10)))
                          (and (car rt)
                               (let batch ((xs to-chk))
                                 (if (null? xs)
                                     (cons (length to-del) (length to-chk))
                                     (let* ((chunk (if (> (length xs) 128) (take xs 128) xs))
                                            (rest  (if (> (length xs) 128) (drop xs 128) '()))
                                            (cmd (string-append
                                                  (vcs-overlay-prelude vcs snap-dir)
                                                  "git checkout-index -f -- "
                                                  (str-join (map shell-word chunk) " ")
                                                  " 2>/dev/null"))
                                            (cr (vcs-run-cmd cmd 10)))
                                       (and (car cr) (batch rest))))))))))))))
