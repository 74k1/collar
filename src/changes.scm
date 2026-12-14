;;;; changes.scm — what a command changed in the working copy, asked of the version
;;;; control that is already there.
;;;;
;;;; Before and after a command the working copy is snapshotted: jj does that by nature,
;;;; and for git a tree is written from a scratch index kept inside the git directory, so
;;;; the real index is never touched. Two snapshots that differ name the files the command
;;;; changed and give their diff, drawn by difftastic when `difft` is on PATH and by the
;;;; version control's own diff otherwise.
;;;;
;;;; collar keeps nothing of its own and tells the model nothing: this is for the person
;;;; watching. Each function here only builds a command for `sh -c`; the screen runs it.

(import (chicken base)
        (chicken file)
        (chicken pathname)
        (chicken string))

;; The version control of the working copy `dir` is in: 'jj, 'git or #f. The nearest
;; wins, and jj wins where both are in one directory (a colocated repository).
(define (vcs-detect dir)
  (let loop ((d dir) (depth 0))
    (cond
      ((or (not d) (> depth 64)) #f)
      ((directory-exists? (make-pathname d ".jj")) 'jj)
      ((file-exists? (make-pathname d ".git")) 'git)
      (else
       (let ((up (pathname-directory (if (str-suffix? "/" d) (substring d 0 (- (string-length d) 1)) d))))
         (if (or (not up) (string=? up d) (string=? d "/"))
             #f
             (loop up (+ depth 1))))))))

;; A commit or tree id, and nothing that could mean something to a shell.
(define (vcs-id? s)
  (and (string? s)
       (>= (string-length s) 40)
       (<= (string-length s) 64)
       (let loop ((i 0))
         (or (= i (string-length s))
             (let ((c (string-ref s i)))
               (and (or (char-numeric? c) (and (char>=? c #\a) (char<=? c #\f)))
                    (loop (+ i 1))))))))

;; Prints the id of the working copy as it is now.
(define (vcs-snapshot-command vcs)
  (if (eq? vcs 'jj)
      "jj --no-pager --color=never log --no-graph -r @ -T commit_id 2>/dev/null"
      (string-append
       "i=\"$(git rev-parse --git-dir)/collar-index\" && { "
       "cp \"$(git rev-parse --git-path index)\" \"$i\" 2>/dev/null; "
       "GIT_INDEX_FILE=\"$i\" git add -A >/dev/null 2>&1; "
       "GIT_INDEX_FILE=\"$i\" git write-tree 2>/dev/null; }")))

;; Prints the files that differ between two snapshots, one to a line.
(define (vcs-names-command vcs from to)
  (if (eq? vcs 'jj)
      (string-append "jj --no-pager --color=never diff --from " from " --to " to " --name-only 2>/dev/null")
      (string-append "git --no-pager diff --name-only " from " " to " 2>/dev/null")))

;; Prints their diff, in colour.
(define (vcs-diff-command vcs from to difft?)
  (cond
    ((and (eq? vcs 'jj) difft?)
     (string-append "jj --no-pager diff --from " from " --to " to " --tool difft --config "
                    "'merge-tools.difft.diff-args=[\"--color=always\",\"--display=inline\",\"$left\",\"$right\"]'"
                    " 2>/dev/null"))
    ((eq? vcs 'jj)
     (string-append "jj --no-pager --color=always diff --from " from " --to " to " 2>/dev/null"))
    (difft?
     (string-append "GIT_EXTERNAL_DIFF='difft --color=always --display=inline' git --no-pager diff "
                    from " " to " 2>/dev/null"))
    (else
     (string-append "git --no-pager diff --color=always " from " " to " 2>/dev/null"))))
