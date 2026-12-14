;;;; changes.scm — net working-copy changes since the first command of a run.
;;;; The TUI runs these commands asynchronously. Only an open file needs a patch.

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
       "set -e; index=$(git rev-parse --git-path index); i=\"$index.collar-$$\"; "
       "trap 'rm -f \"$i\" \"$i.lock\"' EXIT; "
       "if test -f \"$index\"; then cp \"$index\" \"$i\"; fi; "
       "export GIT_INDEX_FILE=\"$i\"; git add -A >/dev/null 2>&1; git write-tree 2>/dev/null")))

;; Both backends emit status, optional rename source, and path, separated by NUL.
(define (vcs-names-command vcs from to)
  (if (eq? vcs 'jj)
      (string-append
       "jj --ignore-working-copy --no-pager --color=never diff --from " from " --to " to
       " -T 'self.status_char() ++ \"\\0\" ++ if(self.status()==\"renamed\" || self.status()==\"copied\", "
       "self.source().path().display() ++ \"\\0\") ++ self.path().display() ++ \"\\0\"' 2>/dev/null")
      (string-append "git --no-pager diff --no-ext-diff --find-renames --name-status -z " from " " to " 2>/dev/null")))

(define-record-type file-change
  (make-file-change mark paths from to patch)
  file-change?
  (mark  change-mark)
  (paths change-paths)
  (from  change-from)
  (to    change-to)
  (patch change-patch change-patch-set!))

(define (vcs-files out from to)
  (let loop ((fields (string-split out "\x00")) (files '()))
    (if (null? fields)
        (reverse files)
        (let* ((status (string-ref (car fields) 0))
               (mark (case status ((#\A) "+") ((#\D) "-") (else "±")))
               (n (if (memv status '(#\R #\C)) 2 1))
               (paths (take (cdr fields) n)))
          (and (= (length paths) n)
               (loop (drop (cdr fields) n) (cons (make-file-change mark paths from to #f) files)))))))

;; Shell quoting and literal path matching are separate: neither a glob nor a
;; fileset expression in a filename can select another file.
(define (vcs-diff-command vcs file difft?)
  (let ((from (change-from file)) (to (change-to file)))
    (string-append
     (if (eq? vcs 'jj)
         (string-append
          "jj --ignore-working-copy --no-pager diff --from " from " --to " to
          (if difft?
              " --tool difft --config 'merge-tools.difft.diff-args=[\"--color=always\",\"--display=inline\",\"$left\",\"$right\"]'"
              (string-append " --color-words --color=always --config 'colors.\"diff added token\".underline=false'"
                             " --config 'colors.\"diff removed token\".underline=false'")))
         (string-append (if difft?
                            "GIT_EXTERNAL_DIFF='difft --color=always --display=inline' git --no-pager diff "
                            "git --no-pager diff --no-ext-diff --color=always ")
                        "--find-renames " from " " to))
     " -- " (str-join (map (lambda (path)
                             (shell-word (if (eq? vcs 'jj)
                                             (string-append "file:" (json->string path))
                                             (string-append ":(top,literal)" path))))
                           (change-paths file)) " ")
     " 2>/dev/null")))
