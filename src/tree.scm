;;;; tree.scm — Session history, branches and forks.
;;
;; tree.jsonl stores one node per line. A line with only a head and an
;; optional move flag switches branches without adding a node. A node holds
;; the new messages unless it is a snapshot of the entire transcript.

;; Keep a node's items in memory until they have been appended to the log.
(define-record-type tree-span
  (make-tree-span path offset length)
  tree-span?
  (path span-path)
  (offset span-offset)
  (length span-length))

(define-record-type tree-node
  (make-tree-node id parent kind label text err? snapshot? proto ts items-at vcs-tree)
  tree-node?
  (id        tn-id)
  (parent    tn-parent)
  (kind      tn-kind)
  (label     tn-label)
  (text      tn-text)
  (err?      tn-err?)
  (snapshot? tn-snapshot?)
  (proto     tn-proto     tn-proto-set!)
  (ts        tn-ts)
  (items-at  tn-items-at  tn-items-at-set!)
  (vcs-tree  tn-vcs-tree))

;; Recovery and tree loading share one replay. Keep its items only until
;; the transcript and the tree agree.
(define-record-type tree-log
  (make-tree-log nodes head moved? torn items)
  tree-log?
  (nodes  log-nodes)
  (head   log-head)
  (moved? log-moved?)
  (torn   log-torn)
  (items  log-items))

(define (session-tree-path ss)
  (make-pathname (ss-dir ss) "tree.jsonl"))

(define (tree-one-line s max-w)
  (let* ((raw (if (string? s) s ""))
         (flat (str-trim (str-replace-all (str-replace-all (str-replace-all raw "\r\n" " ") "\n" " ") "\t" " ")))
         (clean (let loop ((cur flat))
                  (let ((nxt (str-replace-all cur "  " " ")))
                    (if (string=? nxt cur) cur (loop nxt))))))
    (truncate-to-width clean max-w "…")))

(define (tool-result-error? body)
  (and (string? body)
       (let* ((mi (str-index-of body "\n[harness] turn "))
              (b (if mi (substring body 0 mi) body)))
         (or (string=? b "[cancelled before execution]")
             (string=? b interrupted-result)
             (and (str-last-index-of b "\n[timed out") #t)
             (let ((ei (str-last-index-of b "\n[exit ")))
               (and ei
                    (let* ((rest (substring b (+ ei 7)))
                           (cb (str-index-of rest "]"))
                           (code (and cb (string->number (substring rest 0 cb)))))
                      (and (integer? code) (not (= code 0))))))))))

(define (tree-format-cmds cmds)
  (cond
    ((null? cmds) "(command)")
    ((null? (cdr cmds)) (tree-one-line (car cmds) 160))
    (else (string-append (tree-one-line (car cmds) 120)
                         " · +" (number->string (- (length cmds) 1)) " more"))))

(define (tree-node-find nodes id)
  (find (lambda (n) (= (tn-id n) id)) nodes))

(define (tn-items n)
  (let ((at (tn-items-at n)))
    (if (vector? at)
        at
        (let ((items (json-parse (file-span (span-path at) (span-offset at) (span-length at)))))
          (unless (vector? items) (error "tn-items: not an array" (tn-id n)))
          items))))

;; Return the log line and the range of its items array within that line.
(define (tree-node-line n moved?)
  (let ((start (out-length)))
    (out-add! "{")
    (json-add-fields! (tree-node-fields n) #f 1)
    (when moved? (out-add! ",\"moved\":true"))
    (out-add! ",\"items\":")
    (let ((pos (out-length)))
      (json-add! (tn-items n) #f 1)
      (let ((len (- (out-length) pos)))
        (out-add! "}\n")
        (values (out-take! start) (- pos start) len)))))

(define (tree-node-fields n)
  (append
   `(("id" . ,(tn-id n))
     ("parent" . ,(tn-parent n))
     ("kind" . ,(symbol->string (tn-kind n)))
     ("label" . ,(tn-label n))
     ("err" . ,(if (tn-err? n) #t #f))
     ("snapshot" . ,(if (tn-snapshot? n) #t #f))
     ("proto" . ,(symbol->string (tn-proto n)))
     ("ts" . ,(tn-ts n)))
   (if (string? (tn-text n)) `(("text" . ,(tn-text n))) '())
   (if (vcs-id? (tn-vcs-tree n)) `(("tree" . ,(tn-vcs-tree n))) '())))

;; path: the log, when obj is from its index (read-tree-index).
(define (json->tree-node obj path)
  (and (json-object? obj)
       (let* ((id (json-alist-ref obj "id" #f))
              (parent (json-alist-ref obj "parent" #f))
              (kind-s (json-alist-ref obj "kind" #f))
              (label (json-alist-ref obj "label" ""))
              (text (json-alist-ref obj "text" #f))
              (err? (eq? (json-alist-ref obj "err" #f) #t))
              (snap? (eq? (json-alist-ref obj "snapshot" #f) #t))
              (proto-s (json-alist-ref obj "proto" #f))
              (ts (json-alist-ref obj "ts" 0))
              (items (let ((v (json-alist-ref obj "items" #f)))
                       (if (and path (vector? v) (= (vector-length v) 2)
                                (exact-integer? (vector-ref v 0)) (> (vector-ref v 0) 0)
                                (exact-integer? (vector-ref v 1)) (>= (vector-ref v 1) 2))
                           (make-tree-span path (vector-ref v 0) (vector-ref v 1))
                           v)))
              (wt (json-alist-ref obj "tree" #f)))
         (and (integer? id) (> id 0)
              (integer? parent) (>= parent 0)
              (string? kind-s) (member kind-s '("user" "tool" "assistant" "edit"))
              (string? label)
              (or (vector? items) (tree-span? items))
              (make-tree-node id parent (string->symbol kind-s) label
                              (and (string? text) text)
                              err? snap?
                              (and (string? proto-s) (not (string=? proto-s "")) (string->symbol proto-s))
                              (if (number? ts) (inexact->exact (truncate ts)) 0)
                              items
                              (and (vcs-id? wt) wt))))))

;; Collect ancestor chain from root (or nearest snapshot when stop-at-snapshot? is #t) down to head-id.
;; Returns list of tree-nodes in root->leaf order, or #f on a broken chain. A node stands
;; after its parent in the log, so one pass from the end meets them all.
(define (tree-chain nodes head-id #!optional (stop-at-snapshot? #f))
  (let loop ((ns (reverse nodes)) (cur head-id) (acc '()))
    (cond
      ((<= cur 0) acc)
      ((null? ns) #f)
      ((not (= (tn-id (car ns)) cur)) (loop (cdr ns) cur acc))
      ((and stop-at-snapshot? (tn-snapshot? (car ns))) (cons (car ns) acc))
      (else (loop (cdr ns) (tn-parent (car ns)) (cons (car ns) acc))))))

;; The messages you sent on the way to the head, newest first. The output of a ! command
;; and the end of a job are recorded as yours too, and are left out.
(define (session-prompts ss)
  (session-ensure-tree! ss)
  (filter-map (lambda (n)
                (let ((t (tn-text n)))
                  (and (eq? (tn-kind n) 'user)
                       (string? t)
                       (not (str-prefix? "I ran this myself:\n```\n$ " t))
                       (not (str-prefix? "[job #" t))
                       t)))
              (reverse (or (tree-chain (ss-tree-nodes ss) (ss-tree-head ss)) '()))))

;; Reconstruct native items vector at `head-id`, or #f if the chain is broken.
(define (tree-reconstruct-items nodes head-id)
  (let ((chain (tree-chain nodes head-id #t)))
    (and chain
         (handle-exceptions _ #f
           (list->vector (append-map (lambda (n) (vector->list (tn-items n))) chain))))))

(define (tree-item-text content)
  (cond
    ((string? content) content)
    ((vector? content)
     (str-join (filter-map (lambda (b)
                             (and (json-object? b)
                                  (let ((t (json-alist-ref b "type" ""))
                                        (x (json-alist-ref b "text" #f)))
                                    (and (string? x)
                                         (member t '("text" "input_text" "output_text"))
                                         x))))
                           (vector->list content))
               "\n"))
    (else "")))

(define (tree-args-cmd args)
  (let ((a (if (string? args) (or (json-parse-safe args) '()) args)))
    (let ((c (and (json-object? a) (json-alist-ref a "command" #f))))
      (if (string? c) c ""))))

;; Synthesize a clean linear tree from any existing flat transcript.json items vector.
;; Returns (values nodes head next-id).
(define (tree-synthesize-from-items proto items-vec)
  (let* ((n (vector-length items-vec))
         (now (now-epoch))
         (fam (if (eq? proto 'gemini) 'anthropic (proto-schema-family proto))))
    ;; What a Responses model thought and said, which comes before its commands
    (define (assistant-output? it)
      (or (equal? (json-alist-ref it "type" #f) "reasoning")
          (and (equal? (json-alist-ref it "type" #f) "message")
               (equal? (json-alist-ref it "role" #f) "assistant"))))
    (let loop ((i 0) (parent 0) (next-id 1) (acc '()))
      (if (>= i n)
          (values (reverse acc) parent next-id)
          (let* ((native (vector-ref items-vec i))
                 (it (gemini-view native))
                 (role (and (json-object? it) (json-alist-ref it "role" #f)))
                 (type (and (json-object? it) (json-alist-ref it "type" #f)))
                 (content (and (json-object? it) (json-alist-ref it "content" #f))))
            (define (emit! kind label text err? step-items next-i)
              (let ((node (make-tree-node next-id parent kind label text err? #f proto now
                                          (if (eq? proto 'gemini) (subvector items-vec i next-i) (list->vector step-items)) #f)))
                (loop next-i next-id (+ next-id 1) (cons node acc))))
            (cond
              ;; Anthropic / Claude Code
              ((and (eq? fam 'anthropic) (equal? role "assistant") (pair? (blocks-of content "tool_use")))
               (let* ((uses (blocks-of content "tool_use"))
                      (cmds (map (lambda (b) (tree-args-cmd (json-alist-ref b "input" '()))) uses))
                      (has-res? (and (< (+ i 1) n)
                                     (let ((nx (gemini-view (vector-ref items-vec (+ i 1)))))
                                       (and (json-object? nx)
                                            (equal? (json-alist-ref nx "role" #f) "user")
                                            (pair? (blocks-of (json-alist-ref nx "content" #f) "tool_result")))))))
                 (if has-res?
                     (let* ((nx (gemini-view (vector-ref items-vec (+ i 1))))
                            (rbs (blocks-of (json-alist-ref nx "content" #f) "tool_result"))
                            (err? (and (any (lambda (b)
                                              (let ((c (json-alist-ref b "content" "")))
                                                (tool-result-error? (if (string? c) c (tree-item-text c)))))
                                            rbs) #t)))
                       (emit! 'tool (tree-format-cmds cmds) #f err? (list it nx) (+ i 2)))
                     (emit! 'tool (tree-format-cmds cmds) #f #f (list it) (+ i 1)))))
              ((and (eq? fam 'anthropic) (equal? role "assistant"))
               (let ((txt (tree-item-text content)))
                 (emit! 'assistant (tree-one-line txt 160) #f #f (list it) (+ i 1))))
              ((and (eq? fam 'anthropic) (equal? role "user") (not (pair? (blocks-of content "tool_result"))))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))

              ;; OpenAI Responses / Codex
              ((and (eq? fam 'responses) (equal? type "message") (equal? role "user"))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))
              ((and (eq? fam 'responses)
                    (let command-after? ((j i))
                      (and (< j n)
                           (or (equal? (json-alist-ref (vector-ref items-vec j) "type" #f) "function_call")
                               (and (assistant-output? (vector-ref items-vec j)) (command-after? (+ j 1)))))))
               (let scan ((j i) (step '()) (cmds '()) (err? #f) (saw-out? #f))
                 (if (>= j n)
                     (emit! 'tool (tree-format-cmds (reverse cmds)) #f err? (reverse step) j)
                     (let* ((cur (vector-ref items-vec j))
                            (ct (and (json-object? cur) (json-alist-ref cur "type" #f))))
                       (cond
                         ((and (null? cmds) (assistant-output? cur))
                          (scan (+ j 1) (cons cur step) cmds err? saw-out?))
                         ((and (not saw-out?) (equal? ct "function_call"))
                          (scan (+ j 1) (cons cur step)
                                (cons (tree-args-cmd (json-alist-ref cur "arguments" "{}")) cmds)
                                err? #f))
                         ((equal? ct "function_call_output")
                          (scan (+ j 1) (cons cur step) cmds
                                (or err? (tool-result-error? (json-alist-ref cur "output" "")))
                                #t))
                         (else
                          (emit! 'tool (tree-format-cmds (reverse cmds)) #f err? (reverse step) j)))))))
              ((and (eq? fam 'responses) (assistant-output? it))
               (let scan ((j i) (step '()) (txt ""))
                 (if (and (< j n) (assistant-output? (vector-ref items-vec j)))
                     (let ((cur (vector-ref items-vec j)))
                       (scan (+ j 1) (cons cur step)
                             (string-append txt " " (tree-item-text (json-alist-ref cur "content" #f)))))
                     (emit! 'assistant (tree-one-line txt 160) #f #f (reverse step) j))))

              ;; OpenAI Chat
              ((and (eq? fam 'chat) (equal? role "assistant")
                    (let ((tcs (json-alist-ref it "tool_calls" #f)))
                      (and (vector? tcs) (> (vector-length tcs) 0))))
               (let* ((tcs (vector->list (json-alist-ref it "tool_calls" #())))
                      (cmds (map (lambda (tc)
                                   (let ((f (and (json-object? tc) (json-alist-ref tc "function" '()))))
                                     (tree-args-cmd (if (json-object? f) (json-alist-ref f "arguments" "{}") "{}"))))
                                 tcs)))
                 (let scan ((j (+ i 1)) (step (list it)) (err? #f))
                   (if (and (< j n)
                            (json-object? (vector-ref items-vec j))
                            (equal? (json-alist-ref (vector-ref items-vec j) "role" #f) "tool"))
                       (let ((cur (vector-ref items-vec j)))
                         (scan (+ j 1) (cons cur step)
                               (or err? (tool-result-error? (json-alist-ref cur "content" "")))))
                       (emit! 'tool (tree-format-cmds cmds) #f err? (reverse step) j)))))
              ((and (eq? fam 'chat) (equal? role "assistant"))
               (let ((txt (tree-item-text content)))
                 (emit! 'assistant (tree-one-line txt 160) #f #f (list it) (+ i 1))))
              ((and (eq? fam 'chat) (equal? role "user"))
               (let ((txt (tree-item-text content)))
                 (emit! 'user (tree-one-line txt 160) txt #f (list it) (+ i 1))))

              ;; Fallback for any custom/edited item
              (else
               (emit! 'edit (tree-one-line (or (and (string? role) role) (and (string? type) type) "item") 80)
                      #f #f (list it) (+ i 1)))))))))

(define (tree-head-line head moved?)
  (string-append (json->string `(("head" . ,head) ,@(if moved? '(("moved" . #t)) '()))) "\n"))

;; The whole log: each node, then a head line when the head is not the last node
;; or the conversation was moved.
(define (tree-log-string nodes head moved?)
  (string-append
   (apply string-append (map (lambda (n) (receive (line offset len) (tree-node-line n #f) line)) nodes))
   (if (or moved? (not (= head (if (null? nodes) 0 (tn-id (last nodes))))))
       (tree-head-line head moved?)
       "")))

(define (session-tree-rewrite! ss)
  (write-file-atomic! (session-tree-path ss)
                      (tree-log-string (ss-tree-nodes ss) (ss-tree-head ss) (ss-moved? ss))
                      #o600))

;; Returns where in the log the line begins, or #f.
(define (session-tree-append! ss line)
  (handle-exceptions _ #f
    (file-append! (session-tree-path ss) line #o600)))

(define (session-tree-push! ss kind label text err? snapshot? items-vec #!optional (vcs-tree #f))
  (let* ((id (ss-tree-next-id ss))
         (parent (ss-tree-head ss))
         (node (make-tree-node id parent kind (or label "") (and (string? text) text)
                               (and err? #t) (and snapshot? #t)
                               (ss-proto ss) (now-epoch) items-vec
                               (and (vcs-id? vcs-tree) vcs-tree))))
    (ss-tree-nodes-set! ss (append (ss-tree-nodes ss) (list node)))
    (ss-tree-head-set! ss id)
    (ss-tree-next-id-set! ss (+ id 1))
    (receive (line offset len) (tree-node-line node (ss-moved? ss))
      (let ((at (session-tree-append! ss line)))
        (when at
          (tn-items-at-set! node (make-tree-span (session-tree-path ss) (+ at offset) len)))))
    id))

;; Nearest Git tree snapshot for `node`: for a 'user node, its own pre-turn snapshot;
;; for any other node, the newest snapshot along its ancestor chain (inclusive).
(define (session-tree-node-snapshot nodes node)
  (and node
       (if (eq? (tn-kind node) 'user)
           (tn-vcs-tree node)
           (let ((chain (tree-chain nodes (tn-id node) #f)))
             (and chain
                  (let loop ((rs (reverse chain)))
                    (cond ((null? rs) #f)
                          ((tn-vcs-tree (car rs)) => identity)
                          (else (loop (cdr rs))))))))))

(define (tree-replay nodes head moved? torn)
  (let ((items (tree-reconstruct-items nodes head)))
    (and items (make-tree-log nodes head moved? torn items))))

;; Reject an invalid line or an absent head. Ignore the unfinished final line
;; and report its length in bytes as torn.
(define (tree-log-parse s path)
  (let* ((len (string-length s))
         (cut (let loop ((i (- len 1)))
                (cond ((< i 0) 0)
                      ((char=? (string-ref s i) #\newline) (+ i 1))
                      (else (loop (- i 1)))))))
    (let loop ((lines (str-split-lines (if (= cut len) s (substring s 0 cut))))
               (nodes '()) (head #f) (moved? #f))
      (cond
        ((null? lines)
         (and head (tree-replay (reverse nodes) head moved? (- len cut))))
        ((string=? (car lines) "") (loop (cdr lines) nodes head moved?))
        (else
         (let* ((o (json-parse-safe (car lines)))
                (obj? (json-object? o))
                (h (and obj? (not (json-alist-ref o "id" #f)) (json-alist-ref o "head" #f)))
                (n (and obj? (not h) (json->tree-node o path)))
                (m (and obj? (eq? (json-alist-ref o "moved" #f) #t))))
           (cond (n (loop (cdr lines) (cons n nodes) (tn-id n) m))
                 ((and (integer? h) (>= h 0)) (loop (cdr lines) nodes h m))
                 (else #f))))))))

;; A tree.json has no tail length. Convert it to a log on load.
(define (tree-doc-parse raw)
  (let ((parsed (json-parse-safe raw)))
    (and (json-object? parsed)
         (eqv? (json-alist-ref parsed "version" #f) 1)
         (integer? (json-alist-ref parsed "head" #f))
         (>= (json-alist-ref parsed "head" -1) 0)
         (vector? (json-alist-ref parsed "nodes" #f))
         (let* ((raw-nodes (vector->list (json-alist-ref parsed "nodes" #())))
                (nodes (filter-map (lambda (o) (json->tree-node o #f)) raw-nodes)))
           (and (= (length nodes) (length raw-nodes))
                (tree-replay nodes (json-alist-ref parsed "head" 0)
                             (eq? (json-alist-ref parsed "moved" #f) #t) #f))))))

(define (session-tree-synthesize! ss)
  (receive (snodes shead snext) (tree-synthesize-from-items (ss-proto ss) (ss-items-vec ss))
    (ss-tree-nodes-set! ss snodes)
    (ss-tree-head-set! ss shead)
    (ss-tree-next-id-set! ss snext)
    (session-tree-rewrite! ss)))

(define (session-read-tree dir)
  (let* ((path (make-pathname dir "tree.jsonl"))
         (log (read-tree-index path)))
    (if (and log (positive? (string-length log)))
        (tree-log-parse log path)
        (let ((raw (read-file-string (make-pathname dir "tree.json"))))
          (and raw (tree-doc-parse raw))))))

(define (session-tree-load! ss log)
  (if (not log)
      (session-tree-synthesize! ss)
      (let ((path (session-tree-path ss)) (torn (log-torn log)))
        (ss-tree-nodes-set! ss (log-nodes log))
        (ss-tree-head-set! ss (log-head log))
        (let loop ((nodes (log-nodes log)) (next 1))
          (if (null? nodes)
              (ss-tree-next-id-set! ss next)
              (let ((n (car nodes)))
                (unless (tn-proto n) (tn-proto-set! n (ss-proto ss)))
                (loop (cdr nodes) (max next (+ 1 (tn-id n)))))))
        (ss-moved?-set! ss (log-moved? log))
        (cond ((not torn)
               (session-tree-rewrite! ss)
               (delete-file (make-pathname (ss-dir ss) "tree.json")))
              ((positive? torn) (file-truncate path (- (file-size path) torn))))
        (unless (equal? (log-items log) (ss-items-vec ss))
          (session-tree-push! ss 'edit "transcript edited" #f #f #t (ss-items-vec ss))))))

(define (session-ensure-tree! ss)
  (unless (ss-tree-nodes ss)
    (session-tree-load! ss (session-read-tree (ss-dir ss)))))

;; Ensure tree state reflects the current transcript (e.g. before opening /tree).
(define (session-tree-sync! ss)
  (let ((nodes (ss-tree-nodes ss)) (items (ss-items-vec ss)))
    (cond ((not nodes) (session-ensure-tree! ss))
          ((and (null? nodes) (positive? (vector-length items))) (session-tree-synthesize! ss))
          ((not (equal? (tree-reconstruct-items nodes (ss-tree-head ss)) items))
           (session-tree-push! ss 'edit "transcript edited" #f #f #t items)))))

;; Rewind / switch branch inside the current session to `target-id` (0 = empty root).
;; Keeps all existing branches intact in tree.jsonl and updates flat transcript.json.
;; `moved?` is #t when files on disk did not move with the branch (tells the model on next turn),
;; and #f when the working tree was restored to match `target-id`.
(define (session-tree-checkout! ss target-id #!optional (moved? #t))
  (session-tree-sync! ss)
  (let* ((nodes (ss-tree-nodes ss))
         (target (and (> target-id 0) (tree-node-find nodes target-id)))
         (items (if (= target-id 0)
                    (vector)
                    (and target (tree-reconstruct-items nodes target-id)))))
    (and items
         (let ((adapted
                (if (and target
                         (> (vector-length items) 0)
                         (not (eq? (proto-schema-family (tn-proto target))
                                   (proto-schema-family (ss-proto ss)))))
                    (transcript-convert (ss-proto ss) items)
                    items)))
           (ss-items-vec-set! ss adapted)
           (ss-prev-items-vec-set! ss (vector))
           (ss-tree-pending-set! ss #f)
           (ss-edit-report-set! ss #f)
           (ss-tree-head-set! ss target-id)
           (ss-moved?-set! ss moved?)
           (session-log-event! (ss-dir ss) "move" `(("node" . ,target-id) ("files_restored" . ,(not moved?))))
           (ss-context-tokens-set! ss 0)
           (session-write-transcript! ss)
           (ss-converted?-set! ss (not (eq? adapted items)))
           (if (not (eq? adapted items))
               (session-tree-push! ss 'edit (string-append "converted for " (ss-model ss)) #f #f #t adapted)
               (session-tree-append! ss (tree-head-line target-id moved?)))
           #t))))

;; A fork must not depend on access to another session. Copy only output
;; referenced by the selected history, not secrets or unrelated branches.
(define (fork-outputs! from to history)
  (let ((mark "$COLLAR_SESSION/output-"))
    (let loop ((start 0))
      (let ((i (str-index-of history mark start)))
        (when i
          (let* ((a (+ i (string-length mark))) (b (+ a 64)))
            (when (<= b (string-length history))
              (let* ((hash (substring history a b)) (name (string-append "output-" hash))
                     (dest (make-pathname to name)))
                (when (and (not (any (lambda (c) (not (hex-digit-val c))) (string->list hash)))
                           (not (file-exists? dest)))
                  (let ((body (read-request-file (make-pathname from name) *handoff-max-bytes*)))
                    (when (and body (equal? hash (sha256-hex body)))
                      (write-file-atomic! dest body #o600))))))
            (loop a)))))))

(define (session-fork-from-dir! cfg orig-dir interactive?)
  (and (session-dir? orig-dir)
       (let* ((meta (or (session-read-meta orig-dir) (session-fallback-meta orig-dir)))
              (id (meta-str meta "id"))
              (raw (read-file-string (make-pathname orig-dir "transcript.json")))
              (log (read-file-string (make-pathname orig-dir "tree.jsonl")))
              (old (and (or (not log) (zero? (string-length log)))
                        (read-file-string (make-pathname orig-dir "tree.json"))))
              (tree (or old log))
              (dir (session-alloc-dir! (sessions-root) "s-")))
         (when raw (fork-outputs! orig-dir dir raw))
         (when tree
           (fork-outputs! orig-dir dir tree)
           (write-file-atomic! (make-pathname dir (if old "tree.json" "tree.jsonl")) tree #o600))
         (session-restore! cfg dir interactive? meta raw
                           parent: (if (string=? id "") (pathname-strip-directory orig-dir) id)))))

;; Fork at target-id, or at the empty root (0).
(define (session-fork-at-node! cfg ss target-id interactive?)
  (session-tree-sync! ss)
  (let* ((nodes (ss-tree-nodes ss))
         (target (and (> target-id 0) (tree-node-find nodes target-id)))
         (chain (if (= target-id 0) '() (and target (tree-chain nodes target-id #f))))
         (items (if (= target-id 0) #() (and target (tree-reconstruct-items nodes target-id)))))
    (and chain items
         (let* ((adapted (if (and target (> (vector-length items) 0)
                                  (not (eq? (proto-schema-family (tn-proto target))
                                            (proto-schema-family (ss-proto ss)))))
                             (transcript-convert (ss-proto ss) items)
                             items))
                (moved? (or (ss-moved? ss) (not (= target-id (ss-tree-head ss)))))
                (log (tree-log-string chain target-id moved?))
                (dir (session-alloc-dir! (sessions-root) "s-")))
           (fork-outputs! (ss-dir ss) dir log)
           (write-file-atomic! (make-pathname dir "tree.jsonl") log #o600)
           (let ((new (session-restore! cfg dir interactive? (session-branch-meta ss) adapted
                                        parent: (session-id ss))))
             (ss-converted?-set! new (not (eq? adapted items)))
             new)))))
