;; Copyright 2018 - 2026 guenchi
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;     http://www.apache.org/licenses/LICENSE-2.0
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;; A TRACKED BATCH STOPPED PART WAY, SENT AGAIN (README, Requests and replay:
;; the batch states). A batch is not atomic: an item the store refuses stops
;; the rest with the earlier items on disk. Sent again under the same request,
;; the store claims `partial` (a prefix on disk) or `planned` (the receipt
;; alone) only where the position the receipt declared for the first missing
;; item is inside the writer's validated history, so that another record holds
;; it. Where the position is past that history, the answer is unknown,
;; `(batch-open ...)`, with the indices on disk, the first missing item and its
;; position.
;;
;;   BP-1  three items, the second refused; sent again: batch-open (a); after
;;         one more record, sent again: partial (b)
;;   BP-2  CONTROL: three items that all ran; sent again: a replay
;;   BP-3  three items, the first refused; sent again: batch-open (a); after
;;         one more record, sent again: planned (b)
;;   BP-4  the chain: the receipt and item 0 in segment 2, a later record alone
;;         in segment 3 (sealed, the middle), segment 4 current: partial;
;;         segment 3 torn: batch-open, the load's incomplete cut said
;;   BP-5  the same with segment 3's file removed
;;   BP-6  every item ran and the registry never counted them (a child killed
;;         between its commit's flush and the registry's update), then the log
;;         cut back cleanly below item 1: batch-open; BP-6t the same with item 1
;;         seen by the evidence index before the cut
;;   BP-7  the same run, item 1's frame damaged and the store adopted
;;   BP-8  the position held by a record that is validated and not applied
;;   BP-9  a record under item 1's identity away from its declared position
;;   BP-10 the barrier before the claim: the record in the position is counted;
;;         BP-10p the same for planned
;;   LW-1  a request's id is a string: an item's identity is refused where a
;;         request is built
;;   LW-2  and at the store's write entry, in a request built by hand
;;   LW-3  a caller's actor of a request actor's shape is refused at the entry
(import (chezscheme) (theourgia rpc)
        (only (theourgia log) log-clock registry-path discover-prefix discovery-end-seq segment-file-name
              log-begin log-end! session-view session-append! session-commit! make-frame
              view-writer view-expect-seq view-revision view-epoch adopt-needed?)
        (only (theourgia reduce) block-id reduce-applied-cut)
        (only (theourgia store) open-and-reduce store-adopt! make-write-request request-verdict with-store-write)
        (only (theourgia evidence-index) indexed-records))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")
(include "crash-at.ss")

(define bad 0)
(define rows-run 0)
(define (want-1 label got expect)
  (let ((ok (equal? got expect)))
    (unless ok (set! bad (+ bad 1)))
    (printf "~a ~a -> ~s~a\n" (if ok "ok  " "FAIL") label got
            (if ok "" (format "   WANT ~s" expect)))))
(define-syntax caught
  (syntax-rules ()
    ((_ e0)
     (guard (e (#t (list 'RAISED
                         (if (and (condition? e) (message-condition? e))
                             (condition-message e)
                             e))))
       e0))))
(define-syntax want
  (syntax-rules ()
    ((_ label got expect)
     (begin (set! rows-run (+ rows-run 1))
            (with-expected label expect (x) (want-1 label (caught got) (caught x)))))))

(define root
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (string-append (if (and (string? v) (> (string-length v) 0)) v "/tmp/theourgia-test")
                   "/batch-partial-" (number->string (get-process-id)))))
(system (string-append "rm -rf '" root "' && mkdir -p '" root "'"))
(define home (string-append root "/home"))
(define cli "../core.sc")

;; -> the first datum a command answered, with TEXT on its standard input
(define (run store text . args)
  (call-with-output-file (string-append root "/in") (lambda (p) (display text p)) 'replace)
  (system (string-append
            "env -u THEOURGIA_INJECT -u THEOURGIA_FAULT -u THEOURGIA_BARRIER THEOURGIA_HOME=" home
            " scheme --script " cli " "
            (apply string-append (map (lambda (a) (string-append "'" a "' ")) args))
            "--store " store " --wire < " root "/in > " root "/out 2> " root "/err"))
  (let ((x (call-with-input-file (string-append root "/out") read)))
    (if (eof-object? x) (list 'no-answer) x)))
(define n-store 0)
;; -> (<store> <block id> <cursor text>): a store holding one block, and the
;; cursor after it
(define (store-with-a-block!)
  (set! n-store (+ n-store 1))
  (let ((d (string-append root "/s" (number->string n-store))))
    (run d "" "init")
    (let* ((a (run d "" "insert" "--under" "root" "--title" "A"))
           (w (cadr (assq 'cursor (cdr a))))
           (id (car (car (cadr (assq 'state (cdr a)))))))
      (list d id (string-append (car w) ":" (number->string (cdr w)))))))
(define (end-of d)
  (let* ((c (run d "" "check")) (w (cadr (assq 'local-writer (cdr c)))))
    (cadr (assq 'end (cdr (assoc w (cadr (assq 'writers (cdr c)))))))))
;; -> the answer a batch short of item NEXT gets, PRESENT the indices on disk and
;; W . SEQ the position the receipt declared for NEXT
(define (open-at present next w seq)
  (list 'error 'unknown (list 'batch-open (list 'present present) (list 'next next) (list 'at (cons w seq)))))
(define (writer-of d) (cadr (assq 'local-writer (cdr (run d "" "check")))))
;; a batch answer's items, or the answer itself when it is not one
(define (items a) (if (and (pair? a) (eq? (car a) 'batch) (pair? (cdr a))) (cadr a) (list 'not-a-batch a)))

(define (partial-at k) (list 'error 'partial (list 'applied k) (list 'next k) (list 'present (iota k))))
(want "BP-1 a tracked batch stopped by its second item's refusal, sent again under its request: unknown with the indices on disk, the first missing item and its position, one past the end; after one more record holds that position, partial; neither sending writes anything"
      (let* ((s (store-with-a-block!)) (d (car s)) (a (cadr s)) (cursor (caddr s))
             (intents (format "((set ~s title \"x\") (set \"no-such.1\" title \"y\") (set ~s note \"z\"))" a a))
             (first (run d intents "batch" "--req" "r-p" "--cursor" cursor))
             (end1 (end-of d))
             (again (run d intents "batch" "--req" "r-p" "--cursor" cursor))
             (end2 (end-of d))
             (more (run d "" "insert" "--under" "root" "--title" "B"))
             (end3 (end-of d))
             (third (run d intents "batch" "--req" "r-p" "--cursor" cursor)))
        (list (map car (items first)) (equal? (items again) (list (open-at '(0) 1 (writer-of d) (+ end1 1))))
              (= end1 end2) (car more) (= end3 (+ end1 1)) (items third) (= end3 (end-of d))))
      (list '(ok error) #t #t 'ok #t (list (partial-at 1)) #t))

(want "BP-2 CONTROL: a tracked batch of three that all ran, sent again under its request, answers a replay"
      (let* ((s (store-with-a-block!)) (d (car s)) (a (cadr s)) (cursor (caddr s))
             (intents (format "((set ~s title \"x\") (set ~s note \"y\") (set ~s note \"z\"))" a a a))
             (first (run d intents "batch" "--req" "r-w" "--cursor" cursor))
             (again (run d intents "batch" "--req" "r-w" "--cursor" cursor)))
        (list (map car (items first))
              (let ((i (items again))) (and (pair? i) (pair? (car i)) (assq 'replay (cdr (car i)))))))
      '((ok ok ok) (replay #t)))

(want "BP-3 a tracked batch whose first item is refused, sent again under its request: unknown with item 0's position, one past the end; after one more record holds that position, planned; neither sending writes anything"
      (let* ((s (store-with-a-block!)) (d (car s)) (a (cadr s)) (cursor (caddr s))
             (intents (format "((set \"no-such.1\" title \"y\") (set ~s title \"x\") (set ~s note \"z\"))" a a))
             (first (run d intents "batch" "--req" "r-n" "--cursor" cursor))
             (end1 (end-of d))
             (again (run d intents "batch" "--req" "r-n" "--cursor" cursor))
             (end2 (end-of d))
             (more (run d "" "insert" "--under" "root" "--title" "B"))
             (end3 (end-of d))
             (third (run d intents "batch" "--req" "r-n" "--cursor" cursor)))
        (list (map car (items first)) (equal? (items again) (list (open-at '() 0 (writer-of d) (+ end1 1))))
              (= end1 end2) (car more) (= end3 (+ end1 1)) (items third) (= end3 (end-of d))))
      (list '(error) #t #t 'ok #t '((error planned (applied 0) (next 0) (present ()))) #t))

;; ---- the chain cut past the receipt, in process ----------------------------
;; the fixture's own machine home, as the command-line rows above use it
(putenv "THEOURGIA_HOME" home)
;; The log's clock moves an hour between the steps, past the rotation age, so
;; each lands in a segment of its own.
(define hour 3600000)
(define c1 1757300000000)
(define (at-clock c thunk) (parameterize ((log-clock (lambda () c))) (thunk)))
(define (dispatch d c . args) (at-clock c (lambda () (rpc-dispatch d args "tester"))))
(define (id-of a) (let* ((ev (assq 'events (cdr a))) (e (car (cadr ev)))) (block-id (car e) (cdr e))))
(define (segments d w)
  (list-sort string<?
             (filter (lambda (f) (and (> (string-length f) 5) (char-numeric? (string-ref f 0))
                                      (string=? (substring f (- (string-length f) 5) (string-length f)) ".sexp")))
                     (directory-list (string-append d "/writers/" w)))))
(define (bytes-of p) (call-with-port (open-file-input-port p) get-bytevector-all))
;; -> (store writer intents cursor): the chain built, four segments
(define (chain! name)
  (let* ((d (string-append root "/" name))
         (w (cadr (assq 'writer (cdr (dispatch d c1 'init)))))
         (a (id-of (dispatch d c1 'insert "--title" "A")))
         (b (dispatch d c1 'insert "--title" "B"))
         (cursor (let ((c (cadr (assq 'cursor (cdr b))))) (format "~a:~a" (car c) (cdr c))))
         (intents (format "((set ~s title \"x\") (set \"no-such.1\" title \"y\") (set ~s note \"z\"))" a a)))
    (dispatch d (+ c1 hour 1) 'batch intents "--req" "R" "--cursor" cursor)
    (dispatch d (+ c1 (* 2 hour) 2) 'insert "--title" "C")
    (dispatch d (+ c1 (* 3 hour) 3) 'insert "--title" "D")
    (list d w intents cursor)))
(define (again s) (dispatch (car s) (+ c1 (* 3 hour) 4) 'batch (caddr s) "--req" "R" "--cursor" (cadddr s)))
(define (cut-kind a)
  (let ((i (and (list? a) (assq 'incomplete (filter pair? (cdr a))))))
    (and i (let ((c (assq 'cut (filter pair? (cdr i))))) (and c (let ((k (assq 'kind (filter pair? (cdr c))))) (and k (cadr k))))))))

(define torn (chain! "torn"))
(define torn-path (string-append (car torn) "/writers/" (cadr torn) "/" (list-ref (segments (car torn) (cadr torn)) 2)))
(define torn-before (again torn))
(define torn-size (bytevector-length (bytes-of torn-path)))
(let ((b (bytes-of torn-path)))
  (call-with-port (open-file-output-port torn-path (file-options no-fail))
    (lambda (p) (put-bytevector p b 0 (- (bytevector-length b) 3)))))
(define torn-after (again torn))
(printf "BP-4: before the tear ~s\n  after ~s\n" torn-before torn-after)
(want "BP-4 a writer chain whose sealed middle segment holds the first missing item's position: partial; that segment torn: four segments, the tear there, the load says the cut, and the batch sent again answers unknown"
      (list (items torn-before) (length (segments (car torn) (cadr torn))) (- torn-size (bytevector-length (bytes-of torn-path)))
            (cut-kind torn-after) (and (pair? torn-after) (eq? (car torn-after) 'batch) (cadr torn-after)))
      (list (list (partial-at 1)) 4 3 'torn-in-sealed (list (open-at '(0) 1 (cadr torn) 5))))

(define gone (chain! "gone"))
(define gone-path (string-append (car gone) "/writers/" (cadr gone) "/" (list-ref (segments (car gone) (cadr gone)) 2)))
(define gone-before (again gone))
(define gone-count (length (segments (car gone) (cadr gone))))
(delete-file gone-path)
(define gone-after (again gone))
(printf "BP-5: after ~s\n" gone-after)
(want "BP-5 a writer chain whose middle segment past the receipt is removed: partial before; four segments before, three after, the load says the cut, and the batch sent again answers unknown"
      (list (items gone-before) gone-count (length (segments (car gone) (cadr gone))) (cut-kind gone-after)
            (and (pair? gone-after) (eq? (car gone-after) 'batch) (cadr gone-after)))
      (list (list (partial-at 1)) 4 3 'seq (list (open-at '(0) 1 (cadr gone) 5))))

;; ---- every item ran, and the registry never counted them ------------------
;; A child of the command line sends a batch of two that both run, and is
;; killed at its second pass of the read the registry's update begins with: the
;; first pass is the receipt's commit, the second the items'. The items are
;; flushed and the registry's written mark stays at the receipt.
(define (written-mark w)
  (let ((e (find (lambda (e) (and (list? e) (= 6 (length e)) (equal? (caddr e) w)))
                 (call-with-input-file (registry-path) read))))
    (and e (list-ref e 5))))
(define (log-end d w) (discovery-end-seq (discover-prefix d w 'held-exclusive)))
(define (segment-1 d w) (string-append d "/writers/" w "/" (segment-file-name 1)))
(define (write-bytes! p b)
  (call-with-port (open-file-output-port p (file-options no-fail)) (lambda (o) (put-bytevector o b))))
;; the offset of B's last line
(define (last-line-start b)
  (let loop ((i (- (bytevector-length b) 2)))
    (cond ((< i 0) 0) ((= 10 (bytevector-u8-ref b i)) (+ i 1)) (else (loop (- i 1))))))
(define (prefix-of b n) (let ((out (make-bytevector n))) (bytevector-copy! b 0 out 0 n) out))
;; -> (store writer intents cursor-text p ground): P the receipt's sequence;
;; GROUND what the rows below stand on: the child's passes of the barrier, the
;; log's end past P, the written mark past P
(define (uncounted-run! req)
  (let* ((s (store-with-a-block!)) (d (car s)) (a (cadr s)) (cursor (caddr s)) (w (writer-of d))
         (p (+ 1 (end-of d)))
         (intents (format "((set ~s title \"x\") (set ~s note \"y\"))" a a))
         (in (string-append root "/" req ".in")))
    (call-with-output-file in (lambda (o) (display intents o)) 'replace)
    (let ((passes (car (crash-at 2 root home cli
                                 (list "batch" "--req" req "--cursor" cursor "--actor" "tester" "--store" d "--wire")
                                 in "written-identity-read"))))
      (list d w intents cursor p (list passes (- (log-end d w) p) (- (written-mark w) p))))))
(define (send-again u req)
  (items (run (car u) (caddr u) "batch" "--req" req "--cursor" (cadddr u) "--actor" "tester")))
(define (p-of u) (list-ref u 4))
(define (ground-of u) (list-ref u 5))
(define (cut-last-record! u)
  (let* ((path (segment-1 (car u) (cadr u))) (b (bytes-of path)))
    (write-bytes! path (prefix-of b (last-line-start b)))))
;; what `check` says of damage, and whether an adopt is asked for
(define (health d) (list (cadr (assq 'verdict (cdr (run d "" "check")))) (adopt-needed? d)))

(define bp6 (uncounted-run! "r-6"))
(cut-last-record! bp6)
(want "BP-6 both items ran and were flushed, the registry's mark at the receipt; the log cut back cleanly to the end of item 0: no damage, no adopt needed, and the batch sent again answers unknown with item 1's position"
      (let* ((health (health (car bp6))) (again (send-again bp6 "r-6")))
        (list (ground-of bp6) (- (log-end (car bp6) (cadr bp6)) (p-of bp6)) health again))
      (list '(2 2 0) 1 '(ok #f) (list (open-at '(0) 1 (cadr bp6) (+ 2 (p-of bp6))))))

;; the judgement between the run and the cut is the verdict alone: an answer
;; would pass the barrier and count the items. It is wanted only for its scan
;; of the evidence index: its request has other arguments than the one sent, so
;; it answers req-mismatch, which the row pins.
(define bp6t (uncounted-run! "r-6t"))
(define bp6t-judged
  (let ((r (open-and-reduce (car bp6t))))
    (request-verdict (car bp6t)
                     (make-write-request "tester" 'batch '() "r-6t" (cons (cadr bp6t) (- (p-of bp6t) 1)))
                     (reduce-applied-cut r) 2)))
(define bp6t-mark (- (written-mark (cadr bp6t)) (p-of bp6t)))
(cut-last-record! bp6t)
(printf "BP-6t: the judgement before the cut ~s\n" bp6t-judged)
(want "BP-6t TWIN: the same with item 1 seen by the evidence index before the cut, the mark still at the receipt: unknown, item 1's evidence missing"
      (list (ground-of bp6t) (list (car bp6t-judged) (car (cadr bp6t-judged))) bp6t-mark
            (items (rpc-dispatch (car bp6t) (list 'batch (caddr bp6t) "--req" "r-6t" "--cursor" (cadddr bp6t)) "tester")))
      (list '(2 2 0) '(unknown req-mismatch) 0
            (list (list 'error 'unknown (list 'index-evidence-missing (cons (cadr bp6t) (+ 2 (p-of bp6t))))))))

(define bp7 (uncounted-run! "r-7"))
(let* ((path (segment-1 (car bp7) (cadr bp7))) (b (bytes-of path)) (at (+ 2 (last-line-start b))))
  (bytevector-u8-set! b at (if (= (bytevector-u8-ref b at) 48) 49 48))
  (write-bytes! path b))
(define bp7-adopted (store-adopt! (car bp7)))
(want "BP-7 the same run, item 1's frame damaged: adopted for damage, and the batch sent again with the old cursor answers unknown with item 1's position on the old writer"
      (list (ground-of bp7) (car bp7-adopted) (cadr (assq 'reason (cdr bp7-adopted)))
            (- (log-end (car bp7) (cadr bp7)) (p-of bp7)) (send-again bp7 "r-7"))
      (list '(2 2 0) 'adopted 'damage 1 (list (open-at '(0) 1 (cadr bp7) (+ 2 (p-of bp7))))))

;; ---- records built here and appended through the log layer ------------------
;; -> (store writer intents cursor-text p): a batch of three stopped by its
;; second item, the receipt at P and item 0 at P+1; or, with AT-FIRST?, by its
;; first, the receipt alone
(define (stopped! req . at-first?)
  (let* ((s (store-with-a-block!)) (d (car s)) (a (cadr s)) (cursor (caddr s)) (w (writer-of d))
         (p (+ 1 (end-of d)))
         (intents (if (pair? at-first?)
                      (format "((set \"no-such.1\" title \"y\") (set ~s title \"x\") (set ~s note \"z\"))" a a)
                      (format "((set ~s title \"x\") (set \"no-such.1\" title \"y\") (set ~s note \"z\"))" a a))))
    (run d intents "batch" "--req" req "--cursor" cursor "--actor" "tester")
    (list d w intents cursor p)))
;; one record at the log's end, through a session of the log's own; COMMIT? #f
;; leaves it flushed by nothing and counted by nothing
(define (log-put! d actor deps payload commit?)
  (let* ((s (log-begin d (lambda args 'applied))) (v (session-view s)))
    (session-append! s (make-frame (view-revision v) (view-epoch v) (view-writer v) (view-expect-seq v) actor deps payload))
    (when commit? (session-commit! s))
    (log-end! s)))
(define (applied-of d w) (let ((e (assoc w (reduce-applied-cut (open-and-reduce d))))) (if e (cdr e) 0)))
(define (put-of title) (list 'put (list (cons 'kind 'section) (cons 'title title))))

(define bp8 (stopped! "r-8"))
(log-put! (car bp8) "fixture" '(("nosuch00" . 1)) (put-of "waits") #t)
(want "BP-8 item 1's position held by a record validated and not applied (it depends on a writer this store does not hold): partial, for the fact is the log's"
      (list (- (log-end (car bp8) (cadr bp8)) (p-of bp8)) (- (applied-of (car bp8) (cadr bp8)) (p-of bp8))
            (send-again bp8 "r-8"))
      (list 2 1 (list (partial-at 1))))

;; item 0's own record, read back: its actor with item 1's identity and cursor
;; is the actor item 1 would carry
(define bp9 (stopped! "r-9"))
(run (car bp9) "" "insert" "--under" "root" "--title" "B")
(let* ((w (cadr bp9)) (item0 (car (indexed-records (car bp9) (cons w '(batch "r-9" 0))))) (actor (cadr item0)))
  (log-put! (car bp9)
            (list (car actor) (cons w '(batch "r-9" 1)) 'single (list-ref actor 3) #f (cons w (+ 1 (p-of bp9))))
            '() (cadddr item0) #t))
(want "BP-9 a record under item 1's identity at p+3, where the receipt declared p+2: applied, and the batch sent again answers unknown, naming the record"
      (list (- (log-end (car bp9) (cadr bp9)) (p-of bp9)) (- (applied-of (car bp9) (cadr bp9)) (p-of bp9)) (send-again bp9 "r-9"))
      (list 3 3 (list (list 'error 'unknown (list 'item-misplaced (cons (cadr bp9) (+ 3 (p-of bp9))))))))

(define bp10 (stopped! "r-10"))
(log-put! (car bp10) "fixture" '() (put-of "uncounted") #f)
(define bp10-before (- (written-mark (cadr bp10)) (p-of bp10)))
(define bp10-again (send-again bp10 "r-10"))
(want "BP-10 item 1's position held by a record the registry has not counted: partial, and the record is counted before the word is said"
      (list (- (log-end (car bp10) (cadr bp10)) (p-of bp10)) bp10-before bp10-again (- (written-mark (cadr bp10)) (p-of bp10)))
      (list 2 1 (list (partial-at 1)) 2))

(define bp10p (stopped! "r-10p" 'at-first))
(log-put! (car bp10p) "fixture" '() (put-of "uncounted") #f)
(define bp10p-before (- (written-mark (cadr bp10p)) (p-of bp10p)))
(define bp10p-again (send-again bp10p "r-10p"))
(want "BP-10p TWIN: item 0's position held by a record the registry has not counted: planned, and the record is counted before the word is said"
      (list (- (log-end (car bp10p) (cadr bp10p)) (p-of bp10p)) bp10p-before bp10p-again
            (- (written-mark (cadr bp10p)) (p-of bp10p)))
      '(1 0 ((error planned (applied 0) (next 0) (present ()))) 1))

;; ---- the write path writes no identity it did not derive --------------------
(want "LW-1 a request built with a batch item's identity for its id raises; CONTROL: with a string it is built"
      (list (guard (e ((assertion-violation? e) (list (condition-who e) (condition-message e))))
              (make-write-request "tester" 'set '() '(batch "R" 1) '("w" . 1)))
            (list-ref (make-write-request "tester" 'set '() "R" '("w" . 1)) 4))
      '((make-write-request "not a request id") "R"))

(define lw (stopped! "r-lw"))
(run (car lw) "" "insert" "--under" "root" "--title" "B")
(define lw-actor
  (let ((receipt-actor (cadr (car (indexed-records (car lw) (cons (cadr lw) "r-lw"))))))
    (list (car receipt-actor) (cons (cadr lw) '(batch "r-lw" 1)) 'single (list-ref receipt-actor 3) #f
          (cons (cadr lw) (+ 1 (p-of lw))))))
(define (one-insert title) (lambda (state view) (list (list 'insert 'root #f (list (cons 'kind 'section) (cons 'title title))))))
(define (end-past-p) (- (log-end (car lw) (cadr lw)) (p-of lw)))
(want "LW-2 the write entry handed a request list built by hand with an item's identity for its id: refused by name, nothing written"
      (let* ((e0 (end-past-p))
             (a (with-store-write (car lw) (one-insert "C") "tester"
                                  (list 'write-request "tester" 'insert '() '(batch "r-lw" 1) (cons (cadr lw) (+ 1 (p-of lw)))))))
        (list a e0 (end-past-p)))
      '(((error bad-request (reason request-id-not-a-string))) 2 2))
(want "LW-3 the write entry handed, with no request, the actor item 1 would carry: refused by name, nothing written; CONTROL: the same call with a string actor writes"
      (let* ((a (with-store-write (car lw) (one-insert "C") lw-actor))
             (e1 (end-past-p))
             (b (with-store-write (car lw) (one-insert "C") "tester")))
        (list a e1 (map car b) (end-past-p)))
      '(((error bad-request (reason actor-is-a-request))) 2 (ok) 3))

(system (string-append "rm -rf '" root "'"))
(printf "\n~a failures\nrows: ~a\nbatch-partial complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
