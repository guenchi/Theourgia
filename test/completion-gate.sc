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

;; A COMPLETION IS WRITTEN ONLY WHERE THE REQUEST'S LAST RECORD LEADS. A plan
;; persisted and not finished is finished from the plan when the request is
;; sent again. The missing member is written only when this store's writing
;; position follows the request's last record (the highest present member, or
;; the plan): on that record's writer, above it, or on a writer that succeeded
;; it. Any other store answers cursor-unreachable and writes nothing; two
;; stores that each wrote the member would hold a plan-conflict once they met.
;;
;; A FOREIGN LIVE WRITER beside an owned one is a writer directory copied in
;; from another adopted copy of the same original. The plans and members of the
;; rows that say BUILT HERE are appended through the log layer, each in the
;; store that owns its writer, in the words the product writes them in.
;;
;;   CG-1, 10, 2, 3   a commit killed after its plan: on another copy, at home,
;;                    and the two histories met
;;   CG-6, 8, 15      an adopted copy; one member present; an import, which
;;                    hands the store no on-plan
;;   CG-5, 7, 9       measured from the last record: along this store's own
;;                    chain, not from the cursor, not from the plan
;;   CG-10b           on-plan is called for a completion and not for a refusal
;;   CG-11, 12, 16-19 the writers the range test looks along: those of every
;;                    record's chain, as far as each can be read
;;   CG-22            a chain that closes on itself and holds two records
;;   CG-13, 14, 20, 23, 24
;;                    a chain that cannot be read; a session with no view
;;   CG-21            a plan published under a writer no store owns
;; The command line's own tests of a completion not asked the draft writer's
;; ownership question are ownership.sc's W8h and W8h2.
(import (chezscheme)
        (only (theourgia rpc) rpc-dispatch)
        (only (theourgia log) registry-path store-writers segment-file-name log-publish! segment-sha
              log-begin log-end! session-view session-append! session-commit! make-frame
              view-writer view-expect-seq view-revision view-epoch)
        (only (theourgia wire) encode-record storable-encode)
        (only (theourgia reduce) reduce-applied-cut reduce-gates)
        (only (theourgia request) request-fingerprint)
        (only (theourgia store) open-and-reduce make-write-request request-verdict with-store-write
              record-successors store-successors store-evidence)
        (only (theourgia evidence-index) indexed-records))
;; the shell-path guard: see the file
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
     (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e)) (condition-message e) e))))
       e0))))
(define-syntax want
  (syntax-rules ()
    ((_ label got expect)
     (begin (set! rows-run (+ rows-run 1))
            (with-expected label expect (x) (want-1 label (caught got) (caught x)))))))

(define root
  (string-append (let ((v (getenv "THEOURGIA_TEST_ROOT"))) (if (and (string? v) (> (string-length v) 0)) v "/tmp"))
                 "/completion-gate-" (number->string (get-process-id))))
(when (file-exists? root) (assertion-violation 'completion-gate "scratch directory already exists" root))
(define (sh . xs) (system (apply string-append xs)))
(define home (string-append root "/home"))
(sh "mkdir -p " home)
(putenv "THEOURGIA_HOME" home)
(define cli "../core.sc")

;; ---- asking, and reading files ---------------------------------------------
(define (ask st . req) (rpc-dispatch st req "test"))
(define (checked what a)
  (unless (and (pair? a) (memq (car a) '(ok adopted))) (assertion-violation 'completion-gate what a))
  a)
(define (clause name datum)
  (let ((c (and (list? datum) (find (lambda (x) (and (pair? x) (eq? (car x) name))) datum))))
    (and c (cdr c))))
(define (clause1 name datum) (let ((c (clause name datum))) (and (pair? c) (car c))))
(define (file-datum path) (guard (e (#t #f)) (call-with-input-file path read)))
(define (file-bytes path)
  (let ((b (call-with-port (open-file-input-port path) get-bytevector-all))) (if (eof-object? b) #vu8() b)))
(define (write-bytes! p b)
  (call-with-port (open-file-output-port p (file-options no-fail)) (lambda (o) (put-bytevector o b))))
(define (writer-path st w . name) (apply string-append st "/writers/" w (map (lambda (x) (string-append "/" x)) name)))
(define (segment st w) (writer-path st w (segment-file-name 1)))
(define (log-bytes st w) (file-bytes (segment st w)))
(define (title-of st id) (cdr (assq 'title (cdr (assq 'fields (cadr (ask st 'read id)))))))
(define (src-of st id) (cdr (assq 'src (cdr (assq 'fields (cadr (ask st 'read id)))))))
(define (verdict-of st) (clause1 'verdict (ask st 'check)))

;; ---- stores ------------------------------------------------------------------
(define n-store 0)
(define (fresh-dir!) (set! n-store (+ n-store 1)) (string-append root "/s" (number->string n-store)))
(define (first-id a) (car (car (clause1 'state a))))
;; -> a store holding two blocks, one record each, on its one writer
(define (store!)
  (let ((st (fresh-dir!)))
    (sh "mkdir -p " st)
    (checked "init" (ask st 'init))
    (checked "insert" (ask st 'insert "--title" "one" "--text" "first"))
    (checked "insert" (ask st 'insert "--title" "two" "--text" "second"))
    st))
;; the writer STORE owns: owner.sexp names instance.sexp's nonce, no retired.sexp
(define (owned-of st)
  (let ((nonce (clause1 'nonce (file-datum (string-append st "/instance.sexp")))))
    (find (lambda (w) (and (equal? nonce (clause1 'instance (file-datum (writer-path st w "owner.sexp"))))
                           (not (file-exists? (writer-path st w "retired.sexp")))))
          (list-sort string<? (store-writers st)))))
(define (copy! from)
  (let ((st (fresh-dir!)))
    (sh "cp -R " from " " st)
    (checked "adopt" (ask st 'adopt))
    st))
(define (lay! from to w) (sh "cp -R " (writer-path from w) " " (writer-path to w)))

(define original (store!))
(define w0 (car (store-writers original)))
(define e0 (cons w0 2))
(define b1 (string-append w0 ".1"))
(define b2 (string-append w0 ".2"))

;; ---- adopts ------------------------------------------------------------------
;; the registry's written mark of writer W raised by K, as after a log cut back
(define (raise-mark! w k)
  (let* ((reg (file-datum (registry-path)))
         (new (map (lambda (e) (if (and (= 6 (length e)) (equal? (caddr e) w))
                                   (list (car e) (cadr e) (caddr e) (+ k (list-ref e 3)) (list-ref e 4) (+ k (list-ref e 5)))
                                   e))
                   reg)))
    (call-with-output-file (registry-path) (lambda (o) (write new o) (newline o)) 'replace)))
(define (reason-of a) (clause1 'reason (if (pair? a) (cdr a) '())))
;; -> (<reason> <new writer>): the store's own writer retired because the
;; registry stands K above its log; the retirement record holds the closed
;; stretch (<old> <end> <end + K>)
(define (adopt-ahead! st k)
  (raise-mark! (owned-of st) k)
  (let ((a (ask st 'adopt))) (list (reason-of a) (owned-of st))))
;; -> the same for damage: one record more on the store's own writer, and a byte
;; of it changed. The registry never counted that record, so its mark is not above
;; what the log still holds, and this adopt leaves no stretch
(define (adopt-damaged! st)
  (let ((w (owned-of st)))
    (log-append! st "fixture" (if (string=? w w0) '() (list e0)) '(put ((kind . section) (title . "lost"))) #f)
    (let* ((p (segment st w)) (b (file-bytes p)))
      (let loop ((i (- (bytevector-length b) 2)))
        (if (or (< i 0) (= 10 (bytevector-u8-ref b i)))
            (bytevector-u8-set! b (+ i 3) (if (= 48 (bytevector-u8-ref b (+ i 3))) 49 48))
            (loop (- i 1))))
      (write-bytes! p b))
    (let ((a (ask st 'adopt))) (list (reason-of a) (owned-of st)))))
(define (stretches-of st w) (clause1 'uncertain (file-datum (writer-path st w "retired.sexp"))))

;; ---- records BUILT HERE ------------------------------------------------------
;; one record at the end of the log of the writer ST owns -> its event
(define (log-put! st actor deps payload) (log-append! st actor deps payload #t))
;; COUNT? #f leaves the record in the log and uncounted by the registry
(define (log-append! st actor deps payload count?)
  (let* ((s (log-begin st (lambda args 'applied))) (v (session-view s)) (at (cons (view-writer v) (view-expect-seq v))))
    (let ((r (session-append! s (make-frame (view-revision v) (view-epoch v) (car at) (cdr at) actor deps payload))))
      (when count? (session-commit! s))
      (log-end! s)
      (unless (eq? 'committed (car r)) (assertion-violation 'completion-gate "the record was not written" r))
      at)))
;; THE REQUEST of the built rows: a plan of two sub-operations, or of three
(define two (list (list 0 'set b1 'title "planned 0") (list 1 'set b2 'title "planned 1")))
(define three (append two (list (list 2 'set b1 'note "planned 2"))))
;; the plan the builders below write and send; one section sets it to THREE
(define entries two)
(define (fp after) (request-fingerprint "test" 'commit '("cg") after))
(define (identity after) (cons (car after) "R1"))
(define (put-plan! st after)
  (log-put! st (list "test" (identity after) 'plan (fp after) #f after) (if (string=? w0 (owned-of st)) '() (list e0))
            (list 'plan "R1" (fp after) after entries)))
;; member I of the plan at PLAN, linked to PRED (the record before it)
(define (put-member! st after plan i pred)
  (let ((w (owned-of st)))
    (log-put! st (list "test" (identity after) i (fp after) plan after)
              (list-sort (lambda (a b) (string<? (car a) (car b)))
                         (remp (lambda (d) (string=? w (car d))) (list e0 pred)))
              (cdr (list-ref entries i)))))
;; an operator's determination about sub-operation SUB, written as a request of the
;; operator's own, which is what files it under the request it names
(define (put-resolution! st after sub verdict stretch)
  (log-put! st (let ((at (cons (owned-of st) 0))) (list "operator" (cons (car at) "RES") 'single (fp after) #f at)) '()
            (list 'resolve (identity after) (fp after) sub verdict stretch '(supersedes))))
(define (request after) (make-write-request "test" 'commit '("cg") "R1" after))
;; the request sent again at the store's write entry, as a commit sends it
(define (send st after . on-plan)
  (let ((a (apply with-store-write st (lambda (state view) (map cdr entries)) "test" (request after) #f #t #f on-plan)))
    (if (and (list? a) (= 1 (length a))) (car a) a)))
(define (verdict st after)
  (let ((r (open-and-reduce st)))
    (request-verdict st (request after) (reduce-applied-cut r) (length entries) (reduce-gates r) 'plan)))
;; the request's records in ST: ((<event> <sub>) ...), by sub
(define (records st after)
  (let ((rs (filter (lambda (r) (list? (cadr r))) (indexed-records st (identity after)))))
    (list-sort (lambda (a b) (string<? (format "~s" (cadr a)) (format "~s" (cadr b))))
               (map (lambda (r) (list (car r) (list-ref (cadr r) 2))) rs))))
;; -> (<answer> <the store's own writer's bytes unchanged>)
(define (quietly st after)
  (let* ((w (owned-of st)) (before (log-bytes st w)) (a (send st after)))
    (list a (equal? before (log-bytes st w)))))
(define (next st) (let* ((s (log-begin st (lambda args 'applied))) (v (session-view s)))
                    (log-end! s) (cons (view-writer v) (view-expect-seq v))))
(define (refusal anchor writing plan present)
  (list 'error 'cursor-unreachable (list 'after anchor) (list 'writing writing) (list 'plan plan) (list 'present present)))
(define (finished at) (list 'ok (list 'events (list at))))
;; an ok answer's events alone; any other answer whole
;; (a commit answers its items' answers inside one)
(define (brief a)
  (let ((items (and (pair? a) (list? a) (clause 'items (cdr a)))))
    (cond ((and (pair? items) (null? (cdr items))) (brief (car items)))
          ((and (pair? a) (eq? (car a) 'ok) (assq 'events (cdr a))) (list 'ok (assq 'events (cdr a))))
          (else a))))
;; an unknown's reason; any other answer whole
(define (why a) (if (and (pair? a) (eq? (car a) 'error) (eq? (cadr a) 'unknown)) (list 'unknown (caddr a)) a))

;; ---- CG-1 to CG-3, CG-6, CG-10: a commit killed after its plan -----------------
(define drafter "zzzzzzzz")
(define (draft! st id text)
  (checked "the draft" (rpc-dispatch st (list 'write id "-" "--writer" drafter) "test" #f #f (lambda () text) #f)))
(define (draft-version st id) (list-ref (cadr (ask st 'read id "--working-info" "--writer" drafter)) 4))
(define (position-text st) (let ((p (next st))) (string-append (car p) ":" (number->string (- (cdr p) 1)))))
;; a commit of IDS as the draft writer, killed at its N-TH append in an adopted
;; copy that holds one record of its own -> (<store> <writer> <after> <passes> <the commit's words>)
(define (killed-commit! n ids)
  (let ((st (copy! original)))
    (checked "insert" (ask st 'insert "--title" "own" "--text" "own record"))
    (for-each (lambda (id) (draft! st id (string-append "planned " id))) ids)
    (let* ((cursor (position-text st))
           (words (append (list "commit") ids (list "--req" "R1" "--cursor" cursor)
                          (apply append (map (lambda (id) (list "--working-version" (string-append id "=" (draft-version st id)))) ids))
                          (list "--writer" drafter)))
           (passes (car (crash-at n root home cli (append words (list "--actor" "test" "--store" st))))))
      (list st (owned-of st) (cons (owned-of st) 1) passes words))))
;; the commit verb ends each of its refusals with its usage; the rest is the store's answer
(define (commit-again st k)
  (let ((a (rpc-dispatch st (cons 'commit (cdr (list-ref k 4))) "test")))
    (if (and (list? a) (eq? (car a) 'error)) (remp (lambda (c) (and (pair? c) (eq? (car c) 'usage))) a) a)))
;; another adopted copy holding K's writer and its draft
(define (beside k)
  (let ((st (copy! original))) (lay! (car k) st (cadr k)) (lay! (car k) st drafter) st))
(define (draft-there? st id) (pair? (clause 'items (cdr (ask st 'drafts "--writer" drafter)))))
(define (mark-of w) (let ((e (find (lambda (e) (and (= 6 (length e)) (equal? (caddr e) w))) (file-datum (registry-path))))) (and e (cdddr e))))

(define ka (killed-commit! 2 (list b1)))
(define a-st (car ka))
(define a-plan (cons (cadr ka) 2))
(define b-st (beside ka))
(define b-next (next b-st))
(define b-before (list (log-bytes b-st (car b-next)) (log-bytes b-st (cadr ka)) (mark-of (car b-next))))
(define cg1-answer (caught (commit-again b-st ka)))
(want "CG-1 a commit killed after its plan, sent again in a store where the plan's writer is another copy's: refused, the plan and no member named, nothing written, the block as it was"
      (list (cadddr ka) cg1-answer
            (equal? b-before (list (log-bytes b-st (car b-next)) (log-bytes b-st (cadr ka)) (mark-of (car b-next))))
            (src-of b-st b1))
      (list 2 (refusal a-plan b-next a-plan '()) #t "first"))
(want "CG-10 and that refusal says nothing was written and retires no draft"
      (list (clause 'written (if (pair? cg1-answer) (cdr cg1-answer) '())) (draft-there? b-st b1)
            (map cadr (records b-st (caddr ka))))
      (list #f #t '(plan)))
(want "CG-2 CONTROL: the same commit sent again where it was killed completes, its member above the plan on the plan's writer"
      (list (brief (commit-again a-st ka)) (src-of a-st b1))
      (list (finished (cons (cadr ka) 3)) (string-append "planned " b1)))
(sh "cp " (writer-path a-st (cadr ka)) "/[0-9]*.sexp " (writer-path b-st (cadr ka)) "/")
(want "CG-3 the completed writer's log laid over the other store's copy: no damage, no conflict, the planned text, and the commit sent again there is a replay of that member"
      (list (verdict-of b-st) (clause 'items (cdr (ask b-st 'conflicts))) (src-of b-st b1) (commit-again b-st ka))
      (list 'ok '() (string-append "planned " b1) (list 'ok (list 'items (list 'ok '(replay #t) (list 'event (cons (cadr ka) 3)))))))

(define kc (killed-commit! 2 (list b1)))
(define c-st (copy! (car kc)))
(want "CG-6 CONTROL: a copy that took the plan's writer over, whose record of it is open at the top: unknown, the open stretch named, nothing written"
      (let* ((w (owned-of c-st)) (before (log-bytes c-st w)) (a (commit-again c-st kc)))
        (list (why a) (equal? before (log-bytes c-st w))))
      (list (list 'unknown (list 'range-overlaps (list (cadr kc) 2 #f))) #t))

;; ---- CG-8: one member written before the kill ----------------------------------
(define kd (killed-commit! 3 (list b1 b2)))
(define d-beside (beside kd))
(define d-next (next d-beside))
(want "CG-8 a commit of two killed after its first member, sent again beside another copy's writer: refused, the member named as the last record and as present"
      (list (cadddr kd) (commit-again d-beside kd))
      (list 3 (refusal (cons (cadr kd) 3) d-next (cons (cadr kd) 2) '(0))))
(want "CG-8c CONTROL: sent again at home it writes the second member"
      (brief (commit-again (car kd) kd)) (finished (cons (cadr kd) 4)))

;; ---- CG-5: this store's own chain ------------------------------------------------
(define e-st (store!))
(define e-w (owned-of e-st))
(define e-after (cons e-w 2))
(define (local-plan! st after w) (log-put! st (list "test" (identity after) 'plan (fp after) #f after) '() (list 'plan "R1" (fp after) after (own-entries w))))
(define (own-entries w) (list (list 0 'set (string-append w ".1") 'title "planned 0") (list 1 'set (string-append w ".2") 'title "planned 1")))
(define (send-own st after w)
  (with-store-write st (lambda (state view) (map cdr (own-entries w))) "test" (request after) #f #t))
(define e-plan (local-plan! e-st e-after e-w))
(define e-adopt (adopt-damaged! e-st))
(want "CG-5 CONTROL: the plan's writer retired by this store's own adopt, which left no stretch: the request completes on the successor"
      (list (car e-adopt) (stretches-of e-st e-w) (map brief (send-own e-st e-after e-w)))
      (list 'damage '() (list (finished (cons (cadr e-adopt) 1)) (finished (cons (cadr e-adopt) 2)))))

;; ---- CG-7: the cursor's writer leads here and the plan's does not -----------------
(define f-a (copy! original))
(define f-plan (put-plan! f-a e0))
(define (f-beside) (let ((st (copy! original))) (lay! f-a st (car f-plan)) st))
(define f-b (f-beside))
(define f-next (next f-b))
(want "CG-7 BUILT HERE: the cursor's writer retired here for this store's own and elsewhere for the plan's: refused, measured from the plan"
      (quietly f-b e0) (list (refusal f-plan f-next f-plan '()) #t))
(define f-c (f-beside))
(define f-c-own (owned-of f-c))
(checked "insert" (ask f-c 'insert "--title" "own" "--text" "own record"))
(define f-c-adopt (adopt-ahead! f-c 3))
(want "CG-7b CONTROL: the same with a stretch on a successor of the cursor's writer, which the plan's writer does not lead to: unknown, that stretch named"
      (list (car f-c-adopt) (quietly f-c e0))
      (list 'registry-ahead (list (list 'error 'unknown (list 'range-overlaps (list f-c-own 1 4))) #t)))

;; ---- CG-9, CG-9b: the plan and its first member on two live writers ----------------
;; G1 holds the plan on its own writer, G2 the plan's writer and member 0 on its own
(define g1 (copy! original))
(define g-after (cons (owned-of g1) 1))
(checked "insert" (ask g1 'insert "--title" "own" "--text" "own record"))
(define g-plan (put-plan! g1 g-after))
;; the plan's writer as it stands now, kept: a row below sends to G1
(define g-held (string-append root "/held"))
(sh "cp -R " (writer-path g1 (car g-plan)) " " g-held)
(define (with-member!)
  (let ((st (copy! original)))
    (sh "cp -R " g-held " " (writer-path st (car g-plan)))
    (list st (put-member! st g-after g-plan 0 g-plan))))
(define g2 (with-member!))
(define g-member (cadr g2))
(lay! (car g2) g1 (car g-member))
(define g-next (next g1))
(want "CG-9 BUILT HERE: the plan on this store's own writer and its first member on another copy's: refused, measured from the member"
      (quietly g1 g-after) (list (refusal g-member g-next g-plan '(0)) #t))
(want "CG-9b CONTROL: in the store that wrote the member the request completes above it"
      (brief (send (car g2) g-after)) (finished (cons (car g-member) (+ 1 (cdr g-member)))))

;; ---- CG-11: the range test looks along the chain the gate walks --------------------
;; B holds member 0, retired to C with a stretch a resolution clears
(define (exempted!)
  (let* ((m (with-member!)) (st (car m)) (b (cadr m)) (adopted (adopt-ahead! st 2)) (stretch (list (car b) (cdr b) (+ 2 (cdr b)))))
    (let ((r (put-resolution! st g-after 1 'not-executed stretch)))
      (list st b adopted stretch r))))
(define h (exempted!))
(define h-stretch (list (cadr (caddr h)) 1 4))
(define h-adopt (adopt-ahead! (car h) 3))
(want "CG-11 BUILT HERE: the member's writer retired twice, the first stretch cleared by a resolution and the second not: unknown, the second named, nothing written"
      (list (stretches-of (car h) (car (cadr h))) (stretches-of (car h) (cadr (caddr h))) (car h-adopt) (quietly (car h) g-after))
      (list (list (cadddr h)) (list h-stretch) 'registry-ahead
            (list (list 'error 'unknown (list 'range-overlaps h-stretch)) #t)))
(define hc (exempted!))
(want "CG-11c CONTROL: without the second adopt the cleared stretch does not stop the completion"
      (list (car (caddr hc)) (brief (send (car hc) g-after)))
      (list 'registry-ahead (finished (cons (car (list-ref hc 4)) 2))))

;; ---- CG-12: one lineage ------------------------------------------------------------
(define l-st (store!))
(define l-w (owned-of l-st))
(define l-after (cons l-w 2))
(define l-plan (local-plan! l-st l-after l-w))
(define l-1 (adopt-damaged! l-st))
(define l-member (log-put! l-st (list "test" (identity l-after) 0 (fp l-after) l-plan l-after) (list l-plan) (cdr (car (own-entries l-w)))))
(define l-2 (adopt-damaged! l-st))
(want "CG-12 CONTROL: one lineage, the plan and its member on two writers of it and a third live: the request completes on the third"
      (map car (list l-1 l-2)) '(damage damage))
;; before it is sent: the list the range test is handed is the cursor's
;; writer's successors, as for a request with no record
(want "CG-12 and the writers its range test looks along are the successors of the cursor's writer, no other and no repeat"
      (let ((own (car (store-successors l-st l-w))))
        (list own (record-successors l-st l-w own (store-evidence l-st (identity l-after)))))
      (let ((chain (list (cadr l-1) (cadr l-2)))) (list chain chain)))
(want "CG-12 and the completion's answer"
      (map brief (send-own l-st l-after l-w)) (list (finished (cons (cadr l-2) 1))))

;; ---- CG-13, CG-14: a retirement chain that cannot be read ----------------------------
;; In one store the member's writer B is retired to C and C to another, neither with
;; a stretch; WITH-B! runs while B is live. A SECOND store, whose writer is no
;; successor of either, holds the plan's writer, B and C as another copy's, and there
;; SPOIL! is done to C's retirement record. (In the store that made the two adopts a
;; record of its own generations that does not read refuses every write, before any
;; question about the request.) -> (<store> <member 0's event> <C> <with-b!'s value> <the adopts' reasons>)
(define (spoiled! with-b! spoil!)
  (let* ((m (with-member!)) (made-in (car m)) (b (cadr m)) (made (with-b! made-in b))
         (to-c (adopt-damaged! made-in)) (c (cadr to-c)) (to-d (adopt-damaged! made-in)) (st (copy! original)))
    (sh "cp -R " g-held " " (writer-path st (car g-plan)))
    (lay! made-in st (car b))
    (lay! made-in st c)
    (spoil! st (car b) c)
    (list st b c made (list (car to-c) (car to-d)))))
(define (malformed! st b c)
  (call-with-output-file (writer-path st c "retired.sexp") (lambda (o) (display "(((\n" o)) 'replace))
;; C's record naming B as its successor: each of the two reads, and the chain closes on itself
(define (circular! st b c)
  (let* ((p (writer-path st c "retired.sexp")) (d (file-datum p)))
    (call-with-output-file p
      (lambda (o) (write (map (lambda (x) (if (eq? (car x) 'successor) (list 'successor b) x)) d) o) (newline o)) 'replace)))
(define i1 (spoiled! (lambda (st b) (put-resolution! st g-after 1 'executed (list (car g-plan) 0 9))) malformed!))
(want "CG-13 CONTROL, BUILT HERE: the missing member determined to have run, the chain of the member's writer unreadable: the determination answers"
      (list (list-ref i1 4) (quietly (car i1) g-after))
      (list '(damage damage) (list (list 'error 'resolved-executed '(sub 1) (list 'event (cadddr i1))) #t)))
(define i2 (spoiled! (lambda (st b) (put-member! st g-after g-plan 1 b)) malformed!))
(want "CG-13b CONTROL: the plan whole and the same record unreadable: a replay"
      (quietly (car i2) g-after) (list (list 'ok '(replay #t) (list 'event (cadddr i2))) #t))
(define i3 (spoiled! (lambda (st b) #f) malformed!))
(want "CG-14m BUILT HERE: the member missing and a record of its writer's chain that does not parse: unknown, for such a record puts its writer's whole history in doubt"
      (quietly (car i3) g-after) (list (list 'error 'unknown (list 'range-overlaps (list (caddr i3) 0 #f))) #t))
(define i4 (spoiled! (lambda (st b) #f) circular!))
(want "CG-14 BUILT HERE: the chain closes on itself and no stretch touches: the verdict is complete, and the gate answers the chain it cannot read to its end"
      (list (car (caught (verdict (car i4) g-after))) (quietly (car i4) g-after))
      (list 'complete (list (list 'error 'unknown (list 'retirement-cycle (car (cadr i4)))) #t)))

;; the same with C's record parsing and lacking its prefix: the record cannot be used
;; for a successor, and its clause of stretches, which is empty, can be read
(define (prefixless! st b c)
  (let* ((p (writer-path st c "retired.sexp")) (d (file-datum p)))
    (call-with-output-file p (lambda (o) (write (remp (lambda (x) (eq? (car x) 'prefix)) d) o) (newline o)) 'replace)))
(define i5 (spoiled! (lambda (st b) #f) prefixless!))
(want "CG-14u BUILT HERE: a record of the chain that parses and lacks its prefix, no stretch touching: the verdict is complete, and the gate answers the record it cannot read"
      (list (car (caught (verdict (car i5) g-after))) (quietly (car i5) g-after))
      (list 'complete (list (list 'error 'unknown (list 'retirement-unreadable (caddr i5))) #t)))

;; ---- CG-23: a retirement record whose successor is no writer's name ------------------------
;; B's own record, whole and naming the number 42
;; F is given the successor the adopt wrote
(define (rename-successor! st b f)
  (let* ((p (writer-path st b "retired.sexp")) (d (file-datum p)))
    (call-with-output-file p
      (lambda (o) (write (map (lambda (x) (if (eq? (car x) 'successor) (list 'successor (f (cadr x))) x)) d) o) (newline o)) 'replace)))
(define (numbered! st b c) (rename-successor! st b (lambda (w) 42)))
(define i6 (spoiled! (lambda (st b) (put-member! st g-after g-plan 1 b)) numbered!))
(define i7 (spoiled! (lambda (st b) (put-resolution! st g-after 1 'executed (list (car g-plan) 0 9))) numbered!))
(define i8 (spoiled! (lambda (st b) #f) numbered!))
(want "CG-23 BUILT HERE: the member's writer's record names a number as its successor: a whole plan is a replay and a determination answers, as with any chain"
      (list (quietly (car i6) g-after) (quietly (car i7) g-after))
      (list (list (list 'ok '(replay #t) (list 'event (cadddr i6))) #t)
            (list (list 'error 'resolved-executed '(sub 1) (list 'event (cadddr i7))) #t)))
(want "CG-23g and a member missing: the gate answers that the record cannot be read"
      (quietly (car i8) g-after)
      (list (list 'error 'unknown (list 'retirement-unreadable (car (cadr i8)))) #t))

;; ---- CG-24: the same with a string that is no writer's name ---------------------------------
;; one no file system takes as a name; one that names no writer; and the path of the
;; true successor's directory, which opens that writer's record under another name
(define (overlong! st b c) (rename-successor! st b (lambda (w) (make-string 65536 #\a))))
(define (misnamed! st b c) (rename-successor! st b (lambda (w) "zz")))
(define i9 (spoiled! (lambda (st b) (put-member! st g-after g-plan 1 b)) overlong!))
(define i10 (spoiled! (lambda (st b) (put-resolution! st g-after 1 'executed (list (car g-plan) 0 9))) overlong!))
(want "CG-24 BUILT HERE: the member's writer's record names a string of 65536 characters as its successor: a whole plan is a replay and a determination answers"
      (list (quietly (car i9) g-after) (quietly (car i10) g-after))
      (list (list (list 'ok '(replay #t) (list 'event (cadddr i9))) #t)
            (list (list 'error 'resolved-executed '(sub 1) (list 'event (cadddr i10))) #t)))
(define i11 (spoiled! (lambda (st b) #f) overlong!))
(define i12 (spoiled! (lambda (st b) #f) misnamed!))
(want "CG-24g and a member missing, for that string and for one that could be a file's name: the gate answers that the record cannot be read"
      (list (quietly (car i11) g-after) (quietly (car i12) g-after))
      (map (lambda (i) (list (list 'error 'unknown (list 'retirement-unreadable (car (cadr i)))) #t)) (list i11 i12)))
;; the member's writer B retired here to X, and X to the live writer with a stretch
;; -> (<store> <B> <X> <the adopts' reasons>); F #f leaves B's record as the adopt wrote it
(define (stretch-past! f)
  (let* ((m (with-member!)) (st (car m)) (b (car (cadr m))) (to-x (adopt-damaged! st)))
    (checked "insert" (ask st 'insert "--title" "x" "--text" "x"))
    (let ((to-z (adopt-ahead! st 3)))
      (when f (rename-successor! st b f))
      (list st b (cadr to-x) (list (car to-x) (car to-z))))))
(define i13 (stretch-past! #f))
(define i14 (stretch-past! (lambda (w) (string-append "../writers/" w))))
(want "CG-24s BUILT HERE: a stretch on the successor of the last record's writer, named there as adopt names it and as a path to it: the stretch is answered, then the record; nothing written"
      (map (lambda (i) (list (cadddr i) (stretches-of (car i) (caddr i)) (quietly (car i) g-after))) (list i13 i14))
      (let ((built (lambda (i answer) (list '(damage registry-ahead) (list (list (caddr i) 1 4)) (list (list 'error 'unknown answer) #t)))))
        (list (built i13 (list 'range-overlaps (list (caddr i13) 1 4)))
              (built i14 (list 'retirement-unreadable (cadr i14))))))

;; ---- CG-15: a caller that hands no on-plan ---------------------------------------------
;; an import killed after its plan -> (<store> <writer> <passes> <the import's words>)
(define (killed-import! name text . flags)
  (let* ((st (copy! original)) (dir (string-append root "/" name "-src")))
    (checked "insert" (ask st 'insert "--title" "own" "--text" "own record"))
    (sh "mkdir -p " dir)
    (call-with-output-file (string-append dir "/x.sc") (lambda (o) (display text o)))
    (let* ((words (append (list "import-code" dir) flags (list "--req" "R1" "--cursor" (position-text st))))
           (passes (car (crash-at 2 root home cli (append words (list "--actor" "test" "--store" st))))))
      (list st (owned-of st) passes words))))
(define (import-again st k) (rpc-dispatch st (cons 'import-code (cdr (cadddr k))) "test"))
(define (import-beside k) (let ((st (copy! original))) (lay! (car k) st (cadr k)) st))
(define (import-row k)
  (let* ((st (import-beside k)) (w (owned-of st)) (at (next st)) (before (log-bytes st w)) (a (import-again st k)))
    (list (caddr k) a (equal? before (log-bytes st w))
          (let ((home-answer (import-again (car k) k)))
            (list (car home-answer) (pair? (clause1 'items (cdr home-answer)))))
          at)))
(define (import-wanted k row)
  (let ((at (list-ref row 4)))
    (list 2 (refusal (cons (cadr k) 2) at (cons (cadr k) 2) '()) #t (list 'ok #t) at)))
(define j1 (killed-import! "code" "(define x 1)\n(define y 2)\n"))
(define j1-row (caught (import-row j1)))
(want "CG-15 a code import killed after its plan, sent again beside another copy's writer: refused as a commit is, nothing written; sent again at home it completes"
      j1-row (import-wanted j1 j1-row))
(define j2 (killed-import! "datum" "(library (x)\n  (export a)\n  (import (rnrs))\n  (define a 1))\n" "--datum"))
(define j2-row (caught (import-row j2)))
(want "CG-15d and a datum import"
      j2-row (import-wanted j2 j2-row))

;; ---- CG-10b: on-plan -------------------------------------------------------------------
(define calls '())
(define (record-call! events) (set! calls (cons events calls)))
(define k1 (copy! original))
(define k-after (cons (owned-of k1) 1))
(checked "insert" (ask k1 'insert "--title" "own" "--text" "own record"))
(define k-plan (put-plan! k1 k-after))
(define k2 (copy! original))
(lay! k1 k2 (car k-plan))
(want "CG-10b the caller's on-plan is not called for a refusal, and is called once, with the plan's event, for a completion"
      (let* ((refused (send k2 k-after record-call!)) (then calls) (done (send k1 k-after record-call!)))
        (list (cadr refused) then (caar done) calls))
      (list 'cursor-unreachable '() 'ok (list (list k-plan))))

;; ---- CG-16 to CG-19: a plan of three whose records stand on three writers ---------------
;; A holds the plan, B member 0, C member 1, the last; the request is sent in C's store
(set! entries three)
(define m1 (copy! original))
(define m-after (cons (owned-of m1) 1))
(checked "insert" (ask m1 'insert "--title" "own" "--text" "own record"))
(define m-plan (put-plan! m1 m-after))
;; B's writer retired to X without a stretch, and X retired in its turn: with a
;; stretch when STRETCH?, else without; CYCLE? X's record then names B
;; -> (<store> <member 0> <member 1> <X> <X's stretches> <the adopts' reasons>)
(define (spread! stretch? cycle?)
  (let* ((b-store (copy! original)) (c-store (copy! original)))
    (lay! m1 b-store (car m-plan))
    (lay! m1 c-store (car m-plan))
    (let* ((b (put-member! b-store m-after m-plan 0 m-plan)) (to-x (adopt-damaged! b-store)) (x (cadr to-x)))
      (checked "insert" (ask b-store 'insert "--title" "x" "--text" "x"))
      (let ((to-z (if stretch? (adopt-ahead! b-store 3) (adopt-damaged! b-store))))
        (lay! b-store c-store (car b))
        (lay! b-store c-store x)
        (when cycle? (circular! c-store (car b) x))
        (let ((c (put-member! c-store m-after m-plan 1 b)))
          (list c-store b c x (stretches-of c-store x) (list (car to-x) (car to-z))))))))
(define (spread-row! stretch? cycle?)
  (let* ((x (spread! stretch? cycle?)) (w (car (caddr x))) (before (log-bytes (car x) w)) (a (send (car x) m-after)))
    (list (list-ref x 5) (list-ref x 4) (brief a) (equal? before (log-bytes (car x) w)) (list-ref x 3) (caddr x))))
(define (overlap-wanted row)
  (let ((x (list-ref row 4)))
    (list '(damage registry-ahead) (list (list x 1 4)) (list 'error 'unknown (list 'range-overlaps (list x 1 4))) #t x (list-ref row 5))))
(define n1 (caught (spread-row! #t #f)))
(want "CG-16 BUILT HERE: a stretch on a successor of the first member's writer, which neither the plan's writer nor the last member's leads to: unknown, that stretch named"
      n1 (overlap-wanted n1))
(define n2 (caught (spread-row! #t #t)))
(want "CG-18 BUILT HERE: the same where that chain then closes on itself: what was read of it before that is still looked along"
      n2 (overlap-wanted n2))
(define n3 (caught (spread-row! #f #t)))
(want "CG-19 CONTROL: the chain closes on itself and holds no stretch, and the last member's chain is whole: the request completes"
      n3 (list '(damage damage) '() (finished (cons (car (list-ref n3 5)) 2)) #f (list-ref n3 4) (list-ref n3 5)))
(set! entries two)

;; ---- CG-22: a chain that closes on itself, a record of the request on each of two writers of it ----
;; The plan of four on A, member 0 on B, 1 on C, 2 on D, where the request is sent.
;; B is retired to C with a stretch, and C's record names B. The walk from B gives C and
;; the walk from C gives B, so the list is whole only when both are walked.
(set! entries (append three (list (list 3 'set b2 'note "planned 3"))))
(define m4 (copy! original))
(define m4-after (cons (owned-of m4) 1))
(checked "insert" (ask m4 'insert "--title" "own" "--text" "own record"))
(define m4-plan (put-plan! m4 m4-after))
;; -> (<store> <member 0> <member 1> <B's stretches> <the request's evidence>)
(define (closed-chain!)
  (let ((b-store (copy! original)) (d-store (copy! original)))
    (lay! m4 b-store (car m4-plan))
    (lay! m4 d-store (car m4-plan))
    (let* ((b (put-member! b-store m4-after m4-plan 0 m4-plan)) (to-c (adopt-ahead! b-store 3))
           (c (put-member! b-store m4-after m4-plan 1 b)) (to-e (adopt-damaged! b-store)))
      (lay! b-store d-store (car b))
      (lay! b-store d-store (car c))
      (circular! d-store (car b) (car c))
      (put-member! d-store m4-after m4-plan 2 c)
      (list d-store b c (stretches-of d-store (car b)) (store-evidence d-store (identity m4-after))))))
;; the store built again until its evidence holds B's record before C's: writers' names, and
;; so that order, are the store's own to give
(define (b-first? x)
  (let ((ws (map (lambda (e) (car (car e))) (list-ref x 4))))
    (> (length (member (car (cadr x)) ws)) (length (member (car (caddr x)) ws)))))
(define (closed-chain-b-first!)
  (let loop ((k 0))
    (let ((x (closed-chain!)))
      (cond ((b-first? x) x)
            ((= k 40) (assertion-violation 'completion-gate "no store with the order the row needs"))
            (else (loop (+ k 1)))))))
(define v1 (closed-chain-b-first!))
(want "CG-22 BUILT HERE: a chain closing on itself that holds two records of the request: each walked, whichever the evidence holds first"
      (map (lambda (es) (list-sort string<? (record-successors (car v1) (car m4-after) '() es)))
           (list (list-ref v1 4) (reverse (list-ref v1 4))))
      (let ((both (list-sort string<? (list (car (cadr v1)) (car (caddr v1)))))) (list both both)))
(want "CG-22s and the request sent there: unknown, the stretch on the first of them named, nothing written"
      (list (list-ref v1 3) (quietly (car v1) m4-after))
      (let ((stretch (list (car (cadr v1)) 1 4)))
        (list (list stretch) (list (list 'error 'unknown (list 'range-overlaps stretch)) #t))))
(set! entries two)

;; ---- CG-17: a determination's writer is not a record's ------------------------------------
(define o1 (copy! original))
(define o-op (owned-of o1))
(define o-res (put-resolution! o1 g-after 1 'not-executed (list (car g-plan) 50 60)))
(define o-to-y (adopt-damaged! o1))
(checked "insert" (ask o1 'insert "--title" "y" "--text" "y"))
(define o-to-z (adopt-ahead! o1 3))
(define o2 (with-member!))
(lay! o1 (car o2) o-op)
(lay! o1 (car o2) (cadr o-to-y))
(want "CG-17 CONTROL, BUILT HERE: a stretch on a successor of the writer that holds a determination about the request, and no record of it: the request completes"
      (list (car o-to-y) (car o-to-z) (stretches-of (car o2) (cadr o-to-y))
            (map car (filter (lambda (r) (equal? (car r) o-res)) (indexed-records (car o2) (identity g-after))))
            (brief (send (car o2) g-after)))
      (list 'damage 'registry-ahead (list (list (cadr o-to-y) 1 4)) (list o-res) (finished (cons (car (cadr o2)) 2))))

;; ---- CG-20: a session with no view ---------------------------------------------------------
(define q-st (store!))
(define q-w (owned-of q-st))
(define q-after (cons q-w 2))
(define q-plan (local-plan! q-st q-after q-w))
(define q-held (log-put! q-st "fixture" '(("nosuch00" . 1)) '(put ((kind . section) (title . "waits")))))
(want "CG-20 CONTROL: the store's last record waits for a writer it does not hold, so the session has no position to write: the verdict is complete and the answer is the write's own, no-view"
      (list (car (verdict q-st q-after)) (map (lambda (a) (list (car a) (cadr a))) (send-own q-st q-after q-w)))
      (list 'complete '((error no-view))))

;; ---- CG-21: a plan published under a writer no store owns ------------------------------------
;; the way records of elsewhere reach a store: a whole segment published under its writer's name
(define r-st (copy! original))
(define r-after (cons (owned-of r-st) 1))
(checked "insert" (ask r-st 'insert "--title" "own" "--text" "own record"))
(define r-plan (cons "nostore0" 1))
(define r-frame
  (encode-record 1 1789000000005 (list "test" (identity r-after) 'plan (fp r-after) #f r-after) (list e0)
                 (storable-encode (list 'plan "R1" (fp r-after) r-after two))))
(define r-published (car (log-publish! r-st (car r-plan) 1 r-frame (segment-sha r-frame))))
(define r-next (next r-st))
(want "CG-21 a plan published under a writer no store owns, its cursor on this store's own writer: refused, the plan named, nothing written"
      (list r-published (quietly r-st r-after))
      (list 'published (list (refusal r-plan r-next r-plan '()) #t)))

(sh "rm -rf " root)
(printf "\n~a failures\nrows: ~a\ncompletion-gate complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
