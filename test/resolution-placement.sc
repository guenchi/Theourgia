;; Copyright 2026 guenchi
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;; WHAT A RESOLUTION THE STORE CANNOT COUNT MAY DO TO A REQUEST'S ANSWER:
;; hold it at unknown, and nothing else.
;;
;; A resolution about a request is ELIGIBLE when it is delivered, and a STRAY
;; otherwise: a sync candidate in incoming/, a frame in damaged/, in a segment
;; its manifest does not list, at or above its writer's fork, one the index
;; kept and its file has lost, or one past the delivered cut. Any of the strays
;; may turn out to count, so the decision is asked for every subset of them
;; (request.sc, request-decision), and an answer some subset would have changed
;; is (unknown (resolution-not-counted (<placement> <event>) ...)).
;;
;; THE STORE ROWS, RP-0 to RP-6, RP-24 and RP-25, build a store by hand: writer W
;; (local) holds five records and an uncertain.sexp naming the closed stretch
;; (W 2 5); the request R ("R", its cursor (W . 3)) has no evidence of its own.
;; THE RESOLUTION lives on a second writer W2, a mirror (its published.sexp
;; lists its segment), at sequence 3, written by an operator's request actor:
;; (resolve (W . "R") "fp" all not-executed (W 0 10) (supersedes)). There is no
;; verb that writes a resolution, so its frame is encoded by encode-record,
;; checksum and all. A fork on W2 opens a stretch on W2 only, which R's range
;; does not touch; that is why the resolution is not on W.
;;
;; EVERY OTHER ROW hands request-decision, or batch-state, evidence built here.
(import (chezscheme) (theourgia log) (theourgia wire)
        (only (theourgia digest) sha256 bytevector->hex)
        (only (theourgia store) open-and-reduce make-write-request request-verdict)
        (only (theourgia reduce) reduce-applied-cut reduce-gates)
        (only (theourgia request) make-evidence request-decision batch-state)
        (only (theourgia evidence-index) index-forget-memory! indexed-records))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")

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
                   "/resolution-placement-" (number->string (get-process-id)))))
(system (string-append "rm -rf '" root "' && mkdir -p '" root "'"))
(putenv "THEOURGIA_HOME" (string-append root "/home"))

(define W "wwww1111")
(define W2 "mmmm2222")
(define (put! path bv)
  (call-with-port (open-file-output-port path (file-options no-fail)) (lambda (p) (put-bytevector p bv))))
(define (cat . bs)
  (let* ((n (apply + (map bytevector-length bs))) (o (make-bytevector n)))
    (let loop ((bs bs) (i 0))
      (if (null? bs) o
          (begin (bytevector-copy! (car bs) 0 o i (bytevector-length (car bs)))
                 (loop (cdr bs) (+ i (bytevector-length (car bs)))))))))
(define (put-record seq title)
  (encode-record seq (+ 1757300000000 seq) "agent:claude" '()
                 (storable-encode (list 'put (list (cons 'kind 'section) (cons 'title title))))))
(define resolution (list 'resolve (cons W "R") "fp" 'all 'not-executed (list W 0 10) '(supersedes)))
(define operator (list "operator" (cons W2 "OP1") 'single "fp-op" #f (cons W2 2)))
(define resolution-frame
  (encode-record 3 (+ 1757300000000 3) operator '() (storable-encode resolution)))
(define without (cat (put-record 1 "m1") (put-record 2 "m2")))
(define with (cat without resolution-frame))
(define (writer-dir st w) (string-append st "/writers/" w))
;; W2's segment and its manifest, with the resolution or without it
(define (mirror! st segment last)
  (put! (string-append (writer-dir st W2) "/" (segment-file-name 1)) segment)
  (put! (string-append (writer-dir st W2) "/published.sexp")
        (string->utf8 (format "((1 ~s 1 ~a))\n" (bytevector->hex (sha256 segment)) last))))
;; -> a fresh store NAME, W2 holding the resolution in its segment when WITH-RES?
(define (build! name with-res?)
  (let ((st (string-append root "/" name)))
    (system (string-append "mkdir -p '" (writer-dir st W) "' '" (writer-dir st W2) "' '" st "/snap'"))
    (put! (string-append st "/meta.sexp") (string->utf8 "((format 1) (store-id \"t\"))\n"))
    (put! (string-append st "/lock") (make-bytevector 0))
    (put! (string-append (writer-dir st W) "/owner.sexp") (string->utf8 "((machine \"m\"))\n"))
    (let ((n (instance-install! st))) (owner-install! st W n))
    (put! (string-append (writer-dir st W) "/" (segment-file-name 1))
          (apply cat (map (lambda (k) (put-record k (format "w~a" k))) '(1 2 3 4 5))))
    (put! (string-append (writer-dir st W) "/uncertain.sexp") (string->utf8 (format "((~s 2 5))\n" W)))
    (if with-res? (mirror! st with 3) (mirror! st without 2))
    st))
(define request (make-write-request "test" 'insert (list "--title" "x") "R" (cons W 3)))
;; -> the verdict for R on ST, the index forgotten; CUT and GATES the store's
;; own unless given
(define (verdict st . given)
  (index-forget-memory!)
  (let* ((state (and (null? given) (open-and-reduce st)))
         (cut (if (pair? given) (car given) (reduce-applied-cut state)))
         (gates (if (pair? given) (cadr given) (reduce-gates state))))
    (request-verdict st request cut #f gates)))
;; WHERE THE INDEX FILED THE RESOLUTION, printed beside each row's answer so
;; the row shows it reached the placement it names
(define (placements st)
  (index-forget-memory!)
  (map (lambda (r) (list (car r) (list-ref r 4))) (indexed-records st (cons W "R"))))

;; ---- the controls ----------------------------------------------------------------
(define (not-counted . pairs) (list 'unknown (cons 'resolution-not-counted pairs)))
;; the countable records' own reason, with the pairs beside it
(define (beside reason . pairs) (list 'unknown reason (cons 'resolution-not-counted pairs)))

(define rp0 (verdict (build! "rp0" #f)))
(want "RP-0 CONTROL: no resolution: unknown, range-overlaps (W 2 5)"
      rp0 (list 'unknown (list 'range-overlaps (list W 2 5))))
(define rp1 (verdict (build! "rp1" #t)))
(want "RP-1 CONTROL: the resolution in valid history and delivered: execute"
      (list rp1 (placements (string-append root "/rp1")))
      (list '(execute) (list (list (cons W2 3) 'valid-history))))

;; ---- where the store cannot vouch for it -------------------------------------------
;; each row asserts where the index filed the resolution beside the verdict
(define (placed st v) (list v (map cadr (placements st))))
;; RP-2: W2's segment without it; its frame kept as a sync candidate in
;; incoming/, <segment>.<sha>.seg with its .ok marker (log.sc keep-incoming!)
(want "RP-2 the resolution's frame only in incoming/ (a sync candidate): unknown, the stray named"
      (let* ((st (build! "rp2" #f))
             (dir (string-append (writer-dir st W2) "/incoming"))
             (name (string-append (segment-file-name 2) "." (bytevector->hex (sha256 resolution-frame)))))
        (system (string-append "mkdir -p '" dir "'"))
        (put! (string-append dir "/" name ".seg") resolution-frame)
        (put! (string-append dir "/" name ".ok") (make-bytevector 0))
        (placed st (verdict st)))
      (list (not-counted (list 'incoming (cons W2 3))) '(incoming)))
;; RP-3: in W2's segment, and W2's fork at its sequence
(want "RP-3 the resolution's frame at its writer's fork: unknown, the stray named"
      (let ((st (build! "rp3" #t)))
        (put! (string-append (writer-dir st W2) "/quarantine.sexp") (string->utf8 "((format 1) (fork 3))\n"))
        (placed st (verdict st)))
      (list (not-counted (list 'quarantined (cons W2 3))) '(quarantined)))
;; RP-4: the cut and gates taken while W2 did not yet hold it; then its frame
;; written into W2's segment (and its manifest); the verdict asked with that cut
(want "RP-4 the resolution in valid history, not delivered (the cut stops at W2's 2): unknown, the stray named"
      (let* ((st (build! "rp4" #f)) (state (open-and-reduce st))
             (cut (reduce-applied-cut state)) (gates (reduce-gates state)))
        (mirror! st with 3)
        (cons (assoc W2 cut) (placed st (verdict st cut gates))))
      (list (cons W2 2) (not-counted (list 'undelivered (cons W2 3))) '(valid-history)))
;; RP-5: W2's segment without it; its frame in damaged/
(want "RP-5 the resolution's frame in damaged/: unknown, the stray named"
      (let* ((st (build! "rp5" #f)) (dir (string-append (writer-dir st W2) "/damaged")))
        (system (string-append "mkdir -p '" dir "'"))
        (put! (string-append dir "/broken") resolution-frame)
        (placed st (verdict st)))
      (list (not-counted (list 'damaged (cons W2 3))) '(damaged)))
;; RP-6: delivered, and marked superseded: resolution-evidence leaves it out
(want "RP-6 CONTROL of the existing filter: delivered and marked superseded: unknown, range-overlaps"
      (let* ((st (build! "rp6" #t)) (state (open-and-reduce st)))
        (verdict st (reduce-applied-cut state) (cons (cons (cons W2 3) 'superseded) (reduce-gates state))))
      (list 'unknown (list 'range-overlaps (list W 2 5))))
;; RP-24: in a second segment of W2, which its manifest does not list
(want "RP-24 the resolution's frame in a segment its manifest does not list: unknown, the stray named"
      (let ((st (build! "rp24" #f)))
        (put! (string-append (writer-dir st W2) "/" (segment-file-name 2)) resolution-frame)
        (placed st (verdict st)))
      (list (not-counted (list 'unlisted (cons W2 3))) '(unlisted)))
;; RP-25: indexed while W2's segment held it, and the segment then without it.
;; The index is NOT forgotten in between: what it has seen it keeps.
(want "RP-25 the resolution's frame indexed and its file gone: unknown, the stray named"
      (let* ((st (build! "rp25" #t)) (seen (map cadr (placements st))))
        (mirror! st without 2)
        (let* ((state (open-and-reduce st))
               (v (request-verdict st request (reduce-applied-cut state) #f (reduce-gates state))))
          (list seen v (map (lambda (r) (list-ref r 4)) (indexed-records st (cons W "R"))))))
      (list '(valid-history) (not-counted (list 'index-evidence-missing (cons W2 3))) '(index-evidence-missing)))

;; ---- evidence built here -----------------------------------------------------------
;; The request (W . "R"), its cursor (W . 3). Its own records stand on W. The
;; operators' stand on two other writers, A before B in the order of their text.
(define who "agent")
(define fp "fp-r")
(define after (cons W 3))
(define id (cons W "R"))
(define A "aaaa3333")
(define B "bbbb4444")
(define stretch (list W 10 20))
;; EV: placement is a symbol; `undelivered` is valid history past the cut, and
;; `valid-history` is delivered history
(define (ev at actor deps payload place . marks)
  (make-evidence at actor deps payload (if (eq? place 'undelivered) 'valid-history place)
                 (eq? place 'valid-history) marks))
;; a resolution about TARGET for SUB; SUPS the events it supersedes
(define (says target sub verdict interval . sups)
  (list 'resolve target "fp-x" sub verdict interval (cons 'supersedes sups)))
(define (op-actor at) (list "operator" (cons (car at) (format "OP~a" (cdr at))) 'single "fp-op" #f (cons (car at) (- (cdr at) 1))))
;; an operator's determination about the request, at AT, found at PLACE
(define (det at place sub verdict interval . sups)
  (ev at (op-actor at) '() (apply says id sub verdict interval sups) place))
(define (no at place . sups) (apply det at place 'all 'not-executed stretch sups))
(define (yes at place . sups) (apply det at place 'all 'executed stretch sups))
;; a record the request wrote
(define (own seq sub plan payload place)
  (ev (cons W seq) (list who id sub fp plan after) '() payload place))
(define plan-at (cons W 4))
(define two '((0 set "b" "t" "x") (1 set "c" "t" "y")))
(define plan-record (own 4 'plan #f (list 'plan "R" fp after two) 'valid-history))
(define member-0 (own 5 0 plan-at '(set "b" "t" "x") 'valid-history))
(define planned (list plan-record member-0))
(define to-complete (list 'complete '(0) plan-at two #f (list plan-at (cons W 5))))
(define single-record (own 4 'single #f '(set "b" "t" "x") 'valid-history))

(define (decide evidence . intervals) (request-decision id fp who after evidence intervals #f '()))
;; the answer for the evidence as built and for the same reversed
(define (both-ways evidence . intervals)
  (list (apply decide evidence intervals) (apply decide (reverse evidence) intervals)))
(define (twice x) (list x x))
(define (at w n) (cons w n))
;; N strays at A 7, 8, ...: each `not-executed` for all, naming every one below
;; it. In every subset the highest stands and reaches the rest.
(define (chain n)
  (let loop ((k 0) (below '()) (out '()))
    (if (= k n) (reverse out)
        (let ((e (at A (+ 7 k))))
          (loop (+ k 1) (cons e below) (cons (apply no e 'incoming below) out))))))
(define (strays-at n place) (map (lambda (k) (list place (at A (+ 7 k)))) (iota n)))

;; ---- one stray --------------------------------------------------------------------------
(want "RP-7 a delivered executed beside a stray not-executed: unknown, the stray named"
      (decide (list (yes (at A 7) 'valid-history) (no (at A 8) 'incoming)))
      (not-counted (list 'incoming (at A 8))))
(want "RP-7b CONTROL: the stray names the delivered one and is fenced in every subset: resolved-executed"
      (decide (list (yes (at A 7) 'valid-history) (no (at A 8) 'incoming (at A 7))))
      (list 'resolved-executed (at A 7)))
(for-each
  (lambda (place)
    (want (format "RP-8 a stray executed alone, ~a: unknown, the stray named" place)
          (decide (list (yes (at A 7) place)))
          (not-counted (list place (at A 7)))))
  '(incoming damaged unlisted quarantined index-evidence-missing undelivered))
(want "RP-9 a delivered not-executed that clears the stretch and names a stray executed: unknown, the stray named"
      (decide (list (yes (at A 7) 'incoming) (no (at A 8) 'valid-history (at A 7))) stretch)
      (not-counted (list 'incoming (at A 7))))
(want "RP-10 a stray executed beside an unrelated delivered not-executed that clears the stretch: unknown, the stray named"
      (decide (list (yes (at A 7) 'incoming) (no (at A 8) 'valid-history)) stretch)
      (not-counted (list 'incoming (at A 7))))
(want "RP-10b the same, the delivered one not reaching over the stretch: the countable records' reason, the stray beside it"
      (decide (list (yes (at A 7) 'incoming) (det (at A 8) 'valid-history 'all 'not-executed (list W 10 12))) stretch)
      (beside (list 'range-overlaps stretch) (list 'incoming (at A 7))))
(want "RP-11 a delivered not-executed that clears the stretch beside an unrelated stray one: unknown, the stray named"
      (decide (list (no (at A 7) 'valid-history) (no (at A 8) 'incoming)) stretch)
      (not-counted (list 'incoming (at A 8))))
(want "RP-12 a stray not-executed over part of the stretch superseding the delivered one over all of it: unknown, the stray named"
      (decide (list (no (at A 7) 'valid-history) (det (at A 8) 'incoming 'all 'not-executed (list W 10 12) (at A 7))) stretch)
      (not-counted (list 'incoming (at A 8))))
(want "RP-14 CONTROL: a delivered executed superseding a stray executed: resolved-executed, the delivered one named"
      (decide (list (yes (at A 7) 'incoming) (yes (at A 8) 'valid-history (at A 7))))
      (list 'resolved-executed (at A 8)))
(want "RP-15 CONTROL: a stray not-executed and no stretch: every subset answers execute, and so does this"
      (decide (list (no (at A 7) 'incoming))) '(execute))
(want "RP-16 a delivered not-executed that does not reach over the stretch beside an unrelated stray one: the countable records' reason, the stray beside it"
      (decide (list (det (at A 7) 'valid-history 'all 'not-executed (list W 10 12)) (no (at A 8) 'incoming)) stretch)
      (beside (list 'range-overlaps stretch) (list 'incoming (at A 8))))
(want "RP-17 a plan's missing member under a stretch a stray not-executed for it clears: unknown, the stray named"
      (decide (append planned (list (det (at A 7) 'incoming 1 'not-executed stretch))) stretch)
      (not-counted (list 'incoming (at A 7))))
(want "RP-18 a plan's missing member and a stray executed for it: unknown, the stray named"
      (decide (append planned (list (det (at A 7) 'incoming 1 'executed stretch))))
      (not-counted (list 'incoming (at A 7))))
(want "RP-20 a stray executed beside the request's own applied record: unknown, the stray named"
      (decide (list single-record (yes (at A 7) 'incoming)))
      (not-counted (list 'incoming (at A 7))))
(want "RP-21 a stray executed superseding a delivered one: the two name different events: unknown, the stray named"
      (decide (list (yes (at A 7) 'valid-history) (yes (at A 8) 'incoming (at A 7))))
      (not-counted (list 'incoming (at A 8))))
(want "RP-27 CONTROL: a marked stray is in no subset: execute"
      (decide (list (ev (at A 7) (op-actor (at A 7)) '() (says id 'all 'executed stretch) 'incoming 'superseded)))
      '(execute))
(want "RP-28 every subset unknown, for different reasons: the countable records' reason, the stray beside it"
      (decide (list (no (at A 7) 'valid-history) (no (at A 8) 'valid-history)
                    (det (at A 9) 'incoming 'all 'not-executed (list W 10 12) (at A 7) (at A 8)))
              stretch)
      (beside (list 'resolve-incomparable (at A 7) (at A 8)) (list 'incoming (at A 9))))
;; the request's size is read from its own records alone
(want "RP-29 a stray whose actor says it is a plan: unknown, the stray named"
      (decide (list (ev (at A 7) (list "operator" (cons A "OP7") 'plan "fp-op" #f (at A 6)) '()
                        (says id 'all 'executed stretch) 'incoming)))
      (not-counted (list 'incoming (at A 7))))
(want "RP-39 a stray not-executed that clears the stretch and names a stray executed for a sub-operation nothing asks about: unknown, the first alone named"
      (decide (list (det (at A 7) 'incoming 0 'executed stretch) (no (at A 8) 'damaged (at A 7))) stretch)
      (not-counted (list 'damaged (at A 8))))

;; ---- a copy is not a second record -----------------------------------------------------
(want "RP-13 a delivered executed and a stray copy of it, in either order: resolved-executed"
      (both-ways (list (yes (at A 7) 'valid-history) (yes (at A 7) 'damaged)))
      (twice (list 'resolved-executed (at A 7))))
;; two copies that are both strays are one, named at the placement whose name is
;; first in the order of its text
(want "RP-22 two stray copies of one executed, in either order: one stray"
      (both-ways (list (yes (at A 7) 'incoming) (yes (at A 7) 'damaged)))
      (twice (not-counted (list 'damaged (at A 7)))))
;; and two strays of one event that are no copies of each other are two, named in
;; the order of their placements' names
(want "RP-22b two strays with a delivered executed's event, each with an interval of its own, in either order: unknown, both named"
      (let* ((x (at A 7))
             (other (lambda (high place) (ev x (op-actor x) '() (says id 'all 'executed (list W 10 high)) place))))
        (both-ways (list (yes x 'valid-history) (other 21 'incoming) (other 22 'damaged))))
      (twice (not-counted (list 'damaged (at A 7)) (list 'incoming (at A 7)))))
(let ((x (at A 7)))
  (for-each
    (lambda (row)
      (want (format "RP-26 a stray with a delivered executed's event and another ~a is no copy: unknown, the stray named" (car row))
            (decide (list (yes x 'valid-history) (cadr row)))
            (not-counted (list 'damaged x))))
    (list (list "interval" (ev x (op-actor x) '() (says id 'all 'executed (list W 10 21)) 'damaged))
          (list "who" (ev x (cons "someone" (cdr (op-actor x))) '() (says id 'all 'executed stretch) 'damaged))
          (list "deps" (ev x (op-actor x) (list (at B 1)) (says id 'all 'executed stretch) 'damaged)))))
(want "RP-44 a delivered copy marked superseded is left out before copies are joined: its unmarked stray copy is a stray"
      (let ((x (at A 7)))
        (decide (list (ev x (op-actor x) '() (says id 'all 'executed stretch) 'valid-history 'superseded) (yes x 'incoming))))
      (not-counted (list 'incoming (at A 7))))

;; ---- several strays ----------------------------------------------------------------------
;; the two ends agree and a subset between them does not
(want "RP-30 two strays, both or neither leaving the stretch cleared and the first alone not: unknown, both named in the order of their events"
      (both-ways (list (no (at A 7) 'valid-history)
                       (det (at B 7) 'incoming 'all 'not-executed (list W 10 12) (at A 7))
                       (no (at A 8) 'damaged (at B 7)))
                 stretch)
      (twice (not-counted (list 'damaged (at A 8)) (list 'incoming (at B 7)))))
;; the empty set, each stray alone and all of them agree; two of them do not
(want "RP-40 three strays, a pair of which alone leaves two standing: unknown, the three named in the order of their events"
      (both-ways (list (no (at A 7) 'valid-history)
                       (no (at B 5) 'incoming (at A 7))
                       (no (at A 9) 'damaged (at A 7))
                       (no (at B 11) 'incoming (at A 7) (at B 5) (at A 9)))
                 stretch)
      (twice (not-counted (list 'damaged (at A 9)) (list 'incoming (at B 5)) (list 'incoming (at B 11)))))
(want "RP-33a CONTROL: a chain of six strays: every subset is asked, and each answers execute"
      (decide (chain 6)) '(execute))
(want "RP-33b a chain of seven: more than are asked: unknown, the seven named in the order of their sequences"
      (decide (chain 7)) (apply not-counted (strays-at 7 'incoming)))
(define (over n)
  (let ((xs (map (lambda (k) (at A (+ 7 k))) (iota n))))
    (append (map (lambda (x) (yes x 'incoming)) xs) (list (apply yes (at B 30) 'valid-history xs)))))
(want "RP-33c a delivered executed superseding seven stray ones: more than are asked: unknown, the seven named"
      (decide (over 7)) (apply not-counted (strays-at 7 'incoming)))
(want "RP-33d CONTROL: the same over six: resolved-executed, the delivered one named"
      (decide (over 6)) (list 'resolved-executed (at B 30)))
(want "RP-33e a chain of seven beside a record of the request above a fork: that record's reason, the seven beside it"
      (decide (cons (own 4 'single #f '(set "b" "t" "x") 'quarantined) (chain 7)))
      (apply beside (list 'quarantined (at W 4)) (strays-at 7 'incoming)))

;; ---- strays no subset reads --------------------------------------------------------------
(define (seven sub verdict interval) (map (lambda (k) (det (at A (+ 7 k)) 'incoming sub verdict interval)) (iota 7)))
(want "RP-36 CONTROL: seven stray not-executed over an open interval: as if they were not there"
      (decide (seven 'all 'not-executed (list W 10 #f))) '(execute))
(want "RP-36b CONTROL: seven stray executed for all about a plan: as if they were not there"
      (decide (append planned (seven 'all 'executed stretch))) to-complete)
(want "RP-37 CONTROL: seven strays for the member of the plan that is present: as if they were not there"
      (decide (append planned (seven 0 'not-executed stretch))) to-complete)
(want "RP-37b CONTROL: seven strays for sub-operation 3 of a request that has none: as if they were not there"
      (decide (seven 3 'not-executed stretch)) '(execute))
;; a sub-operation is missing and is not asked about: the answer is made before that
(want "RP-47 CONTROL: a request of two sub-operations with no record, and seven strays for the first: as if they were not there"
      (request-decision id fp who after (seven 0 'not-executed stretch) '() 2 '()) '(execute))
(want "RP-48 CONTROL: a plan whose records have another fingerprint, and seven strays for its missing member: a mismatch"
      (request-decision id "fp-2" who after (append planned (seven 1 'not-executed stretch)) '() #f '())
      (list 'req-mismatch plan-at))

;; ---- strays no subset reads, and kept: the limit as it is ----------------------------------
;; Every subset stops before these strays' index, so none reads them. Six are
;; asked about and change nothing; seven are more than are asked about, and the
;; request is held though every subset would have given the one answer. These
;; rows say what the limit is, not that it is wanted.
(define (numbered n sub) (map (lambda (k) (det (at A (+ 7 k)) 'incoming sub 'not-executed stretch)) (iota n)))
(define first-executed (list plan-record (det (at B 30) 'valid-history 0 'executed stretch)))
(define (first-executed-and n) (append first-executed (numbered n 1)))
(want "RP-49 a plan with neither member, its first determined executed, and seven strays for its second: unknown, the seven named"
      (decide (first-executed-and 7)) (apply not-counted (strays-at 7 'incoming)))
(want "RP-49b CONTROL: the same over six: resolved-executed for the first sub-operation"
      (decide (first-executed-and 6)) (list 'resolved-executed '(sub 0) (list 'event (at B 30))))
(define (of-two-over-the-stretch strays) (request-decision id fp who after strays (list stretch) 2 '()))
(want "RP-50 a request of two sub-operations with no record, over a stretch, and seven strays for the first: the stretch, the seven beside it"
      (of-two-over-the-stretch (numbered 7 0))
      (apply beside (list 'range-overlaps stretch) (strays-at 7 'incoming)))
(want "RP-50b CONTROL: the same over six: the stretch alone"
      (of-two-over-the-stretch (numbered 6 0)) (list 'unknown (list 'range-overlaps stretch)))
(want "RP-50c CONTROL: a stray for all beside the six: the stretch alone"
      (of-two-over-the-stretch (cons (no (at B 7) 'incoming) (numbered 6 0))) (list 'unknown (list 'range-overlaps stretch)))

(define for-the-second (det (at A 8) 'damaged 1 'not-executed stretch))
(want "RP-51 a stray executed superseding the first's, and a stray for the second that no subset reads, in either order: unknown, both named"
      (both-ways (append first-executed (list (det (at B 31) 'incoming 0 'executed stretch (at B 30)) for-the-second)))
      (twice (not-counted (list 'damaged (at A 8)) (list 'incoming (at B 31)))))
(want "RP-51b CONTROL: without the stray that supersedes: resolved-executed for the first sub-operation"
      (decide (append first-executed (list for-the-second)))
      (list 'resolved-executed '(sub 0) (list 'event (at B 30))))

;; ---- what a resolution is to the request decided ------------------------------------------
;; A RESOLUTION THE REQUEST ITSELF WROTE is its record, and no determination
(define elsewhere (cons W "S"))
(define (wrote target verdict place) (own 4 'single #f (says target 'all verdict stretch) place))
(want "RP-23 the request that wrote a not-executed about another, sent again: a replay of that record"
      (decide (list (wrote elsewhere 'not-executed 'valid-history)) stretch)
      (list 'replay (at W 4)))
(want "RP-23b the same with an executed"
      (decide (list (wrote elsewhere 'executed 'valid-history))) (list 'replay (at W 4)))
(want "RP-31 the same request, its one record in incoming/: unknown, unverifiable"
      (decide (list (wrote elsewhere 'not-executed 'incoming)))
      (list 'unknown (list 'unverifiable 'incoming (at W 4))))
(want "RP-32 a resolution whose writer and target are both the request: a replay of it, whichever it says"
      (map (lambda (v) (decide (list (wrote id v 'valid-history)))) '(executed not-executed))
      (twice (list 'replay (at W 4))))
(want "RP-42 the request that wrote a resolution, sent again with another fingerprint, another who, another cursor: each a mismatch with that record"
      (let ((es (list (wrote elsewhere 'not-executed 'valid-history))))
        (list (request-decision id "fp-2" who after es '() #f '())
              (request-decision id fp "other" after es '() #f '())
              (request-decision id fp who (at W 2) es '() #f '())))
      (let ((x (list 'req-mismatch (at W 4)))) (list x x x)))
(want "RP-34 a delivered resolution by another request about a third: as if it were not there"
      (decide (list (ev (at A 7) (op-actor (at A 7)) '() (says elsewhere 'all 'executed stretch) 'valid-history)))
      '(execute))
(define (ordinary actor-id fingerprint place)
  (ev (at W 4) (list who actor-id 'single fingerprint #f after) '() '(set "b" "t" "x") place))
(want "RP-43 the request's record with another fingerprint beside a stray executed: unknown, the stray named"
      (decide (list (ordinary id "fp-2" 'valid-history) (yes (at A 7) 'incoming)))
      (not-counted (list 'incoming (at A 7))))
(want "RP-43b CONTROL: without the stray: a mismatch"
      (decide (list (ordinary id "fp-2" 'valid-history))) (list 'req-mismatch (at W 4)))
(want "RP-45 CONTROL: every subset answers the same unknown: no stray is named"
      (decide (list (ordinary id fp 'quarantined) (no (at A 7) 'incoming)) stretch)
      (list 'unknown (list 'quarantined (at W 4))))
(want "RP-46 CONTROL: a record that is no resolution is the request's whoever its actor names: a mismatch, and above a fork unknown"
      (list (decide (list (ordinary (cons W "Z") "fp-2" 'valid-history)))
            (decide (list (ordinary (cons W "Z") fp 'quarantined))))
      (list (list 'req-mismatch (at W 4)) (list 'unknown (list 'quarantined (at W 4)))))

;; ---- a batch counts its own items ------------------------------------------------------------
;; R sent as a batch of two: its receipt at (W . 4), item k declared at the cursor
;; (W . 4 + k) and so standing at (W . 5 + k)
(define receipt
  (ev (at W 4) (list who id 'plan fp #f after) '()
      (list 'batch "R" fp after (list (cons 0 (at W 4)) (cons 1 (at W 5)))) 'valid-history))
(define (item-id w name k) (cons w (list 'batch name k)))
;; a record where item K of R belongs, its actor R's but for the identity
(define (in-place k identity payload)
  (ev (at W (+ 5 k)) (list who identity 'single fp #f (at W (+ 4 k))) '() payload 'valid-history))
(define (batch . items) (batch-state 2 (cons receipt items) fp after '() (lambda (w) 1000) '()))
(define (about-item k) (says (item-id W "R" k) 'all 'executed stretch))
(want "RP-35 two resolutions about the items, written by the items of a batch of another name and fitted to this receipt: unknown, the first has no index here"
      (apply batch (map (lambda (k) (in-place k (item-id W "OTHER" k) (about-item k))) '(0 1)))
      (list 'unknown (list 'item-index-missing (at W 5))))
(want "RP-35b the same, the other batch having this one's name and another writer"
      (apply batch (map (lambda (k) (in-place k (item-id A "R" k) (about-item k))) '(0 1)))
      (list 'unknown (list 'item-index-missing (at W 5))))
(want "RP-38 an item that is itself a resolution counts as that item: committed"
      (batch (in-place 0 (item-id W "R" 0) (says elsewhere 'all 'executed stretch))
             (in-place 1 (item-id W "R" 1) '(set "b" "t" "x")))
      (list 'committed '(0 1) (at W 6)))

(system (string-append "rm -rf '" root "'"))
(printf "\n~a failures\nrows: ~a\nresolution-placement complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
