;; Copyright 2018 - 2026 guenchi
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

;; THE VERBS A CLIENT MEETS GROW WITH THE STORE, NOT WITH ITS SQUARE (F437 D6-6).
;;
;; A per-block accessor that is itself a scan cannot be found by reading the
;; code for it, so this reads behaviour: two generated stores, one twice the
;; other (files and blocks), and on each the verbs a client meets.
;;
;;   GR-0  the stores: files and blocks, the second twice the first
;;   GR-1  each verb's CPU time on the larger store, its cost on an empty store
;;         taken off, is under 2.6 times the same on the smaller: a linear verb
;;         reads about 2, one that asks a whole-store question per file about 4.
;;         The arms are interleaved and each is read by its smallest of three,
;;         so a load that moves meanwhile falls on both. Wall time is not used.
;;         A SECOND SET, ASKED ONLY WHEN THE ROW WOULD BE RED: a judged verb
;;         whose nine readings do not read green, red and unreadable alike,
;;         takes three more rounds, the same R, clock and order, and is judged
;;         by each arm's least over all six. One repeat, never a third set; a
;;         verb green at nine takes nothing more.
;;         A DIFFERENCE TOO SMALL IS UNREADABLE: where the smaller store's
;;         least less the empty store's is under 100 ms the row is red by that
;;         name, and the line before it says both leasts, R and the 100. No
;;         difference is floored, and nothing is rounded before the verdict:
;;         the ratio is the exact quotient of what the clock read and the
;;         bound is 13/5; only the printed figures are rounded.
;;         WHAT THE ROW SAYS RESTS ON AN ASSUMPTION ABOUT THE MACHINE: each
;;         arm has a cost, the least the judged clock can read for its R
;;         questions, which does not move between its readings, and every
;;         reading is that cost plus what the machine added, never less. Call
;;         the smaller store's cost less the empty store's THE NET, and the
;;         larger store's cost less the empty store's, over the net, the TRUE
;;         RATIO. Then:
;;         - A verb whose true ratio is 4 or more can read green only if its
;;           small arm read more than 7/13 of the net (more than 53 % of it)
;;           above its cost in every reading it got. Nothing the machine adds
;;           to the empty arm or to the large one makes it green.
;;         - A verb whose true ratio is 2 or less, its row readable, can read
;;           red only if what its large arm's least carries above its cost,
;;           plus 1.6 times what its empty arm's least carries, is at least
;;           0.6 of the net. At a net of 200 ms that is 120 ms: the large arm
;;           alone 120, or the empty arm alone 75.
;;         GR-1f and GR-1g stand on the two edges. Between 2 and 4 the same
;;         formulas leave less room, and no room at all at 2.6. What an arm
;;         carries above its cost cannot be read, so a green is a reading and
;;         not a proof; "every reading" is three where the first set read
;;         green. Two sets each over the bound can be green together when a
;;         different arm was slow in each (GR-1e (e)). The second set has
;;         a line of its own. Export-code's is the long one: its three rounds
;;         took 161 s of wall time and 14 s of CPU (2026-12-31, plain) where
;;         each other verb's took 2 to 4 s.
;;         EXPORT-CODE IS READ BY USER CPU (F503) where struct rusage's layout
;;         has been read (darwin): its system time, the kernel's per-file
;;         writes, is printed beside and judges nothing, and R is calibrated
;;         on the user time. Elsewhere it is read by (cpu-time), as before,
;;         and a NOTE says why. The other six verbs are read by (cpu-time).
;;         EACH READING IS R QUESTIONS, the same R for the three arms: R doubles
;;         from 1 until one reading of the smaller store LESS ONE OF THE EMPTY
;;         STORE, both at that R, is at least 200 ms (64 at most, and a line
;;         says what the difference read there). The row prints R and its
;;         readings; the calibration prints each R with its two readings and
;;         their difference.
;;         log lists every entry, each asked whether it was applied (F447).
;;         read's block id is found before the timing (it was once found inside
;;         it, by an outline, and read measured outline). UNDER THE
;;         DEGENERACY SWITCH export-code, changed-files and outline are printed
;;         and not judged: their checks (path-holders, children-list,
;;         changed-files-reference) cost what the code they replaced cost,
;;         which is the point of them; GR-2 and GR-3 count the work instead.
;;         THE SCHEDULE IS ONE DECISION, from whether the row is judged: a
;;         judged verb is calibrated and read in three rounds; a verb printed
;;         and not judged takes one round of one question and no calibration,
;;         and its line says R 1 and its three readings.
;;   GR-1b what the schedule did for each verb, against the list for the mode,
;;         written out: the readings it took, the rounds, the R its readings
;;         asked (the questions counted, over the arms and the rounds) and
;;         the calibration probes it made. A judged verb takes nine readings
;;         in three rounds, or eighteen in six where its first verdict was not
;;         green, after at least one probe, its R the machine's and not
;;         pinned (each R tried is two probes); under the switch export-code,
;;         changed-files and outline take three readings in one round of R 1,
;;         with no probe. Its reading prints each verb's clock, and for a
;;         user-CPU clock both shares.
;;   GR-1c the verdict follows the judged share: a stand-in verb on a stand-in
;;         clock, judged through the verdict export-code's row uses with a
;;         user-CPU clock choice, whose system share grows ten times for
;;         twice the store and whose user share doubles reads green; one whose
;;         user share grows four times reads red (under the switch, not
;;         judged).
;;   GR-1d a platform whose rusage layout is not read takes the NOTE path:
;;         (cpu-time) and a NOTE, judged as before: through the verdict
;;         the rows use, a stand-in platform's choice reads red over the
;;         bound and green under it (under the switch, not judged).
;;   GR-1e the second set's rule, on the stand-in clock with a cost per
;;         reading, for a verb name judged plain and under the switch: (a) a
;;         large arm slow in the whole first set and clean in the second is
;;         green after eighteen readings; (b) one that quadruples in both is
;;         red after eighteen and no more; (c) one under the bound at nine
;;         takes nine; (d) one whose second set alone would be green is red,
;;         for the verdict is of all six; (e) two sets each over the bound, a
;;         different arm slow in each, are green together. And the unreadable
;;         verdict: (f) an empty arm over the small one in all six; (g) a
;;         difference of a tenth of a millisecond over an empty arm of 200.9;
;;         (h) a difference of 50, unreadable and not red; (i) a difference of
;;         99 is unreadable and one of 100 is judged; (j) a first set
;;         unreadable and the six readable, green after eighteen; (k) the lines
;;         an unreadable row is said by; and a large arm under the empty one, a
;;         ratio under 0 and not a floored one. An inexact reading is taken as
;;         the number it is, and every clock a row is judged by gives exact
;;         milliseconds.
;;   GR-1f the edge of the first statement above, a true ratio of 4 and a net
;;         of 200, 7/13 of it 107 and 9/13: the small arm 107 above its cost in
;;         every reading is red, 108 is green. The second is the case the
;;         statement excludes. And exactly 7/13 above, on a net of its own, is
;;         red.
;;   GR-1g the edge of the second, a true ratio of 2 and a net of 200: the
;;         large arm 119 above in every reading is green and 120 red; the
;;         empty arm 74 above is green and 75 red. And the large arm less than
;;         a rounding under 120 above is green.
;;   GR-1h the calibration, on the stand-in clock: it reads the net, by the
;;         judged share, both arms anew at each R, and stops at 200 or at 64.
;;   GR-2  where the work is counted: the path questions an export asks, each
;;         counted by the holders it examines (pending-work-counter's `path`),
;;         under 2.2 times on the larger store.
;;
;;   GR-3  where the work is counted: the children an export and a
;;         changed-files read (pending-work-counter's `children`, one per child
;;         listed), under 2.2 times on the larger store.
;;
;;   GR-2 and GR-3 examined: the same runs of the same verbs, counted where
;;         the state is enumerated instead of in the verb (pending-work-counter's
;;         `examined`: the block and link lists, a clone, the whole-table
;;         listings, each entry looked at), under 2.2 times on the larger
;;         store. `path` and `children` count by the answer's length, so a
;;         verb made to walk every block per question counts the same there;
;;         `examined` counts the walk. UNDER THE DEGENERACY SWITCH the checks
;;         enumerate the state themselves, so these rows print their reading
;;         and are not judged, as GR-1 does for the checked verbs.
;;
;; EACH SECTION PRINTS A CLOCK LINE, wall and CPU seconds since the one before
;; (never a row, never judged), so a kept output says where a later drift went.
;;
;; The commit and its verdict are not here (their own brief); `read` stays
;; linear by design.
(import (chezscheme) (theourgia rpc) (only (theourgia reduce) pending-work-counter)
        (only (theourgia degeneracy) degeneracy-active))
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

;; THE SECTION CLOCKS: wall by (current-time 'time-monotonic), this process's
;; CPU by (cpu-time), each line the time since the previous clock
(define clock-wall #f)
(define clock-cpu #f)
(define (clock-now)
  (let ((t (current-time 'time-monotonic)))
    (+ (* 1000. (time-second t)) (/ (time-nanosecond t) 1e6))))
(define (clock! name)
  (let ((w (clock-now)) (c (cpu-time)))
    (when clock-wall
      (printf "CLOCK ~a: wall ~,3f s cpu ~,3f s\n" name (/ (- w clock-wall) 1000.) (/ (- c clock-cpu) 1000.)))
    (set! clock-wall w)
    (set! clock-cpu c)))
(printf "CLOCK load: cpu since process start ~,3f s\n" (/ (cpu-time) 1000.))
(clock! "start")

(define root
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (string-append (if (and (string? v) (> (string-length v) 0)) v "/tmp/theourgia-test")
                   "/growth-" (number->string (get-process-id)))))
(system (string-append "rm -rf '" root "' && mkdir -p '" root "'"))
(putenv "THEOURGIA_HOME" (string-append root "/home"))
(clock! "root")

;; each file imports as its block and one child (the split keeps a file's
;; definitions together here), so 1000 files are about 2000 blocks
(define files-n 1000)

;; -> a store under ROOT/NAME holding FILES generated Scheme files, imported,
;; tagged t0, one block's text changed by a set, tagged t1 (a second import of
;; the directory would add blocks, not update them)
(define (store! name files)
  (let ((src (string-append root "/" name "-src")) (st (string-append root "/" name)))
    (system (string-append "mkdir -p '" src "'"))
    (let loop ((k 0))
      (when (< k files)
        (call-with-output-file (string-append src "/f" (number->string k) ".scm")
          (lambda (p) (fprintf p "(define (f~a x) (+ x ~a))\n" k k))
          'replace)
        (loop (+ k 1))))
    ;; EVERY SETUP ANSWER IS KEPT, and GR-0 asserts each is ok (codex round
    ;; (f)): a failed import would leave a smaller store than the name says
    (let ((answers '()))
      (define (step! request) (let ((a (rpc-dispatch st request "test"))) (set! answers (cons (cons request a) answers)) a))
      (step! '(init))
      (when (> files 0)
        (step! (list 'import-code src))
        (step! '(tag "t0"))
        (let ((id (some-code-id st)))
          (if id
              (step! (list 'set id "src" "(define (f0 x) (- x 1))\n"))
              (set! answers (cons (cons 'set '(no-code-block)) answers)))))
      (step! '(tag "t1"))
      (hashtable-set! setup-answers st (reverse answers)))
    st))
(define setup-answers (make-hashtable string-hash string=?))
;; -> the setup steps of ST whose answer is not ok, each (request answer)
(define (failed-setup st)
  (filter (lambda (e) (not (and (pair? (cdr e)) (eq? 'ok (car (cdr e))))))
          (hashtable-ref setup-answers st '())))
;; -> the id of the first code block the outline lists, or #f
(define (some-code-id st)
  (let ((o (rpc-dispatch st '(outline) "test")))
    (and (pair? o) (eq? 'ok (car o))
         (let ((row (find (lambda (r) (and (pair? r) (eq? 'row (car r)) (pair? (cddr r)) (eq? 'code (caddr r))))
                          (let ((rows (assq 'rows (cdr o)))) (if rows (cdr rows) '())))))
           (and row (cadr row))))))
;; -> the blocks a search scans (its `scanned` clause), or the answer when it
;; has none: check's answer carries no block count
(define (block-count st)
  (let* ((o (rpc-dispatch st '(search "growth-no-such-word") "test"))
         (sc (and (pair? o) (eq? 'ok (car o)) (list? o) (assq 'scanned (filter pair? (cdr o)))))
         (b (and sc (assq 'blocks (cdr sc)))))
    (if b (cadr b) o)))

(define empty (store! "empty" 0))
(clock! "store empty")
(define small (store! "small" files-n))
(clock! "store small")
(define large (store! "large" (* 2 files-n)))
(clock! "store large")
(printf "GR-0 blocks: small ~s large ~s\n" (block-count small) (block-count large))
(want "GR-0 the larger store has twice the files of the smaller, and every import answered"
      (list (length (directory-list (string-append root "/small-src"))) (length (directory-list (string-append root "/large-src"))))
      (list files-n (* 2 files-n)))
;; THE STORES THEMSELVES (codex round (f)): every setup answer ok, and the
;; imported blocks of the larger store twice the smaller's, the empty store's
;; blocks taken off both
(want "GR-0 every setup step answered ok, and the larger store holds twice the smaller's imported blocks"
      (let ((e (block-count empty)) (sm (block-count small)) (lg (block-count large)))
        (list (failed-setup empty) (failed-setup small) (failed-setup large)
              (and (integer? e) (integer? sm) (integer? lg) (> sm e) (= (- lg e) (* 2 (- sm e))))))
      (list '() '() '() #t))

(clock! "GR-0 rows")
;; ---- the verbs, timed by CPU time ------------------------------------------
;; (each verb's answer is checked once on every store, outside the timed
;; runs, after the list below: GR-0b)
(define (out-dir) (string-append root "/out-" (number->string (random 1000000000))))
(define verbs
  (list (cons 'check (lambda (st) (rpc-dispatch st '(check) "test")))
        (cons 'conflicts (lambda (st) (rpc-dispatch st '(conflicts) "test")))
        (cons 'export-code (lambda (st) (rpc-dispatch st (list 'export-code (out-dir)) "test")))
        (cons 'changed-files (lambda (st) (rpc-dispatch st '(changed-files "t0" "t1") "test")))
        (cons 'outline (lambda (st) (rpc-dispatch st '(outline) "test")))
        ;; log, every entry of the store: each asks whether it was applied (F447)
        (cons 'log (lambda (st) (rpc-dispatch st '(log) "test")))
        (cons 'read (let ((ids (map (lambda (st) (cons st (or (some-code-id st) "no-such-block")))
                                    (list empty small large))))
                      (lambda (st) (rpc-dispatch st (list 'read (cdr (assoc st ids))) "test"))))))
(clock! "verbs list")
;; GR-0b, EACH TIMED VERB ANSWERS OK ON EVERY STORE, checked once outside the
;; timing (codex rounds (f) and (h)); and log answers one entry per applied
;; record, the records counted from check's writers, not from log itself.
;; check's success is headed `check` with (verdict ok). THE EMPTY STORE HAS NO
;; TAG t0 AND NO CODE BLOCK: its arm is the overhead taken off, and there
;; changed-files and read refuse by name, which the row names.
(define (answer-ok? verb a)
  (if (eq? verb 'check)
      (and (pair? a) (eq? 'check (car a)) (list? a) (member '(verdict ok) (cdr a)) #t)
      (and (pair? a) (eq? 'ok (car a)))))
(define (applied-records st)
  (let* ((c (rpc-dispatch st '(check) "test")) (ws (and (pair? c) (assq 'writers (cdr c)))))
    (if ws
        (apply + (map (lambda (w) (let ((e (assq 'end (cdr w)))) (if e (cadr e) 0))) (cadr ws)))
        (list 'no-writers c))))
(define (answer-entries a)
  (let ((items (and (pair? a) (list? a) (or (assq 'items (filter pair? (cdr a))) (assq 'entries (filter pair? (cdr a)))))))
    (if items (length (cdr items)) (list 'no-items (if (pair? a) (car a) a)))))
(want "GR-0b every timed verb answers ok on the small and large stores and on the empty one but for its two named refusals, checked outside the timing"
      (filter (lambda (x) x)
              (apply append
                (map (lambda (v)
                       (map (lambda (st)
                              (let ((a ((cdr v) st)))
                                (and (not (answer-ok? (car v) a))
                                     (list (car v) (if (eq? st empty) 'empty st)
                                           (if (and (pair? a) (pair? (cdr a))) (list (car a) (cadr a)) a)))))
                            (list empty small large)))
                     verbs)))
      '((changed-files empty (error unknown-tag)) (read empty (error unknown-id))))
(clock! "GR-0b the 21 runs")
(let ((counts (map (lambda (st) (list (answer-entries (rpc-dispatch st '(log) "test")) (applied-records st))) (list small large))))
  (printf "GR-0b log entries against applied records, small and large: ~s\n" counts)
  (want "GR-0b log answers one entry per applied record on the small and large stores"
        (map (lambda (c) (equal? (car c) (cadr c))) counts)
        '(#t #t)))
(clock! "GR-0b the 4 apart")
;; THE CLOCKS GR-1 READS. A clock is a thunk -> a list of milliseconds
;; since the process started, EACH EXACT (whole for (cpu-time), thousandths
;; for rusage's microseconds): its first is the share the row judges, the
;; rest are printed beside it and judge nothing. Chez's (cpu-time) is the
;; process's user plus system time (sb1221's reading: the two summed within
;; 2 ms), one share.
(define (cpu-clock) (list (cpu-time)))
;; EXPORT-CODE IS JUDGED BY USER CPU (F503): most of its CPU time is the
;; kernel's work of writing one file each (system time, 83 % of the arm in
;; sb1221's reading), which is linear by construction and moves with the
;; disk. getrusage(RUSAGE_SELF) gives the user and the system time apart,
;; read here through a foreign procedure; no library export is involved.
;; -> (library user-offset system-offset) for MACHINE, a value of
;; (machine-type), or #f where struct rusage's layout has not been read.
;; Darwin, read from the macOS SDK's sys/resource.h and sys/_types/_timeval.h
;; (2026-12-19): ru_utime then ru_stime at the start, each a timeval of a
;; long tv_sec and an int32 tv_usec padded to 8 bytes, RUSAGE_SELF 0; the
;; same typedefs for arm64 and x86_64; this machine and the CI runner
;; (macos-latest). FreeBSD's header has not been read here, so it is not in
;; the list.
(define (rusage-layout machine)
  (case machine
    ((tarm64osx arm64osx ta6osx a6osx) '("/usr/lib/libSystem.B.dylib" 0 16))
    (else #f)))
;; -> a clock of (user system), or #f where the layout is unknown
(define (rusage-clock machine)
  (let ((layout (rusage-layout machine)))
    (and layout
         (begin
           (load-shared-object (car layout))
           (let ((getrusage (foreign-procedure "getrusage" (int u8*) int)))
             (lambda ()
               (let ((b (make-bytevector 144 0)))
                 (unless (= 0 (getrusage 0 b))
                   (assertion-violation 'growth "getrusage failed"))
                 (let ((tv (lambda (at)
                             (+ (* 1000 (bytevector-s64-native-ref b at))
                                (/ (bytevector-s32-native-ref b (+ at 8)) 1000)))))
                   (list (tv (cadr layout)) (tv (caddr layout)))))))))))
;; -> (kind clock note) for verb NAME on MACHINE: export-code by user CPU
;; where the layout is known, else (cpu-time) with a NOTE saying so, judged
;; as before; every other verb by (cpu-time)
(define (gr1-clock name machine)
  (cond ((not (eq? name 'export-code)) (list 'cpu cpu-clock #f))
        ((rusage-clock machine) => (lambda (c) (list 'user c #f)))
        (else (list 'cpu cpu-clock
                    (format "NOTE GR-1 export-code: struct rusage's layout is not read for ~a, so the row judges (cpu-time), user plus system, as before" machine)))))
;; -> the share a reading is judged by: its first
(define (judged-ms reading) (car reading))
;; -> milliseconds as printed: whole ones as they are, others to a tenth
(define (shown-ms x) (if (and (exact? x) (integer? x)) x (/ (round (* x 10.)) 10.)))
;; -> the reading of R runs of THUNK by CLOCK, after a collection: each
;; share's milliseconds
(define (cpu-of r thunk clock)
  (collect)
  (let ((t0 (clock)))
    (do ((i 0 (+ i 1))) ((= i r)) (thunk))
    (map - (clock) t0)))
;; -> R for RUN: the least of 1, 2, 4, ... 64 at which one reading of the
;; smaller store less one of the empty store is at least 200 ms by the judged
;; share; 64 with a printed line when none is. BOTH ARE READ ANEW AT EACH R:
;; the cost to take off is that of R questions on the empty store. Each R
;; prints a line, and its two probes are counted in probes-made (GR-1b). ARMS
;; as `readings` takes them (empty small large), the third not read.
(define probes-made 0)
(define (repeats name run clock . arms)
  (let* ((arms (if (pair? arms) (car arms) (list empty small large)))
         (probe (lambda (r arm)
                  (set! probes-made (+ probes-made 1))
                  (judged-ms (cpu-of r (lambda () (run arm)) clock)))))
    (let loop ((r 1))
      (let* ((e (probe r (car arms))) (s (probe r (cadr arms))) (net (- s e)))
        (printf "GR-1 ~a calibration probes: R ~a, judged ms empty ~a small ~a, difference ~a\n"
                name r (shown-ms e) (shown-ms s) (shown-ms net))
        (cond ((>= net 200) r)
              ((>= r 64) (printf "~a\n" (capped-line name net)) 64)
              (else (loop (* r 2))))))))
(define (capped-line name net)
  (format "GR-1 ~a: R capped at 64, the smaller store's reading less the empty store's there ~a ms, under 200" name (shown-ms net)))
;; -> ((empty small large) (each arm's readings, in order)): each arm's
;; reading with the smallest judged share of ROUNDS, interleaved, each
;; reading R questions of RUN on the stores ARMS (empty small large)
(define (least-judged rs)
  (fold-left (lambda (best x) (if (< (judged-ms x) (judged-ms best)) x best)) (car rs) (cdr rs)))
(define (readings run r rounds clock . arms)
  (let ((arms (if (pair? arms) (car arms) (list empty small large))))
    (let loop ((k 0) (e '()) (s '()) (l '()))
      (if (= k rounds)
          (list (list (least-judged e) (least-judged s) (least-judged l))
                (list (reverse e) (reverse s) (reverse l)))
          (let* ((ee (cpu-of r (lambda () (run (car arms))) clock))
                 (ss (cpu-of r (lambda () (run (cadr arms))) clock))
                 (ll (cpu-of r (lambda () (run (caddr arms))) clock)))
            (loop (+ k 1) (cons ee e) (cons ss s) (cons ll l)))))))
;; -> the ratio GR-1 judges from the least readings (empty small large): the
;; larger store's judged share over the smaller's, the empty store's taken
;; off both; `unreadable` where the smaller's, so taken, is under LEAST-WANTED
;; milliseconds (half of what the calibration asks). NO DIFFERENCE IS FLOORED:
;; a floor gives a verb whose arms cannot be told apart a ratio, and so a
;; verdict. A large arm under the empty one is a ratio under 0. THE QUOTIENT IS
;; EXACT, each reading taken as the number it is before anything is taken off:
;; a rounded one can stand on the other side of the bound
(define least-wanted 100)
(define (gr1-ratio least)
  (let* ((r (map (lambda (x) (exact (judged-ms x))) least))
         (small-ms (- (cadr r) (car r)))
         (large-ms (- (caddr r) (car r))))
    (if (< small-ms least-wanted) 'unreadable (/ large-ms small-ms))))
(define (shown-ratio ratio) (if (symbol? ratio) (symbol->string ratio) (format "~,2f" (inexact ratio))))
;; the verbs whose checks cost what the code they replaced cost: under the
;; switch their row reads not-judged, so the fixture runs the same rows either
;; way
(define checked-verbs '(export-code changed-files outline))
(define switched? (degeneracy-active))
(define (judged? name) (not (and switched? (memq name checked-verbs))))
;; -> GR-1's verdict for verb NAME read by clock choice C (gr1-clock's
;; answer) at RATIO: #t under the bound, #f over it, unreadable for a ratio
;; that is, not-judged where the switch exempts the verb, whatever it read. The
;; verdict does not depend on the clock: a NOTE path is judged as before
;; (F503). The row of each verb and GR-1d both decide through here, so a
;; verdict the NOTE path dropped is red there.
(define (gr1-verdict name c ratio)
  (cond ((not (judged? name)) 'not-judged)
        ((eq? ratio 'unreadable) 'unreadable)
        (else (< ratio 13/5))))
;; THE SECOND SET, decided here alone, for the rows and for GR-1e's stand-ins.
;; TAKE is a thunk answering one set of readings, as `readings` does. -> (one
;; all verdict): the first set; every reading taken, the first set alone or
;; both merged arm by arm with each arm's least over all; and the verdict of
;; all. A second set is taken when the first one's verdict is #f or
;; unreadable, that is judged and not green: a verb not judged reads
;; not-judged and takes none. One repeat, whatever it reads.
(define (both-sets one two)
  (let ((arms (map append (cadr one) (cadr two))))
    (list (map least-judged arms) arms)))
(define (judged-sets name c take)
  (let* ((one (take)) (v (gr1-verdict name c (gr1-ratio (car one)))))
    (if (memq v '(#f unreadable))
        (let ((all (both-sets one (take))))
          (list one all (gr1-verdict name c (gr1-ratio (car all)))))
        (list one one v))))
(define (count-of set) (apply + (map length (cadr set))))
;; -> the line a second set is said by, or #f when none was taken
(define (second-set-line name one all)
  (and (> (count-of all) (count-of one))
       (format "GR-1 ~a: a second set taken, the first ratio ~a being not under the bound; its ~a readings ~s; each arm's least over all ~a: empty ~a small ~a large ~a, ratio ~a"
               name (shown-ratio (gr1-ratio (car one))) (- (count-of all) (count-of one))
               (map (lambda (o a) (map (lambda (x) (shown-ms (judged-ms x))) (list-tail a (length o)))) (cadr one) (cadr all))
               (count-of all)
               (shown-ms (judged-ms (car (car all)))) (shown-ms (judged-ms (cadr (car all)))) (shown-ms (judged-ms (caddr (car all))))
               (shown-ratio (gr1-ratio (car all))))))
;; -> the line of a verb's row: R, the first set's leasts TAKEN, its ratio and
;; its readings, by clock choice C
(define (first-set-line name c reps taken)
  (let ((r (map judged-ms (car taken))) (shown (map cdr (car taken))) (count (count-of taken)))
    (format "~a ~a: R ~a, ~a ms empty ~a small ~a large ~a, ratio ~a~a; the ~a readings ~s"
            (if (judged? name) "GR-1" "GR-1 reading (not judged)") name reps
            (if (eq? (car c) 'user) "user" "cpu") (shown-ms (car r)) (shown-ms (cadr r)) (shown-ms (caddr r))
            (shown-ratio (gr1-ratio (car taken)))
            (if (eq? (car c) 'user)
                (format "; system ms (printed, not judged) empty ~a small ~a large ~a"
                        (shown-ms (car (car shown))) (shown-ms (car (cadr shown))) (shown-ms (car (caddr shown))))
                "")
            (case count ((9) "nine") ((3) "three") (else count))
            (map (lambda (arm) (map (lambda (x) (shown-ms (judged-ms x))) arm)) (cadr taken)))))
;; -> what an unreadable verdict rests on: (verb empty small R least-wanted),
;; the leasts of every reading taken
(define (unreadable-reading name reps all)
  (list name (shown-ms (judged-ms (car (car all)))) (shown-ms (judged-ms (cadr (car all)))) reps least-wanted))
;; -> the lines said before a verb's row, in order, from SETS, judged-sets'
;; answer. THE UNREADABLE ONE IS SHORT AND THE LAST: a reader of the CI's
;; annotation has the line just before the first FAIL, cut short, and no other
(define (row-lines name c reps sets)
  (let* ((one (car sets)) (all (cadr sets)) (second (second-set-line name one all)))
    (append (list (first-set-line name c reps one))
            (if second (list second) '())
            (if (eq? (caddr sets) 'unreadable)
                (list (format "GR-1 unreadable (verb empty small R least-wanted): ~s" (unreadable-reading name reps all)))
                '()))))
;; THE SCHEDULE OF ONE VERB, decided here alone from whether its row is judged:
;; -> (R rounds). A judged verb is calibrated and read in three rounds; one
;; printed and not judged takes one round of one question, no calibration.
(define (schedule v clock)
  (if (judged? (car v))
      (list (repeats (car v) (cdr v) clock) 3)
      (list 1 1)))
;; ((verb readings rounds R probes clock shares first-verdict) ...), newest
;; first, for GR-1b: what was done, counted where it happened -- the readings
;; and the rounds from what `readings` returned, both sets where two were
;; taken, R from the questions its runs asked, the probes from probes-made --
;; not read back from `schedule`'s plan
(define readings-taken '())
(for-each
  (lambda (v)
    (let* ((c (gr1-clock (car v) (machine-type)))
           (note (when (caddr c) (printf "~a\n" (caddr c))))
           (p0 probes-made)
           (plan (schedule v (cadr c)))
           (probes (- probes-made p0))
           (reps (car plan))
           (asked 0)
           (counted (lambda (st) (set! asked (+ asked 1)) ((cdr v) st)))
           (c1 (clock! (format "GR-1 ~a calibration" (car v))))
           (sets (judged-sets (car v) c (lambda () (readings counted reps (cadr plan) (cadr c)))))
           (taken (car sets))
           (all (cadr sets))
           (c2 (clock! (format "GR-1 ~a readings" (car v))))
           (r (map judged-ms (car taken)))
           (shown (map cdr (car taken))))
      (let ((rounds (length (car (cadr all)))))
        (set! readings-taken
              (cons (list (car v) (count-of all) rounds (/ asked (* 3 rounds)) probes (car c)
                          (if (eq? (car c) 'user)
                              (list 'user-ms (map shown-ms r) 'system-ms (map (lambda (x) (shown-ms (car x))) shown))
                              '())
                          (gr1-verdict (car v) c (gr1-ratio (car taken))))
                    readings-taken)))
      (for-each (lambda (line) (printf "~a\n" line)) (row-lines (car v) c reps sets))
      (want (format "GR-1 ~a on twice the store costs under 2.6 times, its empty-store cost taken off (under the switch, for export-code, changed-files and outline: not judged)" (car v))
            (caddr sets)
            (if (judged? (car v)) #t 'not-judged))))
  verbs)
;; GR-1b, THE SCHEDULE TAKEN: what was done for each verb, against the list for
;; the mode written out here, not computed by `schedule`. A verb that made a
;; probe shows `calibrated` in R's place, its R being the machine's; one that
;; made none shows the R its readings asked. A judged verb's readings are read
;; against its own first verdict: nine in three rounds when that was green,
;; eighteen in six when it was not, red or unreadable, and no other pair.
;; -> what is wanted of ENTRY, one of readings-taken's
(define (judged-entry entry)
  (if (eq? #t (list-ref entry 7))
      (list (car entry) 9 3 'calibrated 'probed)
      (list (car entry) 18 6 'calibrated 'probed)))
(define (judged-entry-of verb) (judged-entry (assq verb readings-taken)))
(printf "GR-1b reading (verb readings rounds R probes clock shares first-verdict): ~s\n" (reverse readings-taken))
(want "GR-1b what the schedule did for each verb is its mode's: plain, every verb nine readings in three rounds, or eighteen in six where its first verdict was not green, calibrated by at least one probe; under the switch the same for check, conflicts, log and read, and three readings in one round of R 1 with no probe for export-code, changed-files and outline"
      (map (lambda (e)
             (let ((verb (car e)) (count (cadr e)) (rounds (caddr e)) (r (cadddr e)) (probes (car (cddddr e))))
               (list verb count rounds (if (> probes 0) 'calibrated r) (if (> probes 0) 'probed 'no-probe))))
           (reverse readings-taken))
      (if switched?
          (list (judged-entry-of 'check) (judged-entry-of 'conflicts) '(export-code 3 1 1 no-probe)
                '(changed-files 3 1 1 no-probe) '(outline 3 1 1 no-probe) (judged-entry-of 'log) (judged-entry-of 'read))
          (map judged-entry-of '(check conflicts export-code changed-files outline log read))))
(want "GR-1b and what is wanted of a judged verb follows its first verdict: nine readings in three rounds after a green one, eighteen in six after a red or an unreadable one"
      (map judged-entry '((check 9 3 2 4 cpu () #t) (check 18 6 2 4 cpu () #f) (check 18 6 2 4 cpu () unreadable)))
      '((check 9 3 calibrated probed) (check 18 6 calibrated probed) (check 18 6 calibrated probed)))

;; GR-1c AND GR-1d, THE CLOCK'S RULE ON A STAND-IN. A stand-in verb advances a
;; stand-in clock of (user system) by set amounts per arm, and is read by the
;; same readings, cpu-of, gr1-ratio and judged-sets as the rows above, so the
;; verdict's inputs are known and only the rule is judged.
(define stand-in-user 0)
(define stand-in-system 0)
(define (stand-in-clock) (list stand-in-user stand-in-system))
;; -> a run of the stand-in verb on an arm, COSTS being ((arm user . system) ...)
(define (stand-in-run costs)
  (lambda (arm)
    (let ((c (cdr (assq arm costs))))
      (set! stand-in-user (+ stand-in-user (car c)))
      (set! stand-in-system (+ stand-in-system (cdr c))))))
;; -> the sets judged-sets takes and judges for RUN under the verb name NAME,
;; three rounds of R 1 a set, with a user-CPU clock choice
(define (stand-in-sets name run)
  (judged-sets name (list 'user stand-in-clock #f)
               (lambda () (readings run 1 3 stand-in-clock '(empty small large)))))
;; -> (ratio verdict) of the stand-in verb, the verdict export-code's row would
;; give it (not-judged under the switch, which exempts export-code)
(define (stand-in-verdict costs)
  (let ((sets (stand-in-sets 'export-code (stand-in-run costs))))
    (list (gr1-ratio (car (cadr sets))) (caddr sets))))
(define stand-in-system-heavy '((empty 10 . 10) (small 110 . 100) (large 210 . 1000)))
(define stand-in-user-quadruples '((empty 10 . 10) (small 110 . 100) (large 410 . 100)))
(printf "GR-1c reading (ratio verdict): system share ten times for twice the store ~s; user share four times ~s\n"
        (stand-in-verdict stand-in-system-heavy) (stand-in-verdict stand-in-user-quadruples))
(want (if switched?
          "GR-1c under the switch export-code is not judged: a stand-in read by user CPU, its system share ten times for twice the store, reads not-judged"
          "GR-1c the verdict follows the user share: a stand-in read by user CPU, through the verdict export-code's row uses, reads green when its user share doubles for twice the store although its system share grows ten times")
      (cadr (stand-in-verdict stand-in-system-heavy))
      (if switched? 'not-judged #t))
(want (if switched?
          "GR-1c under the switch export-code is not judged: a stand-in read by user CPU, its user share four times for twice the store, reads not-judged"
          "GR-1c and a stand-in read by user CPU whose user share grows four times for twice the store reads red, its system share flat")
      (cadr (stand-in-verdict stand-in-user-quadruples))
      (if switched? 'not-judged #f))
(want "GR-1d a platform whose rusage layout is not read takes the NOTE path: export-code on a stand-in platform name is read by (cpu-time) with a NOTE and judged as before; on this machine it is read by user CPU where the layout is read; another verb is read by (cpu-time)"
      (let ((s (gr1-clock 'export-code 'stand-in-platform))
            (h (gr1-clock 'export-code (machine-type)))
            (o (gr1-clock 'check (machine-type))))
        (list (car s) (eq? (cadr s) cpu-clock) (string? (caddr s)) (car h) (caddr h) (car o)))
      (list 'cpu #t #t (if (rusage-layout (machine-type)) 'user 'cpu)
            (if (rusage-layout (machine-type)) #f (caddr (gr1-clock 'export-code (machine-type)))) 'cpu))
(want (if switched?
          "GR-1d under the switch export-code is not judged, on the NOTE path as on any other: a stand-in platform's clock choice at ratios 3.0 and 2.0 reads not-judged both times"
          "GR-1d the NOTE path is judged: export-code on a stand-in platform's clock choice reads red at ratio 3.0 and green at 2.0, through the verdict the rows above use")
      (let ((s (gr1-clock 'export-code 'stand-in-platform)))
        (list (gr1-verdict 'export-code s 3.0) (gr1-verdict 'export-code s 2.0)))
      (if switched? '(not-judged not-judged) '(#f #t)))

;; GR-1e, THE SECOND SET'S RULE, on the stand-in clock with a cost per reading:
;; COSTS being ((arm user ...) ...), an arm's k-th reading takes its k-th
;; amount, so a set can differ from the one before it. The verb name is check,
;; judged plain and under the switch, so these rows read the same in both.
;; Each arm holds nine amounts, three sets' worth: a third set would be
;; counted, not stopped by the end of a list.
(define (stand-in-by-reading costs)
  (let ((left (map (lambda (c) (cons (car c) (cdr c))) costs)))
    (lambda (arm)
      (let ((e (assq arm left)))
        (set! stand-in-user (+ stand-in-user (cadr e)))
        (set-cdr! e (cddr e))))))
;; -> (verdict readings second-line?) for COSTS, its ratios printed first
(define (second-set-reading label costs)
  (let* ((sets (stand-in-sets 'check (stand-in-by-reading costs)))
         (one (car sets)) (all (cadr sets)) (line (second-set-line 'check one all)))
    (printf "~a reading: first ratio ~a, ratio of all ~a, readings ~a, second line ~s\n"
            label (shown-ratio (gr1-ratio (car one))) (shown-ratio (gr1-ratio (car all))) (count-of all) line)
    (list (caddr sets) (count-of all) (string? line))))
(want "GR-1e (a) a large arm 1.5 times as long in the whole first set and clean in the second is green after eighteen readings, and the second set is said"
      (second-set-reading "GR-1e (a)" '((empty 10 10 10 10 10 10 10 10 10) (small 110 110 110 110 110 110 110 110 110)
                                  (large 310 310 310 210 210 210 210 210 210)))
      '(#t 18 #t))
(want "GR-1e (b) a user share four times for twice the store in both sets is red after eighteen readings, with no third set"
      (second-set-reading "GR-1e (b)" '((empty 10 10 10 10 10 10 10 10 10) (small 110 110 110 110 110 110 110 110 110)
                                  (large 410 410 410 410 410 410 410 410 410)))
      '(#f 18 #t))
(want "GR-1e (c) a verb under the bound at nine readings takes nine, and no second set is said"
      (second-set-reading "GR-1e (c)" '((empty 10 10 10 10 10 10 10 10 10) (small 110 110 110 110 110 110 110 110 110)
                                  (large 210 210 210 210 210 210 210 210 210)))
      '(#t 9 #f))
(want "GR-1e (d) a small arm slow in the second set only does not turn a red green: the verdict is of all six readings of each arm, not of the second set"
      (second-set-reading "GR-1e (d)" '((empty 10 10 10 10 10 10 10 10 10) (small 110 110 110 210 210 210 210 210 210)
                                  (large 410 410 410 410 410 410 410 410 410)))
      '(#f 18 #t))
(want "GR-1e (e) two sets that each read over the bound, the empty arm slow in the first and the large arm in the second, are green together: the six hold one clean reading of each arm"
      (second-set-reading "GR-1e (e)" '((empty 210 210 210 10 10 10 10 10 10) (small 310 310 310 310 310 310 310 310 310)
                                  (large 610 610 610 1210 1210 1210 1210 1210 1210)))
      '(#t 18 #t))
;; THE UNREADABLE VERDICT. Every amount is exact: the stand-in clock is one
;; sum over the whole file, and one inexact amount would leave each later row
;; near its edge instead of on it
(define (nine x) (make-list 9 x))
(define (three-then-six x y) (append (make-list 3 x) (make-list 6 y)))
;; -> COSTS for an empty, a small and a large arm, nine amounts each
(define (arms-of e s l) (list (cons 'empty e) (cons 'small s) (cons 'large l)))
(want "GR-1e (f) an empty arm over the small one in all six readings is unreadable after eighteen, not green"
      (second-set-reading "GR-1e (f)" (arms-of (nine 1000) (nine 210) (three-then-six 1400 810)))
      '(unreadable 18 #t))
(want "GR-1e (g) a difference of a tenth of a millisecond over an empty arm of 200.9 is unreadable after eighteen readings, not green"
      (second-set-reading "GR-1e (g)" (arms-of (nine 2009/10) (nine 201) (three-then-six 204 203)))
      '(unreadable 18 #t))
(want "GR-1e (h) a difference of 50 is unreadable, and not red"
      (second-set-reading "GR-1e (h)" (arms-of (nine 160) (nine 210) (nine 400)))
      '(unreadable 18 #t))
(want "GR-1e (i) a difference of 99 is unreadable, and one of 100 is judged"
      (list (second-set-reading "GR-1e (i) 99" (arms-of (nine 10) (nine 109) (nine 307)))
            (second-set-reading "GR-1e (i) 100" (arms-of (nine 10) (nine 110) (nine 310))))
      '((unreadable 18 #t) (#f 18 #t)))
(want "GR-1e (j) a first set unreadable for a slow empty arm takes the second, and the six readable are judged: green after eighteen"
      (second-set-reading "GR-1e (j)" (arms-of (three-then-six 1000 10) (nine 210) (nine 410)))
      '(#t 18 #t))
(want "GR-1e (k) an unreadable row is said by its own line, by the second set's, and last by one that holds the verb, both leasts of all the readings, R and the least wanted"
      (row-lines 'check (list 'user stand-in-clock #f) 4
                 (stand-in-sets 'check (stand-in-by-reading (arms-of (three-then-six 170 160) (three-then-six 215 210) (three-then-six 400 390)))))
      '("GR-1 check: R 4, user ms empty 170 small 215 large 400, ratio unreadable; system ms (printed, not judged) empty 0 small 0 large 0; the nine readings ((170 170 170) (215 215 215) (400 400 400))"
        "GR-1 check: a second set taken, the first ratio unreadable being not under the bound; its 9 readings ((160 160 160) (210 210 210) (390 390 390)); each arm's least over all 18: empty 160 small 210 large 390, ratio unreadable"
        "GR-1 unreadable (verb empty small R least-wanted): (check 160 210 4 100)"))
(want "GR-1e a large arm under the empty one is a ratio under 0 and not a floored one"
      (gr1-ratio '((10 0) (210 0) (5 0)))
      -1/40)
(want "GR-1e an inexact reading is taken as the number it is: an empty arm of 2^-50 ms is taken off both arms with nothing rounded, and an exact ratio, an inexact one and an exact reading print as figures"
      (let ((ratio (gr1-ratio (list (list (expt 2. -50) 0) '(200. 0) '(400. 0)))))
        (list ratio (shown-ratio ratio) (shown-ratio 2.5) (shown-ms 2009/10)))
      (list (/ (- 400 (expt 2 -50)) (- 200 (expt 2 -50))) "2.00" "2.50" 200.9))
(want "GR-1e every clock a row is judged by gives exact milliseconds on this machine"
      (map (lambda (name) (for-all exact? ((cadr (gr1-clock name (machine-type)))))) '(check export-code))
      '(#t #t))

;; GR-1f AND GR-1g, THE EDGES OF THE HEADER'S TWO STATEMENTS. Each arm reads
;; its cost and the same amount above it every time
(want "GR-1f a true ratio of 4 on a net of 200: the small arm 107 above its cost in every reading, within 7/13 of the net, is red; 108 above, past it, is green after nine"
      (list (second-set-reading "GR-1f 107" (arms-of (nine 10) (nine (+ 210 107)) (nine 810)))
            (second-set-reading "GR-1f 108" (arms-of (nine 10) (nine (+ 210 108)) (nine 810))))
      '((#f 18 #t) (#t 9 #f)))
;; costs 0, D and 4 D for D = 13/20 of 120 + 2^-45, the small arm 7/13 of D
;; above: the ratio read is 13/5 itself, and its flonum quotient is under 2.6
(want "GR-1f and the small arm exactly 7/13 of the net above its cost in every reading is red, where a rounded quotient reads under the bound"
      (let* ((net (* 13/20 (+ 120 (expt 2 -45)))))
        (second-set-reading "GR-1f 7/13" (arms-of (nine 0) (nine (+ net (* 7/13 net))) (nine (* 4 net)))))
      '(#f 18 #t))
(want "GR-1g a true ratio of 2 on a net of 200: the large arm 119 above its cost in every reading is green after nine, and 120 above, 0.6 of the net, is red"
      (list (second-set-reading "GR-1g large 119" (arms-of (nine 10) (nine 210) (nine (+ 410 119))))
            (second-set-reading "GR-1g large 120" (arms-of (nine 10) (nine 210) (nine (+ 410 120)))))
      '((#t 9 #f) (#f 18 #t)))
(want "GR-1g and the empty arm 74 above its cost in every reading is green after nine, and 75 above, 1.6 times which is 0.6 of the net, is red"
      (list (second-set-reading "GR-1g empty 74" (arms-of (nine (+ 10 74)) (nine 210) (nine 410)))
            (second-set-reading "GR-1g empty 75" (arms-of (nine (+ 10 75)) (nine 210) (nine 410))))
      '((#t 9 #f) (#f 18 #t)))
(want "GR-1g and the large arm 2^-45 ms under 120 above its cost in every reading is green after nine, where a rounded quotient reads the bound"
      (second-set-reading "GR-1g large under 120" (arms-of (nine 10) (nine 210) (nine (+ 410 (- 120 (expt 2 -45))))))
      '(#t 9 #f))

;; GR-1h, THE CALIBRATION, through the procedure the rows use: -> (R last-line)
;; for RUN on the stand-in clock, what it printed printed again
(define (stand-in-repeats run)
  (let* ((out (open-output-string))
         (r (parameterize ((current-output-port out)) (repeats 'stand-in run stand-in-clock '(empty small large))))
         (text (get-output-string out)))
    (display text)
    (list r (let loop ((i (- (string-length text) 2)))
              (if (or (< i 0) (char=? #\newline (string-ref text i)))
                  (substring text (+ i 1) (- (string-length text) 1))
                  (loop (- i 1)))))))
;; -> R for a verb whose questions cost E on the empty store and S on the small
(define (stand-in-r e s) (car (stand-in-repeats (stand-in-run (list (cons 'empty e) (cons 'small s))))))
(want "GR-1h the calibration reads the net: a small reading of 210 over an empty one of 150 is asked four times, not once"
      (stand-in-r '(150 . 0) '(210 . 0))
      4)
(want "GR-1h it stops at a net of 200 and not under it: nets of 200, 199, 160 and 100 a question read R 1, 2, 2 and 2"
      (map (lambda (net) (stand-in-r '(150 . 0) (cons (+ 150 net) 0))) '(200 199 160 100))
      '(1 2 2 2))
(want "GR-1h a net of 1 a question is capped at R 64, and the line says what the difference read there"
      (stand-in-repeats (stand-in-run '((empty 150 . 0) (small 151 . 0))))
      '(64 "GR-1 stand-in: R capped at 64, the smaller store's reading less the empty store's there 64 ms, under 200"))
(want "GR-1h it reads the judged share: a net of 60 beside a system share of 300 is asked four times"
      (stand-in-r '(0 . 0) '(60 . 300))
      4)
(want "GR-1h it reads the empty store anew at each R: 100 in one question, then 300 in two and in four, under 210 a question, read R 4"
      (car (stand-in-repeats (stand-in-by-reading '((empty 100 150 150 75 75 75 75) (small 210 210 210 210 210 210 210)))))
      4)

;; ---- the work, counted ----------------------------------------------------
;; ONE RUN OF A VERB COUNTS EVERY KIND AT ONCE: -> a procedure from a kind to
;; the work the run counted of it. `examined` is read from the same runs as
;; `path` and `children`, so its rows add no run of a verb: under the switch
;; each run of export-code or changed-files walks the state per question.
(define (work-of st thunk)
  (let ((t (make-eq-hashtable)))
    (parameterize ((pending-work-counter (lambda (kind k) (hashtable-update! t kind (lambda (n) (+ n k)) 0))))
      (thunk st))
    (lambda (kind) (hashtable-ref t kind 0))))
(define (export-run st) (rpc-dispatch st (list 'export-code (out-dir)) "test"))
;; -> one examined row: judged plain, printed and not judged under the switch
(define (examined-row label s l)
  (printf "~a examined work of ~a: small ~a large ~a~a\n" (car label) (cdr label) s l
          (if switched? " (under the switch: a reading, not judged)" ""))
  (want (format "~a examined: ~a's enumerations of the state are counted, and on twice the store they are under 2.2 times (under the switch: not judged)" (car label) (cdr label))
        (if switched? 'not-judged (list (> s 0) (and (> s 0) (< (/ (inexact l) s) 2.2))))
        (if switched? 'not-judged '(#t #t))))

;; ---- the path questions ------------------------------------------------------
(let ((s (work-of small export-run)) (l (work-of large export-run)))
  (printf "GR-2 path work of an export: small ~a large ~a\n" (s 'path) (l 'path))
  (want "GR-2 an export's path questions are counted, and on twice the store their work is under 2.2 times"
        (list (> (s 'path) 0) (and (> (s 'path) 0) (< (/ (inexact (l 'path)) (s 'path)) 2.2)))
        '(#t #t))
  (examined-row (cons "GR-2" 'export-code) (s 'examined) (l 'examined)))
(clock! "GR-2")

;; ---- the children questions --------------------------------------------------
(for-each
  (lambda (v)
    (let ((s (work-of small (cdr v))) (l (work-of large (cdr v))))
      (printf "GR-3 children work of ~a: small ~a large ~a\n" (car v) (s 'children) (l 'children))
      (want (format "GR-3 ~a's children questions are counted, and on twice the store their work is under 2.2 times" (car v))
            (list (> (s 'children) 0) (and (> (s 'children) 0) (< (/ (inexact (l 'children)) (s 'children)) 2.2)))
            '(#t #t))
      (examined-row (cons "GR-3" (car v)) (s 'examined) (l 'examined))))
  (filter (lambda (v) (memq (car v) '(export-code changed-files))) verbs))
(clock! "GR-3")

(system (string-append "rm -rf '" root "'"))
(clock! "cleanup")
(printf "\n~a failures\nrows: ~a\ngrowth complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
