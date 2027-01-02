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

;; THE CURSOR TAKES PART IN WHAT MAKES TWO REQUESTS THE SAME (README,
;; Requests and replay). A request's identity is its id and the writer its
;; cursor names (request.sc request-identity); its fingerprint holds the whole
;; cursor (request-fingerprint). Read through the dispatch:
;;
;;   RC-1  the same --req and the same cursor again: the replay of the first
;;   RC-2  the same --req, a cursor on the same writer at another sequence:
;;         req-mismatch, and nothing written
;;   RC-3  the same --req, a cursor on another writer (an adopted copy's
;;         successor): another request, which runs
;;
;; AND ITS WRITER IS A WRITER ID OR THE CURSOR IS MALFORMED (log.sc writer-id?,
;; asked by rpc.sc parse-after): eight characters, each 0-9 or a-z. Taken as
;; any text, a path that leads to a writer's directory was read as that writer
;; and compared as another, so a request refused under the writer's name ran
;; under the path.
;;   RC-4  the path to a writer, for insert and for commit, where the name is
;;         refused: malformed-cursor, nothing written
;;   RC-5  the same where the writer's retirement left a closed stretch
;;   RC-6  one character fewer or more, and characters outside the class
;;   RC-7  65536 characters
;;   RC-8  TWIN: the writer's name is taken as before, and its replay is one; a
;;         well-formed name of no writer here is not malformed
;;   RC-9  one path through a daemon and one on the local route
;;   RC-10 TWIN: the refusals that stand before this one keep their place
;;   RC-11 a request written under a path by a caller of the library, which
;;         parses no cursor, and sent again by the verb: malformed-cursor now,
;;         not a replay, and nothing written
;; insert, commit, set and batch are a sample: every tracked verb's cursor is
;; parsed by the one caller of parse-after, before the verb runs.
(import (chezscheme) (theourgia rpc) (theourgia log)
        (only (theourgia store) make-write-request with-store-write))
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
                   "/req-cursor-" (number->string (get-process-id)))))
(system (string-append "rm -rf '" root "' && mkdir -p '" root "'"))
(putenv "THEOURGIA_HOME" (string-append root "/home"))

(define store (string-append root "/store"))
(define W (cadr (assq 'writer (cdr (rpc-dispatch store '(init) "test")))))
(rpc-dispatch store '(insert "--title" "a") "test")
(rpc-dispatch store '(insert "--title" "b") "test")
(define (end-seq st w) (discovery-end-seq (discover-prefix st w 'shared)))
(define (cursor w seq) (format "~a:~a" w seq))
(define (insert! st req at) (rpc-dispatch st (list 'insert "--title" "tracked" "--req" req "--cursor" at) "test"))
;; an answer's shape: (ok replay) (ok new) or (error <kind>)
(define (shape a)
  (cond ((not (pair? a)) (list 'not-an-answer a))
        ((eq? (car a) 'ok)
         (let ((r (assq 'replay (cdr a)))) (list 'ok (if (and r (eq? (cadr r) #t)) 'replay 'new))))
        (else (list (car a) (and (pair? (cdr a)) (cadr a))))))

(define e0 (end-seq store W))
(define first (insert! store "R" (cursor W e0)))
(define e1 (end-seq store W))
(printf "the first: ~s at ~a, the writer's end now ~a\n" (shape first) (cursor W e0) e1)
(want "RC-1 the same --req with the same cursor again is the same request: answered as a replay, nothing written"
      (list (shape first) (shape (insert! store "R" (cursor W e0))) (= (end-seq store W) e1))
      '((ok new) (ok replay) #t))
(want "RC-2 the same --req with a cursor on the same writer at another sequence is the same identity with another fingerprint: req-mismatch, nothing written"
      (list (shape (insert! store "R" (cursor W (- e0 1)))) (= (end-seq store W) e1))
      '((error req-mismatch) #t))

;; ANOTHER WRITER: a copy, adopted, retires W and writes as its successor
(define copy (string-append root "/copy"))
(system (string-append "cp -R '" store "' '" copy "'"))
(define adopted (rpc-dispatch copy '(adopt) "test"))
(define W2 (let* ((ls (log-open copy)) (w (local-writer-of copy ls))) (load-commit! ls) w))
(define s0 (end-seq copy W2))
(define other (insert! copy "R" (cursor W2 s0)))
(printf "the copy: ~s; its writer ~a; R on it ~s\n" (car adopted) W2 other)
(want "RC-3 the same --req with a cursor on another writer is another request: it runs, and its record is written on that writer"
      (list (car adopted) (and (string? W2) (not (equal? W2 W))) (shape other) (= (end-seq copy W2) (+ s0 1))
            (shape (insert! copy "R" (cursor W e0))))
      '(ok #t (ok new) #t (ok replay)))


;; ---- the cursor's writer is a writer id ------------------------------------------
(define malformed '(error bad-request malformed-cursor))
;; every writer's end, by name: a record written anywhere moves one
(define (ends st) (map (lambda (w) (cons w (end-seq st w))) (store-writers st)))
(define (by-path w) (string-append "../writers/" w))
(define (clause name a)
  (let ((c (and (pair? a) (list? a) (find (lambda (x) (and (pair? x) (eq? (car x) name))) (cdr a)))))
    (and c (cdr c))))
;; COPY: W is retired there, so a fresh request naming it cannot be told from one
;; that ran after the copy was made, and is refused; its path must not be taken.
(define W-end (end-seq copy W))
(define copy-ends (ends copy))
(want "RC-4 CONTROL: in the copy, a fresh insert whose cursor names the retired writer is refused unknown, nothing written"
      (list (shape (insert! copy "N1" (cursor W W-end))) (equal? (ends copy) copy-ends))
      '((error unknown) #t))
(want "RC-4 the same insert with the path to that writer's directory in the writer's place: malformed-cursor, nothing written"
      (list (insert! copy "N2" (cursor (by-path W) W-end)) (equal? (ends copy) copy-ends))
      (list malformed #t))
(define block (string-append W ".1"))
(define drafted (rpc-dispatch copy (list 'write block "a draft" "--writer" "me") "test"))
(define draft-version (let ((v (clause 'version drafted))) (and v (car v))))
(define (commit! at req)
  (rpc-dispatch copy (list 'commit block "--writer" "me" "--working-version" draft-version "--req" req "--cursor" at) "test"))
(define drafted-ends (ends copy))
(want "RC-4 a commit with the path to the writer's directory: malformed-cursor, nothing written, the draft still held"
      (list (string? draft-version) (commit! (cursor (by-path W) W-end) "N3") (equal? (ends copy) drafted-ends)
            (length (or (clause 'items (rpc-dispatch copy '(drafts "--writer" "me") "test")) '())))
      (list #t malformed #t 1))

(want "RC-4 a set and a batch with the path to the writer's directory: malformed-cursor, nothing written"
      (let ((at (cursor (by-path W) W-end)) (before (ends copy)))
        (list (rpc-dispatch copy (list 'set block "title" "renamed" "--req" "N4" "--cursor" at) "test")
              (rpc-dispatch copy (list 'batch "((insert root #f ((kind . section) (title . \"batched\"))))" "--req" "N5" "--cursor" at) "test")
              (equal? (ends copy) before)))
      (list malformed malformed #t))
;; THE SAME REQUEST, FIRST WRITTEN THROUGH A DOOR THAT TAKES THE CURSOR AS DATA
;; (make-write-request asks for a string and a number), then sent by the verb.
(define by-hand
  (caught (with-store-write copy (lambda (state view) (list '(insert root #f ((kind . section) (title . "tracked")))))
                            "test" (make-write-request "test" 'insert '("--title" "tracked") "N6" (cons (by-path W) W-end)))))
(define by-hand-ends (ends copy))
(printf "written by hand: ~s\n" by-hand)
(want "RC-11 a request a library caller wrote under the path, sent again by insert with that spelling: malformed-cursor, not a replay, nothing written"
      (list (and (pair? by-hand) (pair? (car by-hand)) (car (car by-hand))) (equal? by-hand-ends copy-ends)
            (insert! copy "N6" (cursor (by-path W) W-end)) (equal? (ends copy) by-hand-ends))
      (list 'ok #f malformed #t))
(want "RC-10 TWIN: a path and no request id is cursor-without-req, a path and a malformed request id malformed-req-id, as before"
      (list (rpc-dispatch copy (list 'insert "--title" "t" "--cursor" (cursor (by-path W) W-end)) "test")
            (insert! copy "not an id!" (cursor (by-path W) W-end)) (equal? (ends copy) by-hand-ends))
      '((error bad-request cursor-without-req) (error bad-request malformed-req-id) #t))

;; A CLOSED STRETCH: the registry stands 3 above the writer's log, as after a log
;; cut back, and the adopt that finds it retires the writer with the stretch.
(define (live-writer st) (let* ((ls (log-open st)) (w (local-writer-of st ls))) (load-commit! ls) w))
(define (raise-mark! w k)
  (let* ((reg (call-with-input-file (registry-path) read))
         (new (map (lambda (e) (if (and (list? e) (= 6 (length e)) (equal? (caddr e) w))
                                   (list (car e) (cadr e) (caddr e) (+ k (list-ref e 3)) (list-ref e 4) (+ k (list-ref e 5)))
                                   e))
                   reg)))
    (call-with-output-file (registry-path) (lambda (o) (write new o) (newline o)) 'replace)))
(define cut-back (string-append root "/cut-back"))
(system (string-append "cp -R '" store "' '" cut-back "'"))
(rpc-dispatch cut-back '(adopt) "test")
(define X (live-writer cut-back))
(rpc-dispatch cut-back '(insert "--title" "own") "test")
(raise-mark! X 3)
(define again (rpc-dispatch cut-back '(adopt) "test"))
(define X-end (end-seq cut-back X))
(define cut-back-ends (ends cut-back))
(want "RC-5 CONTROL: a writer retired with the registry ahead of its log: a fresh insert whose cursor names it is refused unknown, nothing written"
      (list (car again) (clause 'reason again) (equal? X (live-writer cut-back))
            (shape (insert! cut-back "S1" (cursor X X-end))) (equal? (ends cut-back) cut-back-ends))
      '(ok (registry-ahead) #f (error unknown) #t))
(want "RC-5 the same insert with the path to that writer's directory: malformed-cursor, nothing written"
      (list (insert! cut-back "S2" (cursor (by-path X) X-end)) (equal? (ends cut-back) cut-back-ends))
      (list malformed #t))

(define store-ends (ends store))
;; each spelling in a request of its own; -> the spellings not answered malformed-cursor
(define (taken names)
  (let loop ((ns names) (k 0) (out '()))
    (if (null? ns)
        (reverse out)
        (let ((a (caught (insert! store (format "C~a-~a" (string-length (car names)) k) (cursor (car ns) 1)))))
          (loop (cdr ns) (+ k 1) (if (equal? a malformed) out (cons (list (car ns) (shape a)) out)))))))
(define (with-last c) (string-append (substring W 0 7) (string c)))
(want "RC-6 a writer of seven characters and one of nine, each of the class: malformed-cursor, nothing written"
      (list (taken (list (substring W 0 7) (string-append W "0"))) (equal? (ends store) store-ends))
      '(() #t))
(want "RC-6 eight characters, one of them an upper-case letter, a dot, a slash, a blank, a NUL, a letter or a digit outside ASCII, or a neighbour of the class: malformed-cursor, nothing written"
      (list (taken (map with-last (list #\A #\Z #\. #\/ #\space #\nul #\x00E9 #\x0660 #\xFF11 #\` #\{ #\_)))
            (equal? (ends store) store-ends))
      '(() #t))
(want "RC-7 a writer of 65536 characters of the class: malformed-cursor, nothing written"
      (list (insert! store "L1" (cursor (make-string 65536 #\a) 1)) (equal? (ends store) store-ends))
      (list malformed #t))
(define live-end (end-seq store W))
(define unheard (if (string=? W "zzzzzzzz") "yyyyyyyy" "zzzzzzzz"))
(want "RC-8 TWIN: the live writer's name is taken as before and the request sent again is its replay"
      (list (shape (insert! store "T1" (cursor W live-end))) (shape (insert! store "T1" (cursor W live-end)))
            (- (end-seq store W) live-end))
      '((ok new) (ok replay) 1))
(want "RC-8 TWIN: a well-formed name of no writer here is not malformed: it reaches the decision, as before"
      (shape (insert! store "T2" (cursor unheard 0)))
      '(error cursor-unreachable))

;; ---- the routes ------------------------------------------------------------------
(include "signal-send.ss")
(include "serve-for.ss")
(define sock-base
  (let ((v (getenv "THEOURGIA_TEST_SOCK")))
    (if (and (string? v) (> (string-length v) 0)) v "/tmp")))
(define sock-root (string-append sock-base "/rcur-" (number->string (get-process-id))))
(system (string-append "mkdir -p '" sock-root "/run'"))
(putenv "THEOURGIA_RUN" (string-append sock-root "/run"))
(define (stop-daemon! st)
  (signal-processes! (serve-processes st) "TERM")
  (let loop ((k 0))
    (when (and (< k 50) (pair? (serve-pids st))) (system "sleep 0.1") (loop (+ k 1))))
  (signal-processes! (serve-processes st) "KILL"))
;; an insert by the command line; -> (<exit> <the last datum it printed>)
(define (command! tag env req at)
  (let* ((out (string-append root "/" tag ".out"))
         (rc (system (string-append env " scheme --script ../theourgia.sc insert --title routed --req " req " --cursor '" at
                                    "' --store '" store "' --wire > '" out "' 2> '" out ".err' < /dev/null"))))
    (list rc (guard (e (#t 'UNREADABLE))
               (call-with-input-file out
                 (lambda (p) (let loop ((last 'NO-ANSWER)) (let ((d (read p))) (if (eof-object? d) last (loop d))))))))))
(define local-ends (ends store))
(want "RC-9 the path on the local route: malformed-cursor, exit 1, nothing written"
      (list (command! "local" "THEOURGIA_LOCAL=1" "D1" (cursor (by-path W) (end-seq store W))) (equal? (ends store) local-ends))
      (list (list 1 malformed) #t))
(define served (caught (serve-for! root store #f "")))
(define served-pids (length (serve-pids store)))
(define through (command! "daemon" "" "D2" (cursor (by-path W) (end-seq store W))))
(define through-named (command! "named" "" "D3" (cursor W (end-seq store W))))
(define still-pids (length (serve-pids store)))
(define served-ends (ends store))
(stop-daemon! store)
(want "RC-9 the path through a daemon: malformed-cursor, exit 1; the writer's name through it is written, the one record"
      (list served-pids still-pids through (car through-named) (shape (cadr through-named))
            (- (cdr (assoc W served-ends)) (cdr (assoc W local-ends))))
      (list 1 1 (list 1 malformed) 0 '(ok new) 1))
(printf "the daemon's start: ~s\n" served)

(system (string-append "rm -rf '" root "' '" sock-root "'"))
(printf "\n~a failures\nrows: ~a\nreq-cursor complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
