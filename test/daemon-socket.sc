#!r6rs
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

;; What the daemon will and will not remove from its socket path.
;;
;; NEVER: IT UNLINKS ONLY A SOCKET, and the test for that is `stat`'s type
;; bits. It used to be "a regular file or a directory is somebody else's,
;; everything else may go" -- and those are not complements. A fifo is
;; neither, measured, so it fell through and was removed.
;;
;; NOTE: AND THE OFFSET OF `st_mode` IS PER PLATFORM, not derivable at run
;; time. `file-is-socket?` carries three of them. The first section here
;; is what catches a wrong one: four kinds of thing on one path, each
;; asked about. On a platform whose offset is wrong these rows fail,
;; instead of the daemon silently deleting something it does not own.

(import (chezscheme)
        (only (theourgia ffi) file-is-socket? file-is-regular? file-is-directory? path-device-inode)
        (only (theourgia client) socket-path serve-log-path))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")

(define bad 0)
(define rows 0)
(define (want-1 label got expected)
  (set! rows (+ rows 1))
  (if (equal? got expected)
      (printf "ok ~a\n" label)
      (begin (set! bad (+ bad 1)) (printf "FAIL ~a: ~s WANT ~s\n" label got expected))))
(define-syntax caught
  (syntax-rules ()
    ((_ e0)
     (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e))
                                     (condition-message e) e))))
       e0))))
(include "signal-send.ss")
(define-syntax want
  (syntax-rules ()
    ((_ label got expect) (with-expected label expect (x) (want-1 label (caught got) (caught x))))))

(define libs (getenv "CHEZSCHEMELIBDIRS"))
(define exts (getenv "CHEZSCHEMELIBEXTS"))

;; SCRATCH PATHS LIVE UNDER THE RUNNER'S TWO ROOTS: files and
;; directories under THEOURGIA_TEST_ROOT, socket paths under
;; THEOURGIA_TEST_SOCK, which is short enough for one. Run alone, without
;; them, a path falls back to /tmp as it always did.
(define scratch-base
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (if (and (string? v) (> (string-length v) 0)) v "/tmp")))
(define socket-base
  (let ((v (getenv "THEOURGIA_TEST_SOCK")))
    (if (and (string? v) (> (string-length v) 0)) v "/tmp")))

(define here (string-append scratch-base "/dsock-" (number->string (get-process-id))))
(define sock-here (string-append socket-base "/dsock-" (number->string (get-process-id))))

(define (file-text path)
  (if (not (file-exists? path)) ""
      (let ((t (call-with-input-file path get-string-all))) (if (string? t) t ""))))

(define (contains? text needle)
  (let ((n (string-length needle)) (m (string-length text)))
    (let loop ((i 0))
      (cond ((> (+ i n) m) #f)
            ((string=? (substring text i (+ i n)) needle) #t)
            (else (loop (+ i 1)))))))

(system (string-append "rm -rf " here " " sock-here "; mkdir -p " here "/store " sock-here))

;; ---- the predicate, against all four kinds ------------------------------------
;;
;; NEVER: ALL FOUR, ON ONE PATH, IN TURN. Asking only about a socket would
;; pass for a predicate that answers #t to everything.
(define (kinds-of name make)
  (let ((p (string-append sock-here "/" name)))
    (system (string-append "rm -rf " p))
    (system (make p))
    (list (file-is-socket? p) (file-is-regular? p) (file-is-directory? p))))

(want "DS-1 a socket is a socket"
      (kinds-of "s" (lambda (p) (string-append
                                  "python3 -c \"import socket,sys; s=socket.socket(socket.AF_UNIX); s.bind(sys.argv[1])\" " p)))
      '(#t #f #f))

;; KEY: THE ROW THE CHANGE IS FOR. A fifo answers #f to BOTH of the
;; questions the old guard asked, so it was treated as removable.
(want "DS-1 a fifo is none of the three, which is why the old test let it through"
      (kinds-of "f" (lambda (p) (string-append "mkfifo " p)))
      '(#f #f #f))

(want "DS-1 a regular file is a regular file"
      (kinds-of "r" (lambda (p) (string-append "touch " p)))
      '(#f #t #f))

(want "DS-1 a directory is a directory"
      (kinds-of "d" (lambda (p) (string-append "mkdir -p " p)))
      '(#f #f #t))

;; ---- and what the daemon does with each ---------------------------------------
;;
;; NOTE: A SHORT PATH: `sun_path` holds 104 bytes, and this suite's usual
;; scratch directory is longer -- a daemon there reports `listener-down`
;; and looks broken for a reason that has nothing to do with this row.
(define (serve-onto path)
  (let ((out (string-append here "/serve.txt")))
    (system (string-append "rm -f " out))
    ;; NOTE: THE ASSIGNMENTS GO INSIDE THE SUBSHELL. `VAR=x ( cmd & )` is a
    ;; syntax error, and the shell reports it on stderr while `system`
    ;; returns as though something ran -- the rows then read "the daemon
    ;; said nothing", which looks like a daemon that failed to start.
    (system (string-append
              "( CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
              "scheme --script ../theourgiad.sc serve " here "/store --socket " path
              " > " out " 2>&1 & echo $! > " here "/pid )"))
    ;; $! IS REGISTERED RIGHT AFTER THE SPAWN (test/signal-send.ss), so the
    ;; stop below reaches this daemon or, if it has already exited, nothing.
    (started! (pid-of-file (string-append here "/pid")))
    (system "sleep 4")
    (let ((said (file-text out)))
      (signal! (pid-of-file (string-append here "/pid")) "TERM")
      (system "sleep 1")
      said)))

(system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' THEOURGIA_LOCAL=1 "
                       "scheme --script ../core.sc init --store " here "/store --wire > /dev/null 2>&1"))

;; NEVER: A FIFO ON THE PATH IS NOT THIS DAEMON'S TO REMOVE. Before the
;; change it was unlinked and the daemon started on top of it.
(define fifo (string-append socket-base "/dsf-" (number->string (get-process-id))))
(system (string-append "rm -f " fifo "; mkfifo " fifo))
(define fifo-said (serve-onto fifo))

(want "DS-2 a fifo on the socket path is refused, and survives"
      (list (if (contains? fifo-said "serve-path-occupied") 'refused (list 'said fifo-said))
            (if (file-exists? fifo) 'and-still-there 'DELETED-IT))
      '(refused and-still-there))

(system (string-append "rm -f " fifo))

;; NEVER: TWIN: AND A STALE SOCKET IS STILL CLEARED. Without this row the one
;; above is satisfied by a daemon that refuses every path it finds
;; occupied -- which would mean a crashed daemon's leftover socket stopped
;; the next one for ever.
(define stale (string-append socket-base "/dss-" (number->string (get-process-id))))
(system (string-append "rm -f " stale))
(system (string-append "python3 -c \"import socket,sys; s=socket.socket(socket.AF_UNIX); s.bind(sys.argv[1])\" " stale))

(want "DS-2 TWIN: a leftover socket nobody holds is cleared and served"
      (let ((said (serve-onto stale)))
        (if (contains? said "(serving ") 'took-it-over (list 'said said)))
      'took-it-over)

(system (string-append "rm -f " stale))

;; NEVER: AND A REGULAR FILE IS STILL REFUSED, which is the case the original
;; guard was written for and must not be lost.
(define plain (string-append socket-base "/dsp-" (number->string (get-process-id))))
(system (string-append "rm -f " plain "; touch " plain))

(want "DS-2 a regular file on the socket path is refused, and survives"
      (let ((said (serve-onto plain)))
        (list (if (contains? said "serve-path-occupied") 'refused (list 'said said))
              (if (file-exists? plain) 'and-still-there 'DELETED-IT)))
      '(refused and-still-there))

;; ---- DS-3 a daemon that cannot bind never said it was serving ------------
;;
;; KEY: THE ABSENCE IS THE ASSERTION. `(serving ...)` used to be reported
;; when the listener PROCESS was spawned, which is before `listen!` is
;; called -- so a daemon that could not bind printed
;;
;;   (serving (store "...") (socket "..."))
;;   (exiting (reason listener-down))
;;
;; in that order, and the first line is the one a caller waits for and
;; believes. It is now reported on the `bound` message the listener sends
;; after `listen!` returns.
;;
;; NEVER: A ROW THAT ONLY LOOKED FOR THE `exiting` LINE WOULD STILL PASS with
;; the old order: both lines were there. What has to be true is that the
;; first one is NOT.
;;
;; NOTE: AND THE PATH HAS TO BE ONE THAT FAILS AT `bind`, NOT ONE THAT IS
;; REFUSED BEFORE IT. Written first against a REGULAR FILE, this row
;; stayed green under the old order -- an occupied path is refused before
;; any listener is spawned, so `serving` was never printed either way and
;; the row measured nothing. The seed is what said so. A path longer than
;; `sun_path` used to be the shape, and is no longer: a start now refuses a
;; path with no room for its private name `<socket>.d/<pid>` before anything
;; is made. So the bind is made to fail in the kernel instead: the daemon is
;; held at the `bind` stage, after it made and published its own namespace
;; directory, the directory is made unwritable, and the bind into it fails.
(define (serve-failing-bind path)
  (let ((out (string-append here "/serve.txt"))
        (rel (string-append here "/bind-rel")))
    (system (string-append "rm -f " out " " rel " " rel ".held"))
    (system (string-append
              "( CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
              "THEOURGIA_INJECT=on THEOURGIA_HOLD='bind:" rel "' "
              "scheme --script ../theourgiad.sc serve " here "/store --socket " path
              " > " out " 2>&1 & echo $! > " here "/pid )"))
    (started! (pid-of-file (string-append here "/pid")))
    (let wait ((i 0))
      (unless (or (file-exists? (string-append rel ".held")) (>= i 300))
        (system "sleep 0.05") (wait (+ i 1))))
    (system (string-append "chmod 500 " path ".d/ && touch " rel))
    (system "sleep 3")
    (let ((said (file-text out)))
      (signal! (pid-of-file (string-append here "/pid")) "TERM")
      (system (string-append "sleep 1; chmod 700 " path ".d/"))
      said)))

(want "DS-3 a start that cannot bind never announces that it is serving"
      (let ((said (serve-failing-bind (string-append sock-here "/unbindable.sock"))))
        (list (if (contains? said "(serving") 'ANNOUNCED-IT-ANYWAY 'never-said-it)
              (if (contains? said "listener-down") 'and-said-why (list 'said said))))
      '(never-said-it and-said-why))

;; TWIN: without it, "no serving line" is also true of a daemon that
;; printed nothing at all, and of a check reading the wrong file.
(want "DS-3 TWIN: a start that does bind announces it"
      (let ((said (serve-onto (string-append sock-here "/announced.sock"))))
        (if (contains? said "(serving") 'said-it (list 'said said)))
      'said-it)

(system (string-append "rm -f " plain))

;; ---- DS-4 a serve for a store that is not there creates nothing ----------------
;;
;; KEY: THE DAEMON'S OWN CHECK COMES BEFORE --detach, which opens the log,
;; and before the lock: a serve for a path holding no store answers
;; (error store-not-found (store <path>) (attempt <T>)), exit 75, with no
;; directory, log or lock made. UNDER --detach THE ANSWER GOES TO STDERR,
;; as detach-failed's does: a daemon a client spawned writes to the
;; client's own stdout, which carries one answer, the client's. In the
;; foreground it goes to stdout, read by whoever ran it.
(define (datums-of text)
  (let ((in (open-string-input-port text)))
    (let loop ((out '()))
      (let ((d (guard (e (#t (eof-object))) (read in))))
        (if (eof-object? d) (reverse out) (loop (cons d out)))))))
(define (error-datum text)
  (find (lambda (d) (and (pair? d) (eq? (car d) 'error))) (datums-of text)))
(define (entries-of dir)
  (if (file-directory? dir) (list-sort string<? (directory-list dir)) 'NO-DIRECTORY))
(define (dir-of path)
  (let loop ((i (- (string-length path) 1)))
    (if (char=? (string-ref path i) #\/) (substring path 0 i) (loop (- i 1)))))
;; -> (status stdout stderr) of one serve, run to its end
(define (serve-for tag run args)
  (let ((out (string-append here "/" tag ".out")) (err (string-append here "/" tag ".err"))
        (rcf (string-append here "/" tag ".rc")))
    (system (string-append "( CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' THEOURGIA_RUN=" run
                           " scheme --script ../theourgiad.sc serve " args " > " out " 2> " err " < /dev/null; echo $? > " rcf " )"))
    (list (let ((d (datums-of (file-text rcf)))) (and (pair? d) (car d))) (file-text out) (file-text err))))
;; the run directory and log a client would name for STORE under RUN
(define (key-paths store run)
  (let ((old (getenv "THEOURGIA_RUN")))
    (putenv "THEOURGIA_RUN" run)
    (let ((p (cons (dir-of (socket-path store)) (serve-log-path store))))
      (putenv "THEOURGIA_RUN" (or old ""))
      p)))
(define absent4 (string-append here "/absent4"))
(define run4 (string-append sock-here "/run4"))
(system (string-append "mkdir -p " run4))
(want "DS-4 --detach for a store that is not there: exit 75, stdout empty, the refusal on stderr, and no directory, log or lock"
      (let ((r (serve-for "ds4" run4 (string-append absent4 " --detach --log " (cdr (key-paths absent4 run4)) " --attempt t4"))))
        (list (car r) (cadr r) (error-datum (caddr r)) (entries-of run4)))
      (list 75 "" (list 'error 'store-not-found (list 'store absent4) '(attempt "t4")) '()))
(want "DS-4 in the foreground: exit 75, the refusal on stdout and none on stderr, nothing made"
      (let ((r (serve-for "ds4f" run4 (string-append absent4 " --attempt t4f"))))
        (list (car r) (error-datum (cadr r)) (error-datum (caddr r)) (entries-of run4)))
      (list 75 (list 'error 'store-not-found (list 'store absent4) '(attempt "t4f")) #f '()))
;; RESIDUE IS KEPT through this route too: a serve refused for an absent
;; store neither removes nor changes what an earlier start left.
(define (identity path)
  (list (call-with-values (lambda () (path-device-inode path)) list)
        (call-with-port (open-file-input-port path) get-bytevector-all)))
(let* ((absent4r (string-append here "/absent4r"))
       (paths (key-paths absent4r run4)) (key-dir (car paths))
       (names '(".socket.lock" "sentinel" "serve.log")))
  (system (string-append "mkdir -p " key-dir "; : > " key-dir "/.socket.lock; printf 'old log\\n' > "
                         key-dir "/serve.log; printf sentinel > " key-dir "/sentinel"))
  (let ((before (map (lambda (n) (identity (string-append key-dir "/" n))) names)))
    (want "DS-4 a refused --detach serve keeps what an earlier start left: the lock, the old log and a sentinel keep their identity and bytes"
          (let ((r (serve-for "ds4r" run4 (string-append absent4r " --detach --log " (cdr paths) " --attempt t4r"))))
            (list (car r) (and (error-datum (caddr r)) (cadr (error-datum (caddr r))))
                  (equal? before (map (lambda (n) (identity (string-append key-dir "/" n))) names))
                  (entries-of key-dir)))
          (list 75 'store-not-found #t names))))
;; ---- DS-5 a start that cannot ask about its store, under --detach ---------------
;;
;; KEY: THE TABLE'S REPORT BEFORE THE DETACH GOES WHERE THE REFUSAL DOES. A
;; store whose parent cannot be searched makes store-here? raise; the
;; failure is the table's (error unreadable ...), and under --detach it is
;; written to stderr, not to the stdout a client-spawned daemon shares with
;; its client. Nothing is made. The log named is a path under the run root,
;; not one derived from the store: deriving it resolves the store's path,
;; which is exactly what cannot be done here (the daemon meets the same
;; raise computing its socket, into the same table handler).
(let* ((locked (string-append here "/locked5")) (st (string-append locked "/store"))
       (run5 (string-append sock-here "/run5")))
  (system (string-append "mkdir -p " st " " run5 "; chmod 000 " locked))
  (want "DS-5 --detach with a store whose parent cannot be searched: exit 75, stdout empty, the unreadable report on stderr, nothing made"
        (let ((r (serve-for "ds5" run5 (string-append st " --detach --log " run5 "/k5/serve.log --attempt t5"))))
          (let ((d (error-datum (caddr r))))
            (list (car r) (cadr r) (and d (cadr d)) (and d (list-ref d (- (length d) 1))) (entries-of run5))))
        (list 75 "" 'unreadable '(attempt "t5") '()))
  (system (string-append "chmod 700 " locked)))

(system (string-append "rm -rf " here " " sock-here))
(printf "rows: ~a\n~a failures\ndaemon-socket complete\n" rows bad)
(exit (if (zero? bad) 0 1))
