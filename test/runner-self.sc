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

;; The runner, run on a directory of tiny fixtures, answers for what it
;; leaves behind and counts what it says it counts.
;;
;; Each case builds a small test directory -- copies of run-fixtures.sh,
;; env.sh and row-baseline-check.sh, an empty row baseline, and fixtures
;; written here, always of both kinds (.sc and .py), because the runner
;; runs an unmatched pattern as a file (design amendment 2, A2.8) -- and
;; runs the runner in it, in the background, on a base directory of its
;; own. Then it reads the runner's output and the file system. Design:
;; theourgos core/briefs/runner-hygiene-design.md with amendments 1 and 2.
;;
;; WHAT THE RUNNER SAYS IS CHECKED AGAINST WHAT A FIXTURE SAW. The roots
;; are read by an inner fixture from its own environment, and the runner's
;; lines are compared with those, so a runner that printed paths it did not
;; use would be red.
;;
;; Every process this file starts is stopped by its pid before the file
;; ends, and each one also stops by itself within 90 s.
;;
;; RS-5 kills its inner runner with SIGKILL, not SIGTERM: a handler can run
;; on TERM and tidy up, and the row asks what a run that could do nothing
;; leaves.
;;
;; GUARD ROWS ARE GREEN ON THE TREE BEFORE THIS CHANGE BY CONSTRUCTION: that
;; runner made no roots, so it could neither fail to remove them nor remove
;; someone else's. They go red for a runner that makes roots and gets that
;; wrong, which is the runner this change brings. Each is labelled GUARD.
;;
;; ON macOS THE ENVIRONMENT OF A SYSTEM BINARY (/bin, /usr/bin) IS NOT
;; VISIBLE, so a leaked /bin/sleep carries the token and cannot be counted
;; (design amendment 3). The row for a leaked process that is not scheme
;; therefore leaves a Homebrew python3, whose environment is visible.

(import (chezscheme))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")

(define bad 0)
(define rows 0)
(define (want-1 label got expected)
  (let ((ok (equal? got expected)))
    (unless ok (set! bad (+ bad 1)))
    (printf "~a ~a -> ~s~a\n" (if ok "ok  " "FAIL") label got
            (if ok "" (format "   WANT ~s" expected)))))
(define-syntax caught
  (syntax-rules ()
    ((_ e0)
     (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e))
                                     (condition-message e)
                                     e))))
       e0))))
(include "signal-send.ss")
(define-syntax want
  (syntax-rules ()
    ((_ label got expected)
     (begin (set! rows (+ rows 1))
            (with-expected label expected (x) (want-1 label (caught got) (caught x)))))))

(define root
  (string-append (let ((v (getenv "THEOURGIA_TEST_ROOT")))
                   (if (and (string? v) (> (string-length v) 0)) v "/tmp"))
                 "/runner-self-" (number->string (get-process-id))))
(when (file-exists? root)
  (assertion-violation 'runner-self "scratch directory already exists" root))
;; PATHS GO INTO SHELL COMMANDS UNQUOTED, so a root that would need quoting
;; is refused rather than half-used.
(let loop ((i 0))
  (when (< i (string-length root))
    (let ((c (string-ref root i)))
      (unless (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\/ #\. #\- #\_)))
        (assertion-violation 'runner-self "the scratch root needs quoting" root)))
    (loop (+ i 1))))
(system (string-append "mkdir -p " root))

;; ---- small tools -----------------------------------------------------------

(define (sh . parts) (system (apply string-append parts)))
(define (spit! path text)
  (call-with-output-file path (lambda (o) (put-string o text)) 'replace))
(define (slurp path)
  (if (file-exists? path)
      (call-with-input-file path
        (lambda (i) (let loop ((acc '()))
                      (let ((c (read-char i)))
                        (if (eof-object? c) (list->string (reverse acc)) (loop (cons c acc)))))))
      ""))
(define (read-datum path)
  (guard (e (#t #f))
    (and (file-exists? path) (call-with-input-file path read))))
(define (lines-of text)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((= i (string-length text))
           (reverse (if (> i start) (cons (substring text start i) acc) acc)))
          ((char=? (string-ref text i) #\newline)
           (loop (+ i 1) (+ i 1) (cons (substring text start i) acc)))
          (else (loop (+ i 1) start acc)))))
(define (starts-with? s p)
  (and (string? s) (>= (string-length s) (string-length p))
       (string=? p (substring s 0 (string-length p)))))
(define (contains? s w)
  (let loop ((i 0))
    (and (<= (+ i (string-length w)) (string-length s))
         (or (string=? w (substring s i (+ i (string-length w)))) (loop (+ i 1))))))
(define (basename p)
  (let loop ((i (- (string-length p) 1)))
    (cond ((< i 0) p)
          ((char=? (string-ref p i) #\/) (substring p (+ i 1) (string-length p)))
          (else (loop (- i 1))))))
(define (pause-tenths n)
  (sleep (make-time 'time-duration (* (remainder n 10) 100000000) (quotient n 10))))
;; Waits up to `secs` for `path` to exist; answers whether it does.
(define (await path secs)
  (let loop ((k 0))
    (cond ((file-exists? path) #t)
          ((> k (* 10 secs)) #f)
          (else (pause-tenths 1) (loop (+ k 1))))))
;; (stop-pid! file): KILL the pid FILE holds through signal!, so only while it
;; is the process registered under it (test/signal-send.ss); a file with no
;; pid sends nothing. Most of these processes have ended by the time a case
;; tidies up, which is why the send is checked.
(define (stop-pid! file)
  (let ((pid (pid-of-file file)))
    (when pid (signal! pid "9"))))
;; (pid-registered! file) -> the pid FILE holds, registered with started!.
;;
;; NEVER: A REGISTRATION AFTER THE RUN HAS FINISHED. A pid is registered while
;; its process is expected to be running: the file is awaited right after the
;; inner run starts (or right after the spawn), never read first once the run
;; is over, since by then the process may have ended and its pid be another
;; process's, and registering that one would authorise the KILL the check is
;; there to stop. A registration just before the send is no check at all.
;;
;; The file is waited for (up to 120 s), and then the number in it: the
;; process writes the file itself, so the file can exist a moment before the
;; number is in it (up to a second).
(define (pid-registered! file)
  (await file 120)
  (let loop ((k 0))
    (let ((pid (pid-of-file file)))
      (if (or pid (>= k 10))
          (started! pid)
          (begin (pause-tenths 1) (loop (+ k 1)))))))
(define (entries dir)
  (if (file-directory? dir) (list-sort string<? (directory-list dir)) '()))
(define (ths-now)
  (filter (lambda (n) (starts-with? n "ths.")) (entries "/tmp")))
;; THE RUNNER'S PRIVATE SNAPSHOT DIRECTORY is made with mktemp -t under
;; $TMPDIR (or /tmp), named ths-snap.<token>.<random> (design amendment 4 and
;; the code session's reading: a bare mktemp name left an unnamed directory
;; behind a SIGKILLed run). Full paths of those carrying `token`.
(define tmp-base
  (let ((t (or (getenv "TMPDIR") "/tmp")))
    (if (and (> (string-length t) 1) (char=? #\/ (string-ref t (- (string-length t) 1))))
        (substring t 0 (- (string-length t) 1))
        t)))
(define (snap-dirs token)
  (if (and (string? token) (> (string-length token) 0))
      (map (lambda (n) (string-append tmp-base "/" n))
           (filter (lambda (n) (starts-with? n (string-append "ths-snap." token ".")))
                   (entries tmp-base)))
      '()))
(define (mode-of path)
  (sh "stat -f %Lp " path " > " root "/mode.txt 2>/dev/null")
  (read-datum (string-append root "/mode.txt")))

;; ---- the inner fixtures ------------------------------------------------------

;; the body of a witness fixture NAME: it writes a child under the run root
;; that runs kept-prefix's check, violating when VIOLATE?, its error port sent
;; to /dev/null; when OWN?, the child is given a witness directory of the
;; fixture's own, which the fixture then reads and reports
(define (witness-child-text name violate? own?)
  (string-append
    "(define child (string-append (getenv \"THEOURGIA_TEST_ROOT\") \"/" name "-child.ss\"))\n"
    "(define own (string-append (getenv \"THEOURGIA_TEST_ROOT\") \"/" name "-own\"))\n"
    "(call-with-output-file child (lambda (p) (write '(import (chezscheme) (theourgia degeneracy)) p)\n"
    "  (write '(guard (e (#t #f)) (degeneracy-check kept-prefix "
    (if violate? "(assertion-violation 'stand-in \"a stand-in violation\")" "(void)")
    ")) p)) 'replace)\n"
    (if own? "(system (string-append \"mkdir -p '\" own \"'\"))\n" "")
    "(system (string-append \"THEOURGIA_DEGENERACY=only:kept-prefix "
    (if own? "THEOURGIA_DEGENERACY_WITNESS='\" own \"' " "")
    "scheme --script '\" child \"' 2>/dev/null\"))\n"
    (if own?
        (string-append "(printf \"" name ": its own directory holds ~s~%\" (list (length (directory-list own)) "
                       "(apply string-append (map (lambda (f) (call-with-input-file (string-append own \"/\" f) get-string-all)) (directory-list own)))))\n")
        "")))
(define (scheme-fixture name body)
  (cons (string-append name ".sc")
        (string-append "(import (chezscheme))\n" body
                       "(printf \"0 failures~%" name " complete~%\")\n")))
(define wait-for-go
  (string-append
    "(let loop ((k 0))\n"
    "  (unless (or (file-exists? \"go\") (> k 900))\n"
    "    (sleep (make-time 'time-duration 100000000 0))\n"
    "    (loop (+ k 1))))\n"))
(define (await-file name)
  (string-append
    "(let loop ((k 0))\n"
    "  (unless (or (file-exists? \"" name "\") (> k 300))\n"
    "    (sleep (make-time 'time-duration 100000000 0))\n"
    "    (loop (+ k 1))))\n"))
;; the body of a fixture that runs WRITES with d its witness directory (the
;; empty string in a preflight, which has none) and then waits to be stopped
(define (signal-witness-text writes)
  (string-append
    "(define d (or (getenv \"THEOURGIA_DEGENERACY_WITNESS\") \"\"))\n"
    writes
    "(call-with-output-file \"wait.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
    "(call-with-output-file \"started\" (lambda (o) (write 1 o)) 'replace)\n"
    wait-for-go))
(define fixture-texts
  (list
    (cons "ok.py" "print(\"0 failures\")\nprint(\"ok complete\")\n")
    (cons "redpy.py" "print(\"1 failures\")\nprint(\"redpy complete\")\n")
    ;; A PROBE: it prints a usage line and stops, which is how the runner
    ;; tells a probe from a fixture. It is not a python fixture that ran.
    (cons "probepy.py" "import sys\nprint(\"usage: probepy <input>\")\nsys.exit(2)\n")
    (scheme-fixture "green" "")
    ;; A ROW THAT COULD NOT BE ESTABLISHED: one VOID line, no failure.
    (scheme-fixture "void" "(printf \"VOID somerow: the instrument did not see its own control~%\")\n")
    ;; A FIXTURE THAT COUNTS ROWS, which the empty table does not list.
    (scheme-fixture "rowsy" "(printf \"ok one~%rows: 1~%\")\n")
    (cons "red.sc" "(import (chezscheme))\n(printf \"1 failures~%red complete~%\")\n")
    ;; A LONE FAILURE LINE: counters 0 and the sentinel present, and one line
    ;; on the error port beginning FAIL, after an unfinished line on the other
    ;; port, as degeneracy-check writes one (degeneracy.sc)
    (cons "failline.sc"
          (string-append
            "(import (chezscheme))\n"
            "(display \"unfinished, no newline\")\n(flush-output-port (current-output-port))\n"
            "(let ((p (console-error-port))) (put-string p \"\\nFAIL degeneracy: stand-in: a line alone\\n\") (flush-output-port p))\n"
            "(printf \"~%0 failures~%failline complete~%\")\n"))
    ;; THE DEGENERACY WITNESS. Each of these starts a child that loads
    ;; (theourgia degeneracy) with one check on; the child's error port goes to
    ;; /dev/null, so nothing of it reaches the fixture's output, and only the
    ;; line written into THEOURGIA_DEGENERACY_WITNESS can make the fixture red.
    ;; witnessred: the child violates, with the directory the runner named.
    (scheme-fixture "witnessred" (witness-child-text "witnessred" #t #f))
    ;; witnessquiet: the child runs the check and does not violate.
    (scheme-fixture "witnessquiet" (witness-child-text "witnessquiet" #f #f))
    ;; witnessown: the child violates with a directory of the fixture's own,
    ;; which the fixture reads: one line there, and the fixture is green.
    (scheme-fixture "witnessown" (witness-child-text "witnessown" #t #t))
    ;; witnessunread: a line the runner cannot read (its file made unreadable):
    ;; red with witness=UNREAD, never counted as an empty witness.
    (scheme-fixture "witnessunread"
      (string-append
        "(define d (getenv \"THEOURGIA_DEGENERACY_WITNESS\"))\n"
        "(call-with-output-file (string-append d \"/1\") (lambda (p) (display \"FAIL degeneracy: stand-in: unread\\n\" p)))\n"
        "(system (string-append \"chmod 000 '\" d \"/1'\"))\n"))
    ;; witnesscount: one witness line, which a grep shim (RS-W count) then
    ;; refuses to count.
    (scheme-fixture "witnesscount"
      "(call-with-output-file (string-append (getenv \"THEOURGIA_DEGENERACY_WITNESS\") \"/1\") (lambda (p) (display \"FAIL degeneracy: stand-in: uncounted\\n\" p)))\n")
    ;; late1 leaves the path of its directory under the run root; late2, run
    ;; after it, writes a failure line into THAT directory -- a line arriving
    ;; after late1 ended -- and says whether its own directory is another.
    (scheme-fixture "late1"
      "(call-with-output-file (string-append (getenv \"THEOURGIA_TEST_ROOT\") \"/late1.dir\") (lambda (p) (write (getenv \"THEOURGIA_DEGENERACY_WITNESS\") p)) 'replace)\n")
    (scheme-fixture "late2"
      (string-append
        "(define first (call-with-input-file (string-append (getenv \"THEOURGIA_TEST_ROOT\") \"/late1.dir\") read))\n"
        "(call-with-output-file (string-append first \"/late\") (lambda (p) (display \"FAIL degeneracy: stand-in: a late line\\n\" p)) 'append)\n"
        "(printf \"late2: its own directory is another: ~s~%\" (not (equal? first (getenv \"THEOURGIA_DEGENERACY_WITNESS\"))))\n"))
    ;; TWO FIXTURES THAT DEFINE want: one evaluates the expected value bare,
    ;; one through the guard (expected.ss). The runner names the first and not
    ;; the second.
    (scheme-fixture "want-bare"
      (string-append
        "(define (want-1 n g e) (printf \"ok ~a~%\" n))\n"
        "(define-syntax caught\n  (syntax-rules () ((_ e0) (guard (x (#t (list 'RAISED x))) e0))))\n"
        "(define-syntax want\n  (syntax-rules () ((_ n g e) (want-1 n (caught g) e))))\n"
        "(want \"one\" 1 1)\n"))
    (scheme-fixture "want-guarded"
      (string-append
        "(define (want-1 n g e) (printf \"ok ~a~%\" n))\n"
        "(define-syntax caught\n  (syntax-rules () ((_ e0) (guard (x (#t (list 'RAISED x))) e0))))\n"
        "(include \"expected.ss\")\n"
        "(define-syntax want\n  (syntax-rules () ((_ n g e) (with-expected n e (x) (want-1 n (caught g) x)))))\n"
        "\n(want \"one\" 1 1)\n"))
    ;; THE GUARD MENTIONED, NOT USED: the include, and (with-expected in a
    ;; comment, while want itself evaluates the expected value bare.
    (scheme-fixture "want-mention"
      (string-append
        "(define (want-1 n g e) (printf \"ok ~a~%\" n))\n"
        "(define-syntax caught\n  (syntax-rules () ((_ e0) (guard (x (#t (list 'RAISED x))) e0))))\n"
        "(include \"expected.ss\")\n"
        ";; (with-expected is not used below\n"
        "(define-syntax want\n  (syntax-rules () ((_ n g e) (want-1 n (caught g) e))))\n"
        "\n(want \"one\" 1 1)\n"))
    ;; THE COMPUTED VALUE BARE, the expected value guarded: want-1's second
    ;; argument is what the runner asks about, not a guard elsewhere in want.
    (scheme-fixture "want-gotbare"
      (string-append
        "(define (want-1 n g e) (printf \"ok ~a~%\" n))\n"
        "(define-syntax caught\n  (syntax-rules () ((_ e0) (guard (x (#t (list 'RAISED x))) e0))))\n"
        "(include \"expected.ss\")\n"
        "(define-syntax want\n  (syntax-rules () ((_ n g e) (with-expected n e (x) (want-1 n g (caught x))))))\n"
        "(want \"one\" 1 1)\n"))
    ;; THE COMPUTED VALUE GUARDED ANOTHER WAY (as context-stale's tolerant):
    ;; no `caught` definition, and guarded all the same.
    (scheme-fixture "want-tolerant"
      (string-append
        "(define (want-1 n g e) (printf \"ok ~a~%\" n))\n"
        "(define-syntax tolerant\n  (syntax-rules () ((_ e0) (guard (x (#t (list 'TOLERATED x))) e0))))\n"
        "(include \"expected.ss\")\n"
        "(define-syntax want\n  (syntax-rules () ((_ n g e) (with-expected n e (x) (want-1 n (tolerant g) x)))))\n"
        "\n(want \"one\" 1 1)\n"))
    ;; What the runner handed its fixtures, read from the fixture's own
    ;; environment; and a marker file written into each root, so "removed"
    ;; is about roots that held something.
    (scheme-fixture "probe-roots"
      (string-append
        "(define (v n) (or (getenv n) \"\"))\n"
        "(define troot (v \"THEOURGIA_TEST_ROOT\"))\n"
        "(define tsock (v \"THEOURGIA_TEST_SOCK\"))\n"
        "(define (mark! d) (and (> (string-length d) 0) (file-directory? d)\n"
        "  (begin (call-with-output-file (string-append d \"/probe-mark\") (lambda (o) (write 1 o)) 'replace) #t)))\n"
        "(define marked (list (mark! troot) (mark! tsock)))\n"
        "(call-with-output-file \"roots.txt\"\n"
        "  (lambda (o) (write (list troot tsock marked (v \"THEOURGIA_SUITE_TOKEN\")) o))\n"
        "  'replace)\n"))
    ;; Holds the run open until the outer file says go (at most 90 s).
    (scheme-fixture "wait"
      (string-append
        "(call-with-output-file \"wait.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
        "(call-with-output-file \"started\" (lambda (o) (write 1 o)) 'replace)\n"
        wait-for-go))
    ;; THE WITNESS ON A SIGNAL (RS-W signal): each holds the run open as wait does,
    ;; after writing into the witness directory the runner named: one line, one
    ;; line in a file then made unreadable, or nothing.
    (scheme-fixture "sigwitone" (signal-witness-text "(call-with-output-file (string-append d \"/1\") (lambda (p) (display \"FAIL degeneracy: stand-in: before the signal\\n\" p)))\n"))
    (scheme-fixture "sigwitunread"
      (signal-witness-text
        (string-append
          "(call-with-output-file (string-append d \"/1\") (lambda (p) (display \"FAIL degeneracy: stand-in: before the signal\\n\" p)))\n"
          "(system (string-append \"chmod 000 '\" d \"/1'\"))\n")))
    (scheme-fixture "sigwitnone" (signal-witness-text ""))
    ;; Writes one line, arms the sed shim (RS-W signal, the result's window) and
    ;; ends: the shim holds the runner where it reads this launch's result.
    (scheme-fixture "sigwitresult"
      (string-append
        "(call-with-output-file (string-append (getenv \"THEOURGIA_DEGENERACY_WITNESS\") \"/1\") (lambda (p) (display \"FAIL degeneracy: stand-in: before the signal\\n\" p)))\n"
        "(call-with-output-file \"sed-armed\" (lambda (o) (write 1 o)) 'replace)\n"))
    ;; The same, under the name of the runner's second preflight.
    (scheme-fixture "structure" (signal-witness-text ""))
    ;; Leaves a scheme process behind, started from a shell.
    (scheme-fixture "leaker"
      (string-append
        "(system \"scheme --script sleeper.ss > /dev/null 2>&1 < /dev/null &\")\n"
        (await-file "sleeper.pid")))
    ;; Leaves a scheme process behind the way the product starts a daemon:
    ;; posix_spawnp, and the child calls setsid.
    (scheme-fixture "leakspawn"
      (string-append
        "(define spawn! (eval 'spawn-detached! (environment '(theourgia ffi))))\n"
        "(spawn! (list \"scheme\" \"--script\" \"sleeper2.ss\"))\n"
        (await-file "sleeper2.pid")))
    ;; The same, with a newline inside its command line.
    (scheme-fixture "leakline"
      (string-append
        "(define spawn! (eval 'spawn-detached! (environment '(theourgia ffi))))\n"
        "(spawn! (list \"scheme\" \"--script\" \"sleeper2.ss\" \"first\\nsecond\"))\n"
        (await-file "sleeper2.pid")))
    ;; Leaves a process behind that is not scheme.
    (scheme-fixture "leaksh"
      "(system \"python3 -c 'import os, time; os.setsid(); time.sleep(90)' > /dev/null 2>&1 < /dev/null & echo $! > sleepsh.pid\")\n")
    ;; Makes the run's base unsearchable, as the last .sc fixture, so the
    ;; runner cannot remove its scratch root and cannot see that it failed to.
    (scheme-fixture "zz-lockbase"
      (string-append
        "(define r (or (getenv \"THEOURGIA_TEST_ROOT\") \"\"))\n"
        "(define base (let loop ((i (- (string-length r) 1)))\n"
        "  (cond ((< i 1) #f) ((char=? (string-ref r i) #\\/) (substring r 0 i)) (else (loop (- i 1))))))\n"
        "(call-with-output-file \"locked.txt\" (lambda (o) (write (list r base) o)) 'replace)\n"
        ";; ONLY A RUN ROOT'S PARENT: a runner that hands over no run-<token>\n"
        ";; directory gets nothing locked, because its parent is someone else's.\n"
        "(define run-root? (let loop ((i (- (string-length r) 1)))\n"
        "  (cond ((< i 0) #f) ((char=? (string-ref r i) #\\/)\n"
        "         (let ((n (substring r (+ i 1) (string-length r))))\n"
        "           (and (> (string-length n) 4) (string=? (substring n 0 4) \"run-\"))))\n"
        "        (else (loop (- i 1))))))\n"
        "(when (and base run-root?) (system (string-append \"chmod 000 \" base)))\n"))
    ;; Makes a file INSIDE the run root immutable (chflags uchg), beside
    ;; witness/ and not above it: the runner's chmod -R before its removal does
    ;; not undo that flag, so the root cannot be removed, while the fixture's
    ;; witness stays readable and the fixture is green.
    (scheme-fixture "zz-locksub"
      (string-append
        "(define r (or (getenv \"THEOURGIA_TEST_ROOT\") \"\"))\n"
        "(call-with-output-file \"lockedsub.txt\" (lambda (o) (write r o)) 'replace)\n"
        "(when (> (string-length r) 0)\n"
        "  (system (string-append \"mkdir -p '\" r \"/locked' && : > '\" r \"/locked/f' && chflags uchg '\" r \"/locked/f'\")))\n"))
    ;; Makes the socket root unsearchable, as the last .sc fixture.
    (scheme-fixture "zz-locksock"
      (string-append
        "(define d (or (getenv \"THEOURGIA_TEST_SOCK\") \"\"))\n"
        "(call-with-output-file \"lockedsock.txt\" (lambda (o) (write d o)) 'replace)\n"
        "(when (and (> (string-length d) 9) (string=? (substring d 0 9) \"/tmp/ths.\"))\n"
        "  (system (string-append \"chmod 000 \" d)))\n"))
    ;; Holds the run open until go, then -- a fixture still running after its
    ;; runner is gone -- writes into the scratch root it was handed.
    (scheme-fixture "wait-late"
      (string-append
        "(call-with-output-file \"wait.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
        "(call-with-output-file \"started\" (lambda (o) (write 1 o)) 'replace)\n"
        wait-for-go
        "(let ((r (getenv \"THEOURGIA_TEST_ROOT\")))\n"
        "  (when (and r (> (string-length r) 0))\n"
        "    (system (string-append \"mkdir -p \" r \"/late && echo 1 > \" r \"/late/mark\"))))\n"))
    ;; A fixture that makes itself a session leader, as a daemon does.
    (cons "setsid.py"
          (string-append
            "import os\n"
            "try:\n"
            "    os.setsid()\n"
            "    r = 'ok'\n"
            "except OSError as e:\n"
            "    r = 'refused %d' % e.errno\n"
            "open('setsid.txt', 'w').write(r)\n"
            "print('0 failures')\n"
            "print('setsid complete')\n"))
    ;; A fixture that leaves a member in its own group (no setsid).
    (scheme-fixture "leavegroup"
      "(system \"sleep 60 > /dev/null 2>&1 < /dev/null & echo $! > lg.pid\")\n")
    ;; A fixture that reports whether the runner's marker reached it.
    (scheme-fixture "marker"
      "(call-with-output-file \"marker.txt\" (lambda (o) (write (or (getenv \"THEOURGIA_RUNNER_NORMALISED\") \"\") o)) 'replace)\n")
    ;; A fixture that reports what its standard input is.
    (cons "stdin.py"
          (string-append
            "import os, stat\n"
            "st = os.fstat(0)\n"
            "dn = os.stat('/dev/null')\n"
            "r = 'null' if (stat.S_ISCHR(st.st_mode) and st.st_rdev == dn.st_rdev) else 'other'\n"
            "open('stdin.txt', 'w').write(r)\n"
            "print('0 failures')\n"
            "print('stdin complete')\n"))
    ;; A fixture that reports how it found SIGINT when it started.
    (cons "sigint.py"
          (string-append
            "import signal\n"
            "r = 'ignored' if signal.getsignal(signal.SIGINT) == signal.SIG_IGN else 'default'\n"
            "open('sigint.txt', 'w').write(r)\n"
            "print('0 failures')\n"
            "print('sigint complete')\n"))
    ;; A fixture whose child ignores TERM, then holds the run until go.
    (scheme-fixture "termchild"
      (string-append
        "(system \"sh -c 'trap \\\"\\\" TERM; echo $$ > tchild.pid; exec sleep 60' > /dev/null 2>&1 < /dev/null &\")\n"
        (await-file "tchild.pid")
        "(call-with-output-file \"started\" (lambda (o) (write 1 o)) 'replace)\n"
        wait-for-go))
    ;; Arms the failing awk of RS-11d, as the last .sc fixture.
    (scheme-fixture "zz-armawk"
      "(call-with-output-file \"awk-armed\" (lambda (o) (write 1 o)) 'replace)\n")
    ;; Binds a real unix socket with a 60-byte name under the socket root.
    (cons "bind.py"
          (string-append
            "import os, socket\n"
            "d = os.environ.get('THEOURGIA_TEST_SOCK', '')\n"
            "p = os.path.join(d, 'b' * 55 + '.sock')\n"
            "ok = False\n"
            "try:\n"
            "    s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)\n"
            "    s.bind(p)\n"
            "    s.close()\n"
            "    os.unlink(p)\n"
            "    ok = len(d) > 0\n"
            "except OSError:\n"
            "    ok = False\n"
            "open('bind.txt', 'w').write('bound' if ok else 'not-bound')\n"
            "print('0 failures')\n"
            "print('bind complete')\n"))))
;; NOT FIXTURES: `.ss` and `.sh`, which the runner does not run.
(define helper-texts
  (list
    ;; A PREFLIGHT, which the runner runs before any fixture when the file is
    ;; there: it starts a writer that, six seconds on, writes into the scratch
    ;; root, and then holds the run for thirty seconds.
    (cons "slow-preflight.ss"
          (string-append
            "(import (chezscheme))\n"
            "(call-with-output-file \"pre.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
            "(call-with-output-file \"pre-root.txt\" (lambda (o) (write (or (getenv \"THEOURGIA_TEST_ROOT\") \"\") o)) 'replace)\n"
            "(system \"sh -c 'echo $$ > writer.pid; sleep 6; mkdir -p \\\"$THEOURGIA_TEST_ROOT/late\\\"' > /dev/null 2>&1 < /dev/null &\")\n"
            "(call-with-output-file \"pre-started\" (lambda (o) (write 1 o)) 'replace)\n"
            "(sleep (make-time 'time-duration 0 30))\n"
            "(printf \"0 failures~%expansion-branches complete~%\")\n"))
    ;; A LEAVER: it leaves the fixture's group with setsid, so the launcher
    ;; does not stop it and only the token count at the end can find it.
    (cons "sleeper.ss"
          (string-append
            "(import (chezscheme))\n"
            "((eval 'setsid! (environment '(theourgia ffi))))\n"
            "(call-with-output-file \"sleeper.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
            "(sleep (make-time 'time-duration 0 90))\n"))
    (cons "sleeper2.ss"
          (string-append
            "(import (chezscheme))\n"
            "((eval 'setsid! (environment '(theourgia ffi))))\n"
            "(call-with-output-file \"sleeper2.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
            "(sleep (make-time 'time-duration 0 90))\n"))
    (cons "foreign.ss"
          (string-append
            "(import (chezscheme))\n"
            "(call-with-output-file \"foreign.pid\" (lambda (o) (write (get-process-id) o)) 'replace)\n"
            "(sleep (make-time 'time-duration 0 90))\n"))
    ;; Runs the runner in <dir> with THEOURGIA_TEST_ROOT = <base>, or with it
    ;; unset when <base> is "-"; records the runner's own pid, its output and
    ;; its exit status. A third argument replaces THEOURGIA_LIBDIR.
    (cons "drive.sh"
          (string-append
            "cd \"$1\" || exit 9\n"
            "if [ \"$2\" = - ]; then unset THEOURGIA_TEST_ROOT; else export THEOURGIA_TEST_ROOT=\"$2\"; fi\n"
            "if [ -n \"$3\" ] && [ \"$3\" != - ]; then export THEOURGIA_LIBDIR=\"$3\"; fi\n"
            "if [ -n \"$4\" ] && [ \"$4\" != - ]; then export PATH=\"$4:$PATH\"; fi\n"
            "if [ -n \"$5\" ] && [ \"$5\" != - ]; then export TMPDIR=\"$5\"; fi\n"
            ". ./env.sh\n"
            "if [ -n \"$DRIVE_IGNORE_TERM\" ]; then\n"
            "  perl -e '$SIG{TERM} = q(IGNORE); exec @ARGV' sh -c 'echo $$ > runner.pid; exec sh run-fixtures.sh out' > run.log 2>&1\n"
            "else\n"
            "  sh -c 'echo $$ > runner.pid; exec sh run-fixtures.sh out' > run.log 2>&1\n"
            "fi\n"
            "echo $? > run.rc\n"))))

(define case-n 0)
;; `(dir base)`: a fresh inner test directory holding the named fixtures.
(define (inner! names)
  (set! case-n (+ case-n 1))
  (let* ((dir (string-append root "/case" (number->string case-n)))
         (base (string-append root "/base" (number->string case-n))))
    (sh "mkdir -p " dir " " base)
    (for-each (lambda (f) (sh "cp " f " " dir "/" f))
              '("run-fixtures.sh" "env.sh" "row-baseline-check.sh"))
    ;; THE LAUNCHER GOES WITH THE RUNNER when this tree has one: the runner
    ;; calls ./launch.pl beside itself and refuses to start without it.
    (when (file-exists? "launch.pl") (sh "cp launch.pl " dir "/launch.pl"))
    ;; AND THE EXPECTED-VALUE GUARD, which a fixture defining want includes.
    (when (file-exists? "expected.ss") (sh "cp expected.ss " dir "/expected.ss"))
    (spit! (string-append dir "/rows-baseline.txt") "")
    (for-each (lambda (h) (spit! (string-append dir "/" (car h)) (cdr h))) helper-texts)
    (for-each (lambda (name)
                (let ((t (assoc name fixture-texts)))
                  (unless t (assertion-violation 'inner! "no such inner fixture" name))
                  (spit! (string-append dir "/" name) (cdr t))))
              names)
    (list dir base)))
;; Options: a base ("-" for unset), a THEOURGIA_LIBDIR ("-" to keep), a
;; directory to put first on PATH ("-" for none), a TMPDIR ("-" for the
;; ambient one), a file to give the runner as standard input (else
;; /dev/null), and #t to start the runner with TERM ignored.
(define (start! c . opts)
  (let ((opt (lambda (k) (and (> (length opts) k) (list-ref opts k)))))
    (sh (if (opt 5) "DRIVE_IGNORE_TERM=1 " "")
        "sh " (car c) "/drive.sh " (car c) " "
        (or (opt 0) (cadr c))
        " " (or (opt 1) "-")
        " " (or (opt 2) "-")
        " " (or (opt 3) "")
        " < " (or (opt 4) "/dev/null") " > /dev/null 2>&1 &")))
(define (finished? c secs) (await (string-append (car c) "/run.rc") secs))
(define (rc-of c) (read-datum (string-append (car c) "/run.rc")))
(define (run-log c) (slurp (string-append (car c) "/run.log")))
(define (roots-of c) (read-datum (string-append (car c) "/roots.txt")))
(define (go! c) (spit! (string-append (car c) "/go") "1"))
(define (leaked? c) (contains? (run-log c) "LEAKED-PROCESSES"))
;; The lines from the LEAKED-PROCESSES line up to the verdict.
(define (leak-lines c)
  (let loop ((ls (lines-of (run-log c))) (in? #f) (acc '()))
    (cond ((null? ls) (reverse acc))
          ((starts-with? (car ls) "LEAKED-PROCESSES") (loop (cdr ls) #t (cons (car ls) acc)))
          ((and in? (starts-with? (car ls) "REFUSING")) (reverse acc))
          (in? (loop (cdr ls) #t (cons (car ls) acc)))
          (else (loop (cdr ls) #f acc)))))
;; WHICH OF count_leaks' PLACES COUNTED, read from the line it announces itself
;; with; #f when the log holds none of them.
(define (leak-place c)
  (let ((log (run-log c)))
    (cond ((contains? log "leak count: machine-wide by executable name") "the count by name")
          ((contains? log "leak count: by this run's token, ") "the count by token without one of its own")
          ((contains? log "LEAKED-PROCESSES: ") "the count by token, the environment shown")
          (else #f))))
(define (word-in? line w)
  (let loop ((i 0))
    (and (<= (+ i (string-length w)) (string-length line))
         (or (and (string=? w (substring line i (+ i (string-length w))))
                  (or (= i 0) (not (char-numeric? (string-ref line (- i 1)))))
                  (or (= (+ i (string-length w)) (string-length line))
                      (not (char-numeric? (string-ref line (+ i (string-length w)))))))
             (loop (+ i 1))))))
;; Some leak line holds the pid, and that same line holds `text`.
(define (listed? c pid text)
  (and (integer? pid)
       (exists (lambda (l) (and (word-in? l (number->string pid)) (contains? l text)))
               (leak-lines c))))
(define (line-with c . words)
  (exists (lambda (l) (for-all (lambda (w) (contains? l w)) words)) (lines-of (run-log c))))
;; THE INNER RUN'S OWN ACCOUNT, for a row that went red. The inner run
;; lives in this fixture's scratch, which is removed; a red reading of its
;; exit code alone -- (#f 6 #f) -- said that it stopped and not why. These
;; are the lines that say why: the verdicts, the abort and the output it
;; quoted, the summary. Bounded, so a runaway log cannot swamp the line.
(define (inner-account c)
  ;; NOTE: `NOTE <fixture>:` lines are the launcher's own notes, copied from its
  ;; result file -- a watcher that could not block a signal, an anchor that
  ;; died. When the launcher wrote one, it is the nearest thing to a cause.
  (let ((marks '("REFUSING" "NOT ALL LAUNCHED" "ABORTED AT" "  | " "RESULT NOT READ"
                 "GROUP NOT READ" "OUTLIVED KILL" "LEFT IN GROUP" "NOTE " "fixtures run:")))
    (let loop ((ls (lines-of (run-log c))) (acc '()) (k 0))
      (cond ((or (null? ls) (>= k 40)) (cons 'inner (reverse acc)))
            ((exists (lambda (m) (starts-with? (car ls) m)) marks)
             (loop (cdr ls) (cons (car ls) acc) (+ k 1)))
            (else (loop (cdr ls) acc k))))))
;; The reading, and on red the inner account beside it.
(define (with-account c got expected)
  (if (equal? got expected) got (append got (list (inner-account c)))))

;; ============================================================================

(printf "== RS-1, RS-4, RS-6: an asker alive during the run; the two roots ==\n")
(let ((c (inner! '("ok.py" "bind.py" "probe-roots.sc" "wait.sc"))))
  ;; OTHER PEOPLE'S DIRECTORIES IN THE SAME BASE: one ordinary, one named
  ;; the way a run root is named. Neither is this run's to remove.
  (sh "mkdir -p " (cadr c) "/keep-me " (cadr c) "/run-zzzzzz")
  (spit! (string-append (cadr c) "/keep-me/file") "1")
  (spit! (string-append (cadr c) "/run-zzzzzz/file") "1")
  (start! c)
  (let ((started (await (string-append (car c) "/started") 60)))
    ;; THE ASKER: a shell loop whose own command line holds the text a
    ;; command-line match looks for, started after the run's first count.
    (sh "cd " (car c) " && { sh -c 'i=0; while [ ! -f stop-asker ] && [ $i -lt 90 ]; do sleep 1; i=$((i+1)); done # scheme --script' "
        "> /dev/null 2>&1 < /dev/null & echo $! > asker.pid; }")
    (pid-registered! (string-append (car c) "/asker.pid"))
    (pause-tenths 10)
    (go! c)
    (let ((done (finished? c 120)))
      (spit! (string-append (car c) "/stop-asker") "1")
      (stop-pid! (string-append (car c) "/asker.pid"))
      (let* ((r (roots-of c))
             (troot (and r (car r)))
             (tsock (and r (cadr r))))
        (want "CONTROL RS-1 the inner run started and finished, and its probe reported"
              (list started done (and r #t))
              '(#t #t #t))
        (want "RS-1 a shell loop naming \"scheme --script\", started mid-run, is not counted as a leak; status 0"
              (list (leaked? c) (rc-of c))
              '(#f 0))
        (want "RS-6 the scratch root is <base>/run-<token> and the socket root /tmp/ths.<token>, at most 20 bytes, each marked by the probe"
              (and r
                   (list (starts-with? troot (string-append (cadr c) "/run-"))
                         (starts-with? tsock "/tmp/ths.")
                         (<= (string-length tsock) 20)
                         (caddr r)))
              '(#t #t #t (#t #t)))
        (want "RS-6 one token: run-<token>, ths.<token> and THEOURGIA_SUITE_TOKEN agree"
              (and r (> (string-length tsock) 4) (> (string-length troot) 4)
                   (let ((a (basename troot)) (b (basename tsock)))
                     (list (string=? (substring a 4 (string-length a)) (substring b 4 (string-length b)))
                           (string=? (list-ref r 3) (substring b 4 (string-length b))))))
              '(#t #t))
        (want "RS-6 a 60-byte socket name binds under the socket root"
              (slurp (string-append (car c) "/bind.txt"))
              "bound")
        (want "GUARD RS-6 this machine shows environments: the count is not in its machine-wide fallback"
              (contains? (run-log c) "machine-wide")
              #f)
        (want "RS-4 the start line names both roots the fixtures saw, and the removal line names both"
              (and r (> (string-length tsock) 0)
                   (list (and (line-with c "this run" troot tsock) #t)
                         (and (line-with c "removed" troot tsock) #t)))
              '(#t #t))
        (want "RS-4 after the run neither root exists"
              (and r (> (string-length tsock) 0)
                   (list (file-exists? troot) (file-exists? tsock)))
              '(#f #f))
        (want "RS-4 and no ths-snap.<token>.* snapshot directory of this run remains"
              (and r (> (string-length (list-ref r 3)) 0)
                   (snap-dirs (list-ref r 3)))
              '())
        (want "GUARD RS-4 the base's other directories are untouched, the run-shaped one included"
              (list (file-exists? (string-append (cadr c) "/keep-me/file"))
                    (file-exists? (string-append (cadr c) "/run-zzzzzz/file")))
              '(#t #t))))))

(printf "== RS-6: no base given ==\n")
(let ((c (inner! '("ok.py" "probe-roots.sc"))))
  (start! c "-")
  (let* ((done (finished? c 120))
         (r (roots-of c)))
    (want "RS-6 with THEOURGIA_TEST_ROOT unset the scratch root is /tmp/run-<token>, and it is gone afterwards"
          (and r (list done (starts-with? (car r) "/tmp/run-") (file-exists? (car r))))
          '(#t #t #f))))

(printf "== RS-2: a process from outside the run ==\n")
(let ((c (inner! '("ok.py" "wait.sc"))))
  (start! c)
  (let ((started (await (string-append (car c) "/started") 60)))
    ;; STARTED BY THIS FILE after the run's first count: it carries this
    ;; file's environment, which holds an outer run's token if any, and not
    ;; the inner run's.
    (sh "cd " (car c) " && { scheme --script foreign.ss > /dev/null 2>&1 < /dev/null & }")
    (let ((foreign-up (await (string-append (car c) "/foreign.pid") 30)))
      (pid-registered! (string-append (car c) "/foreign.pid"))
      (go! c)
      (let ((done (finished? c 120)))
        (stop-pid! (string-append (car c) "/foreign.pid"))
        (want "CONTROL RS-2 the inner run started and finished, the foreign process alive across its end"
              (list started foreign-up done)
              '(#t #t #t))
        (want "RS-2 a scheme process without the run's token is not counted, and the run's status is 0"
              (list (leaked? c) (rc-of c))
              '(#f 0))))))

(printf "== RS-3: fixtures that leave processes running ==\n")
(let ((c (inner! '("ok.py" "leaker.sc" "leakspawn.sc" "leaksh.sc"))))
  (start! c)
  (let* ((p1 (pid-registered! (string-append (car c) "/sleeper.pid")))
         (p2 (pid-registered! (string-append (car c) "/sleeper2.pid")))
         (p3 (pid-registered! (string-append (car c) "/sleepsh.pid")))
         (done (finished? c 120)))
    (for-each (lambda (f) (stop-pid! (string-append (car c) "/" f)))
              '("sleeper.pid" "sleeper2.pid" "sleepsh.pid"))
    (want "CONTROL RS-3 the inner run finished and each left process wrote its pid"
          (list done (integer? p1) (integer? p2) (integer? p3))
          '(#t #t #t #t))
    (want "RS-3 a scheme left from a shell is listed with its command line, and the run refuses with status 3"
          (list (listed? c p1 "sleeper.ss") (rc-of c))
          '(#t 3))
    (want "RS-3 a scheme left through posix_spawnp and setsid, as the product starts a daemon, is listed"
          (listed? c p2 "sleeper2.ss")
          #t)
    (want "RS-3 a process that is not scheme but carries the run's token is listed"
          ;; MATCHED ON ITS ARGUMENTS: Homebrew's python3 re-executes as Python.app
          ;; in the same pid, so the command line the system reports never says
          ;; "python3" (measured 09-23).
          (listed? c p3 "time.sleep(90)")
          #t)))
;; ps'S TEXT IS PRINTED UNCHANGED. A command holding a newline is read from ps
;; while its process still runs, and the run's log holds that text under the
;; leak, with its backslashes, if that is how this ps spells it. The three
;; places that print such a line are signal-audit's SA-8g, over stand-ins; the
;; row says which of them printed this one, by the count the run's log announces.
;; Only where sh's echo expands escapes does an echo in that place red this row.
(let ((c (inner! '("ok.py" "leakline.sc"))))
  (start! c)
  (let* ((p (pid-registered! (string-append (car c) "/sleeper2.pid")))
         (done (finished? c 120))
         (ps-out (string-append (car c) "/ps.out"))
         (_ (when (integer? p) (sh "ps -ww -o command= -p " (number->string p) " > " ps-out)))
         (text (let* ((t (slurp ps-out)) (n (string-length t)))
                 (if (and (> n 0) (char=? #\newline (string-ref t (- n 1)))) (substring t 0 (- n 1)) t))))
    (stop-pid! (string-append (car c) "/sleeper2.pid"))
    (printf "RS-3 ps spells the command ~s\n" text)
    (printf "RS-3 printed by ~a\n" (leak-place c))
    (want "RS-3 a leaked process whose command holds a newline is printed as ps prints it: two spaces, the pid, a space, ps's text; the place is one of the three"
          (list (string? (leak-place c)) done (integer? p) (contains? text "sleeper2.ss") (contains? text "second")
                (and (integer? p) (contains? (run-log c) (string-append "\n  " (number->string p) " " text "\n"))))
          '(#t #t #t #t #t #t))))
;; THE TWO COUNTS CAN CANCEL. A foreign process alive at the first count
;; ends during the run while a fixture leaves one behind: a before/after
;; total is unchanged, and the leak is still a leak.
(let ((c (inner! '("ok.py" "leaker.sc" "wait.sc"))))
  (sh "cd " (car c) " && { scheme --script foreign.ss > /dev/null 2>&1 < /dev/null & }")
  (let ((foreign-up (await (string-append (car c) "/foreign.pid") 30)))
    (pid-registered! (string-append (car c) "/foreign.pid"))
    (start! c)
    (let ((started (await (string-append (car c) "/started") 60)))
      (stop-pid! (string-append (car c) "/foreign.pid"))
      (pause-tenths 10)
      (go! c)
      (let* ((p (pid-registered! (string-append (car c) "/sleeper.pid")))
             (done (finished? c 120)))
        (stop-pid! (string-append (car c) "/sleeper.pid"))
        (want "CONTROL RS-3 cancel: the foreign process was up before the run, the run finished"
              (list foreign-up started done (integer? p))
              '(#t #t #t #t))
        (want "RS-3 a leak is reported even when a foreign process ended during the run"
              (listed? c p "sleeper.ss")
              #t)))))

(printf "== RS-4: removal on every exit ==\n")
;; A RED VERDICT.
(let ((c (inner! '("ok.py" "probe-roots.sc" "red.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         (r (roots-of c)))
    (want "RS-4 after a run that refuses for a red fixture, both roots are gone"
          (and r (list done (rc-of c) (file-exists? (car r)) (file-exists? (cadr r))))
          '(#t 2 #f #f)))
  ;; AN EARLY REFUSAL, before any fixture: a library path with no igropyr.
  (let* ((c2 (inner! '("ok.py" "green.sc")))
         (before (ths-now)))
    (start! c2 #f (string-append root "/no-such-libdir"))
    (let* ((done (finished? c2 120))
           (after (ths-now)))
      (want "GUARD RS-4 after a run refused on its library path, the base is empty and no new /tmp/ths.* remains"
            (list done (rc-of c2) (entries (cadr c2))
                  (filter (lambda (n) (not (member n before))) after))
            '(#t 1 () ())))))

(printf "== RS-11: a root that cannot be removed is not reported removed (codex r2 A2) ==\n")
(let ((c (inner! '("ok.py" "green.sc" "zz-lockbase.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         (l (read-datum (string-append (car c) "/locked.txt")))
         (troot (and l (car l))))
    ;; Restore the base before reading anything under it, then tidy up.
    (sh "chmod 700 " (cadr c))
    (want "CONTROL RS-11 the run finished, and the fixture locked this run's base"
          (list done (and l (equal? (cadr l) (cadr c))))
          '(#t #t))
    ;; THE CODE MOVED FROM 5 TO 2: locking the base locks the fixture's own
    ;; witness directory under it, which the runner then cannot read, so the
    ;; locking fixture is red (witness=UNREAD) and the run's code is that first
    ;; refusal's. Exit 5 for a root that cannot be removed is pinned by RS-11g.
    (want "RS-11 the runner says NOT REMOVED for its scratch root and does not exit 0; its code is 2, the locking fixture being red with witness=UNREAD (its witness is under the locked base), and exit 5 is RS-11g's"
          (and troot
               (list (and (line-with c "NOT REMOVED" troot) #t)
                     (rc-of c)
                     (file-exists? troot)
                     (and (line-with c "RED zz-lockbase" "witness=UNREAD") #t)
                     (and (line-with c "WITNESS UNREAD for zz-lockbase") #t)))
          '(#t 2 #t #t #t))
    (when (and troot (starts-with? troot (string-append (cadr c) "/run-")))
      (sh "rm -rf " troot))))

;; RS-11g: EXIT 5 FOR A ROOT THAT CANNOT BE REMOVED, in a run with no red
;; fixture. The lock is an immutable file inside the run root, beside
;; witness/, so the locking fixture's witness is read and it is green. Where
;; chflags does not exist the row cannot be made, and says so.
;; IF THIS FIXTURE IS KILLED BETWEEN THE LOCK AND THE TIDY, an immutable file
;; is left under a run root in this fixture's scratch, and `rm -rf` cannot
;; remove it. A person removes it with `chflags -R nouchg <that run root>`
;; and then `rm -rf <that run root>`.
(if (not (eqv? 0 (system "command -v chflags > /dev/null 2>&1")))
    (printf "SKIP RS-11g: needs chflags to make a file the runner's chmod -R cannot unlock (macOS, the BSDs)~%")
(let ((c (inner! '("ok.py" "green.sc" "zz-locksub.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         (troot (read-datum (string-append (car c) "/lockedsub.txt")))
         (locked (and (string? troot) (string-append troot "/locked"))))
    (want "CONTROL RS-11g the run finished, the fixture locked a file inside this run's root, and the witness was read"
          (list done (and (string? troot) (starts-with? troot (string-append (cadr c) "/run-")))
                (and (line-with c "WITNESS UNREAD") #t))
          '(#t #t #f))
    (want "RS-11g with no fixture red, a run root that cannot be removed is said NOT REMOVED, is still there, and the run exits 5"
          (and (string? troot)
               (list (rc-of c)
                     (and (line-with c "RED ") #t)
                     (and (line-with c "NOT REMOVED" troot) #t)
                     (file-exists? troot)))
          '(5 #f #t #t))
    (when (and locked (starts-with? troot (string-append (cadr c) "/run-")))
      (sh "chflags nouchg " locked "/f; rm -rf " troot)))))

;; A LEAK AND A LOCKED BASE TOGETHER: the count must not depend on the
;; scratch root the fixtures were handed, and the leak still refuses first.
(let ((c (inner! '("ok.py" "leaker.sc" "zz-lockbase.sc"))))
  (start! c)
  (let* ((p (pid-registered! (string-append (car c) "/sleeper.pid")))
         (done (finished? c 120))
         (l (read-datum (string-append (car c) "/locked.txt")))
         (troot (and l (car l))))
    (sh "chmod 700 " (cadr c))
    (stop-pid! (string-append (car c) "/sleeper.pid"))
    (want "CONTROL RS-11b the run finished, the base was locked, and the leak wrote its pid"
          (list done (and l (equal? (cadr l) (cadr c))) (integer? p))
          '(#t #t #t))
    ;; THE CODE MOVED FROM 3 TO 2, for RS-11's reason; exit 3 for a leak is
    ;; pinned by RS-3, RS-11d and RS-11f, in runs with no red fixture.
    (want "RS-11b with its base locked the run still lists the leak and says NOT REMOVED; its code is 2, the locking fixture being red with witness=UNREAD, and exit 3 is RS-3's, RS-11d's and RS-11f's"
          (and troot
               (list (listed? c p "sleeper.ss")
                     (and (line-with c "NOT REMOVED" troot) #t)
                     (rc-of c)
                     (and (line-with c "RED zz-lockbase" "witness=UNREAD") #t)
                     (and (line-with c "WITNESS UNREAD for zz-lockbase") #t)))
          '(#t #t 2 #t #t))
    (when (and troot (starts-with? troot (string-append (cadr c) "/run-")))
      (sh "rm -rf " troot))))

;; A LOCKED SOCKET ROOT DOES NOT BLIND THE COUNT. The process snapshots live
;; in a directory of the runner's own, not exported (design amendment 4), so
;; a fixture that locks what it was handed changes nothing about the count;
;; and the runner still removes the root it made.
(let ((c (inner! '("ok.py" "green.sc" "zz-locksock.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         (d (read-datum (string-append (car c) "/lockedsock.txt"))))
    (when (and (string? d) (starts-with? d "/tmp/ths.") (file-exists? d)) (sh "chmod 700 " d))
    (want "CONTROL RS-11c the run finished and the fixture was handed a socket root to lock"
          (list done (and (string? d) (starts-with? d "/tmp/ths.")))
          '(#t #t))
    (want "RS-11c with the socket root locked the count is still taken, the run exits 0, and the socket root is gone"
          (and (string? d)
               (list (and (line-with c "LEAK COUNT NOT TAKEN") #t)
                     (and (line-with c "none carrying") #t)
                     (rc-of c)
                     (file-exists? d)))
          '(#f #t 0 #f))
    (when (and (string? d) (starts-with? d "/tmp/ths.") (<= (string-length d) 20))
      (sh "rm -rf " d))))

;; WHEN THE COUNT CANNOT BE TAKEN, IT SAYS SO AND REFUSES. An `awk` on PATH
;; that fails exactly when it is asked to match this run's token -- the
;; matcher's own call -- and passes every other use through: a failure a
;; pipe after it must not mask as "none carrying". It fails only once the
;; last .sc fixture has armed it (a file in the runner's directory), so the
;; runner's opening probe, which uses the same matcher, is left alone.
(let* ((c (inner! '("ok.py" "green.sc" "zz-armawk.sc")))
       (shim (string-append root "/shim-awk"))
       (real (begin (sh "command -v awk > " root "/real-awk")
                    (let ((t (slurp (string-append root "/real-awk"))))
                      (if (and (> (string-length t) 0)
                               (char=? #\newline (string-ref t (- (string-length t) 1))))
                          (substring t 0 (- (string-length t) 1))
                          t)))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/awk")
         (string-append "#!/bin/sh\n"
                        "if [ -f awk-armed ]; then for a in \"$@\"; do case \"$a\" in *THEOURGIA_SUITE_TOKEN=*) exit 2;; esac; done; fi\n"
                        "exec " real " \"$@\"\n"))
  (sh "chmod +x " shim "/awk")
  (start! c #f #f shim)
  (let ((done (finished? c 120)))
    (want "CONTROL RS-11d the real awk was found, the run finished, it was armed, and the opening probe was not failed"
          (list (> (string-length real) 0) done
                (file-exists? (string-append (car c) "/awk-armed"))
                (contains? (run-log c) "machine-wide"))
          '(#t #t #t #f))
    (want "RS-11d a matcher that fails is LEAK COUNT NOT TAKEN, never \"none carrying\", and the run refuses with 3"
          (list (and (line-with c "LEAK COUNT NOT TAKEN") #t)
                (and (line-with c "none carrying") #t)
                (rc-of c))
          '(#t #f 3))))

;; THE THIRD DIRECTORY BEHIND AN UNSEARCHABLE PARENT (codex r4 A1). With
;; TMPDIR set to the run's base, the private snapshot directory sits beside
;; the scratch root, and locking the base hides both. The snapshots cannot
;; be taken either, so the count is not taken; what matters here is that the
;; snapshot directory is not reported removed.
(let ((c (inner! '("ok.py" "green.sc" "zz-lockbase.sc"))))
  (start! c #f #f #f (cadr c))
  (let* ((done (finished? c 120))
         (l (read-datum (string-append (car c) "/locked.txt"))))
    (sh "chmod 700 " (cadr c))
    (want "CONTROL RS-11e the run finished and the fixture locked this run's base, which was TMPDIR"
          (list done (and l (equal? (cadr l) (cadr c))))
          '(#t #t))
    (want "RS-11e the snapshot directory behind the locked base is NOT REMOVED too, and the run refuses: with 2, the locking fixture being red with witness=UNREAD (its witness is under the locked base)"
          (list (and (line-with c "NOT REMOVED" "ths-snap.") #t)
                (rc-of c)
                (and (line-with c "RED zz-lockbase" "witness=UNREAD") #t)
                (and (line-with c "WITNESS UNREAD for zz-lockbase") #t))
          '(#t 2 #t #t))
    (want "RS-11e a result that cannot be read is RESULT NOT READ, and nothing is launched after it"
          (list (and (line-with c "RESULT NOT READ") #t)
                (file-exists? (string-append (car c) "/out/ok.out")))
          '(#t #f))
    ;; THE ABORT SAYS WHERE AND WHY, and quotes the fixture's output,
    ;; in the run's own log -- the one place that survives the run's removal
    ;; of its scratch.
    (want "ABORT-1 an aborted run names the fixture it stopped at and the reason, and quotes that fixture's last lines of output"
          (list (and (line-with c "ABORTED AT" "could not be read") #t)
                (and (line-with c "the last 20 lines of") #t))
          '(#t #t))
    (for-each (lambda (n)
                (when (or (starts-with? n "run-") (starts-with? n "ths-snap."))
                  (sh "rm -rf " (cadr c) "/" n)))
              (entries (cadr c)))))

;; A SNAPSHOT THAT NEVER SUCCEEDS IS A COUNT NOT TAKEN, from the first probe
;; on (codex r4 A2): a `ps` on PATH that fails every time must not send the
;; run to the fallback, whose line says the platform hides environments.
(let* ((c (inner! '("ok.py" "green.sc")))
       (shim (string-append root "/shim-ps")))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps") "#!/bin/sh\nexit 1\n")
  (sh "chmod +x " shim "/ps")
  (start! c #f #f shim)
  (let ((done (finished? c 120)))
    (want "CONTROL RS-11f the run with a failing ps finished"
          done
          #t)
    (want "RS-11f with every snapshot failing the run says LEAK COUNT NOT TAKEN, not the fallback, and refuses with 3"
          (list (and (line-with c "LEAK COUNT NOT TAKEN") #t)
                (contains? (run-log c) "machine-wide")
                (rc-of c))
          '(#t #f 3))))

(printf "== RS-P: a directory with no python fixture ==\n")
;; THE LITERAL `*.py`: with no python fixture the runner's loop met the glob
;; itself, launched it, read it RED and refused that the directory changed
;; under the run. Every other case here carries ok.py, which hid it.
(let ((c (inner! '("green.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-P a run over scheme fixtures only reads no `*` entry, no UNACCOUNTED line, no complaint about a missing file, and exits 0"
          (list done (and (line-with c "RED *") #t) (and (line-with c "UNACCOUNTED") #t)
                (and (line-with c "the directory changed under the run") #t)
                (and (line-with c "No such file") #t) (rc-of c))
          '(#t #f #f #f #f 0))))

(printf "== RS-7: the summary's python numbers ==\n")
(let ((c (inner! '("ok.py" "red.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-7 one red .sc, one green .py: the exact summary, and the old wording is gone"
          (list done
                (contains? (run-log c) "not-green: 1   (python among them: 0)")
                (and (line-with c "python fixtures run: 1") #t)
                (contains? (run-log c) "(of those,"))
          '(#t #t #t #f))))
(let ((c (inner! '("ok.py" "redpy.py" "green.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-7 one red .py, one green .py, one green .sc: python among them 1, python fixtures run 2"
          (list done
                (contains? (run-log c) "not-green: 1   (python among them: 1)")
                (and (line-with c "python fixtures run: 2") #t))
          '(#t #t #t))))

(let ((c (inner! '("ok.py" "probepy.py" "green.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "CONTROL RS-7 the runner classified the python probe as a probe"
          (list done (and (line-with c "probes" "probepy") #t))
          '(#t #t))
    (want "RS-7 a python probe is not counted in python fixtures run (codex r1 A6)"
          (list (and (line-with c "python fixtures run: 1") #t)
                (and (line-with c "python fixtures run: 2") #t))
          '(#t #f))))


(printf "== RS-V: void rows are counted by fixture in the summary ==\n")
(let ((c (inner! '("ok.py" "green.sc" "void.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-V a fixture that printed one VOID row is named in the summary's void line, and a green one is not"
          (list done (and (line-with c "void rows: 1 in: void(1)") #t) (and (line-with c "void rows:" "green") #t))
          '(#t #t #f))))
(let ((c (inner! '("ok.py" "green.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-V TWIN: with no VOID row the summary says so, with the number"
          (list done (and (line-with c "void rows: 0") #t))
          '(#t #t))))

(printf "== RS-L: under THEOURGIA_FIXTURE_LIMIT the row baseline is not judged ==\n")
;; The variable is set and cleared around each start here, and the outer
;; value restored: this file may itself run under a limit.
(define outer-limit (or (getenv "THEOURGIA_FIXTURE_LIMIT") ""))
(let ((c (inner! '("ok.py" "rowsy.sc"))))
  (putenv "THEOURGIA_FIXTURE_LIMIT" "")
  (start! c)
  (putenv "THEOURGIA_FIXTURE_LIMIT" outer-limit)
  (let ((done (finished? c 120)))
    (want "RS-L CONTROL: without the limit, a fixture whose rows the table does not list refuses the run"
          (list done (and (line-with c "NO ROW BASELINE" "rowsy") #t) (and (line-with c "REFUSING: the row baseline") #t))
          '(#t #t #t))))
(let ((c (inner! '("ok.py" "rowsy.sc"))))
  (putenv "THEOURGIA_FIXTURE_LIMIT" "60")
  (start! c)
  (putenv "THEOURGIA_FIXTURE_LIMIT" outer-limit)
  (let ((done (finished? c 120)))
    (want "RS-L under the limit the step prints one line saying it did not run, and the baseline does not refuse"
          (list done (and (line-with c "row baseline: not checked: THEOURGIA_FIXTURE_LIMIT=60") #t)
                (and (line-with c "NO ROW BASELINE") #t) (and (line-with c "REFUSING: the row baseline") #t))
          '(#t #t #f #f))))

(printf "== RS-8: the token matcher, on synthetic snapshots (codex r1 A2, A3) ==\n")
;; THE MATCHER IS TAKEN OUT OF THE RUNNER AS IT IS, not copied: the lines
;; from `carrying_token() {` to the closing `}` are sourced by a shell that
;; sets the run root and the token, over three snapshot files written here.
;; `.ps-argv` is the command lines taken first, `.ps-env` the environments,
;; `.ps-argv2` the command lines taken after them (design amendment on r1's
;; findings: a process can be born, exec, or change its argv between two
;; snapshots). SELF stands for the matching shell's own pid. The shell sets
;; both run_root and snap_dir to the case directory: the snapshots moved from
;; the scratch root to the socket root (a locked scratch base blinded the
;; count, codex r2 follow-up), and the rows hold whichever the matcher reads.
;; The "is not listed" rows read green on a runner with no matcher at all;
;; the CONTROL row above them is what goes red there.
(define (matcher-case name argv env argv2)
  (let* ((d (string-append root "/matcher-" name)))
    (sh "mkdir -p " d)
    (spit! (string-append d "/.ps-argv") argv)
    (spit! (string-append d "/.ps-env") env)
    (spit! (string-append d "/.ps-argv2") argv2)
    (spit! (string-append d "/m.sh")
           (string-append
             "run_root=\"$1\"\n"
             "snap_dir=\"$1\"\n"
             "THEOURGIA_SUITE_TOKEN=tokA1\n"
             "export THEOURGIA_SUITE_TOKEN\n"
             "for f in .ps-argv .ps-env .ps-argv2; do sed \"s/SELF/$$/g\" \"$run_root/$f\" > \"$run_root/$f.t\" && mv \"$run_root/$f.t\" \"$run_root/$f\"; done\n"
             "eval \"$(sed -n '/^carrying_token() {/,/^}/p' run-fixtures.sh)\"\n"
             "carrying_token | tr '\\n' ' ' > \"$run_root/found\"\n"))
    (sh "sh " d "/m.sh " d " > " d "/m.out 2>&1")
    (let ((found (slurp (string-append d "/found"))))
      (let loop ((ws (lines-of (list->string (map (lambda (c) (if (char=? c #\space) #\newline c))
                                                  (string->list found)))))
                 (acc '()))
        (cond ((null? ws) (list-sort < acc))
              ((string->number (car ws)) => (lambda (n) (loop (cdr ws) (cons n acc))))
              (else (loop (cdr ws) acc)))))))
(define S "/opt/x/scheme --script a.ss")
(define T "THEOURGIA_SUITE_TOKEN=tokA1")
(define (ln . parts) (string-append (apply string-append parts) "\n"))
(want "CONTROL RS-8 the matcher was found in run-fixtures.sh and lists a steady process carrying the token"
      (matcher-case "steady" (ln "123 1 " S) (ln "123 1 " S " " T " HOME=/h") (ln "123 1 " S))
      '(123))
(want "RS-8 a process born between the first command-line snapshot and the environment snapshot is listed"
      (matcher-case "born" "" (ln "123 1 " S " " T " HOME=/h") (ln "123 1 " S))
      '(123))
(want "RS-8 a process that exec'd between the first command-line snapshot and the environment snapshot is listed"
      (matcher-case "exec" (ln "123 1 /bin/sh -c x") (ln "123 1 " S " " T " HOME=/h") (ln "123 1 " S))
      '(123))
(want "RS-8 a token in the command line only, written there before the environment snapshot, is not listed"
      (matcher-case "argv" (ln "123 1 " S) (ln "123 1 " S " " T " HOME=/h") (ln "123 1 " S " " T))
      '())
(want "RS-8 a longer token that begins with this run's is not listed"
      (matcher-case "prefix" (ln "123 1 " S) (ln "123 1 " S " " T "X HOME=/h") (ln "123 1 " S))
      '())
(want "RS-8 the matching shell itself and its direct child are not listed; a grandchild is"
      ;; All three are in all three snapshots, so this row is about the
      ;; exclusion alone and not about a process born between them.
      (matcher-case "self"
                    (string-append (ln "SELF 1 sh m.sh") (ln "124 SELF " S) (ln "125 124 " S))
                    (string-append (ln "SELF 1 sh m.sh " T) (ln "124 SELF " S " " T) (ln "125 124 " S " " T))
                    (string-append (ln "SELF 1 sh m.sh") (ln "124 SELF " S) (ln "125 124 " S)))
      '(125))

(printf "== RS-9: the fallback lists what it counts (codex r1 A7) ==\n")
;; THE FALLBACK COUNTS scheme PROCESSES BY NAME, MACHINE-WIDE, and reports a
;; leak only when the count rose. So this row can read red when another
;; session's scheme processes end during the inner run and cancel the leak
;; (09-23: red once in a whole-file run while the code session was running
;; its own scheme probes; green three times out of three run alone). That is
;; the fallback's named limit, not the listing's; a red here is read, not
;; waived, and rerun alone.
;; A `uname` on PATH that answers Linux leaves the runner without an
;; environment flag, which is the fallback by construction.
(let* ((c (inner! '("ok.py" "leaker.sc")))
       (shim (string-append root "/shim-uname")))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/uname") "#!/bin/sh\necho Linux\n")
  (sh "chmod +x " shim "/uname")
  (start! c #f #f shim)
  (let* ((p (pid-registered! (string-append (car c) "/sleeper.pid")))
         (done (finished? c 120)))
    (stop-pid! (string-append (car c) "/sleeper.pid"))
    (want "CONTROL RS-9 with uname answering Linux the run finished and said it was in its machine-wide fallback"
          (list done (contains? (run-log c) "machine-wide") (integer? p))
          '(#t #t #t))
    (want "RS-9 in the fallback the leak is still listed per pid, with its command line"
          (listed? c p "sleeper.ss")
          #t)))

(printf "== RS-10: a slow start is waited for, not read once (codex r1 A5) ==\n")
;; A `scheme` on PATH that waits 2 s before it becomes the real scheme: the
;; runner's environment probe is not visible at 1 s, and is at 2 s.
(let* ((c (inner! '("ok.py" "green.sc")))
       (shim (string-append root "/shim-scheme"))
       (real (begin (sh "command -v scheme > " root "/real-scheme")
                    (let ((t (slurp (string-append root "/real-scheme"))))
                      (if (and (> (string-length t) 0)
                               (char=? #\newline (string-ref t (- (string-length t) 1))))
                          (substring t 0 (- (string-length t) 1))
                          t)))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/scheme") (string-append "#!/bin/sh\nsleep 2\nexec " real " \"$@\"\n"))
  (sh "chmod +x " shim "/scheme")
  (start! c #f #f shim)
  (let ((done (finished? c 180)))
    (want "CONTROL RS-10 the real scheme was found and the run with the slow shim finished"
          (list (> (string-length real) 0) done)
          '(#t #t))
    (want "RS-10 a probe that takes 2 s to become scheme is waited for: the count is by the run's token"
          (list (contains? (run-log c) "machine-wide")
                (contains? (run-log c) "by this run's token"))
          '(#f #t))))

(printf "== RS-5b: a runner stopped with TERM stops its running fixture ==\n")
;; TERM TO THE RUNNER'S PID, the way a gate is stopped: the fixture it was
;; running must not outlive it, or it writes into a root the runner has just
;; reported removed (measured 09-23 16:14-16:16 on the r4 gate: cli1 rebuilt
;; the scratch root with 21 files two minutes after "removed").
(let ((c (inner! '("ok.py" "probe-roots.sc" "wait-late.sc"))))
  (start! c)
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid")))
         (holder (pid-registered! (string-append (car c) "/wait.pid"))))
    (when (and (integer? runner) (> runner 1))
      (signal! runner "TERM"))
    (pause-tenths 30)
    (let ((alive (and (integer? holder)
                      (= 0 (system (string-append "kill -0 " (number->string holder) " 2>/dev/null"))))))
      (go! c)
      (pause-tenths 40)
      (stop-pid! (string-append (car c) "/wait.pid"))
      (let* ((r (roots-of c))
             (troot (and r (car r))))
        (want "CONTROL RS-5b the run started and its runner and holder wrote their pids"
              (list started (integer? runner) (integer? holder))
              '(#t #t #t))
        (want "RS-5b three seconds after TERM the fixture it was running is gone, and the scratch root stays removed"
              (and r (list alive (file-exists? troot)))
              '(#f #f))
        (when (and troot (starts-with? troot (string-append (cadr c) "/run-")))
          (sh "rm -rf " troot))
        (when (and r (starts-with? (cadr r) "/tmp/ths.") (<= (string-length (cadr r)) 20))
          (sh "rm -rf " (cadr r)))
        (when r
          (for-each (lambda (d)
                      (when (starts-with? d (string-append tmp-base "/ths-snap." (list-ref r 3) "."))
                        (sh "rm -rf " d)))
                    (snap-dirs (list-ref r 3))))))))

(printf "== RS-12: how a fixture is started, and how it is stopped (codex r5) ==\n")
(let ((c (inner! '("ok.py" "green.sc" "setsid.py" "sigint.py"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "CONTROL RS-12 the run finished and both python fixtures reported"
          (list done
                (file-exists? (string-append (car c) "/setsid.txt"))
                (file-exists? (string-append (car c) "/sigint.txt")))
          '(#t #t #t))
    (want "RS-12a a fixture may make itself a session leader: os.setsid() is ok"
          (slurp (string-append (car c) "/setsid.txt"))
          "ok")
    ;; WHATEVER THE CALLER HANDED DOWN: the launcher resets SIGINT. On the
    ;; tree before this change the answer depends on who started the suite
    ;; (from this session's tools it arrives ignored even there).
    (want "RS-12b a fixture starts with SIGINT at its default, not ignored"
          (slurp (string-append (car c) "/sigint.txt"))
          "default")))
;; A PREFLIGHT IS STOPPED LIKE A FIXTURE (codex r5 A2).
(let ((c (inner! '("ok.py" "green.sc"))))
  (sh "cp " (car c) "/slow-preflight.ss " (car c) "/expansion-branches.sc")
  (start! c)
  (let* ((pre (await (string-append (car c) "/pre-started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid"))))
    (pid-registered! (string-append (car c) "/pre.pid"))
    (pid-registered! (string-append (car c) "/writer.pid"))
    (when (and (integer? runner) (> runner 1)) (signal! runner "TERM"))
    (pause-tenths 110)
    (let* ((writer (read-datum (string-append (car c) "/writer.pid")))
           (troot (read-datum (string-append (car c) "/pre-root.txt")))
           (writer-alive (and (integer? writer)
                              (= 0 (system (string-append "kill -0 " (number->string writer) " 2>/dev/null")))))
           (root-there (and (string? troot) (> (string-length troot) 0) (file-exists? troot))))
      (finished? c 60)
      (stop-pid! (string-append (car c) "/writer.pid"))
      (stop-pid! (string-append (car c) "/pre.pid"))
      (want "CONTROL RS-12c the preflight started, handed a scratch root, and the runner was stopped by TERM"
            (list pre (integer? runner) (and (string? troot) (starts-with? troot (string-append (cadr c) "/run-"))))
            '(#t #t #t))
      (want "RS-12c eleven seconds after TERM during a preflight, its writer is gone and the scratch root is not there"
            (list writer-alive root-there)
            '(#f #f))
      (when (and (string? troot) (starts-with? troot (string-append (cadr c) "/run-")))
        (sh "rm -rf " troot)))))
;; A CHILD THAT IGNORES TERM IS STOPPED WITH ITS GROUP (codex r5 A1). The
;; window codex read is narrow, so on a runner that sends KILL to the group
;; this row may be green without polling the group; it is a GUARD for the
;; property, labelled so.
(let ((c (inner! '("ok.py" "termchild.sc"))))
  (start! c)
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid")))
         (child (pid-registered! (string-append (car c) "/tchild.pid"))))
    (when (and (integer? runner) (> runner 1)) (signal! runner "TERM"))
    (let ((done (finished? c 60)))
      (pause-tenths 10)
      (let ((alive (and (integer? child)
                        (= 0 (system (string-append "kill -0 " (number->string child) " 2>/dev/null"))))))
        (go! c)
        (stop-pid! (string-append (car c) "/tchild.pid"))
        (want "CONTROL RS-12d the fixture's TERM-ignoring child started, and the runner exited after TERM"
              (list started (integer? child) done)
              '(#t #t #t))
        (want "GUARD RS-12d a second after the runner exits, a child that ignores TERM is gone with its group"
              alive
              #f)))))

(printf "== RS-13: every fixture reads /dev/null, whatever the runner was given ==\n")
;; THE RUNNER ITSELF IS GIVEN A REGULAR FILE AS STANDARD INPUT here, so the
;; fixture sees /dev/null only if the runner hands it that; a row whose
;; runner already read /dev/null could not tell. (Replaces client-program
;; P-17, which matched the runner's text and went red when the redirection
;; moved into the launcher with the behaviour unchanged.)
;;
;; WHAT MAKES IT RED, measured 09-23: the runner of 89124d4 with its
;; `< /dev/null` removed from the foreground fixture line gives "other".
;; A launcher that starts the fixture as a background job does not, with or
;; without the explicit redirection: POSIX gives an asynchronous list
;; /dev/null as standard input when job control is off. The row holds the
;; property, not the line that provides it today.
(let ((c (inner! '("ok.py" "green.sc" "stdin.py"))))
  (spit! (string-append (car c) "/given-stdin") "not the null device\n")
  (start! c #f #f #f #f (string-append (car c) "/given-stdin"))
  (let ((done (finished? c 120)))
    (want "CONTROL RS-13 the run finished and the fixture reported its standard input"
          (list done (file-exists? (string-append (car c) "/stdin.txt")))
          '(#t #t))
    (want "RS-13 a fixture's standard input is /dev/null although the runner's was a regular file"
          (slurp (string-append (car c) "/stdin.txt"))
          "null")))

(printf "== RS-14: a member left in the group is reported at its fixture ==\n")
(let ((c (inner! '("ok.py" "green.sc" "leavegroup.sc"))))
  (start! c)
  ;; THE MEMBER IS REGISTERED AS ITS PID FILE APPEARS, while the fixture that
  ;; started it is running; the runner stops it when that fixture ends. Either
  ;; outcome is safe: registered alive, a later process on its pid fails the
  ;; start-instant comparison; registered after it was stopped, no instant is
  ;; recorded and nothing is sent. What remains is a reuse of its pid inside
  ;; the moment between the runner's stop and this read.
  (let* ((p (pid-registered! (string-append (car c) "/lg.pid")))
         (done (finished? c 120)))
    (want "CONTROL RS-14 the run finished and the fixture recorded its group member"
          (list done (integer? p))
          '(#t #t))
    (want "RS-14 LEFT IN GROUP names the fixture and the pid, the run refuses with 3, and the member is gone"
          (with-account c
                        (list (and (integer? p) (line-with c "LEFT IN GROUP" "leavegroup" (number->string p)) #t)
                              (rc-of c)
                              (alive? p))
                        '(#t 3 #f))
          '(#t 3 #f))
    (stop-pid! (string-append (car c) "/lg.pid"))))

(printf "== RS-15: a runner started with TERM ignored still stops on TERM ==\n")
;; MEASURED: a non-interactive sh started with TERM ignored cannot trap TERM.
;; The runner re-execs itself through perl to put TERM back to default first
;; (launcher design L7'').
(let ((c (inner! '("ok.py" "probe-roots.sc" "wait.sc" "marker.sc"))))
  (start! c #f #f #f #f #f #t)
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid"))))
    (pid-registered! (string-append (car c) "/wait.pid"))
    (when (and (integer? runner) (> runner 1)) (signal! runner "TERM"))
    (let ((done (finished? c 20)))
      (go! c)
      (stop-pid! (string-append (car c) "/wait.pid"))
      (let ((r (roots-of c)))
        (want "CONTROL RS-15 the run started under an ignored TERM, and TERM was sent to its pid"
              (list started (integer? runner))
              '(#t #t))
        (want "RS-15 within twenty seconds of TERM the runner has stopped with 143 and said SIGNALLED"
              (list done (rc-of c) (and (line-with c "SIGNALLED") #t))
              '(#t 143 #t))
        ;; I3: AND IT NAMES THE LAUNCH THE SIGNAL CUT. TERM reaches the
        ;; runner while `wait` holds the run open (it wrote `started`), so the
        ;; line names wait and the signal's number. Without it SIGNALLED alone
        ;; did not say which launch was cut.
        (want "SIGNAL-1 the signalled run names the launch the signal cut: ABORTED AT wait: signal 15"
              (and (line-with c "ABORTED AT wait: signal 15") #t)
              #t)
        (when (and r (starts-with? (car r) (string-append (cadr c) "/run-"))) (sh "rm -rf " (car r)))
        (when (and r (starts-with? (cadr r) "/tmp/ths.") (<= (string-length (cadr r)) 20)) (sh "rm -rf " (cadr r)))))))

(printf "== RS-W signal: a signal to the runner counts and keeps the running fixture's witness ==\n")
;; TERM once the inner run has written `started`. -> (started runner-pid? done
;; rc): RS-15's twenty seconds. PID?: the process that wrote `started` left its
;; pid in wait.pid. GO?: that process is not a launch the runner stops, so it is
;; let go right after the signal, and the trap runs when it ends. SHIM: a
;; directory to put first on the inner run's PATH, or none.
(define (signalled! c pid? go? . shim)
  (if (pair? shim) (start! c #f #f (car shim)) (start! c))
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid"))))
    (when pid? (pid-registered! (string-append (car c) "/wait.pid")))
    (when (and (integer? runner) (> runner 1)) (signal! runner "TERM"))
    (when go? (go! c))
    (let ((done (finished? c 20)))
      (go! c)
      (when pid? (stop-pid! (string-append (car c) "/wait.pid")))
      (list started (integer? runner) done (rc-of c)))))
;; every line of the inner log that speaks of a witness; the runner's summary
;; line is lower case and is not reached on a signal
(define (witness-said c)
  (filter (lambda (l) (contains? l "WITNESS")) (lines-of (run-log c))))
(define (roots-gone? c)
  (let ((r (roots-of c))) (and r (not (file-exists? (car r))) (not (file-exists? (cadr r))))))
(let* ((c (inner! '("ok.py" "probe-roots.sc" "sigwitone.sc"))) (got (signalled! c #t #f)))
  (want "RS-W signal: TERM during a fixture that has written one witness line: 143, the runner says the count and where the copy is, the copy holds the file, and both roots are gone"
        (with-account c
                      (list got (witness-said c) (entries (string-append (car c) "/out/sigwitone.witness")) (roots-gone? c))
                      '((#t #t #t 143) ("WITNESS OF sigwitone AT THE SIGNAL: 1 line(s), kept as out/sigwitone.witness") ("1") #t))
        '((#t #t #t 143) ("WITNESS OF sigwitone AT THE SIGNAL: 1 line(s), kept as out/sigwitone.witness") ("1") #t)))
(let* ((c (inner! '("ok.py" "probe-roots.sc" "sigwitunread.sc"))) (got (signalled! c #t #f)))
  (want "RS-W signal: TERM during a fixture whose witness cannot be read: 143, the line says UNREAD and not a count, the runner says why, and both roots are gone"
        (with-account c
                      (list got
                            (and (line-with c "WITNESS UNREAD for sigwitunread: a file or directory in it could not be read") #t)
                            (and (line-with c "WITNESS OF sigwitunread AT THE SIGNAL: UNREAD, ") #t)
                            (roots-gone? c))
                      '((#t #t #t 143) #t #t #t))
        '((#t #t #t 143) #t #t #t)))
(let* ((c (inner! '("ok.py" "probe-roots.sc" "sigwitnone.sc"))) (got (signalled! c #t #f)))
  (want "RS-W signal CONTROL: TERM during a fixture that has written no witness line: 143, the line says 0, and nothing is kept"
        (with-account c
                      (list got (witness-said c) (file-exists? (string-append (car c) "/out/sigwitnone.witness")) (roots-gone? c))
                      '((#t #t #t 143) ("WITNESS OF sigwitnone AT THE SIGNAL: 0 line(s), nothing kept") #f #t))
        '((#t #t #t 143) ("WITNESS OF sigwitnone AT THE SIGNAL: 0 line(s), nothing kept") #f #t)))
(let* ((c (inner! '("ok.py" "structure.sc"))) (got (signalled! c #t #f)))
  (want "RS-W signal CONTROL: TERM during a preflight, which has no witness: 143, the preflight is named and nothing is said of a witness"
        (with-account c
                      (list got (and (line-with c "ABORTED AT structure: signal 15") #t) (witness-said c))
                      '((#t #t #t 143) #t ()))
        '((#t #t #t 143) #t ())))
;; AFTER THE LAST COUNT: the runner calls row-baseline-check.sh when the loop is
;; over, so one that waits holds the run where every fixture has been counted
;; and none is open. The signal needs no window to hit. NOT UNDER A LIMIT: the
;; runner skips that step when THEOURGIA_FIXTURE_LIMIT is set, and this file may
;; itself run under one, as it does on the CI; so the variable is cleared for
;; this inner run and the outer value restored, as RS-L does.
(let ((c (inner! '("ok.py" "green.sc"))))
  (spit! (string-append (car c) "/row-baseline-check.sh")
         "echo 1 > started\ni=0\nwhile [ ! -e go ] && [ \"$i\" -lt 900 ]; do sleep 0.1; i=$((i + 1)); done\nexit 0\n")
  (putenv "THEOURGIA_FIXTURE_LIMIT" "")
  (let ((got (signalled! c #f #t)))
    (putenv "THEOURGIA_FIXTURE_LIMIT" outer-limit)
    (want "RS-W signal: one that comes after the last fixture was counted names no witness: 143, no launch was running, and nothing is said of one"
          (with-account c
                        (list got (and (line-with c "ABORTED AT (no launch running; the last to run was ok): signal 15") #t) (witness-said c))
                        '((#t #t #t 143) #t ()))
          '((#t #t #t 143) #t ()))))

;; BETWEEN THE WATCHER'S END AND THE READING OF ITS RESULT the runner has no
;; watcher to stop and does not yet know what became of the group. A sed first
;; on PATH holds the first reading of the armed fixture's result: it makes the
;; cleanup line CLEANUP (or leaves it), says `started` and waits for go; every
;; later call is the real sed's. -> (c got): the inner run and signalled!'s answer
(define (signalled-in-result! cleanup)
  (let ((c (inner! '("ok.py" "probe-roots.sc" "sigwitresult.sc")))
        (shim (string-append root "/shim-sed-" (or cleanup "as-is"))))
    (sh "mkdir -p " shim)
    (spit! (string-append shim "/sed")
           (string-append
             "#!/bin/sh\n"
             "for last in \"$@\"; do :; done\n"
             "case \"$last\" in */result.*)\n"
             "  if [ -f sed-armed ] && [ ! -e started ]; then\n"
             (if cleanup
                 (string-append "    /usr/bin/sed 's/^cleanup .*/cleanup " cleanup "/' \"$last\" > sed-result && cat sed-result > \"$last\"\n")
                 "")
             "    echo 1 > started; i=0\n"
             "    while [ ! -e go ] && [ \"$i\" -lt 900 ]; do sleep 0.1; i=$((i + 1)); done\n"
             "  fi ;;\n"
             "esac\n"
             "exec /usr/bin/sed \"$@\"\n"))
    (sh "chmod +x " shim "/sed")
    (list c (signalled! c #f #t shim))))
(let* ((cg (signalled-in-result! "unknown")) (c (car cg)) (r (roots-of c)))
  (want "RS-W signal: TERM before the result of an ended launch was read, the result saying its group could not be: 143, the count is said as a lower bound, and the roots are said kept and are there"
        (with-account c
                      (list (cadr cg) (witness-said c) (and (line-with c "GROUP NOT READ for sigwitresult") #t)
                            (and (line-with c "NOT REMOVED") #t) (and r (file-exists? (car r))))
                      '((#t #t #t 143) ("WITNESS OF sigwitresult AT THE SIGNAL: 1 line(s), a lower bound, kept as out/sigwitresult.witness") #t #t #t))
        '((#t #t #t 143) ("WITNESS OF sigwitresult AT THE SIGNAL: 1 line(s), a lower bound, kept as out/sigwitresult.witness") #t #t #t))
  (when r
    (for-each (lambda (d) (when (starts-with? d (string-append tmp-base "/ths-snap." (list-ref r 3) ".")) (sh "rm -rf " d)))
              (snap-dirs (list-ref r 3))))
  (when (and r (starts-with? (car r) (string-append (cadr c) "/run-"))) (sh "rm -rf " (car r)))
  (when (and r (starts-with? (cadr r) "/tmp/ths.") (<= (string-length (cadr r)) 20)) (sh "rm -rf " (cadr r))))
(let* ((cg (signalled-in-result! #f)) (c (car cg)))
  (want "RS-W signal CONTROL: the same moment with a result that says clean: 143, the count is said whole, nothing is said kept, and both roots are gone"
        (with-account c
                      (list (cadr cg) (witness-said c) (and (line-with c "NOT REMOVED") #t) (roots-gone? c))
                      '((#t #t #t 143) ("WITNESS OF sigwitresult AT THE SIGNAL: 1 line(s), kept as out/sigwitresult.witness") #f #t))
        '((#t #t #t 143) ("WITNESS OF sigwitresult AT THE SIGNAL: 1 line(s), kept as out/sigwitresult.witness") #f #t)))

(printf "== CLOCK: a clock that cannot be read while stopping a launch is named ==\n")
;; A `perl` on PATH that answers the monotonic clock's reading with a word
;; that is not a number, once armed, and passes every other use through --
;; the runner's re-exec, launch.pl, the probe. It is armed by this row after
;; the fixture has started and before TERM, so the only clock reads it
;; fails are the ones the signal path makes: the wait for the watcher.
(let* ((c (inner! '("ok.py" "wait.sc")))
       (shim (string-append root "/shim-perl"))
       (real (begin (sh "command -v perl > " root "/real-perl")
                    (let ((t (slurp (string-append root "/real-perl"))))
                      (if (and (> (string-length t) 0)
                               (char=? #\newline (string-ref t (- (string-length t) 1))))
                          (substring t 0 (- (string-length t) 1))
                          t)))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/perl")
         (string-append "#!/bin/sh\n"
                        "if [ -f clock-armed ]; then case \"$1\" in *CLOCK_MONOTONIC*) echo not-a-number; exit 0;; esac; fi\n"
                        "exec " real " \"$@\"\n"))
  (sh "chmod +x " shim "/perl")
  (start! c #f #f shim)
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid"))))
    (pid-registered! (string-append (car c) "/wait.pid"))
    (spit! (string-append (car c) "/clock-armed") "1")
    (when (and (integer? runner) (> runner 1)) (signal! runner "TERM"))
    (let ((done (finished? c 30)))
      (go! c)
      (stop-pid! (string-append (car c) "/wait.pid"))
      (let ((r (roots-of c)))
        (want "CONTROL CLOCK the real perl was found, the run started, the clock was armed, and TERM was sent"
              (list (> (string-length real) 0) started
                    (file-exists? (string-append (car c) "/clock-armed")) (integer? runner))
              '(#t #t #t #t))
        (want "CLOCK-1 a clock that cannot be read while stopping the watcher is named as the clock, not as a watcher that did not stop"
              (list done (rc-of c)
                    (and (line-with c "GROUP NOT READ" "wait" "CLOCK NOT READ") #t)
                    (and (line-with c "did not stop within") #t))
              '(#t 143 #t #f))
        (when (and r (starts-with? (car r) (string-append (cadr c) "/run-"))) (sh "rm -rf " (car r)))
        (when (and r (starts-with? (cadr r) "/tmp/ths.") (<= (string-length (cadr r)) 20)) (sh "rm -rf " (cadr r)))))))

(printf "== RS-16: the runner's marker does not reach its fixtures ==\n")
(let ((c (inner! '("ok.py" "marker.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "GUARD RS-16 a fixture does not see THEOURGIA_RUNNER_NORMALISED, so a runner it starts normalises itself"
          (list done (read-datum (string-append (car c) "/marker.txt")))
          '(#t ""))))

(printf "== RS-5: a run killed mid-way ==\n")
(let ((c (inner! '("ok.py" "probe-roots.sc" "wait.sc"))))
  (start! c)
  (let* ((started (await (string-append (car c) "/started") 60))
         (runner (pid-registered! (string-append (car c) "/runner.pid"))))
    (pid-registered! (string-append (car c) "/wait.pid"))
    (when (and (integer? runner) (> runner 1))
      (signal! runner "9"))
    (pause-tenths 10)
    (go! c)
    (stop-pid! (string-append (car c) "/wait.pid"))
    (let* ((r (roots-of c))
           (troot (and r (car r)))
           (tsock (and r (cadr r)))
           (left (entries (cadr c))))
      ;; drive.sh outlives the runner it started, so it does write a status:
      ;; 137, killed by signal 9.
      (want "CONTROL RS-5 the run started and its runner was killed by signal 9"
            (list started (integer? runner) (and (finished? c 30) (rc-of c)))
            '(#t #t 137))
      (want "RS-5 a killed run leaves exactly its two roots: one run-* entry in the base, and its socket root, marked"
            (and r (> (string-length tsock) 4)
                 (list (length left)
                       (and (pair? left) (starts-with? (car left) "run-"))
                       (equal? left (list (basename troot)))
                       (file-exists? (string-append troot "/probe-mark"))
                       (file-exists? (string-append tsock "/probe-mark"))))
            '(1 #t #t #t #t))
      (want "RS-5 and exactly one private snapshot directory, named ths-snap.<token>.*, mode 700"
            (and r (> (string-length (list-ref r 3)) 0)
                 (let ((ds (snap-dirs (list-ref r 3))))
                   (list (length ds)
                         (and (pair? ds) (file-directory? (car ds)))
                         (and (pair? ds) (mode-of (car ds))))))
            '(1 #t 700))
      ;; A SECOND RUN ON THE SAME BASE neither removes the killed run's roots
      ;; nor uses them.
      (let ((c2 (list (string-append root "/case" (number->string case-n) "b") (cadr c))))
        (sh "mkdir -p " (car c2))
        (for-each (lambda (f) (sh "cp " (car c) "/" f " " (car c2) "/" f))
                  '("run-fixtures.sh" "env.sh" "row-baseline-check.sh" "rows-baseline.txt"
                    "drive.sh" "ok.py" "probe-roots.sc"))
        (when (file-exists? (string-append (car c) "/launch.pl"))
          (sh "cp " (car c) "/launch.pl " (car c2) "/launch.pl"))
        (start! c2)
        (let* ((done (finished? c2 120))
               (r2 (roots-of c2)))
          (want "RS-5 a second run on the same base used other roots and left the killed run's three, marks intact"
                (and r (> (string-length tsock) 0)
                     (list done
                           (and r2 (not (equal? (car r2) troot)) (not (equal? (cadr r2) tsock)))
                           (file-exists? (string-append troot "/probe-mark"))
                           (file-exists? (string-append tsock "/probe-mark"))
                           (length (snap-dirs (list-ref r 3)))))
                '(#t #t #t #t 1))))
      ;; Tidy up what the killed run left, by the exact paths it reported.
      (when r
        (for-each (lambda (d)
                    (when (starts-with? d (string-append tmp-base "/ths-snap." (list-ref r 3) "."))
                      (sh "rm -rf " d)))
                  (snap-dirs (list-ref r 3))))
      (when (and r (starts-with? troot (string-append (cadr c) "/run-")))
        (sh "rm -rf " troot))
      (when (and r (starts-with? tsock "/tmp/ths.") (<= (string-length tsock) 20))
        (sh "rm -rf " tsock)))))

(printf "== the inner runs leave nothing behind ==\n")
;; A RUN THAT KEEPS ITS ROOTS SAYS WHERE THEY ARE: "NOT REMOVED: ...; the roots
;; are left for it: <run root> <socket root> <snapshot dir>". Rows whose inner
;; run keeps them by design (a census or a result that could not be read:
;; RS-11e, RS-11f) are tidied here from those exact paths. Each path is
;; checked against the three shapes a runner makes before anything is
;; removed. Found 09-23 by the code session: two sets left per runner-self run.
;; THE GUARD BELOW SEES ONLY TOKENS AN INNER RUN PRINTED on its "this run:"
;; line; a run that died before printing it is outside it. A before/after
;; listing of /tmp would not do better: another suite running at the same time
;; adds its own live roots there (measured 09-23 19:28, a concurrent suite13).
(define (inner-dirs)
  (filter (lambda (n) (starts-with? n "case")) (entries root)))
(define (words-of line)
  (let loop ((cs (string->list line)) (cur '()) (acc '()))
    (cond ((null? cs) (reverse (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
          ((char=? (car cs) #\space) (loop (cdr cs) '() (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
          (else (loop (cdr cs) (cons (car cs) cur) acc)))))
(define (strip-colon w)
  (if (and (> (string-length w) 0) (memv (string-ref w (- (string-length w) 1)) '(#\: #\; #\,)))
      (substring w 0 (- (string-length w) 1))
      w))
(define (runner-made? path)
  (or (and (starts-with? path (string-append root "/base")) (contains? path "/run-"))
      (and (starts-with? path "/tmp/ths.") (<= (string-length path) 20))
      (contains? path "/ths-snap.")))
(define (tokens-seen)
  (let loop ((ds (inner-dirs)) (acc '()))
    (if (null? ds) acc
        (loop (cdr ds)
              (append (filter (lambda (t) (> (string-length t) 0))
                              (map (lambda (l)
                                     (let ((ws (words-of l)))
                                       (if (and (>= (length ws) 4) (equal? (car ws) "this") (equal? (cadr ws) "run:")
                                                (equal? (caddr ws) "token"))
                                           (strip-colon (cadddr ws))
                                           "")))
                                   (lines-of (slurp (string-append root "/" (car ds) "/run.log")))))
                      acc)))))
(for-each
  (lambda (dname)
    (for-each
      (lambda (l)
        (when (starts-with? l "NOT REMOVED")
          (for-each (lambda (w)
                      (let ((pth (strip-colon w)))
                        (when (and (starts-with? pth "/") (runner-made? pth) (file-exists? pth))
                          (sh "chmod -R u+rwX " pth " 2>/dev/null; rm -rf " pth))))
                    (words-of l))))
      (lines-of (slurp (string-append root "/" dname "/run.log")))))
  (inner-dirs))
(let ((toks (tokens-seen)))
  (want "GUARD no inner run's token has a socket root or a snapshot directory left after the tidy"
        (filter (lambda (t)
                  (or (file-exists? (string-append "/tmp/ths." t))
                      (pair? (snap-dirs t))))
                toks)
        '()))

(printf "== RS-G: a fixture's want guards its expected value ==\n")
(let ((c (inner! '("ok.py" "want-bare.sc" "want-guarded.sc" "want-mention.sc" "want-tolerant.sc" "want-gotbare.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         (line (find (lambda (l) (starts-with? l "UNGUARDED FIXTURES")) (lines-of (run-log c))))
         (named? (lambda (w) (and line (word-in? line w) #t))))
    (want "RS-G the runner names the fixtures whose want evaluates its expected value bare (also when the guard is only mentioned) or its computed value bare, and not those that guard both, by caught or another guard"
          (list done (named? "want-bare") (named? "want-mention") (named? "want-gotbare") (named? "want-guarded") (named? "want-tolerant"))
          '(#t #t #t #t #f #f))))

(printf "== RS-R: every refusal is printed, and the code is the first one's ==\n")
;; TWO REFUSALS IN ONE RUN: a fixture not green (code 2) and an unguarded one
;; (code 4). Both lines are printed, in the runner's order; the code is 2.
(let ((c (inner! '("ok.py" "red.sc" "want-bare.sc"))))
  (start! c)
  (let* ((done (finished? c 120))
         ;; the positions of the two refusal lines in the log, in its order
         (at (lambda (text) (let loop ((ls (lines-of (run-log c))) (i 0))
                              (cond ((null? ls) #f) ((contains? (car ls) text) i) (else (loop (cdr ls) (+ i 1)))))))
         (red (at "REFUSING: 1 fixture(s) not green"))
         (unguarded (at "REFUSING: unguarded fixture(s)")))
    (want "RS-R a run with a red fixture and an unguarded one prints both refusals, the red one first, and exits with its code"
          (list done (and red #t) (and unguarded #t) (and red unguarded (< red unguarded)) (rc-of c))
          '(#t #t #t #t 2))))

(printf "== RS-H: a lone failure line makes a fixture red ==\n")
;; NOTHING BUT THE LINE: the fixture's counters say 0 and its sentinel is
;; there; the one line beginning FAIL, written on its error port after an
;; unfinished line on its output, is what makes it red. A violation that a
;; verb's guard turned into an answer is red through this alone.
(let ((c (inner! '("ok.py" "failline.sc"))))
  (start! c)
  (let ((done (finished? c 120)))
    (want "RS-H a fixture with counters 0, its sentinel, and one FAIL line on its error port after an unfinished line is red, and the run refuses with code 2"
          (list done (and (line-with c "RED failline") #t) (rc-of c))
          '(#t #t 2))))

(printf "== RS-W: a violation in a child is red by the witness directory ==\n")
;; ONE INNER RUN, SIX FIXTURES (see witness-child-text): only witnessred's
;; child writes into a directory the runner named and reads; witnessunread
;; leaves a line there the runner cannot read.
(let ((c (inner! '("ok.py" "witnessred.sc" "witnessquiet.sc" "witnessown.sc" "witnessunread.sc" "late1.sc" "late2.sc"))))
  (start! c)
  (let* ((done (finished? c 180))
         (red-line (find (lambda (l) (starts-with? l "RED witnessred")) (lines-of (run-log c))))
         (summary (find (lambda (l) (starts-with? l "witness lines:")) (lines-of (run-log c))))
         (out-text (lambda (n) (slurp (string-append (car c) "/out/" n ".out")))))
    (printf "RS-W reading: rc ~s; ~s; ~s\n" (and done (rc-of c)) red-line summary)
    (want "RS-W a fixture whose child violates with its error port sent to /dev/null is red by the witness alone: counters 0, its sentinel there, and its RED line says witness=1; the run refuses with 2"
          (list done (rc-of c) (and red-line (word-in? red-line "witness=1") (word-in? red-line "counters=0")
                                    (word-in? red-line "sentinel=1") #t)
                (file-exists? (string-append (car c) "/out/witnessred.witness")))
          '(#t 2 #t #t))
    (want "RS-W a fixture whose child runs the check and does not violate is green, and no witness directory of it is kept"
          (list (and (line-with c "RED witnessquiet") #t) (file-exists? (string-append (car c) "/out/witnessquiet.witness")))
          '(#f #f))
    (want "RS-W a line written after a fixture ended, into its directory, is not counted for the next fixture: each has a fresh one"
          (list (and (line-with c "RED late1") #t) (and (line-with c "RED late2") #t)
                (contains? (out-text "late2") "its own directory is another: #t"))
          '(#f #f #t))
    (want "RS-W a fixture that points its child at a directory of its own is not red for that child, and its directory holds the check's line, in one file, and no other"
          (list (and (line-with c "RED witnessown") #t)
                (contains? (out-text "witnessown") "its own directory holds (1 \"FAIL degeneracy: kept-prefix: a stand-in violation\\n\")"))
          '(#f #t))
    (want "RS-W a witness the runner cannot read is not an empty one: the fixture is red with witness=UNREAD and the runner says why"
          (list (and (line-with c "RED witnessunread" "witness=UNREAD") #t) (and (line-with c "WITNESS UNREAD for witnessunread") #t))
          '(#t #t))
    (want "RS-W the summary names the fixtures with witness lines, with the count or UNREAD"
          summary
          "witness lines: 2 fixture(s) in: witnessred(1) witnessunread(UNREAD)")))

(printf "== RS-W count: a count that fails is UNREAD, not an empty witness ==\n")
;; THE COUNT'S OWN READ FAILS: a grep first on the inner run's PATH exits 2
;; when its last argument is witnesscount's witness text (the runner's count
;; of it), leaving a mark, and execs the real grep for every other call, so
;; no other grep of the runner is touched. The fixture left one line; the
;; runner must say UNREAD, never count it as none.
(let* ((c (inner! '("ok.py" "witnesscount.sc")))
       (shim (string-append root "/shim-grep"))
       (mark (string-append shim "/called"))
       (real (begin (sh "command -v grep > " root "/real-grep")
                    (let ((t (slurp (string-append root "/real-grep"))))
                      (if (and (> (string-length t) 0)
                               (char=? #\newline (string-ref t (- (string-length t) 1))))
                          (substring t 0 (- (string-length t) 1))
                          t)))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/grep")
         (string-append "#!/bin/sh\n"
                        "last=; for a in \"$@\"; do last=$a; done\n"
                        "case \"$last\" in */witness/witnesscount.text) : > " mark "; exit 2;; esac\n"
                        "exec " real " \"$@\"\n"))
  (sh "chmod +x " shim "/grep")
  (start! c #f #f shim)
  (let ((done (finished? c 120)))
    (want "CONTROL RS-W count the run finished, the real grep was found, and the shim was called for witnesscount's witness text"
          (list done (> (string-length real) 0) (file-exists? mark))
          '(#t #t #t))
    (want "RS-W count a witness whose lines cannot be counted is UNREAD: the fixture is red with witness=UNREAD, the runner says why, and the summary names it"
          (list (and (line-with c "RED witnesscount" "witness=UNREAD") #t)
                (and (line-with c "WITNESS UNREAD for witnesscount: its lines could not be counted") #t)
                (and (line-with c "witness lines: 1 fixture(s) in: witnesscount(UNREAD)") #t)
                (rc-of c))
          '(#t #t #t 2))))

(printf "== RS-S: a root a shell would split is refused before anything is made from it ==\n")
;; A ROOT HOLDING A SPACE: unquoted, `rm -rf <d>/a b` removes <d>/a, the
;; directory beside the one meant. Each case makes <d>/a/keep as the sentinel
;; and gives the space-holding <d>/a b; the guard refuses before any command.
(define (spaced-case name)
  (let ((d (string-append root "/" name)))
    (sh "mkdir -p " d "/a")
    (spit! (string-append d "/a/keep") "kept")
    (list d (string-append d "/a/keep") (string-append d "/a b"))))
(define guard-line "may use only letters, digits, / . - and _")
(define (s-fixture! dir name)
  (spit! (string-append dir "/" name ".sc")
         (string-append "(import (chezscheme))\n(include \"expected.ss\")\n"
                        "(system (string-append \"rm -rf \" (getenv \"THEOURGIA_TEST_ROOT\") \"/x\"))\n"
                        "(printf \"" name " ran~%\")\n")))
(let* ((c (inner! '())) (s (spaced-case "s1")) (out (string-append (car c) "/s1.out"))
       (rc (sh "cd " (car c) " && THEOURGIA_TEST_ROOT='" (caddr s) "' sh run-fixtures.sh > " out " 2>&1 < /dev/null"))
       (text (slurp out)))
  (want "RS-S1 the runner given a base holding a space refuses it before anything is made: exit 2, the line naming THEOURGIA_TEST_ROOT and the space, the sentinel beside it untouched, nothing made beside it"
        (list rc (contains? text (string-append "REFUSING: THEOURGIA_TEST_ROOT " guard-line " (it holds ' ')"))
              (slurp (cadr s)) (entries (car s)) (entries (string-append (car s) "/a")))
        '(2 #t "kept" ("a") ("keep"))))
;; THE VALUE IS PRINTED AS IT WAS GIVEN: a backslash is one of the characters
;; refused, and an echo that expands escapes broke the line that says so.
(let* ((c (inner! '())) (out (string-append (car c) "/s7.out")) (value (string-append root "/s7/a\\nb"))
       (rc (sh "cd " (car c) " && THEOURGIA_TEST_ROOT='" value "' sh run-fixtures.sh > " out " 2>&1 < /dev/null")))
  (want "RS-S7 the runner given a base holding a backslash and an n refuses it on one line, the value as it was given: exit 2"
        (list rc (and (member (string-append "REFUSING: THEOURGIA_TEST_ROOT " guard-line " (it holds '\\'): " value) (lines-of (slurp out))) #t)
              (file-exists? (string-append root "/s7")))
        '(2 #t #f)))
(let* ((c (inner! '())) (s (spaced-case "s2")) (out (string-append (car c) "/s2.out")))
  (s-fixture! (car c) "s2")
  (let* ((rc (sh "cd " (car c) " && THEOURGIA_TEST_ROOT='" (caddr s) "' scheme --script s2.sc > " out " 2>&1 < /dev/null"))
         (text (slurp out)))
    (want "RS-S2 a fixture run alone with a root holding a space is refused at its include of expected.ss: exit 2, the line naming THEOURGIA_TEST_ROOT and the space, its shell command never run, the sentinel untouched"
          (list rc (contains? text (string-append "REFUSING: THEOURGIA_TEST_ROOT " guard-line " (it holds #\\space)"))
                (contains? text "s2 ran") (slurp (cadr s)) (entries (car s)))
          '(2 #t #f "kept" ("a")))))
(let* ((s (spaced-case "s3")) (out (string-append root "/s3.out"))
       (rc (sh "scheme --script dirfault.sc '" (caddr s) "' > " out " 2>&1 < /dev/null"))
       (text (slurp out)))
  (want "RS-S3 a probe given a directory holding a space refuses it: exit 2, the line naming the directory argument and the space, the sentinel untouched, nothing made beside it"
        (list rc (contains? text (string-append "REFUSING: the directory argument " guard-line " (it holds #\\space)"))
              (slurp (cadr s)) (entries (car s)))
        '(2 #t "kept" ("a"))))
(let* ((c (inner! '())) (s (spaced-case "s4")) (out (string-append (car c) "/s4.out")))
  (s-fixture! (car c) "s4")
  (let* ((rc (sh "cd " (car c) " && THEOURGIA_TEST_ROOT=" (car s) "/ok scheme --script s4.sc > " out " 2>&1 < /dev/null"))
         (text (slurp out)))
    (want "RS-S4 CONTROL: the same fixture with a root of letters, digits and / . - _ runs its shell command and finishes, the sentinel untouched"
          (list rc (contains? text "s4 ran") (contains? text "REFUSING") (slurp (cadr s)))
          '(0 #t #f "kept"))))
;; EVERY PROGRAM OF THIS DIRECTORY THAT NAMES A SHELL PRIMITIVE RUNS THE GUARD
;; BEFORE ANY FORM OF ITS OWN: its first top-level form after its import forms
;; is (include "expected.ss"), whose definitions check the paths it takes from
;; outside before anything runs. TWO FACTS per file, read with the reader and
;; no procedure body: (1) the file names system, process or
;; open-process-ports anywhere in its forms; (2) its first top-level form after
;; its import forms is the include. A file with (1) and not (2) is red; a file
;; that does not read is red. THE FILES READ: every .sc beside this one, and
;; every .ss beside it whose first form is an import form (a program of its
;; own, run by hand or as a child: query-base.ss, read-receipt-base.ss and
;; validity-base.ss today, and start-driver.ss, which names none) or that does
;; not read at all (counted as a program, and red).
;; AND THE INCLUDED HELPERS (every other .ss that names a shell primitive):
;; every top-level form is one of a few INERT shapes, so including one runs no
;; shell: a procedure definition (define (f ...) ...); a definition whose value
;; is a literal, a quoted datum, a symbol, a lambda or a case-lambda; a macro
;; by syntax-rules. Any other form is red, a quasiquoted value, a record type
;; and a macro whose transformer is another expression among them (each can
;; run code at the include).
;; WHAT IT DOES NOT SEE, and does not claim: a shell reached through a
;; library's own export; a command a child program runs (the child's own
;; guard, if it is a program of this directory, is read here as a file); the
;; python fixtures; a primitive bound under another name by an import's rename.
;; IT READS NAMES, NOT BINDINGS: it assumes the standard bindings of the
;; keywords it trusts (quote, lambda, case-lambda, syntax-rules, define,
;; define-syntax) and of the shell primitives' names. A file that rebinds one
;; of them (a helper with (define quote system), then (quote "true")), or a
;; program that includes a helper under an import that renames or excludes
;; one, is not seen. The helper row is for the mistake, a helper that grows a
;; top-level call, not for a helper written to defeat it.
(define shell-primitives '(system process open-process-ports))
(define (forms-of file)
  (guard (e (#t 'unreadable))
    (call-with-input-file file
      (lambda (p) (let loop ((out '())) (let ((x (read p))) (if (eof-object? x) (reverse out) (loop (cons x out)))))))))
;; -> the symbols X holds, in reading order (strings and other atoms left out)
(define (symbols-in x)
  (cond ((symbol? x) (list x))
        ((pair? x) (append (symbols-in (car x)) (symbols-in (cdr x))))
        ((vector? x) (apply append (map symbols-in (vector->list x))))
        (else '())))
(define (names-shell? forms) (exists (lambda (y) (memq y shell-primitives)) (symbols-in forms)))
(define (import-form? x) (and (pair? x) (eq? (car x) 'import)))
;; -> #t when the first top-level form after the import forms is the include
(define (include-first? forms)
  (let ((rest (let skip ((fs forms)) (if (and (pair? fs) (import-form? (car fs))) (skip (cdr fs)) fs))))
    (and (pair? rest) (equal? (car rest) '(include "expected.ss")))))
;; -> 'unreadable, #t (names a shell and the include is not first), or #f
(define (unguarded-shell? file)
  (let ((forms (forms-of file)))
    (cond ((eq? forms 'unreadable) 'unreadable)
          ((and (names-shell? forms) (not (include-first? forms))) #t)
          (else #f))))
;; -> #t for a top-level form that runs nothing when the file is included
(define (inert-form? x)
  (and (pair? x)
       (case (car x)
         ((define)
          (and (pair? (cdr x))
               (or (pair? (cadr x))
                   (and (symbol? (cadr x))
                        (or (null? (cddr x))
                            (let ((v (caddr x)))
                              (or (not (pair? v)) (memq (car v) '(quote lambda case-lambda)))))))))
         ((define-syntax)
          (and (pair? (cdr x)) (pair? (cddr x)) (pair? (caddr x)) (eq? (car (caddr x)) 'syntax-rules)))
         (else #f))))
;; -> the top-level forms of FILE that are not inert, or 'unreadable
(define (helper-runs file)
  (let ((forms (forms-of file)))
    (if (eq? forms 'unreadable)
        'unreadable
        (filter (lambda (x) (not (inert-form? x))) forms))))
(define (suffixed? f s) (let ((n (string-length f)) (m (string-length s))) (and (> n m) (string=? (substring f (- n m) n) s))))
;; -> program, helper or #f for the .ss at PATH: a program opens with an import
;; form or does not read; a helper is any other .ss that names a shell primitive
(define (ss-kind path)
  (let ((fs (forms-of path)))
    (cond ((eq? fs 'unreadable) 'program)
          ((and (pair? fs) (import-form? (car fs))) 'program)
          ((and (pair? fs) (names-shell? fs)) 'helper)
          (else #f))))
;; -> the names of DIR's programs (every .sc, and the .ss that are programs) and
;; of its helpers, sorted
(define (programs-in dir)
  (list-sort string<? (filter (lambda (f) (or (suffixed? f ".sc") (and (suffixed? f ".ss") (eq? (ss-kind (string-append dir "/" f)) 'program))))
                              (directory-list dir))))
(define (helpers-in dir)
  (list-sort string<? (filter (lambda (f) (and (suffixed? f ".ss") (eq? (ss-kind (string-append dir "/" f)) 'helper)))
                              (directory-list dir))))
;; -> the programs of DIR that name a shell primitive without the include
;; first, or do not read; and the helpers of DIR with a form that is not inert
(define (unguarded-in dir)
  (filter (lambda (f) (unguarded-shell? (string-append dir "/" f))) (programs-in dir)))
(define (running-helpers-in dir)
  (filter (lambda (f) (let ((r (helper-runs (string-append dir "/" f)))) (or (eq? r 'unreadable) (pair? r)))) (helpers-in dir)))
(define program-files (programs-in "."))
(define helper-files (helpers-in "."))
(printf "RS-S5 reading: ~a programs read (~a of them .ss), ~a helpers that name a shell primitive: ~s\n"
        (length program-files) (length (filter (lambda (f) (suffixed? f ".ss")) program-files))
        (length helper-files) helper-files)
(want "RS-S5 every program of this directory that names a shell primitive has the include as its first top-level form after its imports, so it runs the guard before any form of its own (the files that do not, or do not read)"
      (unguarded-in ".")
      '())
(want "RS-S5 every top-level form of an included helper that names a shell primitive is one of the inert shapes, read by name (the helpers with another form)"
      (running-helpers-in ".")
      '())
;; ITS CONTROLS, each a small file it reads: a program that shells with the
;; include second is flagged; one that names no shell primitive is passed over;
;; one whose include stands first is passed; one that does not read is
;; flagged. A helper whose top level calls a shell, defines a value by one,
;; quasiquotes one, or declares a record type or a macro whose expression runs
;; one, is flagged; one of inert definitions only is passed. And THE SELECTION
;; ITSELF, over a directory of its own: a .ss that does not read is a program
;; and red, a helper with a quasiquoted shell is red, a guarded program passes.
(define (control! name text) (let ((f (string-append root "/" name))) (spit! f text) f))
(want "RS-S5c the reading flags a program that shells with the include second and one that does not read, and passes one that names no shell primitive and one whose include stands first"
      (map (lambda (c) (and (unguarded-shell? (control! (car c) (cdr c))) #t))
           (list (cons "c-include-second.sc" "(import (chezscheme))\n(define d \"x\")\n(include \"expected.ss\")\n(system \"true\")\n")
                 (cons "c-unreadable.sc" "(import (chezscheme))\n(system \"true\"\n")
                 (cons "c-no-shell.sc" "(import (chezscheme))\n(define d \"x\")\n(display d)\n")
                 (cons "c-include-first.sc" "(import (chezscheme))\n(include \"expected.ss\")\n(define d \"x\")\n(system \"true\")\n")))
      '(#t #t #f #f))
(want "RS-S5c a helper whose top level calls a shell, defines a value by one, quasiquotes one, or declares a record type or a macro whose expression runs one is flagged; one of inert definitions only is passed"
      (map (lambda (c) (let ((r (helper-runs (control! (car c) (cdr c))))) (and (pair? r) #t)))
           (list (cons "h-call.ss" "(define (f) (system \"true\"))\n(f)\n")
                 (cons "h-value.ss" "(define x (system \"true\"))\n")
                 (cons "h-qq.ss" "(define x `(,(system \"true\")))\n")
                 (cons "h-record.ss" "(define-record-type thing (fields a) (protocol (begin (system \"true\") (lambda (new) new))))\n")
                 (cons "h-syntax.ss" "(define-syntax m (begin (system \"true\") (syntax-rules () ((_ x) x))))\n")
                 (cons "h-defs.ss" "(define n 0)\n(define seen '())\n(define (f) (system \"true\"))\n(define g (lambda () (system \"true\")))\n(define-syntax h (syntax-rules () ((_ x) x)))\n")))
      '(#t #t #t #t #t #f))
(define selection-dir (string-append root "/rs-s5-selection"))
(want "RS-S5c the selection over a directory: a .ss that does not read is a program and red, a helper with a quasiquoted shell is red, a program with the include first passes"
      (begin
        (sh "mkdir -p " selection-dir)
        (spit! (string-append selection-dir "/p-unreadable.ss") "(import (chezscheme))\n(system \"true\"\n")
        (spit! (string-append selection-dir "/p-guarded.ss") "(import (chezscheme))\n(include \"expected.ss\")\n(system \"true\")\n")
        (spit! (string-append selection-dir "/h-qq.ss") "(define x `(,(system \"true\")))\n")
        (list (unguarded-in selection-dir) (running-helpers-in selection-dir)))
      '(("p-unreadable.ss") ("h-qq.ss")))
;; HOW A FIXTURE ENDS: one that printed a FAIL line must not exit 0. The runner
;; judges by what a fixture prints, but a fixture run alone answers its caller
;; with its status, and one whose counts the runner's patterns do not match
;; has nothing else. READ WITH THE READER, over every .sc the runner runs: its
;; last top-level form has one of TWO SHAPES. S1: an exit form whose argument
;; is not a literal. S2: a call of start-scheduler or
;; start-scheduler-with-teardown from which following the last element down,
;; form by form, reaches an exit form of S1's kind. Any other program is in
;; the list below with its reason, and THE LIST IS READ BOTH WAYS: a name that
;; is no program the runner runs is red, and so is one that has a shape.
;; WHAT IT DOES NOT SEE, and does not claim: an earlier exit; a guard that
;; answers 0; whether the argument depends on the count. S2 reads the last
;; element, not control flow. It is the shape of the ending that is read, by
;; NAMES, NOT BINDINGS, as above: a quoted list (exit bad) standing last in a
;; scheduler's body is taken for an exit form, and a file that rebinds exit or
;; start-scheduler is not seen.
;; THE HELPERS ARE THE RUNNER'S OWN: the names its loop skips, read from that
;; line of run-fixtures.sh; a line that is not there once is red. A NAME IT
;; SKIPS BECAUSE IT RAN BEFORE THE LOOP IS READ ALL THE SAME: a .sc the
;; runner launches by its literal name is a program here. Those names are read
;; in the one spelling the runner uses (run_tracked after spaces, scheme
;; --script, a bare name), and a launch in another spelling gives no name.
;; SO THE LAUNCH LINES THEMSELVES ARE PINNED, WHOLE: every line of
;; run-fixtures.sh that names run_tracked and is no comment line, without the
;; spaces and tabs at its ends, is one of the lines below, in the file's
;; order. A launch added through run_tracked is red however it is spelled, and
;; so is a launch line changed or removed. The price: a limit changed from 120
;; to 180 is red too, and whoever changes such a line renews the list, and
;; looks whether the program it launches is read here. A line that names
;; run_tracked after other text, in a function's body or in a comment at its
;; end, is read like any other.
;; WHAT THE PIN DOES NOT SEE: a program started on a line that does not name
;; run_tracked. The runner starts one scheme program so today, its own probe:
;; scheme --script on the .probe.ss it has just written, a sleep, which is no
;; program of this directory, so no ending is read for it. A call of a
;; function that wraps run_tracked is such a line too, and so is what follows
;; a launch's backslash on the next line. NOR A LAUNCH IN ANOTHER FILE: the
;; runner sources none; row-baseline-check.sh, which it runs with sh, starts
;; no scheme and no python; launch.pl, which run_tracked runs, starts the
;; command it is given, and ps for its census. What a fixture starts itself is
;; not read.
;; THE PYTHON FIXTURES ARE OUTSIDE IT, since scheme's reader does not read
;; them; the ones the runner runs are pinned by name, so a new one is red
;; until it is added here with how it ends: datum-processes and
;; working-processes by an assert that raises, q8-cli by SystemExit on its
;; count.
(define launched-fixtures '("expansion-branches.sc" "structure.sc"))
(define pinned-launch-lines
  '("run_tracked() {"
    "run_tracked 120 \"$out/preflight.out\" preflight scheme --script expansion-branches.sc"
    "run_tracked 120 \"$out/structure.out\" structure scheme --script structure.sc"
    "run_tracked \"$fixture_limit\" \"$out/$n.out\" \"$n\" $runner \"$f\""))
(define python-fixtures '("datum-processes.py" "q8-cli.py" "working-processes.py"))
(define endings-listed
  '(("prints readings for a person and judges none: a wrong one is reported by nothing"
     "actor-check.sc" "actor-cost.sc" "crc-cost.sc" "dep-check.sc" "devino.sc" "ffiprobe.sc" "inode-detect.sc"
     "link-barrier.sc" "reader-creates.sc" "smoke-crc32.sc" "smoke-shortwrite.sc" "smoke-wire-trace.sc"
     "verify-guard.sc" "verify-l4.sc")
    ("a probe: run with no argument it prints its usage and exits 2"
     "barrier-probe.sc" "dirfault.sc" "dirflush.sc" "fault-file.sc" "fault-pipe.sc" "probe.sc" "row.sc"
     "shared-lock.sc" "stagefault.sc")
    ("another fixture's child: run with no argument it prints its usage and exits 0"
     "evidence-index-child.sc" "working-process-child.sc")
    ("keeps no count and fails by raising"
     "crlf-consumers.sc")
    ;; READ BY RUNNING: with one expectation made false (stage-gate: with one
    ;; finding added) each of these prints it and exits 1
    ("its exit on the count stands inside a conditional or a dynamic-wind, not last"
     "crash.sc" "paper-scenario.sc" "stage-gate.sc")))
(define (last-of x) (if (pair? (cdr x)) (last-of (cdr x)) (car x)))
(define (exit-form? x) (and (pair? x) (eq? (car x) 'exit)))
;; -> #t for an exit form whose argument is a name or a call
(define (exit-on-value? x)
  (and (exit-form? x) (pair? (cdr x))
       (let ((v (cadr x))) (or (symbol? v) (and (pair? v) (not (eq? (car v) 'quote)))))))
;; -> the first exit form met going from X to its last element, and on, or #f
(define (exit-down x)
  (cond ((not (and (pair? x) (list? x))) #f)
        ((exit-form? x) x)
        (else (exit-down (last-of x)))))
;; -> S1, S2, #f (neither) or unreadable
(define (ending-of file)
  (let ((forms (forms-of file)))
    (cond ((eq? forms 'unreadable) 'unreadable)
          ((null? forms) #f)
          (else
           (let ((x (last-of forms)))
             (cond ((exit-on-value? x) 'S1)
                   ((and (pair? x) (memq (car x) '(start-scheduler start-scheduler-with-teardown))
                         (exit-on-value? (exit-down x)))
                    'S2)
                   (else #f)))))))
;; -> the names the runner's loop skips as helpers, without their extension
(define (runner-helpers text)
  (let* ((mark ") helpers=\"$helpers $n\"; continue;;")
         (ls (filter (lambda (l) (contains? l mark)) (lines-of text))))
    (if (= (length ls) 1)
        (let loop ((cs (string->list (car ls))) (word '()) (out '()))
          (define (done) (if (null? word) out (cons (list->string (reverse word)) out)))
          (cond ((char=? (car cs) #\)) (reverse (done)))
                ((char=? (car cs) #\|) (loop (cdr cs) '() (done)))
                ((char=? (car cs) #\space) (loop (cdr cs) word out))
                (else (loop (cdr cs) (cons (car cs) word) out))))
        '())))
;; -> the .sc files the runner's TEXT launches by a literal name: the word
;; after "scheme --script " on each line that begins with run_tracked
(define (launched-by-name text)
  (define (unindented l) (if (starts-with? l " ") (unindented (substring l 1 (string-length l))) l))
  (define (word-at l i)
    (let loop ((j i)) (if (or (= j (string-length l)) (char=? (string-ref l j) #\space)) (substring l i j) (loop (+ j 1)))))
  (define mark "scheme --script ")
  (define (program-of l)
    (let loop ((i 0))
      (cond ((> (+ i (string-length mark)) (string-length l)) "")
            ((string=? mark (substring l i (+ i (string-length mark)))) (word-at l (+ i (string-length mark))))
            (else (loop (+ i 1))))))
  (list-sort string<?
    (filter (lambda (w) (and (suffixed? w ".sc") (not (contains? w "$"))))
            (map program-of (filter (lambda (l) (starts-with? l "run_tracked ")) (map unindented (lines-of text)))))))
;; -> the lines of TEXT that name run_tracked and are no comment lines, each
;; without the spaces and tabs at its ends, in order
(define (launch-lines text)
  (define (blank? c) (memv c '(#\space #\tab)))
  (define (trimmed l)
    (let ((n (string-length l)))
      (cond ((= n 0) l)
            ((blank? (string-ref l 0)) (trimmed (substring l 1 n)))
            ((blank? (string-ref l (- n 1))) (trimmed (substring l 0 (- n 1))))
            (else l))))
  (filter (lambda (l) (and (contains? l "run_tracked") (not (starts-with? l "#"))))
          (map trimmed (lines-of text))))
(define (launch-lines-pinned? text) (equal? (launch-lines text) pinned-launch-lines))
;; -> the files of DIR with EXT that the runner runs: one it launches by name,
;; or one of its loop's, which is no helper and no library of the tree (it
;; tests for one by the same line)
(define (run-by-runner dir ext helpers launched)
  (list-sort string<?
    (filter (lambda (f)
              (and (suffixed? f ext)
                   (or (member f launched)
                       (and (not (member (substring f 0 (- (string-length f) (string-length ext))) helpers))
                            (not (exists (lambda (l) (starts-with? l "(library (theourgia")) (lines-of (slurp (string-append dir "/" f)))))))))
            (directory-list dir))))
;; -> three lists: the programs of DIR with neither shape that LISTED does not
;; name; the names of LISTED that are not among them; those that have a shape
(define (endings-off dir programs listed)
  (define (shaped? f) (memq (ending-of (string-append dir "/" f)) '(S1 S2)))
  (list (filter (lambda (f) (not (or (member f listed) (shaped? f)))) programs)
        (filter (lambda (f) (not (member f programs))) listed)
        (filter (lambda (f) (and (member f programs) (shaped? f))) listed)))
(define skipped-by-runner (runner-helpers (slurp "run-fixtures.sh")))
(define launched-by-runner (launched-by-name (slurp "run-fixtures.sh")))
(define ending-programs (run-by-runner "." ".sc" skipped-by-runner launched-by-runner))
(define ending-names (apply append (map cdr endings-listed)))
(printf "RS-E reading: ~a programs read, ~a of them listed under ~a reasons; run by the runner and not read here: ~s; launched by name: ~s; names its loop skips: ~s\n"
        (length ending-programs) (length ending-names) (length endings-listed) (run-by-runner "." ".py" skipped-by-runner launched-by-runner)
        launched-by-runner skipped-by-runner)
(want "RS-E every .sc the runner runs ends in an exit on a value, plainly or as the last thing its scheduler's body does, or is listed with its reason (neither and not listed; listed and not a program it runs; listed and ending so)"
      (endings-off "." ending-programs ending-names)
      '(() () ()))
(want "RS-E the python fixtures the runner runs, which this reading does not cover, are the ones named here with how each ends"
      (run-by-runner "." ".py" skipped-by-runner launched-by-runner)
      python-fixtures)
(want "RS-E the .sc files the runner launches by their literal names, outside its loop, are the ones named here"
      launched-by-runner
      launched-fixtures)
(want "RS-E the lines of run-fixtures.sh that name run_tracked, comment lines apart, are the ones written here, whole and in order"
      (launch-lines (slurp "run-fixtures.sh"))
      pinned-launch-lines)
;; ITS CONTROLS, small files it reads. A reading of the last LINE in place of
;; the last form would get four of them wrong: the string, the when, the exit
;; over several lines and the one with a comment after it.
(want "RS-Ec no ending: a last printf, an exit in a comment, one in a string, a literal argument, no argument, an exit inside a last when, a scheduler body whose last element reaches none or reaches a literal, a file that does not read"
      (map (lambda (c) (ending-of (control! (car c) (string-append "(import (chezscheme))\n(define bad 0)\n" (cdr c)))))
           '(("e-printf.sc" . "(printf \"done\\n\")\n")
             ("e-comment.sc" . "(printf \"done\\n\")\n;; then\n;(exit (if (zero? bad) 0 1))\n")
             ("e-string.sc" . "(printf \"then\n(exit (if (zero? bad) 0 1))\")\n")
             ("e-literal.sc" . "(exit 0)\n")
             ("e-none.sc" . "(exit)\n")
             ("e-when.sc" . "(when (> bad 0)\n  (printf \"bad\\n\")\n(exit bad))\n")
             ("e-scheduler-none.sc" . "(start-scheduler (lambda () (when (> bad 0) (exit bad)) (printf \"done\\n\")))\n")
             ("e-scheduler-literal.sc" . "(start-scheduler (lambda () (printf \"done\\n\") (exit 0)))\n")
             ("e-unreadable.sc" . "(exit (if (zero? bad) 0 1)\n")))
      '(#f #f #f #f #f #f #f #f unreadable))
(want "RS-Ec an ending: an exit on a value, one over several lines, one with a comment after it, one last in a scheduler's body, one last in a body run with a teardown"
      (map (lambda (c) (ending-of (control! (car c) (string-append "(import (chezscheme))\n(define bad 0)\n" (cdr c)))))
           '(("e-plain.sc" . "(exit (if (zero? bad) 0 1))\n")
             ("e-lines.sc" . "(exit\n  (if (zero? bad)\n      0\n      1))\n")
             ("e-after.sc" . "(exit (if (zero? bad) 0 1))\n;; the end\n")
             ("e-scheduler.sc" . "(start-scheduler (lambda () (let ((x 1)) (printf \"done\\n\") (exit (if (zero? bad) 0 1)))))\n")
             ("e-teardown.sc" . "(start-scheduler-with-teardown (lambda () (exit bad)))\n")))
      '(S1 S1 S1 S2 S2))
(want "RS-Ec launches by name, read from made-up runner texts: the two there are today are the ones named above; a third differs from them, and so do a launch by a variable, one in a comment, and none"
      (map (lambda (t) (let ((names (launched-by-name t))) (list names (equal? names launched-fixtures))))
           (let ((two (string-append "if [ -f structure.sc ]; then\n  run_tracked 120 \"$out/structure.out\" structure scheme --script structure.sc\nfi\n"
                                     "run_tracked 120 \"$out/preflight.out\" preflight scheme --script expansion-branches.sc\n")))
             (list two
                   (string-append two "  run_tracked 60 \"$out/third.out\" third scheme --script third.sc < /dev/null\n")
                   "  run_tracked \"$fixture_limit\" \"$out/$n.out\" \"$n\" $runner \"$f\"\n  run_tracked 60 \"$out/$p.out\" \"$p\" scheme --script $p.sc\n"
                   "# run_tracked 120 \"$out/structure.out\" structure scheme --script structure.sc\n"
                   "")))
      '((("expansion-branches.sc" "structure.sc") #t)
        (("expansion-branches.sc" "structure.sc" "third.sc") #f)
        (() #f) (() #f) (() #f)))
(want "RS-Ec the launch lines, over made-up runner texts: whether each text's lines are the pinned ones, and the names read from two spellings the names are not read in"
      (let* ((text-of (lambda (ls) (apply string-append (map (lambda (l) (string-append l "\n")) ls))))
             (today (text-of pinned-launch-lines))
             (and-line (lambda (l) (launch-lines-pinned? (string-append today l "\n"))))
             (preflight (cadr pinned-launch-lines))
             (with-preflight (lambda (l) (launch-lines-pinned? (text-of (cons* (car pinned-launch-lines) l (cddr pinned-launch-lines))))))
             (continued (lambda (file) (launch-lines (string-append today "run_tracked 60 \"$out/x.out\" x \\\n  scheme --script " file "\n")))))
        (list
         (list 'indented-by-spaces (launch-lines-pinned? (text-of (map (lambda (l) (string-append "  " l "  ")) pinned-launch-lines))))
         (list 'indented-by-a-tab (launch-lines-pinned? (text-of (map (lambda (l) (string-append "\t" l "\t")) pinned-launch-lines))))
         (list 'added-quoted (and-line "  run_tracked 60 \"$out/x.out\" x scheme --script \"import-walk.sc\""))
         (list 'added-after-a-tab (and-line "\trun_tracked 60 \"$out/x.out\" x scheme --script import-walk.sc"))
         (list 'added-python3 (and-line "  run_tracked 60 \"$out/x.out\" x python3 paths.py"))
         (list 'added-by-a-variable (and-line "  run_tracked 60 \"$out/x.out\" x scheme --script \"$p\""))
         (list 'added-on-a-continued-line (and-line "  [ -f import-walk.sc ] && \\\n    run_tracked 60 \"$out/x.out\" x scheme --script import-walk.sc"))
         (list 'added-a-second-time (and-line preflight))
         (list 'limit-changed (with-preflight "run_tracked 180 \"$out/preflight.out\" preflight scheme --script expansion-branches.sc"))
         (list 'removed (launch-lines-pinned? (text-of (cons (car pinned-launch-lines) (cddr pinned-launch-lines)))))
         (list 'in-another-order (launch-lines-pinned? (text-of (reverse pinned-launch-lines))))
         (list 'comment-after-spaces (and-line "  # run_tracked 60 \"$out/x.out\" x scheme --script import-walk.sc"))
         (list 'comment-after-a-tab (and-line "\t# run_tracked 60 \"$out/x.out\" x scheme --script import-walk.sc"))
         (list 'in-a-wrapper (and-line "launch() { run_tracked 60 \"$out/$1.out\" \"$1\" scheme --script \"$1.sc\"; }"))
         (list 'in-a-comment-at-the-end (and-line "  n=0 # run_tracked counts from here"))
         (list 'not-seen-without-it (and-line "  scheme --script import-walk.sc"))
         (list 'not-seen-by-a-wrapper (and-line "  launch import-walk"))
         (list 'not-seen-after-a-backslash (equal? (continued "import-walk.sc") (continued "own-verbs.sc")))
         (list 'no-name-from-another-spelling
               (launched-by-name "  run_tracked 60 x x scheme --script \"import-walk.sc\"\n\trun_tracked 60 x x scheme --script import-walk.sc\n"))))
      '((indented-by-spaces #t) (indented-by-a-tab #t)
        (added-quoted #f) (added-after-a-tab #f) (added-python3 #f) (added-by-a-variable #f)
        (added-on-a-continued-line #f) (added-a-second-time #f)
        (limit-changed #f) (removed #f) (in-another-order #f)
        (comment-after-spaces #t) (comment-after-a-tab #t)
        (in-a-wrapper #f) (in-a-comment-at-the-end #f)
        (not-seen-without-it #t) (not-seen-by-a-wrapper #t) (not-seen-after-a-backslash #t)
        (no-name-from-another-spelling ())))
(define endings-dir (string-append root "/rs-e-endings"))
(want "RS-Ec the list is read both ways, over a directory: a program with no ending that is not listed, a listed name that is gone and a listed program that has an ending are each named; a listed one with none is not"
      (begin
        (sh "mkdir -p " endings-dir)
        (spit! (string-append endings-dir "/new.sc") "(printf \"done\\n\")\n")
        (spit! (string-append endings-dir "/known.sc") "(printf \"done\\n\")\n")
        (spit! (string-append endings-dir "/needless.sc") "(exit (if (zero? bad) 0 1))\n")
        (endings-off endings-dir (run-by-runner endings-dir ".sc" '() '()) '("known.sc" "gone.sc" "needless.sc")))
      '(("new.sc") ("gone.sc") ("needless.sc")))
(define selected-dir (string-append root "/rs-e-selection"))
(want "RS-Ec what is read is what the runner runs, over a directory: of a counted .sc, a .py, a helper of each kind the runner skips by name, one it skips there and launches by name before, a library of the tree and a child .ss, the counted one and the launched one are read and the .py alone is named as not read"
      (begin
        (sh "mkdir -p " selected-dir)
        (for-each (lambda (c) (spit! (string-append selected-dir "/" (car c)) (cdr c)))
          '(("counted.sc" . "(exit (if (zero? bad) 0 1))\n") ("ended.py" . "raise SystemExit(1)\n")
            ("import-walk.sc" . "(define x 1)\n") ("paths.py" . "x = 1\n") ("structure.sc" . "(exit (main))\n")
            ("tree.sc" . "#!r6rs\n(library (theourgia tree) (export) (import (chezscheme)))\n")
            ("child.ss" . "(import (chezscheme))\n(printf \"done\\n\")\n")))
        (list (run-by-runner selected-dir ".sc" skipped-by-runner launched-by-runner)
              (run-by-runner selected-dir ".py" skipped-by-runner launched-by-runner)))
      '(("counted.sc" "structure.sc") ("ended.py")))
;; A LIBRARY DIRECTORY HOLDING A SPACE: fixtures build "CHEZSCHEMELIBDIRS="
;; followed by it unquoted, and the space would end the assignment
(let* ((c (inner! '())) (s (spaced-case "s6")) (out (string-append (car c) "/s6.out")))
  (s-fixture! (car c) "s6")
  (let* ((rc (sh "cd " (car c) " && CHEZSCHEMELIBDIRS='" (caddr s) ":/tmp' scheme --script s6.sc > " out " 2>&1 < /dev/null"))
         (text (slurp out)))
    (want "RS-S6 a fixture run alone with a CHEZSCHEMELIBDIRS entry holding a space is refused at its include: exit 2, the line naming that entry and the space, its shell command never run"
          (list rc (contains? text (string-append "REFUSING: an entry of CHEZSCHEMELIBDIRS " guard-line " (it holds #\\space)"))
                (contains? text "s6 ran") (slurp (cadr s)))
          '(2 #t #f "kept"))))

(printf "rows: ~a\n" rows)
(printf "~a failures\n" bad)
(sh "rm -rf " root)
(printf "runner-self complete\n")
(exit (if (zero? bad) 0 1))
