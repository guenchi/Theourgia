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

;; The fixture launcher, test/launch.pl, given commands directly.
;;
;; The design (theourgos core/briefs/launcher-design.md, versions 2 to 4.1 and
;; its interface section) gives the launcher three processes: a watcher W that
;; is the process this file starts, an anchor A that leads the fixture's
;; group G, and the command C. W owns the time limit, the stop and the census,
;; and writes one result file:
;;   id ID / status N / cleanup clean|left|survivor|unknown / member ... /
;;   note ... / end
;; These rows give W commands a fixture could not easily be made to be: a
;; command that is not executable (126), one that does not exist (127), and
;; commands that signal their own group.
;;
;; Every process a row starts is ended by its pid before the row is judged,
;; and every one ends by itself within 90 s.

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
                 "/launch-self-" (number->string (get-process-id))))
(when (file-exists? root)
  (assertion-violation 'launch-self "scratch directory already exists" root))
(let loop ((i 0))
  (when (< i (string-length root))
    (let ((c (string-ref root i)))
      (unless (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\/ #\. #\- #\_)))
        (assertion-violation 'launch-self "the scratch root needs quoting" root)))
    (loop (+ i 1))))
(system (string-append "mkdir -p " root))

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
(define (pause-tenths n)
  (sleep (make-time 'time-duration (* (remainder n 10) 100000000) (quotient n 10))))
(define (await path secs)
  (let loop ((k 0))
    (cond ((file-exists? path) #t)
          ((> k (* 10 secs)) #f)
          (else (pause-tenths 1) (loop (+ k 1))))))
;; (stop-pid! file): KILL the pid FILE holds through signal!, so only while it
;; is the process registered under it (test/signal-send.ss); a file with no
;; pid sends nothing.
;;
;; THE DESCENDANT IS REGISTERED AT THE FIRST READ OF d.pid, and is expected
;; gone by then: it is started inside W's command, and W has ended its group
;; before this file can read the pid. Registered gone, it records no instant
;; and is never signalled. What remains is the milliseconds between W's end
;; and that read, in which the pid would have to be reused. Recording the
;; instant inside the command instead (a ps after `sleep 60 &`) would put
;; one more process into the group these rows measure.
(define (stop-pid! file)
  (let ((pid (pid-of-file file)))
    (when pid (signal! pid "9"))))
(define (now-ms) (let ((t (current-time))) (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))

;; ---- the launcher --------------------------------------------------------------

(define launcher "launch.pl")
(define n 0)
;; A case directory, and the argument text that starts W in it. The command is
;; given as shell words already quoted by the row.
(define (case!)
  (set! n (+ n 1))
  (let ((d (string-append root "/c" (number->string n))))
    (sh "mkdir -p " d)
    d))
(define (getenv-or v d) (let ((x (getenv v))) (if (and x (> (string-length x) 0)) x d)))
;; THE LAUNCHER IS FOUND BESIDE THIS FILE: the runner runs fixtures with
;; test/ as the working directory, and so does a run by hand.
(define here (current-directory))
(define launcher-path (string-append here "/" launcher))
;; Runs W to its end in the foreground: `(status elapsed-ms)`.
(define (run-w d limit command)
  (let ((t0 (now-ms)))
    (sh "cd " d " && { perl " launcher-path
        " --limit " (number->string limit)
        " --out " d "/out --result " d "/result --id L" (number->string n)
        " -- " command " < /dev/null > " d "/w.log 2>&1; echo $? > " d "/w.rc; }")
    (list (read-datum (string-append d "/w.rc")) (- (now-ms) t0))))
;; Starts W in the background. W's own pid goes to w.pid from $!, never
;; from a pattern match: the shell around it carries the same words in its
;; command line. Its status goes to w.rc.
(define (start-w d limit command)
  (sh "cd " d " && { perl " launcher-path
      " --limit " (number->string limit)
      " --out " d "/out --result " d "/result --id L" (number->string n)
      " -- " command " < /dev/null > " d "/w.log 2>&1 & echo $! > " d "/w.pid; wait $!; echo $? > " d "/w.rc; }"
      " > /dev/null 2>&1 &"))
;; The result file as `(valid? id status cleanup members notes)`, or #f.
(define (result-of d)
  (let ((ls (lines-of (slurp (string-append d "/result")))))
    (and (pair? ls)
         (let ((field (lambda (k) (let ((l (find (lambda (x) (starts-with? x (string-append k " "))) ls)))
                                    (and l (substring l (+ 1 (string-length k)) (string-length l))))))
               (all (lambda (k) (map (lambda (x) (substring x (+ 1 (string-length k)) (string-length x)))
                                     (filter (lambda (x) (starts-with? x (string-append k " "))) ls)))))
           (list (and (equal? (car ls) (string-append "id L" (number->string n)))
                      (equal? (list-ref ls (- (length ls) 1)) "end"))
                 (field "id")
                 (let ((s (field "status"))) (and s (string->number s)))
                 (field "cleanup")
                 (all "member")
                 (all "note"))))))
(define (status-and-cleanup d)
  (let ((r (result-of d)))
    (and r (list (car r) (caddr r) (cadddr r)))))

(printf "== the launcher is there ==\n")
(want "CONTROL LS-0 test/launch.pl exists beside this file"
      (file-exists? launcher-path)
      #t)

(printf "== L3: status ==\n")
(let ((d (case!)))
  (let ((r (run-w d 30 "sh -c 'exit 7'")))
    (want "LS-1 an ordinary exit 7 is the status, and the group is clean"
          (list (car r) (status-and-cleanup d))
          '(7 (#t 7 "clean")))))
(let ((d (case!)))
  (let ((r (run-w d 30 "sh -c 'kill -TERM $$'")))
    (want "LS-2 death by TERM is 143"
          (list (car r) (status-and-cleanup d))
          '(143 (#t 143 "clean")))))
(let ((d (case!)))
  (let ((r (run-w d 30 (string-append d "/no-such-command"))))
    (want "LS-3 a command that does not exist is 127"
          (list (car r) (status-and-cleanup d))
          '(127 (#t 127 "clean")))))
(let ((d (case!)))
  (spit! (string-append d "/not-executable") "#!/bin/sh\nexit 0\n")
  (sh "chmod 644 " d "/not-executable")
  (let ((r (run-w d 30 (string-append d "/not-executable"))))
    (want "LS-4 a command that exists and cannot be executed is 126, not 127"
          (list (car r) (status-and-cleanup d))
          '(126 (#t 126 "clean")))))
(let ((d (case!)))
  (let ((r (run-w d 1 "sh -c 'sleep 30'")))
    (want "LS-5 over its limit the command is 142, the group is clean, and W returned within ten seconds"
          (list (car r) (status-and-cleanup d) (< (cadr r) 10000))
          '(142 (#t 142 "clean") #t))))

(printf "== L1: how the command starts ==\n")
;; W IS STARTED WITH TERM IGNORED AND BLOCKED, and with INT ignored, so the
;; command's clean state is W's doing and not the caller's.
;; CPYTHON INSTALLS ITS OWN default_int_handler FOR SIGINT whenever SIGINT is
;; at default when it starts (measured 09-23 by the code session and checked
;; here); that handler is therefore read as "default", and SIG_IGN is not.
(let ((d (case!)))
  (spit! (string-append d "/report.py")
         (string-append
           "import os, signal, stat\n"
           "names = ['SIGHUP','SIGINT','SIGQUIT','SIGTERM','SIGUSR1','SIGUSR2','SIGFPE','SIGALRM']\n"
           "def default(n):\n"
           "    h = signal.getsignal(getattr(signal, n))\n"
           "    return h == signal.SIG_DFL or (n == 'SIGINT' and h is signal.default_int_handler)\n"
           "odd = [n for n in names if not default(n)]\n"
           "mask = sorted(s.name for s in signal.pthread_sigmask(signal.SIG_BLOCK, []))\n"
           "leader = os.getpgrp() == os.getpid()\n"
           "try:\n"
           "    os.setsid(); ss = 'ok'\n"
           "except OSError as e:\n"
           "    ss = 'refused'\n"
           "st = os.fstat(0); dn = os.stat('/dev/null')\n"
           "null = stat.S_ISCHR(st.st_mode) and st.st_rdev == dn.st_rdev\n"
           "open('report.txt', 'w').write('(%s %s %s %s %s)' % ('(' + ' '.join(odd) + ')', '(' + ' '.join(mask) + ')',\n"
           "   '#t' if leader else '#f', ss, '#t' if null else '#f'))\n"))
  (sh "cd " d " && perl -e 'use POSIX; my $s = POSIX::SigSet->new(POSIX::SIGTERM()); "
      "POSIX::sigprocmask(POSIX::SIG_BLOCK(), $s); $SIG{TERM} = q(IGNORE); $SIG{INT} = q(IGNORE); exec @ARGV' "
      "perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L" (number->string n)
      " -- python3 " d "/report.py < /dev/null > " d "/w.log 2>&1")
  (want "LS-6 the command has every checked signal at default, an empty mask, is not the group leader, may setsid, and reads /dev/null"
        (read-datum (string-append d "/report.txt"))
        '(() () #f ok #t)))

(printf "== L2': no signal to its own group ends the supervision ==\n")
(let ((d (case!)))
  (spit! (string-append d "/signaller.py")
         (string-append
           "import os, signal, time\n"
           "sigs = [signal.SIGTERM, signal.SIGINT, signal.SIGHUP, signal.SIGQUIT, signal.SIGUSR1]\n"
           "for s in sigs: signal.signal(s, signal.SIG_IGN)\n"
           "for s in sigs: os.killpg(os.getpgrp(), s)\n"
           "open('sent', 'w').write('1')\n"
           "k = 0\n"
           "while not os.path.exists('go') and k < 300:\n"
           "    time.sleep(0.1); k += 1\n"
           "raise SystemExit(5)\n"))
  (start-w d 60 (string-append "python3 " d "/signaller.py"))
  (let* ((sent (await (string-append d "/sent") 30))
         (w (begin (pause-tenths 5) (read-datum (string-append d "/w.pid"))))
         (w-alive (alive? w)))
    (spit! (string-append d "/go") "1")
    (await (string-append d "/w.rc") 30)
    (want "CONTROL LS-7 the command sent TERM, INT, HUP, QUIT and USR1 to its own group"
          sent
          #t)
    (want "LS-7 W was alive after all five, and the command's own status 5 came back"
          (list w-alive (read-datum (string-append d "/w.rc")) (status-and-cleanup d))
          '(#t 5 (#t 5 "clean")))))

(printf "== L4, L5: the group ends with its command ==\n")
(let ((d (case!)))
  (let ((r (run-w d 30 (string-append "sh -c 'sleep 60 & echo $! > " d "/d.pid; exit 0'"))))
    (let ((dp (started! (read-datum (string-append d "/d.pid"))))
          (res (result-of d)))
      (stop-pid! (string-append d "/d.pid"))
      ;; ON RED THE LAUNCH'S OWN ACCOUNT GOES WITH THE READING -- its
      ;; result file and W's log, from this case's directory, which is
      ;; removed. (0 "unknown" #f #f) alone said the group was not read and
      ;; not why.
      (let ((got (list (car r)
                       (and res (cadddr res))
                       (and res (integer? dp)
                            (exists (lambda (m) (starts-with? m (string-append (number->string dp) " ")))
                                    (list-ref res 4)))
                       (alive? dp)))
            (expected '(0 "left" #t #f)))
        (want "LS-8 a descendant left in the group is reported as left, by pid, and is gone once W returns"
              (if (equal? got expected)
                  got
                  (append got (list (list 'inner
                                          (list 'result (slurp (string-append d "/result")))
                                          (list 'w-log (slurp (string-append d "/w.log")))))))
              expected)))))
(let ((d (case!)))
  (let ((r (run-w d 30 "sh -c '(sleep 1) & exit 0'")))
    (want "LS-9 a descendant that ends within the grace is not reported: clean"
          (list (car r) (status-and-cleanup d))
          '(0 (#t 0 "clean")))))
(let ((d (case!)))
  (let ((r (run-w d 1 (string-append "sh -c 'sleep 60 & echo $! > " d "/d.pid; sleep 60'"))))
    (let ((dp (started! (read-datum (string-append d "/d.pid")))))
      (stop-pid! (string-append d "/d.pid"))
      (want "LS-10 over the limit, the command AND its descendant are gone once W returns"
            (list (car r) (alive? dp) (< (cadr r) 15000))
            '(142 #f #t)))))

(printf "== stop requests ==\n")
(let ((d (case!)))
  (start-w d 60 (string-append "sh -c 'sleep 60 & echo $! > " d "/d.pid; sleep 60'"))
  (let* ((up (await (string-append d "/d.pid") 30))
         (w (begin (pause-tenths 5) (started! (read-datum (string-append d "/w.pid"))))))
    (when (integer? w) (signal! w "TERM"))
    (let* ((done (await (string-append d "/w.rc") 20))
           (dp (started! (read-datum (string-append d "/d.pid")))))
      (stop-pid! (string-append d "/d.pid"))
      (want "LS-11 TERM to W stops its group: W exits 143, the group is clean, the descendant is gone"
            (list up (integer? w) done (read-datum (string-append d "/w.rc"))
                  (let ((r (result-of d))) (and r (cadddr r)))
                  (alive? dp))
            '(#t #t #t 143 "clean" #f)))))

(printf "== L6'': the census is validated ==\n")
;; A `ps` that prints nothing and exits 0, as Apple's ps can when it cannot
;; read the process table: the census is not valid, so cleanup is unknown.
(let* ((d (case!))
       (shim (string-append d "/shim")))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps") "#!/bin/sh\nexit 0\n")
  (sh "chmod +x " shim "/ps")
  ;; The shim must reach W, not only the command, so W is started with it.
  (sh "cd " d " && PATH=" shim ":$PATH perl " launcher-path " --limit 30 --out " d "/out --result "
      d "/result2 --id L" (number->string n) " -- sh -c 'exit 0' < /dev/null > " d "/w2.log 2>&1")
  (want "LS-12 a census that is empty (ps printing nothing, exit 0) is unknown, never clean"
        (let ((ls (lines-of (slurp (string-append d "/result2")))))
          (find (lambda (l) (starts-with? l "cleanup ")) ls))
        "cleanup unknown")
  ;; AND THE RESULT SAYS WHY. A note names what the census lacked.
  (want "NOTE-1 the empty census's result carries a note saying ps exited 0 without W in its table"
        (let ((ls (lines-of (slurp (string-append d "/result2")))))
          (and (find (lambda (l) (and (starts-with? l "note census unknown: ")
                                      (contains? l "ps exited 0 but its table did not show")))
                     ls)
               #t))
        #t))

;; A ps THAT FAILS, WITH A LINE ON STDERR. The census turns unknown, and
;; the note carries the exit code and that line: before the note the census's
;; stderr went to /dev/null and nothing said why cleanup was unknown.
(let* ((d (case!))
       (shim (string-append d "/shim")))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps") "#!/bin/sh\necho 'ps: probe shim refused' >&2\nexit 3\n")
  (sh "chmod +x " shim "/ps")
  (sh "cd " d " && PATH=" shim ":$PATH perl " launcher-path " --limit 30 --out " d "/out --result "
      d "/result --id L" (number->string n) " -- sh -c 'exit 0' < /dev/null > " d "/w.log 2>&1")
  (let ((ls (lines-of (slurp (string-append d "/result")))))
    (want "CONTROL NOTE a census whose ps exits 3 is unknown"
          (find (lambda (l) (starts-with? l "cleanup ")) ls)
          "cleanup unknown")
    (want "NOTE-2 its result carries a note with ps's exit code and its stderr line"
          (filter (lambda (l) (starts-with? l "note census unknown: ")) ls)
          '("note census unknown: ps exited 3; ps stderr tail: ps: probe shim refused"))))
(let* ((d (case!))
       (shim (string-append d "/shim")))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps") "#!/bin/sh\nsleep 100\n")
  (sh "chmod +x " shim "/ps")
  (let ((t0 (now-ms)))
    (sh "cd " d " && PATH=" shim ":$PATH perl " launcher-path " --limit 30 --out " d "/out --result "
        d "/result --id L" (number->string n) " -- sh -c 'exit 0' < /dev/null > " d "/w.log 2>&1")
    (let ((elapsed (- (now-ms) t0)))
      (sh "pkill -f '" shim "/ps' 2>/dev/null; true")
      (want "LS-13 a census that hangs is unknown, and W returns within sixty seconds"
            (list (let ((ls (lines-of (slurp (string-append d "/result")))))
                    (find (lambda (l) (starts-with? l "cleanup ")) ls))
                  (< elapsed 60000))
            '("cleanup unknown" #t))
      (want "NOTE-3 the hung census's result carries a note saying ps did not finish before the deadline"
            (let ((ls (lines-of (slurp (string-append d "/result")))))
              (and (find (lambda (l) (and (starts-with? l "note census unknown: ")
                                          (contains? l "ps did not finish before the deadline")))
                         ls)
                   #t))
            #t))))

;; GUARD (sb4 r4): ps's stderr is a FILE, as the base's /dev/null was a
;; place a write always lands. The shim prints ps's real table, closes its
;; stdout, then writes one megabyte to stderr and exits 0 only if that write
;; succeeded. With stderr on a pipe (r3) the census read once and closed it,
;; the write met EPIPE and the census answered unknown; on a file it lands,
;; and the census is clean. The shim's perl ignores SIGPIPE, so a closed
;; reader shows as a failed write and exit 9, not as a signal.
;; WHAT THE ROW ASSERTS IS THAT THE CENSUS ENDS CLEAN. Under load the first
;; ps can miss its deadline and be retried (census_attempt); the retry's note
;; is then a reading of the machine, printed beside the row, not a failure of
;; it. Any other census note still fails it. SLOW-FIRST? seeds that case: the
;; shim sleeps on its first call, as CENSUS RETRY's does (a PATH shim is the
;; seam; launch.pl has none of its own for it).
;; -> (<cleanup line> <census notes other than a retry> <retry notes>), the dir
(define (megabyte-stderr-launch slow-first?)
  (let* ((d (case!))
         (shim (string-append d "/shim"))
         (real-ps (let ((f (string-append d "/real-ps")))
                    (sh "command -v ps > " f)
                    (car (lines-of (slurp f))))))
    (sh "mkdir -p " shim)
    (spit! (string-append shim "/ps")
           (string-append "#!/bin/sh\n"
                          (if slow-first?
                              (string-append "c=" d "/ps.count\n"
                                             "n=$(cat \"$c\" 2>/dev/null || echo 0); n=$((n + 1)); echo \"$n\" > \"$c\"\n"
                                             "if [ \"$n\" -eq 1 ]; then exec sleep 100; fi\n")
                              "")
                          real-ps " \"$@\" || exit $?\n"
                          "exec 1>&-\n"
                          "perl -e '$SIG{PIPE} = \"IGNORE\"; print STDERR \"x\" x 1048576 or exit 9; close STDERR or exit 9; exit 0' || exit 9\n"
                          "exit 0\n"))
    (sh "chmod +x " shim "/ps")
    (sh "cd " d " && PATH=" shim ":$PATH perl " launcher-path " --limit 30 --out " d "/out --result "
        d "/result --id L" (number->string n) " -- sh -c 'exit 0' < /dev/null > " d "/w.log 2>&1")
    (let* ((ls (lines-of (slurp (string-append d "/result"))))
           (retried (filter (lambda (l) (starts-with? l "note census retried: ")) ls)))
      (for-each (lambda (l) (printf "reading: ~a\n" l)) retried)
      (list (find (lambda (l) (starts-with? l "cleanup ")) ls)
            (filter (lambda (l) (and (starts-with? l "note census") (not (starts-with? l "note census retried: ")))) ls)
            retried
            d))))
(let* ((r (megabyte-stderr-launch #f)) (d (cadddr r)))
  (want "NOTE-4 GUARD a ps that writes a megabyte to stderr after closing stdout: the census ends clean, with no note but a retry's (printed as a reading)"
        (list (car r) (cadr r))
        '("cleanup clean" ()))
  ;; NEVER: THE FILE IS REMOVED. One is made per census, beside --result; a
  ;; launch makes several, and none may be left in the directory.
  (want "NOTE-5 no census stderr file is left beside the result"
        (let ((f (string-append d "/ls.txt")))
          (sh "ls " d " > " f)
          (filter (lambda (l) (let ((k (string-length "result.census-")))
                                (and (>= (string-length l) k) (string=? (substring l 0 k) "result.census-"))))
                  (lines-of (slurp f))))
        '()))
(let ((r (megabyte-stderr-launch #t)))
  (want "NOTE-4 GUARD SEEDED the same with the first ps made to miss its deadline: the census ends clean, the retry's note is there and is not counted"
        (list (car r) (cadr r) (length (caddr r)))
        '("cleanup clean" () 1)))

;; ONE RETRY WHEN PS MISSES THE CENSUS BOUND. The shim sleeps on
;; its first call -- past the five-second bound -- and is the real ps on every
;; later one. The census tries once more under the same bound, and the launch
;; is clean; the result says a retry happened and how long each attempt
;; took. Red on a launch.pl without the retry: unknown after one attempt.
(let* ((d (case!))
       (shim (string-append d "/shim"))
       (real-ps (let ((f (string-append d "/real-ps")))
                  (sh "command -v ps > " f)
                  (car (lines-of (slurp f))))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps")
         (string-append "#!/bin/sh\n"
                        "c=" d "/ps.count\n"
                        "n=$(cat \"$c\" 2>/dev/null || echo 0); n=$((n + 1)); echo \"$n\" > \"$c\"\n"
                        "if [ \"$n\" -eq 1 ]; then exec sleep 100; fi\n"
                        "exec " real-ps " \"$@\"\n"))
  (sh "chmod +x " shim "/ps")
  (sh "cd " d " && PATH=" shim ":$PATH perl " launcher-path " --limit 30 --out " d "/out --result "
      d "/result --id L" (number->string n) " -- sh -c 'exit 0' < /dev/null > " d "/w.log 2>&1")
  (let ((ls (lines-of (slurp (string-append d "/result")))))
    (want "CENSUS RETRY a census whose first ps misses the bound is retried once, and the launch is clean"
          (find (lambda (l) (starts-with? l "cleanup ")) ls)
          "cleanup clean")
    (want "CENSUS RETRY the result says the census was retried, with both attempts' times"
          (map (lambda (l) (and (contains? l "attempt 1") (contains? l "attempt 2")))
               (filter (lambda (l) (starts-with? l "note census retried: ")) ls))
          '(#t))))

(printf "== C2: A's end is seen on the end pipe, not reaped ==\n")
;; W NO LONGER REAPS A WHEN IT ENDS. It sees A's end as EOF on the end pipe,
;; and A stays a zombie, holding G's pgid, through the grace and the stop;
;; A is reaped after, and gives the status. These rows read that order from
;; outside: A's zombie during the grace, the status and cleanup unchanged, no
;; wait added, and the reap's two misses (LAUNCH_TEST_REAP_MISS, a hook of
;; launch.pl's read by these rows only) as status 126 with a note.
;;
;; (fields-of line k): the first k whitespace-separated fields of LINE, then
;; the rest of it; #f when it has fewer than k.
(define (fields-of line k)
  (let ((len (string-length line)))
    (let loop ((i 0) (k k) (acc '()))
      (let ((a (let skip ((j i)) (if (and (< j len) (char-whitespace? (string-ref line j))) (skip (+ j 1)) j))))
        (if (= k 0)
            (reverse (cons (substring line a len) acc))
            (let ((b (let scan ((j a)) (if (and (< j len) (not (char-whitespace? (string-ref line j)))) (scan (+ j 1)) j))))
              (and (> b a) (loop b (- k 1) (cons (substring line a b) acc)))))))))
(define (ps-text args)
  (let* ((p (process (string-append "perl -e 'alarm shift; exec { \"ps\" } \"ps\", @ARGV; exit 127' 5 "
                                    args " 2>/dev/null")))
         (t (get-string-all (car p))))
    (close-port (car p))
    (close-port (cadr p))
    (if (eof-object? t) "" t)))
;; ((pid ppid pgid stat command instant) ...) of every process, one bounded ps
;; read. THE INSTANT IS THE SAME LISTING'S (lstart, the 24-character field
;; signal-send-listing cuts), so a process this listing identifies is
;; registered with it (started-at!), not with a later read of its pid.
(define (ps-table)
  (filter values
          (map (lambda (line)
                 (let ((f (fields-of line 4)))
                   (and f (string->number (car f))
                        (>= (string-length (list-ref f 4)) 24)
                        (let ((rest (list-ref f 4)))
                          (list (string->number (car f)) (string->number (cadr f))
                                (string->number (caddr f)) (cadddr f)
                                (signal-send-trim (substring rest 24 (string-length rest)))
                                (signal-send-trim (substring rest 0 24)))))))
               (lines-of (ps-text "-A -ww -o pid= -o ppid= -o pgid= -o stat= -o lstart= -o command=")))))
;; The state ps prints for PID, trimmed; "" when it prints none.
(define (stat-of pid)
  (let ((f (fields-of (ps-text (string-append "-o stat= -p " (number->string pid))) 1)))
    (if f (car f) "")))
(define (run-w-env d limit command env)
  (let ((t0 (now-ms)))
    (sh "cd " d " && { " env "perl " launcher-path
        " --limit " (number->string limit)
        " --out " d "/out --result " d "/result --id L" (number->string n)
        " -- " command " < /dev/null > " d "/w.log 2>&1; echo $? > " d "/w.rc; }")
    (list (read-datum (string-append d "/w.rc")) (- (now-ms) t0))))

;; LS-N A'S ZOMBIE DURING THE GRACE. The command leaves a scheme sleeping 30 s,
;; its script path carrying this row's token, and exits 0. The row finds the
;; sleeper by that token, reads G from its pgid, and while the sleeper is
;; alive (checked on the same turn) polls G's state for up to 2 s: it must
;; begin with Z, A ended and not reaped. Red on the base, whose wait loop
;; reaps A at once: ps prints nothing for G. Then the result reads as on the
;; base: status 0, the sleeper left in the group (and ended by the stop).
(let* ((d (case!))
       (tok (string-append "lsn-" (number->string (get-process-id)) "-" (number->string n)))
       (ss (string-append d "/" tok ".ss")))
  (spit! ss "(sleep (make-time 'time-duration 0 30))\n")
  (start-w d 30 (string-append "sh -c 'scheme --script " ss " & exit 0'"))
  (let* ((found (let poll ((k 0))
                  (let ((ps (command-processes (lambda (c) (and (starts-with? c "scheme") (contains? c tok))))))
                    (cond ((pair? ps) (car ps))
                          ((> k 100) #f)
                          (else (sleep (make-time 'time-duration 20000000 0)) (poll (+ k 1)))))))
         (sp (and found (started-at! (car found) (cdr found))))
         (g (and sp (let ((f (fields-of (ps-text (string-append "-o pgid= -p " (number->string sp))) 1)))
                      (and f (string->number (car f))))))
         (seen (and g (let poll ((k 0) (last 'none))
                        (let ((alive (alive? sp)) (st (stat-of g)))
                          (cond ((not alive) (list 'sleeper-gone last))
                                ((starts-with? st "Z") #t)
                                ((> k 40) (list 'not-z st))
                                (else (sleep (make-time 'time-duration 50000000 0)) (poll (+ k 1) st)))))))
         (done (await (string-append d "/w.rc") 30))
         (res (result-of d)))
    (when (and sp (alive? sp)) (signal! sp "KILL"))
    (printf "   LS-N: sleeper ~a registered at the listing's instant ~s, G ~a, A's state ~s, result ~s\n"
            sp (and found (cdr found)) g seen res)
    (want "LS-N A is a zombie holding G through the grace; the status and cleanup are the base's: 0, left with the sleeper"
          (list (integer? sp) (integer? g) seen done (read-datum (string-append d "/w.rc"))
                (and res (caddr res)) (and res (cadddr res))
                (and res (integer? sp)
                     (exists (lambda (m) (starts-with? m (string-append (number->string sp) " "))) (list-ref res 4))))
          '(#t #t #t #t 0 0 "left" #t))))

;; LS-N2 NO WAIT ADDED: a command that ends at once with nothing left is clean,
;; with its status, and W ends within D2 + 1 s of it. Red on a census that
;; counts A's zombie as a member: survivor, not clean.
(let* ((d (case!))
       (r (run-w d 30 "true")))
  (want "LS-N2 a command that ends at once with nothing left: clean, status 0, W within D2 + 1 s"
        (list (car r) (status-and-cleanup d) (< (cadr r) 6000))
        '(0 (#t 0 "clean") #t)))

;; LS-N3 C CLOSES THE END PIPE FIRST. --out is a FIFO with no reader, so C
;; blocks in its open of stdout, before its exec, still launch.pl's perl. The
;; row finds A (ppid W, its own group), waits until it sees C in that state
;; (ppid A, launch.pl in its command, sleeping, on two polls 100 ms apart),
;; then KILLs A. W must end within GRACE + D2 + 1 s of the KILL with status
;; 137, A's KILL read from its reap. Red on a C that keeps the end pipe's
;; write end: W sees no EOF and runs to its limit (20 s), 142. The base reaps
;; A at once and is green here: a mutant row, not red-first. A is registered
;; with the instant of the listing that found it.
(define a-instant #f)
(let* ((d (case!))
       (fifo (string-append d "/fifo")))
  (sh "mkfifo " fifo)
  (sh "cd " d " && { perl " launcher-path
      " --limit 20 --out " fifo " --result " d "/result --id L" (number->string n)
      " -- sleep 30 < /dev/null > " d "/w.log 2>&1 & echo $! > " d "/w.pid; wait $!; echo $? > " d "/w.rc; }"
      " > /dev/null 2>&1 &")
  (let* ((up (await (string-append d "/w.pid") 10))
         (w (read-datum (string-append d "/w.pid")))
         (a (and (integer? w)
                 (let poll ((k 0))
                   (let ((e (find (lambda (e) (and (eqv? (cadr e) w) (eqv? (caddr e) (car e)))) (ps-table))))
                     (cond (e (set! a-instant (list-ref e 5)) (started-at! (car e) (list-ref e 5)))
                           ((> k 20) #f)
                           (else (pause-tenths 1) (poll (+ k 1))))))))
         (c-blocked? (lambda ()
                       (exists (lambda (e) (and (eqv? (cadr e) a) (contains? (list-ref e 4) "launch.pl")
                                                (starts-with? (cadddr e) "S")))
                               (ps-table))))
         (c-seen (and a (let poll ((k 0) (prev #f))
                          (let ((now (c-blocked?)))
                            (cond ((and prev now) #t)
                                  ((> k 20) #f)
                                  (else (pause-tenths 1) (poll (+ k 1) now)))))))
         (sent (and c-seen (signal! a "KILL")))
         (t0 (now-ms))
         (done (await (string-append d "/w.rc") 25))
         (took (- (now-ms) t0))
         (res (result-of d)))
    (printf "   LS-N3: W ~a, A ~a registered at its listing's instant ~s, C seen ~a, W ended ~a ms after the KILL, result ~s\n"
            w a a-instant c-seen took res)
    (want "LS-N3 C blocked before its exec: A KILLed, W ends within GRACE + D2 + 1 s, status 137, cleanup as read"
          (list up (integer? a) c-seen sent done (< took 8000)
                (read-datum (string-append d "/w.rc")) (and res (caddr res)) (and res (cadddr res)))
          '(#t #t #t sent #t #t 137 137 "left"))))

;; LS-N4, LS-N5 A REAP THAT ANSWERS NO STATUS: the hook makes the bounded reap
;; miss, as on a D2 timeout and as on a waitpid error. The status is 126 with
;; the note, never 0, and cleanup is still computed: clean. Red on a W that
;; decodes the missing status as an exit 0.
(for-each
  (lambda (m)
    (let* ((d (case!))
           (r (run-w-env d 30 "true" (string-append "LAUNCH_TEST_REAP_MISS=" (car m) " ")))
           (res (result-of d)))
      (printf "   ~a: result ~s\n" (cadr m) res)
      (want (format "~a LAUNCH_TEST_REAP_MISS=~a: status 126, the note \"~a\", cleanup clean" (cadr m) (car m) (caddr m))
            (list (car r) (and res (caddr res)) (and res (cadddr res))
                  (and res (exists (lambda (x) (starts-with? x (caddr m))) (list-ref res 5))))
            '(126 126 "clean" #t))))
  '(("timeout" "LS-N4" "anchor reap: no answer within D2")
    ("error" "LS-N5" "anchor reap: waitpid ")))

;; LS-N8 THE HOOK IS NOT INHERITED: W reads LAUNCH_TEST_REAP_MISS and removes it
;; from the environment before its first fork, so the command does not see
;; it, as --fault-setpgid is never forwarded. Red on a W that leaves it set.
(let* ((d (case!))
       (r (run-w-env d 30 (string-append "sh -c 'echo \"[${LAUNCH_TEST_REAP_MISS-unset}]\" > " d "/env.txt'")
                     "LAUNCH_TEST_REAP_MISS=timeout "))
       (seen (slurp (string-append d "/env.txt"))))
  (printf "   LS-N8: the command saw ~s\n" seen)
  (want "LS-N8 the command does not inherit LAUNCH_TEST_REAP_MISS, and the hook still acts: status 126"
        (list (car r) seen)
        '(126 "[unset]\n")))

;; LS-N6 THE MISS WITH A MEMBER LEFT: status 126, and cleanup is the grace's,
;; left with the sleeper (ended by the stop). Red on a W that takes the
;; stop's answer as the cleanup: clean.
(let* ((d (case!))
       (r (run-w-env d 30 (string-append "sh -c 'sleep 30 & echo $! > " d "/d.pid; exit 0'")
                     "LAUNCH_TEST_REAP_MISS=timeout "))
       (dp (started! (read-datum (string-append d "/d.pid"))))
       (res (result-of d)))
  (stop-pid! (string-append d "/d.pid"))
  (printf "   LS-N6: result ~s\n" res)
  (want "LS-N6 a reap miss with a member left in the grace: status 126, cleanup left with that member"
        (list (car r) (and res (caddr res)) (and res (cadddr res))
              (and res (integer? dp)
                   (exists (lambda (m) (starts-with? m (string-append (number->string dp) " "))) (list-ref res 4))))
        '(126 126 "left" #t)))

;; LS-N7 THE MISS WITH AN UNKNOWN GRACE: a ps shim that hangs on its first two
;; calls (the grace's census and its one retry) and is the real ps after, so
;; the grace is unknown while the stop's censuses answer and the stop is
;; clean. Status 126, cleanup unknown. Red on a W that takes the stop's
;; answer as the cleanup: clean. (LS-13's shim never recovers, so it makes the
;; stop unknown too and cannot tell that mutant.)
(let* ((d (case!))
       (shim (string-append d "/shim"))
       (real-ps (let ((f (string-append d "/real-ps")))
                  (sh "command -v ps > " f)
                  (car (lines-of (slurp f))))))
  (sh "mkdir -p " shim)
  (spit! (string-append shim "/ps")
         (string-append "#!/bin/sh\n"
                        "c=" d "/ps.count\n"
                        "n=$(cat \"$c\" 2>/dev/null || echo 0); n=$((n + 1)); echo \"$n\" > \"$c\"\n"
                        "if [ \"$n\" -le 2 ]; then exec sleep 100; fi\n"
                        "exec " real-ps " \"$@\"\n"))
  (sh "chmod +x " shim "/ps")
  (let* ((r (run-w-env d 30 "true" (string-append "LAUNCH_TEST_REAP_MISS=timeout PATH=" shim ":$PATH ")))
         (res (result-of d))
         (calls (read-datum (string-append d "/ps.count"))))
    (printf "   LS-N7: ps calls ~a, result ~s\n" calls res)
    (want "LS-N7 a reap miss after an unknown grace and a clean stop: status 126, cleanup unknown"
          (list (car r) (and res (caddr res)) (and res (cadddr res)) (and (integer? calls) (> calls 2)))
          '(126 126 "unknown" #t))))

(printf "== the anchor's group: an error is not a state ==\n")
;; W'S SETPGID ERRNO IS NOT THE ANCHOR'S STATE. Whatever setpgid answered, W
;; reads the anchor's group back: its own group means the launch goes on,
;; another group is ANCHOR GROUP NOT SET, and only a read that fails ESRCH is
;; ANCHOR DIED. No fixture can make a live child's setpgid fail, so
;; --fault-setpgid takes W's call as failed with a named errno; with no mode
;; it reaches the watcher only, and the anchor still sets its own group. Red
;; on a launch.pl that reads every errno as the anchor gone (status 126, no
;; command).
;; The number a note gives after `key ` (up to the next comma or closing
;; parenthesis), or #f.
(define (number-after s key)
  (let ((k (string-length key)))
    (let loop ((i 0))
      (cond ((> (+ i k) (string-length s)) #f)
            ((string=? key (substring s i (+ i k)))
             (let end ((j (+ i k)))
               (if (and (< j (string-length s)) (not (memv (string-ref s j) '(#\, #\)))))
                   (end (+ j 1))
                   (string->number (substring s (+ i k) j)))))
            (else (loop (+ i 1)))))))
(let ((d (case!)))
  (sh "cd " d " && { perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L"
      (number->string n) " --fault-setpgid EPERM -- sh -c 'exit 7' < /dev/null > " d "/w.log 2>&1; echo $? > "
      d "/w.rc; }")
  (let ((r (result-of d))
        (p "watcher setpgid EPERM; the anchor's group was already "))
    (want "ANCHOR-1 --fault-setpgid EPERM while the anchor set its group: status 7, the command ran, clean, and the one note names EPERM and the group"
          (list (read-datum (string-append d "/w.rc")) (and r (car r)) (and r (caddr r)) (and r (cadddr r))
                (file-exists? (string-append d "/out"))
                (and r (map (lambda (x)
                              (and (starts-with? x p)
                                   (let ((g (string->number (substring x (string-length p) (string-length x)))))
                                     (and g (> g 1)))))
                            (list-ref r 5))))
          '(7 #t 7 "clean" #t (#t)))))
;; THE GROUP NOT SET IS NOT A DEATH. With ":anchor-skips" the anchor takes
;; its own setpgid(0,0) as failed with the same errno and does not make it,
;; so W reads the group as W's own: no release, no command, 126. Two notes,
;; in this order: the anchor's own failure, from the note pipe, and W's,
;; naming the state, EPERM, the group read (W's own, not the anchor's pid),
;; the anchor's pid and the reap. Red on a launch.pl that says ANCHOR DIED,
;; that takes the mode as an errno name, or whose anchor does not report its
;; own failure.
(let ((d (case!)))
  (sh "cd " d " && { perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L"
      (number->string n) " --fault-setpgid EPERM:anchor-skips -- sh -c 'exit 7' < /dev/null > " d "/w.log 2>&1; echo $? > "
      d "/w.rc; }")
  (let* ((r (result-of d))
         (ns (if r (list-ref r 5) '()))
         (not-set? (lambda (x)
                     (let ((g (number-after x ", getpgid "))
                           (a (number-after x ", anchor "))
                           (w (number-after x ", watcher group ")))
                       (and (starts-with? x "ANCHOR GROUP NOT SET before the release (setpgid EPERM, getpgid ")
                            (contains? x ", reap exit 0)")
                            (not (contains? x "DIED"))
                            g a w (= g w) (not (= g a)))))))
    (want "ANCHOR-4 --fault-setpgid EPERM:anchor-skips: status 126, no command ran, clean, the anchor's own EPERM note, then GROUP NOT SET with the group read equal to W's group and not the anchor"
          (list (read-datum (string-append d "/w.rc")) (and r (car r)) (and r (caddr r)) (and r (cadddr r))
                (file-exists? (string-append d "/out"))
                (length ns) (and (pair? ns) (car ns))
                (and (= (length ns) 2) (not-set? (cadr ns))))
          '(126 #t 126 "clean" #f 2 "anchor setpgid(0,0) failed: EPERM" #t))))
;; THE SECOND READ IS WHAT FINDS A LATE GROUP. With ":anchor-late" the anchor
;; makes its setpgid(0,0) only after W's first read of the group, so that
;; read finds W's group, and only the read after the note pipe turns
;; readable finds the anchor's own: the command runs, status 7, and the one
;; note is W's EPERM with the group. Red on a launch.pl that classifies on
;; the first read (126, GROUP NOT SET), whatever the scheduling.
(let ((d (case!)))
  (sh "cd " d " && { perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L"
      (number->string n) " --fault-setpgid EPERM:anchor-late -- sh -c 'exit 7' < /dev/null > " d "/w.log 2>&1; echo $? > "
      d "/w.rc; }")
  (let ((r (result-of d))
        (p "watcher setpgid EPERM; the anchor's group was already "))
    (want "ANCHOR-6 --fault-setpgid EPERM:anchor-late: the group set after W's first read is found by the second, status 7, the command ran, clean, one note"
          (list (read-datum (string-append d "/w.rc")) (and r (car r)) (and r (caddr r)) (and r (cadddr r))
                (file-exists? (string-append d "/out"))
                (and r (map (lambda (x)
                              (and (starts-with? x p)
                                   (let ((g (string->number (substring x (string-length p) (string-length x)))))
                                     (and g (> g 1)))))
                            (list-ref r 5))))
          '(7 #t 7 "clean" #t (#t)))))
;; AN UNKNOWN MODE IS REFUSED BEFORE THE FORK, as an unknown name is, and the
;; note says it was the mode. Red on a launch.pl that reads the whole value
;; as an errno name.
(let ((d (case!)))
  (sh "cd " d " && { perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L"
      (number->string n) " --fault-setpgid EPERM:no-such-mode -- sh -c 'exit 7' < /dev/null > " d "/w.log 2>&1; echo $? > "
      d "/w.rc; }")
  (let ((r (result-of d)))
    (want "ANCHOR-5 --fault-setpgid with an unknown mode: status 126, clean, no command ran, the note names the mode"
          (list (read-datum (string-append d "/w.rc")) (and r (caddr r)) (and r (cadddr r))
                (file-exists? (string-append d "/out")) (and r (list-ref r 5)))
          '(126 126 "clean" #f ("unknown mode for --fault-setpgid: EPERM:no-such-mode")))))
;; AN UNKNOWN NAME IS REFUSED BEFORE THE FORK: no anchor, no command, and the
;; note says which name it was.
(let ((d (case!)))
  (sh "cd " d " && { perl " launcher-path " --limit 30 --out " d "/out --result " d "/result --id L"
      (number->string n) " --fault-setpgid ENOSUCHNAME -- sh -c 'exit 7' < /dev/null > " d "/w.log 2>&1; echo $? > "
      d "/w.rc; }")
  (let ((r (result-of d)))
    (want "ANCHOR-2 --fault-setpgid with an unknown errno name: status 126, clean, no command ran, the note names it"
          (list (read-datum (string-append d "/w.rc")) (and r (caddr r)) (and r (cadddr r))
                (file-exists? (string-append d "/out")) (and r (list-ref r 5)))
          '(126 126 "clean" #f ("unknown errno name for --fault-setpgid: ENOSUCHNAME")))))
;; THE SUITE NEVER PASSES IT. The runner's text holds no fault-setpgid, and
;; the same reading of launch.pl finds it, so the zero is a reading of a file
;; that was looked at.
(want "ANCHOR-3 the suite's runner never passes --fault-setpgid; the same reading finds it in launch.pl"
      (list (contains? (slurp (string-append here "/run-fixtures.sh")) "fault-setpgid")
            (contains? (slurp launcher-path) "--fault-setpgid"))
      '(#f #t))

(printf "rows: ~a\n" rows)
(printf "~a failures\n" bad)
(sh "rm -rf " root)
(printf "launch-self complete\n")
(exit (if (zero? bad) 0 1))
