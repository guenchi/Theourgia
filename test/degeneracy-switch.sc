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

;; THE DEGENERACY SWITCH NAMES ITS CHECKS (degeneracy.sc).
;;
;;   DS-1  the names the library knows are exactly the names its uses carry,
;;         read from the tree's source: a use cannot carry a name the switch
;;         does not know, nor the switch keep a name no use has; its
;;         CONTROL runs the census walk on given forms (quoted data, an
;;         active unquote, nested quasiquotes)
;;   DS-2  each check a whole-suite gate leaves out for its cost has a
;;         witness: a fixture whose own child sets THEOURGIA_DEGENERACY=1 and
;;         whose named row judges it
;;   DS-3  the variable's three forms, each read in a child that expands the
;;         library: unset, empty or 0 none, 1 every check, only: those,
;;         all-but: the rest
;;   DS-4  an unknown name in the variable, an empty one, any other value of
;;         the variable (yes, on), and an unknown name at a use each refuse at
;;         expansion, naming what they refuse
;;   DS-5  one check on and another off: degeneracy-active and
;;         degeneracy-value answer by name
;;   DS-6  a violation is a failure line whatever the caller does: a body
;;         that raises, in a child, writes `FAIL degeneracy: <check>: ...` on
;;         the console's error port although the caller's guard swallows the
;;         raise, the guard receiving the same object; a continuable raise
;;         stays continuable; the line begins a line after an unfinished line
;;         on the other port; off, nothing runs or prints, and a use expands as
;;         (if #f #f) does
;;   DS-7  the library's checks read as forms: every known name but
;;         replay-scan is carried by a degeneracy-check use, and no such body
;;         nor a procedure it calls in its file names an error port (one line
;;         per violation, the macro's)
;;
;; The children run from this tree's library path, as this process does; each
;; writes its answer on stdout, and a refusal is read from stderr.
(import (chezscheme) (theourgia degeneracy))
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

(define script-dir
  (let* ((self (car (command-line)))
         (cut (let loop ((i (- (string-length self) 1)))
                (cond ((< i 0) #f)
                      ((char=? (string-ref self i) #\/) i)
                      (else (loop (- i 1)))))))
    (if cut (substring self 0 cut) ".")))
(define tree-dir (string-append script-dir "/.."))
(define root
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (string-append (if (and (string? v) (> (string-length v) 0)) v "/tmp/theourgia-test")
                   "/degeneracy-switch-" (number->string (get-process-id)))))
(system (string-append "rm -rf '" root "' && mkdir -p '" root "'"))

(define (file-text p)
  (if (file-exists? p) (let ((t (call-with-input-file p get-string-all))) (if (string? t) t "")) ""))
(define (contains? text needle)
  (let ((n (string-length needle)))
    (let loop ((i 0))
      (cond ((> (+ i n) (string-length text)) #f)
            ((string=? (substring text i (+ i n)) needle) #t)
            (else (loop (+ i 1)))))))
(define (symbol-list<? a b) (string<? (symbol->string a) (symbol->string b)))

;; ---- DS-1, the census ----------------------------------------------------
;; -> the names carried by every (degeneracy-check <name> ...) and
;; (degeneracy-value <name> ...) form in the file at PATH, in order, repeats
;; kept: the file is read as data by the reader, so a comment or a string
;; holding the same text is not a use, and the head may be followed by any
;; spacing. A file the reader cannot read answers (UNREADABLE), which the
;; census names.
;; QUOTED DATA IS NOT A USE (codex round (i)), BUT AN UNQUOTE RUNS (codex
;; tc-sb1117-c): a quasiquote is walked with its depth, an unquote or
;; unquote-splicing steps the depth down, and a form counts only at depth 0;
;; quote skips its datum only at depth 0 (inside a quasiquote an unquote under
;; a quote still runs). Lists are walked element by element, so a list that
;; merely holds the symbol quote is not read as a quote form.
(define (names-in-forms forms)
  (define (walk x qq out)
    (cond
      ;; A VECTOR TEMPLATE UNDER A QUASIQUOTE holds unquotes that run (codex
      ;; tc-sb1117-d); a vector at depth 0 is data
      ((vector? x) (if (> qq 0) (walk-elements (vector->list x) qq out) out))
      ((not (pair? x)) out)
      ((and (list? x) (= (length x) 2) (eq? (car x) 'quote))
       (if (= qq 0) out (walk (cadr x) qq out)))
      ((and (list? x) (= (length x) 2) (eq? (car x) 'quasiquote))
       (walk (cadr x) (+ qq 1) out))
      ((and (list? x) (= (length x) 2) (memq (car x) '(unquote unquote-splicing)))
       (walk (cadr x) (if (> qq 0) (- qq 1) 0) out))
      ((and (= qq 0) (list? x) (memq (car x) '(degeneracy-check degeneracy-value)) (pair? (cdr x)))
       (walk-elements (cddr x) qq (cons (cadr x) out)))
      (else (walk-elements x qq out))))
  (define (walk-elements xs qq out)
    (cond ((pair? xs) (walk-elements (cdr xs) qq (walk (car xs) qq out)))
          (else (walk xs qq out))))
  (reverse (walk-elements forms 0 '())))
(define (names-used path)
  (let ((forms (guard (e (#t #f))
                 (call-with-input-file path
                   (lambda (p) (let loop ((acc '())) (let ((x (read p))) (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))))
    (if (not forms)
        '(UNREADABLE)
        (names-in-forms forms))))
;; THE WALK ON FORMS GIVEN HERE, read by the reader: quoted data, an active
;; unquote, nested quasiquotes, a quote reached through an unquote, and vector
;; templates (active, at depth 0, under two quasiquotes)
(want "DS-1 CONTROL the census walk: quoted data no use; an unquote's form, at any nesting, a use; a quote under an unquote no use; a vector template's unquote a use"
      (map (lambda (text) (names-in-forms (list (read (open-string-input-port text)))))
           (list "'(degeneracy-check a (void))"
                 "`(x ,(degeneracy-check b (void)))"
                 "`(x `(y ,(z ,(degeneracy-check c (void)))))"
                 "`(x `(y ,(degeneracy-check d (void))))"
                 "`(x ,'(degeneracy-check e (void)))"
                 "`(x ',(degeneracy-check f (void)))"
                 "(begin (degeneracy-check g (void)) (list 'quote (degeneracy-value h)))"
                 "`#(x ,(degeneracy-check i (void)))"
                 "(list #((degeneracy-check j (void))))"
                 "`(x `#(,(degeneracy-check k (void))))"))
      '(() (b) (c) () () (f) (g h) (i) () ()))
;; the tree's library files: every .sc at its root but this switch's own
(define product-files
  (filter (lambda (f) (and (> (string-length f) 3)
                           (string=? (substring f (- (string-length f) 3) (string-length f)) ".sc")
                           (not (string=? f "degeneracy.sc"))))
          (list-sort string<? (directory-list tree-dir))))
(define uses
  (apply append (map (lambda (f) (map (lambda (n) (cons f n)) (names-used (string-append tree-dir "/" f))))
                     product-files)))
(printf "DS-1 the uses: ~s\n" uses)
(want "DS-1 the names the switch knows are exactly the names its uses carry, read from the tree's source, and there are seventeen uses"
      (list (list-sort symbol-list<? (let dedupe ((ns (map cdr uses)) (out '()))
                                       (cond ((null? ns) out)
                                             ((memq (car ns) out) (dedupe (cdr ns) out))
                                             (else (dedupe (cdr ns) (cons (car ns) out))))))
            (length uses))
      (list (list-sort symbol-list<? (degeneracy-known-checks)) 17))

;; ---- DS-2, the two checks a gate leaves out, and their witnesses ----------
(define witnesses
  '((structure-per-record "structure-graph.sc" "SG-1")
    (kept-prefix "append-prefix.sc" "AP-D")))
(want "DS-2 each check a whole-suite gate leaves out is a known name, and its witness fixture sets THEOURGIA_DEGENERACY=1 for its own child, has that child report the check on by name, and holds the row that judges it"
      (map (lambda (w)
             (let ((text (file-text (string-append script-dir "/" (cadr w)))))
               (list (car w)
                     (and (memq (car w) (degeneracy-known-checks)) #t)
                     (contains? text "THEOURGIA_DEGENERACY=1 ")
                     (contains? text (string-append "(degeneracy-active " (symbol->string (car w)) ")"))
                     (contains? text (string-append "(want \"" (caddr w) " ")))))
           witnesses)
      '((structure-per-record #t #t #t #t) (kept-prefix #t #t #t #t)))

;; ---- the children ----------------------------------------------------------
;; -> (stdout-datum-or-#f . stderr text) of a child that expands PROGRAM with
;; THEOURGIA_DEGENERACY set to SETTING (#f: unset).
;; EVERY CHILD HAS A DEGENERACY WITNESS DIRECTORY OF ITS OWN (witness-dir-of
;; TAG), never the one the runner named for this fixture: the children here
;; violate on purpose, and the rows judge what each wrote there. WITNESS, when
;; given, overrides it: 'unset runs the child without the variable, a string
;; names the directory.
(define (witness-dir-of tag) (string-append root "/" tag ".degeneracy-witness"))
;; -> the environment words for a child's switch and witness
(define (child-environment tag setting witness)
  (let ((dir (if (pair? witness) (car witness) (witness-dir-of tag))))
    (unless (pair? witness)
      (system (string-append "rm -rf '" dir "' && mkdir -p '" dir "'")))
    (string-append "env"
                   (if setting "" " -u THEOURGIA_DEGENERACY")
                   (if (eq? dir 'unset) " -u THEOURGIA_DEGENERACY_WITNESS" "")
                   (if setting (string-append " THEOURGIA_DEGENERACY='" setting "'") "")
                   (if (string? dir) (string-append " THEOURGIA_DEGENERACY_WITNESS='" dir "'") "")
                   " ")))
;; -> every line the child TAG wrote into its own witness directory, as one
;; text, and the number of files there: (text . files)
(define (witness-of tag)
  (let* ((d (witness-dir-of tag)) (fs (if (file-directory? d) (directory-list d) '())))
    (cons (apply string-append (map (lambda (f) (file-text (string-append d "/" f))) fs)) (length fs))))
(define (child tag setting program . witness)
  (let ((script (string-append root "/" tag ".ss"))
        (out (string-append root "/" tag ".out"))
        (err (string-append root "/" tag ".err")))
    (call-with-output-file script (lambda (p) (for-each (lambda (f) (write f p) (newline p)) program)) 'replace)
    (system (string-append (child-environment tag setting witness)
                           "scheme --script '" script "' > '" out "' 2> '" err "' < /dev/null"))
    (cons (guard (e (#t #f))
            (let ((x (read (open-string-input-port (file-text out))))) (if (eof-object? x) #f x)))
          (file-text err))))
(define checks-on-program
  '((import (chezscheme) (theourgia degeneracy)) (write (degeneracy-checks-on))))
(define (checks-on tag setting) (car (child tag setting checks-on-program)))

;; ---- DS-3, the three forms --------------------------------------------------
(want "DS-3 unset, no check is on"
      (checks-on "unset" #f)
      '())
(want "DS-3 empty and 0, as before the names, no check is on"
      (list (checks-on "empty-value" "") (checks-on "zero" "0"))
      '(() ()))
(want "DS-3 1, every check, in the known order"
      (checks-on "all" "1")
      (degeneracy-known-checks))
(want "DS-3 only:, those checks and no other, in the known order"
      (checks-on "only" "only:kept-prefix,replay-scan")
      '(replay-scan kept-prefix))
(want "DS-3 all-but:, every check but those: the whole-suite gate's form"
      (checks-on "all-but" "all-but:structure-per-record,kept-prefix")
      (filter (lambda (n) (not (memq n '(structure-per-record kept-prefix)))) (degeneracy-known-checks)))

;; ---- DS-4, the refusals -----------------------------------------------------
;; -> (<the child answered nothing> <its error names the refused text>)
(define (refused tag setting program needle)
  (let ((r (child tag setting program)))
    (list (not (car r)) (contains? (cdr r) needle))))
(want "DS-4 an unknown name in only: refuses at expansion, naming it"
      (refused "unknown" "only:replay-scna" checks-on-program "replay-scna")
      '(#t #t))
(want "DS-4 an unknown name in all-but: refuses at expansion, naming it"
      (refused "unknown-but" "all-but:kept-prefx" checks-on-program "kept-prefx")
      '(#t #t))
(want "DS-4 an empty name refuses, a trailing comma's too, and so does any other value of the variable"
      (list (refused "empty" "only:" checks-on-program "empty check")
            (refused "trailing" "only:replay-scan," checks-on-program "empty check")
            (refused "other" "yes" checks-on-program "only:<names>")
            (refused "other-on" "on" checks-on-program "only:<names>"))
      '((#t #t) (#t #t) (#t #t) (#t #t)))
(want "DS-4 a use carrying a name the library does not know refuses at expansion, naming it"
      (refused "use" "1" '((import (chezscheme) (theourgia degeneracy))
                           (write (list (degeneracy-check no-such-check (display "ran")))))
               "no-such-check")
      '(#t #t))

;; ---- DS-5, by name ----------------------------------------------------------
(want "DS-5 with only replay-scan on, the checks on are that one"
      (checks-on "by-name" "only:replay-scan")
      '(replay-scan))
(want "DS-5 degeneracy-active and degeneracy-value answer by name"
      (car (child "by-name-forms" "only:replay-scan"
                  '((import (chezscheme) (theourgia degeneracy))
                    (write (list (degeneracy-active) (degeneracy-active replay-scan) (degeneracy-active kept-prefix)
                                 (degeneracy-value replay-scan 'on 'off) (degeneracy-value kept-prefix 'on 'off)
                                 (let ((ran #f)) (degeneracy-check kept-prefix (set! ran #t)) ran)
                                 (let ((ran #f)) (degeneracy-check replay-scan (set! ran #t)) ran))))))
      '(#t #t #f on off #f #t))

;; ---- DS-6, a violation is a failure line whatever the caller does ----------
;; A CHILD'S FAILURE LINE IS READ HERE AS TEXT, NEVER COPIED INTO THIS FILE'S
;; OUTPUT: it begins FAIL, and the runner would count it as this fixture's.
;; -> the number of lines of TEXT that begin with PREFIX
(define (lines-beginning text prefix)
  (let ((n (string-length prefix)))
    (let loop ((i 0) (start #t) (k 0))
      (cond ((>= i (string-length text)) k)
            ((and start (<= (+ i n) (string-length text)) (string=? (substring text i (+ i n)) prefix))
             (loop (+ i 1) #f (+ k 1)))
            (else (loop (+ i 1) (char=? (string-ref text i) #\newline) k))))))
;; -> (stdout-datum-or-#f . text) of a child whose two ports go to ONE file,
;; as a fixture's do under the runner
(define (merged-child tag setting program)
  (let ((script (string-append root "/" tag ".ss"))
        (out (string-append root "/" tag ".both")))
    (call-with-output-file script (lambda (p) (for-each (lambda (f) (write f p) (newline p)) program)) 'replace)
    (system (string-append (child-environment tag setting '()) "scheme --script '" script "' > '" out "' 2>&1 < /dev/null"))
    (file-text out)))
;; the child: a use of a check whose body raises a stand-in violation, inside
;; the caller's own guard, which swallows it
(define raising-program
  '((import (chezscheme) (theourgia degeneracy))
    (define c (condition (make-assertion-violation) (make-message-condition "a stand-in violation")
                         (make-irritants-condition (list 1 "two"))))
    (define ran #f)
    (define got (guard (e (#t e)) (degeneracy-check kept-prefix (set! ran #t) (raise c)) 'nothing-raised))
    (write (list ran (eq? got c)))))
(define stand-in-line "FAIL degeneracy: kept-prefix: a stand-in violation 1 \"two\"")
(define ds6-on (child "raising-on" "only:kept-prefix" raising-program))
(define ds6-off (child "raising-off" "only:replay-scan" raising-program))
(printf "DS-6 reading: on ~s, its error port's failure lines ~a; off ~s, ~a\n"
        (car ds6-on) (lines-beginning (cdr ds6-on) "FAIL") (car ds6-off) (lines-beginning (cdr ds6-off) "FAIL"))
(want "DS-6 the check on: its body ran and raised, the caller's guard received the same object, and the error port holds one line, the check's failure line, although the guard swallowed the raise; the child's own witness directory holds that line once, in one file"
      (list (car ds6-on) (lines-beginning (cdr ds6-on) "FAIL") (lines-beginning (cdr ds6-on) stand-in-line)
            (witness-of "raising-on"))
      (list '(#t #t) 1 1 (cons (string-append stand-in-line "\n") 1)))
(want "DS-6 the check off: the body did not run, nothing was raised, nothing was printed, nothing was written into the child's own witness directory"
      (list (car ds6-off) (cdr ds6-off) (witness-of "raising-off"))
      '((#f #f) "" ("" . 0)))
(want "DS-6 a continuable raise in the body stays continuable: the outer handler's value comes back to the body"
      (car (child "continuable" "only:kept-prefix"
                  '((import (chezscheme) (theourgia degeneracy))
                    (define v #f)
                    (with-exception-handler (lambda (c) 'outer-value)
                      (lambda () (degeneracy-check kept-prefix (set! v (raise-continuable (make-warning))))))
                    (write v))))
      'outer-value)
(want "DS-6 the continuable raise's child wrote its one failure line into its own witness directory, in one file, and no other line"
      (let ((w (witness-of "continuable")))
        (list (lines-beginning (car w) "FAIL degeneracy: kept-prefix: ") (lines-beginning (car w) "") (cdr w)))
      '(1 1 1))
(want "DS-6 the failure line begins a line after an unfinished line on the other port: a child that writes text with no newline and then violates, its two ports in one file"
      (lines-beginning (merged-child "unfinished" "only:kept-prefix"
                                     '((import (chezscheme) (theourgia degeneracy))
                                       (display "unfinished, no newline")
                                       (flush-output-port (current-output-port))
                                       (guard (e (#t #f)) (degeneracy-check kept-prefix (assertion-violation 'stand-in "a stand-in violation")))))
                       "FAIL degeneracy: kept-prefix: a stand-in violation")
      1)
(want "DS-6 the unfinished-line child's own witness directory holds its check's line, in one file, and no other line"
      (witness-of "unfinished")
      (cons "FAIL degeneracy: kept-prefix: a stand-in violation\n" 1))
;; ---- DS-8, the witness directory ---------------------------------------------
;; The variable is read at the violation (degeneracy.sc): unset, nothing is
;; written; naming a directory, the line goes into one file per process there;
;; naming one that cannot be written, the violation is as it was and a second
;; failure line says the copy was lost. Each child here has its own directory
;; or none: no line of these reaches the runner's.
;; the raising program, also writing what it reads of the variable
(define raising-reading-program
  (append (reverse (cdr (reverse raising-program)))
          '((write (list ran (eq? got c) (getenv "THEOURGIA_DEGENERACY_WITNESS"))))))
(define ds8-unset (child "witness-unset" "only:kept-prefix" raising-reading-program 'unset))
(want "DS-8 the variable unset (the child reads #f for it): the violation prints its one line and raises the same object, as with it set, and has nowhere to write"
      (list (car ds8-unset) (lines-beginning (cdr ds8-unset) "FAIL") (lines-beginning (cdr ds8-unset) stand-in-line))
      '((#t #t #f) 1 1))
;; a regular file where the directory should be: no file can be made under it,
;; whoever runs the suite (a mode would not stop a superuser)
(define ds8-blocked (string-append root "/witness-blocked-file"))
(call-with-output-file ds8-blocked (lambda (p) (display "not a directory" p)) 'replace)
(define ds8-unwritable (child "witness-unwritable" "only:kept-prefix" raising-program ds8-blocked))
(printf "DS-8 reading: unwritable ~s, its error port's failure lines ~a\n"
        (car ds8-unwritable) (lines-beginning (cdr ds8-unwritable) "FAIL"))
(want "DS-8 the variable naming what cannot be written: the caller's guard receives the violation's own object, the check's failure line is printed, and one more failure line names the directory as a datum; the blocking file is unchanged"
      (list (car ds8-unwritable)
            (lines-beginning (cdr ds8-unwritable) "FAIL")
            (lines-beginning (cdr ds8-unwritable) stand-in-line)
            (lines-beginning (cdr ds8-unwritable)
                             (string-append "FAIL degeneracy: the witness could not be written: "
                                            (call-with-string-output-port (lambda (o) (write ds8-blocked o)))))
            (file-text ds8-blocked))
      '((#t #t) 2 1 1 "not a directory"))
(define ds8-twice
  (child "witness-twice" "only:kept-prefix"
         '((import (chezscheme) (theourgia degeneracy))
           (define (violate) (guard (e (#t #t)) (degeneracy-check kept-prefix (assertion-violation 'stand-in "a stand-in violation"))))
           (violate)
           (violate)
           (write (get-process-id)))))
(want "DS-8 two violations of one process: two lines of one file, named by the process id"
      (let* ((d (witness-dir-of "witness-twice")) (fs (if (file-directory? d) (directory-list d) '())))
        (list fs
              (lines-beginning (car (witness-of "witness-twice")) "FAIL degeneracy: kept-prefix: a stand-in violation")
              (lines-beginning (car (witness-of "witness-twice")) "FAIL")))
      (list (list (number->string (or (car ds8-twice) -1))) 2 2))

;; AN ERROR PORT THAT FAILS: the child's console error port is a custom port
;; that raises from the Nth time it is written on. Whatever it does, the
;; caller's guard receives the violation's own object, and the witness write
;; is attempted. The child writes (<got c?> <writes attempted>).
(define (failing-port-program n)
  `((import (chezscheme) (theourgia degeneracy))
    (define writes 0)
    (define port
      (make-custom-textual-output-port "failing"
        (lambda (s start k) (set! writes (+ writes 1)) (if (>= writes ,n) (raise 'error-port-broken) k))
        #f #f #f))
    (define c (condition (make-assertion-violation) (make-message-condition "a stand-in violation")))
    (define got (parameterize ((console-error-port port))
                  (guard (e (#t e)) (degeneracy-check kept-prefix (raise c)))))
    (write (list (eq? got c) writes))))
(define ds8-port-first (child "port-first" "only:kept-prefix" (failing-port-program 1)))
(want "DS-8 an error port that fails at its first write (the violation's own line): the caller's guard receives the violation's own object, and the child's own witness directory holds the check's line, in one file"
      (list (car ds8-port-first) (witness-of "port-first"))
      (list '(#t 1) (cons "FAIL degeneracy: kept-prefix: a stand-in violation\n" 1)))
(define ds8-port-second (child "port-second" "only:kept-prefix" (failing-port-program 2) ds8-blocked))
;; A VIOLATION WHOSE TEXT CANNOT BE WRITTEN: its irritant is a record whose
;; writer raises. The caller's guard receives the violation's own object, and
;; the check's fallback line stands for it on the error port and in the
;; child's own witness directory, and no other line.
(define fallback-line "FAIL degeneracy: kept-prefix: (the violation's text could not be written)")
(define ds8-text (child "text-lost" "only:kept-prefix"
                        '((import (chezscheme) (theourgia degeneracy))
                          (define-record-type thing (fields x))
                          (record-writer (record-type-descriptor thing) (lambda (r p wr) (raise 'writer-broken)))
                          (define c (condition (make-assertion-violation) (make-message-condition "a stand-in violation")
                                               (make-irritants-condition (list (make-thing 1)))))
                          (write (eq? c (guard (e (#t e)) (degeneracy-check kept-prefix (raise c))))))))
(want "DS-8 a violation whose irritant cannot be written: the caller's guard receives the violation's own object; the error port holds the check's fallback line and no other failure line, and so does the child's own witness directory, in one file"
      (list (car ds8-text) (lines-beginning (cdr ds8-text) "FAIL") (lines-beginning (cdr ds8-text) fallback-line)
            (witness-of "text-lost"))
      (list #t 1 1 (cons (string-append fallback-line "\n") 1)))
(want "DS-8 an error port that fails at its second write (the diagnostic of a witness that cannot be written): the caller's guard receives the violation's own object, both prints having been attempted"
      (car ds8-port-second)
      '(#t 2))
;; A WITNESS WRITE ONTO A FULL VOLUME: the row makes its own small volume (an
;; 8 MB HFS+ image under this fixture's root, filled to the end, detached
;; whatever happens); the full pass's other-volume opt-in is shared by other
;; fixtures and must not be filled. The child first makes its own witness file
;; (so the appends that follow OPEN it and fail at the WRITE, the path that
;; must close), then fills the volume to its last block, then violates twenty
;; times, counting its open descriptors before and after.
(define ds8-volume (string-append root "/full-volume"))
(define ds8-attached?
  (and (eqv? 0 (system "command -v hdiutil > /dev/null 2>&1"))
       (eqv? 0 (system (string-append "hdiutil create -size 8m -fs HFS+ -volname DSFULL -quiet '" root "/full.dmg' && mkdir -p '"
                                      ds8-volume "' && hdiutil attach '" root "/full.dmg' -mountpoint '" ds8-volume "' -nobrowse -quiet")))))
(define ds8-full
  (and ds8-attached?
       (dynamic-wind
         (lambda () #f)
         (lambda ()
           (system (string-append "mkdir -p '" ds8-volume "/w'"))
           (child "full-volume" "only:kept-prefix"
                  `((import (chezscheme) (theourgia degeneracy))
                    (define dir (getenv "THEOURGIA_DEGENERACY_WITNESS"))
                    (call-with-output-file (string-append dir "/" (number->string (get-process-id))) (lambda (p) #t))
                    (system ,(string-append "dd if=/dev/zero of='" ds8-volume "/fill' bs=65536 > /dev/null 2>&1; "
                                            "dd if=/dev/zero of='" ds8-volume "/fill2' bs=512 > /dev/null 2>&1"))
                    (define (fds) (length (directory-list "/dev/fd")))
                    (define before (fds))
                    (define c (condition (make-assertion-violation) (make-message-condition "a stand-in violation")))
                    (define same
                      (let loop ((i 0) (k 0))
                        (if (= i 20) k
                            (loop (+ i 1) (if (eq? c (guard (e (#t e)) (degeneracy-check kept-prefix (raise c)))) (+ k 1) k)))))
                    (write (list same (- (fds) before))))
                  (string-append ds8-volume "/w")))
         (lambda () (system (string-append "hdiutil detach '" ds8-volume "' -quiet > /dev/null 2>&1"))))))
(if ds8-attached?
    (want "DS-8 a witness write onto a full volume, twenty times: the caller's guard receives the violation's own object each time, no descriptor is left open, and each lost copy is said on the error port"
          (list (car ds8-full)
                (lines-beginning (cdr ds8-full) "FAIL degeneracy: the witness could not be written: "))
          '((20 0) 20))
    (printf "SKIP DS-8 full volume: needs hdiutil to make and attach a small full volume (macOS; the full pass and the CI have it)\n"))

(want "DS-6 off, a use expands to what it expanded to before the line: the expansion of the use equals that of (if #f #f), with the switch unset and with the check off"
      (map (lambda (setting)
             (car (child (string-append "expansion-" (or setting "unset")) setting
                         '((import (chezscheme) (theourgia degeneracy))
                           (write (equal? (expand '(degeneracy-check kept-prefix (display "ran")))
                                          (expand '(if #f #f))))))))
           (list #f "only:replay-scan"))
      '(#t #t))

;; ---- DS-7, the library's checks read as forms --------------------------------
;; Every known name but replay-scan is carried by a degeneracy-check use, and
;; replay-scan by degeneracy-value; and NO PROCEDURE A degeneracy-check BODY
;; CALLS, defined in the same file, names an error port: the macro writes the
;; one line a violation gets, and a compare procedure that printed for itself
;; would make it two.
;; -> ((name . body-forms) ...) of every (define (name ...) body ...) in FORMS, at any depth
(define (definitions-in forms)
  (let walk ((x forms) (out '()))
    (cond ((not (pair? x)) out)
          ((and (eq? (car x) 'define) (pair? (cdr x)) (pair? (cadr x)) (symbol? (caadr x)) (list? (cddr x)))
           (walk (cddr x) (cons (cons (caadr x) (cddr x)) out)))
          (else (walk (cdr x) (walk (car x) out))))))
;; -> ((name . body-forms) ...) of every (degeneracy-check name body ...) in FORMS
(define (check-uses-in forms)
  (let walk ((x forms) (out '()))
    (cond ((not (pair? x)) out)
          ((and (eq? (car x) 'degeneracy-check) (pair? (cdr x)) (symbol? (cadr x)) (list? (cddr x)))
           (cons (cons (cadr x) (cddr x)) out))
          (else (walk (cdr x) (walk (car x) out))))))
(define (symbols-in x)
  (cond ((symbol? x) (list x)) ((pair? x) (append (symbols-in (car x)) (symbols-in (cdr x)))) (else '())))
(define error-port-names '(console-error-port current-error-port))
(define (file-forms path)
  (call-with-input-file path
    (lambda (p) (let loop ((acc '())) (let ((x (read p))) (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))
(define ds7
  (map (lambda (f)
         (let* ((forms (file-forms (string-append tree-dir "/" f)))
                (defs (definitions-in forms))
                (uses (check-uses-in forms)))
           (list f
                 (map car uses)
                 (filter values
                         (map (lambda (u)
                                (let* ((called (symbols-in (cdr u)))
                                       (printing (filter (lambda (n)
                                                           (let ((d (assq n defs)))
                                                             (and d (exists (lambda (s) (memq s error-port-names)) (symbols-in (cdr d))))))
                                                         called)))
                                  (and (or (pair? printing) (exists (lambda (s) (memq s error-port-names)) called))
                                       (cons (car u) printing))))
                              uses)))))
       product-files))
(printf "DS-7 reading (file, checks used, uses whose body or a procedure it calls names an error port): ~s\n"
        (filter (lambda (e) (or (pair? (cadr e)) (pair? (caddr e)))) ds7))
(want "DS-7 every known check is carried by a degeneracy-check use (replay-scan's two in its replay comparison, which degeneracy-value chooses), and no degeneracy-check body nor a procedure it calls names an error port"
      (let ((used (apply append (map cadr ds7))))
        (list (list-sort symbol-list<?
                         (filter (lambda (n) (not (memq n used))) (degeneracy-known-checks)))
              (apply append (map caddr ds7))))
      '(() ()))

(system (string-append "rm -rf '" root "'"))
(printf "\n~a failures\nrows: ~a\ndegeneracy-switch complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
