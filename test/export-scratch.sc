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

;; AN EXPORT INTO A DIRECTORY ITS CALLER REMOVES IS NOT MADE DURABLE
;; (log.sc atomic-write-scratch!, code-project.sc export-code-view's
;; durability). eval's projection (eval-runner.sc) and the all-but switch's
;; changed-files reference (landing-files.sc) write each file as a temporary
;; and a rename with no fsync of the file or of its directory; the verb
;; export-code still makes both, as before. Each row counts the trace's fsync
;; lines (THEOURGIA_TRACE=1) whose subject is under the directory written,
;; and prints how many files were written there, so that no flush of no file
;; cannot pass.
;;
;;   ES-1 eval --lang shell over a store of five files: five files exported
;;        under eval-<token>/, and no fsync line there
;;   ES-2 the verb export-code of the same store: two fsync lines a file
;;        under its directory (the file's and the directory's), ten; this is
;;        the verb's plain route, code-project.sc export-code
;;   ES-2b the same with --cut t1: the verb's export at a cut (rpc.sc,
;;        export-at-cut), which calls export-code-view itself
;;   ES-2c the same with --working --writer: the verb's export of a writer's
;;        working view (rpc.sc, working-export), which calls it itself too
;;   ES-3 changed-files under THEOURGIA_DEGENERACY=only:changed-files-reference:
;;        the reference renamed its files into place under
;;        changed-files-reference-<pid>, and no fsync line there
;;   ES-4 a write fault aimed at one file of eval's projection at stage
;;        `working` still fires: eval answers unwritable, naming that
;;        file's temporary, and the file is never renamed into place
(import (chezscheme))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")

(define bad 0)
(define rows 0)
(define (want-1 label got expected)
  (set! rows (+ rows 1))
  (if (equal? got expected)
      (printf "ok   ~a -> ~s\n" label got)
      (begin (set! bad (+ bad 1)) (printf "FAIL ~a -> ~s   WANT ~s\n" label got expected))))
(define-syntax caught
  (syntax-rules ()
    ((_ e0)
     (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e))
                                     (condition-message e) e))))
       e0))))
(define-syntax want
  (syntax-rules ()
    ((_ label got expect) (with-expected label expect (x) (want-1 label (caught got) (caught x))))))

(define root
  (string-append (let ((v (getenv "THEOURGIA_TEST_ROOT")))
                   (if (and (string? v) (> (string-length v) 0)) v "/tmp"))
                 "/export-scratch-" (number->string (get-process-id))))
(when (file-exists? root)
  (assertion-violation 'export-scratch "scratch directory already exists" root))
(define (quoted a)
  (string-append "'" (apply string-append (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list a))) "'"))
(system (string-append "mkdir -p " (quoted root)))
(define (sh . xs) (system (apply string-append xs)))
(define (sh-out . xs)
  (let* ((p (process (apply string-append xs))) (s (get-string-all (car p))))
    (close-port (car p)) (close-port (cadr p))
    (if (eof-object? s) "" s)))
(define (text-of-file p)
  (if (file-exists? p) (let ((t (call-with-input-file p get-string-all))) (if (eof-object? t) "" t)) ""))
(define (put! p text) (call-with-output-file p (lambda (o) (put-string o text)) 'replace))
(define (has-substring? text needle)
  (let ((n (string-length needle)) (m (string-length text)))
    (let loop ((i 0)) (cond ((> (+ i n) m) #f) ((string=? (substring text i (+ i n)) needle) #t) (else (loop (+ i 1)))))))
(define (lines-of text)
  (let loop ((cs (string->list text)) (cur '()) (acc '()))
    (cond ((null? cs) (reverse (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
          ((char=? (car cs) #\newline) (loop (cdr cs) '() (cons (list->string (reverse cur)) acc)))
          (else (loop (cdr cs) (cons (car cs) cur) acc)))))
(define (starts-with? s p) (and (>= (string-length s) (string-length p)) (string=? (substring s 0 (string-length p)) p)))
;; -> the trace lines of OP whose text holds NEEDLE
(define (trace-lines text op needle)
  (filter (lambda (l) (and (starts-with? l (string-append "(trace " op " ")) (has-substring? l needle)))
          (lines-of text)))
(define (datum-of text) (guard (e (#t 'UNREADABLE)) (read (open-string-input-port text))))
(define (clause-of a head) (and (pair? a) (list? a) (find (lambda (c) (and (pair? c) (eq? (car c) head))) (cdr a))))
(define (head-of a)
  (cond ((not (pair? a)) a) ((and (eq? (car a) 'error) (pair? (cdr a))) (list 'error (cadr a))) (else (car a))))

(define home (string-append root "/home"))
(define run (string-append root "/run"))
(sh "mkdir -p " (quoted home) " " (quoted run))
(define scheme-path (let ((s (sh-out "command -v scheme"))) (substring s 0 (max 0 (- (string-length s) 1)))))

;; (core env args...) -> (answer . stderr): one CLI run from source, with
;; THEOURGIA_TRACE=1, the trace on stderr
(define n 0)
(define (core env . args)
  (set! n (+ n 1))
  (let ((out (string-append root "/out-" (number->string n))) (err (string-append root "/err-" (number->string n))))
    (sh "THEOURGIA_LOCAL=1 THEOURGIA_TRACE=1 THEOURGIA_HOME=" (quoted home) " THEOURGIA_RUN=" (quoted run) " " env " "
        (quoted scheme-path) " --script ../core.sc "
        (apply string-append (map (lambda (a) (string-append (quoted a) " ")) args))
        "--wire < /dev/null > " (quoted out) " 2> " (quoted err))
    (cons (guard (e (#t 'UNREADABLE)) (let ((d (call-with-input-file out read))) (if (eof-object? d) 'NO-ANSWER d)))
          (text-of-file err))))
(define (cli store . args)
  (sh-out "THEOURGIA_LOCAL=1 THEOURGIA_HOME=" (quoted home) " " (quoted scheme-path) " --script ../core.sc "
          (apply string-append (map (lambda (a) (string-append (quoted a) " ")) args))
          "--store " (quoted store) " --wire 2>/dev/null < /dev/null"))
(define ON "THEOURGIA_RUNNERS=on")

;; ---- the store: five shell files, tagged t0, one changed, tagged t1 -------
(define files '("a.sh" "b.sh" "c.sh" "d.sh" "e.sh"))
(define S (string-append root "/s/store"))
(define SRC (string-append root "/s/src"))
(sh "mkdir -p " (quoted S) " " (quoted SRC))
(cli S "init")
(for-each (lambda (f) (put! (string-append SRC "/" f) (string-append "echo " f "\n"))) files)
(cli S "import-code" SRC)
(cli S "tag" "t0")
(define (find-headed x head)
  (cond ((and (pair? x) (eq? (car x) head)) x)
        ((pair? x) (or (find-headed (car x) head) (find-headed (cdr x) head)))
        (else #f)))
(define a-block (let ((m (find-headed (datum-of (cli S "grep" "echo a.sh")) 'match))) (and m (cadr m))))
(when a-block (cli S "set" a-block "src" "echo a.sh changed\n"))
(cli S "tag" "t1")

;; ---- ES-1: eval's projection ----------------------------------------------
(let* ((r (core ON "eval" "--lang" "shell" "--store" S "true\n"))
       (a (car r)) (err (cdr r))
       (projection (clause-of a 'projection)))
  (printf "ES-1 reading: projection ~s; renames under eval- ~a, fsync lines under eval- ~a\n"
          projection (length (trace-lines err "rename" "/eval-")) (length (trace-lines err "fsync" "/eval-")))
  (want "ES-1 eval --lang shell exports five files into its scratch tree and flushes none of them (answer, files, renames there, fsync lines there)"
        (list (head-of a) projection (length (trace-lines err "rename" "/eval-")) (length (trace-lines err "fsync" "/eval-")))
        (list 'ok '(projection (files 5)) 5 0)))

;; ---- ES-2: the verb -----------------------------------------------------------
(define X (string-append root "/x"))
(let* ((r (core "" "export-code" X "--store" S))
       (a (car r)) (err (cdr r)))
  (printf "ES-2 reading: ~s; renames under x ~a, fsync lines under x ~a\n"
          a (length (trace-lines err "rename" (string-append root "/x/"))) (length (trace-lines err "fsync" (string-append root "/x"))))
  (want "ES-2 the verb export-code still makes each file durable: five renames, ten fsync lines (each file and its directory)"
        (list (head-of a) (length (trace-lines err "rename" (string-append root "/x/"))) (length (trace-lines err "fsync" (string-append root "/x"))))
        (list 'ok 5 10)))

;; ---- ES-2b, ES-2c: the verb's two other routes -------------------------------
(for-each
  (lambda (c)
    (let* ((dir (string-append root "/" (car c)))
           (r (apply core "" "export-code" dir (append (caddr c) (list "--store" S))))
           (a (car r)) (err (cdr r)))
      (printf "~a reading: ~s; renames under ~a ~a, fsync lines under it ~a\n"
              (cadr c) a (car c) (length (trace-lines err "rename" (string-append dir "/"))) (length (trace-lines err "fsync" dir)))
      (want (format "~a the verb export-code ~a still makes each file durable: five renames, ten fsync lines" (cadr c) (caddr c))
            (list (head-of a) (length (trace-lines err "rename" (string-append dir "/"))) (length (trace-lines err "fsync" dir)))
            (list 'ok 5 10))))
  (list (list "xcut" "ES-2b" '("--cut" "t1"))
        (list "xwork" "ES-2c" '("--working" "--writer" "w9"))))

;; ---- ES-3: the switch's reference -------------------------------------------
(let* ((r (core "THEOURGIA_DEGENERACY=only:changed-files-reference" "changed-files" "t0" "t1" "--store" S))
       (a (car r)) (err (cdr r)))
  (printf "ES-3 reading: ~s; renames under the reference ~a, fsync lines under it ~a\n"
          a (length (trace-lines err "rename" "/changed-files-reference-")) (length (trace-lines err "fsync" "/changed-files-reference-")))
  (want "ES-3 under the switch the changed-files reference writes both cuts (ten files renamed into place) and flushes none"
        (list (head-of a) (length (trace-lines err "rename" "/changed-files-reference-")) (length (trace-lines err "fsync" "/changed-files-reference-")))
        (list 'ok 10 0)))

;; ---- ES-4: a fault at the scratch entry's write ------------------------------
(let* ((r (core (string-append ON " THEOURGIA_INJECT=on THEOURGIA_FAULT=write-eio-first@working:file=c.sh")
                "eval" "--lang" "shell" "--store" S "true\n"))
       (a (car r)) (err (cdr r)))
  (printf "ES-4 reading: ~s\n" a)
  (want "ES-4 a write fault aimed at c.sh at stage working fires in eval's scratch export: unwritable at the write of c.sh's temporary, and c.sh is never renamed into place"
        (list (head-of a) (clause-of a 'op)
              (let ((p (clause-of a 'path))) (and p (string? (cadr p)) (has-substring? (cadr p) "/tree/c.sh.tmp-")))
              (length (trace-lines err "rename" "/c.sh.tmp-")))
        (list '(error unwritable) '(op write) #t 0)))

(system (string-append "rm -rf " (quoted root)))
(printf "\n~a failures\nrows: ~a\nexport-scratch complete\n" bad rows)
(exit (if (= bad 0) 0 1))
