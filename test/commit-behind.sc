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

;; A COMMIT'S `behind` NAMES WHAT LANDED AFTER ITS DRAFTS WERE TAKEN, NOT ITS
;; OWN RECORDS (README, commit). A commit's plan and sets are appended by the
;; store's log writer, whose name is not the draft writer's, and a lone
;; writer's commit was named behind its own records.
;;
;;   CB-1  a lone writer writes a draft and commits it: no behind clause
;;   CB-2  a set landed on another block between the draft and the commit:
;;         behind names it, one record, and not the commit's own two
;;   CB-3  a commit that is its log writer's FIRST record (an adopted copy's
;;         successor): no behind clause, its writer read at 0 has not moved
;;   CB-4  a commit killed after its plan record and completed by the same
;;         request again: no behind clause, the plan is its own record
;;   CB-5  the same, with another block's set landed between the crash and
;;         the retry: behind names that one record, not the plan
;;   CB-6  a commit of two drafts killed after its plan and its first member,
;;         then the retry: no behind clause, both earlier records are its own
;;   CB-7  three drafts, killed after the plan and member 0, the retry killed
;;         after member 1, then a second retry: no behind clause
(import (chezscheme))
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
                   "/commit-behind-" (number->string (get-process-id)))))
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
;; -> the behind and behind-records clauses of a commit's answer
(define (behind-of a) (list (and (list? a) (assq 'behind (filter pair? (cdr a))))
                            (and (list? a) (assq 'behind-records (filter pair? (cdr a))))))

(want "CB-1 a lone writer's commit of its own draft answers no behind clause: nothing landed after the draft but the commit itself"
      (let* ((s (store-with-a-block!)) (d (car s)) (c (cadr s)))
        (run d "" "write" c "new text" "--writer" "me")
        (let ((a (run d "" "commit" c "--writer" "me")))
          (list (car a) (behind-of a))))
      '(ok (#f #f)))

(define s2 (store-with-a-block!))
(define d2 (car s2))
(define c2 (cadr s2))
(define other (car (car (cadr (assq 'state (cdr (run d2 "" "insert" "--under" "root" "--title" "D")))))))
(run d2 "" "write" c2 "new text" "--writer" "me")
;; the set's record, (<log writer> . <seq>): the one record that landed after the draft
(define landed (cadr (assq 'cursor (cdr (run d2 "" "set" other "note" "after the draft")))))
(printf "the set after the draft: ~s\n" landed)
(want "CB-2 a set landed on another block between the draft and the commit: behind names that one record, not the commit's own"
      (let ((a (run d2 "" "commit" c2 "--writer" "me")))
        (list (car a) (behind-of a)))
      (list 'ok (list (list 'behind (list landed)) (list 'behind-records (list (cons (car landed) 1))))))

(define s3 (store-with-a-block!))
(define copy3 (string-append (car s3) "-copy"))
(system (string-append "cp -R '" (car s3) "' '" copy3 "'"))
(define adopted (run copy3 "" "adopt"))
(run copy3 "" "write" (cadr s3) "the copy text" "--writer" "me")
(define first-commit (run copy3 "" "commit" (cadr s3) "--writer" "me"))
(printf "the copy's adopt: ~s\n  its first commit: ~s\n" adopted first-commit)
(want "CB-3 a commit that is its log writer's first record (an adopted copy's successor) answers no behind clause"
      (list (car adopted) (car first-commit) (behind-of first-commit))
      '(ok ok (#f #f)))

;; CB-4, A COMMIT COMPLETED ON RETRY: a tracked commit killed at its second
;; append (after its plan record, crash-at.ss), then the same request again.
;; The plan is this commit's own record, written by the log writer before the
;; retry began; the retry must not name it behind.
(include "crash-at.ss")
(define s4 (store-with-a-block!))
(define d4 (car s4))
(define c4 (cadr s4))
(run d4 "" "write" c4 "the crashed commit text" "--writer" "me")
(define v4 (list-ref (assq 'projection (cdr (run d4 "" "read" c4 "--working-info" "--writer" "me"))) 4))
(define w4 (let ((t (caddr s4))) (substring t 0 (let loop ((i 0)) (if (char=? (string-ref t i) #\:) i (loop (+ i 1)))))))
(define cur4 (string-append w4 ":" (number->string (end-of d4))))
(define crashed4
  (car (crash-at 2 root home cli
                 (list "commit" c4 "--req" "req-cb4" "--cursor" cur4 "--working-version" v4 "--writer" "me" "--store" d4))))
(define retry4 (run d4 "" "commit" c4 "--req" "req-cb4" "--cursor" cur4 "--working-version" v4 "--writer" "me"))
(printf "CB-4 the crash stopped at barrier ~s; the retry: ~s\n" crashed4 retry4)
(want "CB-4 a commit killed after its plan record and completed by the retry answers no behind clause: the plan is its own"
      (list crashed4 (car retry4) (behind-of retry4))
      '(2 ok (#f #f)))

;; CB-5, A RECORD BETWEEN THE CRASH AND THE RETRY (codex tc-sb1117-b): the
;; plan is the commit's own and is not counted, but the set another block
;; got in between is, on the same log writer: behind names it, one record.
(define s5 (store-with-a-block!))
(define d5 (car s5))
(define c5 (cadr s5))
(define other5 (car (car (cadr (assq 'state (cdr (run d5 "" "insert" "--under" "root" "--title" "E")))))))
(run d5 "" "write" c5 "the crashed commit text" "--writer" "me")
(define v5 (list-ref (assq 'projection (cdr (run d5 "" "read" c5 "--working-info" "--writer" "me"))) 4))
(define w5 (let ((t (caddr s5))) (substring t 0 (let loop ((i 0)) (if (char=? (string-ref t i) #\:) i (loop (+ i 1)))))))
(define cur5 (string-append w5 ":" (number->string (end-of d5))))
(define crashed5
  (car (crash-at 2 root home cli
                 (list "commit" c5 "--req" "req-cb5" "--cursor" cur5 "--working-version" v5 "--writer" "me" "--store" d5))))
(define landed5 (cadr (assq 'cursor (cdr (run d5 "" "set" other5 "note" "between the crash and the retry")))))
(define retry5 (run d5 "" "commit" c5 "--req" "req-cb5" "--cursor" cur5 "--working-version" v5 "--writer" "me"))
(printf "CB-5 the crash stopped at barrier ~s; the set between: ~s; the retry: ~s\n" crashed5 landed5 retry5)
(want "CB-5 a set landed between the crash and the retry: the retry's behind names that one record, not its own plan"
      (list crashed5 (car retry5) (behind-of retry5))
      (list 2 'ok (list (list 'behind (list landed5)) (list 'behind-records (list (cons (car landed5) 1))))))

;; CB-6, TWO EARLIER RECORDS OF ITS OWN (main's question, 12-16): a commit of
;; two drafts killed after its plan and its first member (the third append),
;; then the same request again: the plan and member 0 are both this request's,
;; written before the retry began; the retry must name neither.
(define s6 (store-with-a-block!))
(define d6 (car s6))
(define a6 (cadr s6))
(define b6 (car (car (cadr (assq 'state (cdr (run d6 "" "insert" "--under" "root" "--title" "F")))))))
(run d6 "" "write" a6 "the first draft" "--writer" "me")
(run d6 "" "write" b6 "the second draft" "--writer" "me")
(define (version6 id) (list-ref (assq 'projection (cdr (run d6 "" "read" id "--working-info" "--writer" "me"))) 4))
(define va6 (version6 a6))
(define vb6 (version6 b6))
(define w6 (let ((t (caddr s6))) (substring t 0 (let loop ((i 0)) (if (char=? (string-ref t i) #\:) i (loop (+ i 1)))))))
(define cur6 (string-append w6 ":" (number->string (end-of d6))))
(define args6 (list "commit" a6 b6 "--req" "req-cb6" "--cursor" cur6
                    "--working-version" (string-append a6 "=" va6) "--working-version" (string-append b6 "=" vb6)
                    "--writer" "me"))
(define crashed6 (car (crash-at 3 root home cli (append args6 (list "--store" d6)))))
(define retry6 (apply run d6 "" args6))
(printf "CB-6 the crash stopped at barrier ~s; the retry: ~s\n" crashed6 retry6)
(want "CB-6 a commit of two drafts killed after its plan and first member, completed by the retry: no behind clause, both are its own"
      (list crashed6 (car retry6) (behind-of retry6))
      '(3 ok (#f #f)))

;; CB-7, TWO CRASHES (codex tc-sb1117-d): the first attempt leaves the plan
;; and member 0, the first retry member 1, and the second retry completes
;; member 2. Every earlier record is the request's own; none is behind.
(define s7 (store-with-a-block!))
(define d7 (car s7))
(define a7 (cadr s7))
(define (insert7 title) (car (car (cadr (assq 'state (cdr (run d7 "" "insert" "--under" "root" "--title" title)))))))
(define b7 (insert7 "G"))
(define e7 (insert7 "H"))
(for-each (lambda (id) (run d7 "" "write" id (string-append "draft of " id) "--writer" "me")) (list a7 b7 e7))
(define (version7 id) (list-ref (assq 'projection (cdr (run d7 "" "read" id "--working-info" "--writer" "me"))) 4))
(define w7 (let ((t (caddr s7))) (substring t 0 (let loop ((i 0)) (if (char=? (string-ref t i) #\:) i (loop (+ i 1)))))))
(define cur7 (string-append w7 ":" (number->string (end-of d7))))
(define args7 (append (list "commit" a7 b7 e7 "--req" "req-cb7" "--cursor" cur7)
                      (apply append (map (lambda (id) (list "--working-version" (string-append id "=" (version7 id)))) (list a7 b7 e7)))
                      (list "--writer" "me")))
(define crashed7a (car (crash-at 3 root home cli (append args7 (list "--store" d7)))))
(define crashed7b (car (crash-at 2 root home cli (append args7 (list "--store" d7)))))
(define retry7 (apply run d7 "" args7))
(printf "CB-7 the crashes stopped at barriers ~s and ~s; the second retry: ~s\n" crashed7a crashed7b retry7)
(want "CB-7 three drafts, two crashes (after member 0, then after member 1), the second retry: no behind clause"
      (list crashed7a crashed7b (car retry7) (behind-of retry7))
      '(3 2 ok (#f #f)))

(system (string-append "rm -rf '" root "'"))
(printf "\n~a failures\nrows: ~a\ncommit-behind complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
