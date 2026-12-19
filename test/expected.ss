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

;; A ROW'S EXPECTED VALUE, EVALUATED UNDER A GUARD.
;;
;; A row is (want <label> <got> <expected>). The value it computes is caught
;; (`caught`), so a row that raises is a FAIL line and the rows after it run.
;; The expected value needs the same, and it did not have it: left bare, one
;; that raised ended the file; wrapped in `caught` as well, a row whose two
;; sides raised the same message compared equal and read green.
;;
;; (with-expected <label> <expected> (<x>) <body>) evaluates <expected>; when
;; it returns, <body> runs with <x> bound to its value. When it raises, the row
;; is reported through the including fixture's own want-1 -- its counters, its
;; format -- with the raise's message as the value got, against a fresh
;; procedure as the value wanted, which nothing a row computes can equal; and
;; <body> does not run.
;;
;; THE INCLUDING FIXTURE DEFINES want-1 (label got expected) before its first
;; row runs, and includes this before it defines `want`. The runner requires
;; both of every fixture that defines `want` (run-fixtures.sh).
(define-syntax with-expected
  (syntax-rules ()
    ((_ label expected (x) body)
     (call-with-current-continuation
       (lambda (k)
         (let ((x (guard (e (#t (k (want-1 label
                                          (list 'expected-raised
                                                (if (and (condition? e) (message-condition? e)) (condition-message e) e))
                                          (lambda () 'expected-raised)))))
                    expected)))
           body))))))

;; A ROOT A SHELL WOULD SPLIT OR EXPAND IS REFUSED BEFORE ANY SHELL COMMAND
;; IS BUILT FROM IT. Fixtures build `rm -rf <root>` and `mkdir -p <root>`
;; unquoted, and a root holding a space would be two arguments: `rm -rf` of a
;; directory beside the one meant. So every path a fixture takes from outside --
;; the variables below when set, each entry of CHEZSCHEMELIBDIRS and
;; CHEZSCHEMELIBEXTS (their colons are their syntax and are not checked), the
;; current directory and the fixture's own path -- is checked here, against
;; the rule the fixtures' own test-dir helpers use (letters, digits, / . - and
;; _; a letter as char-alphabetic? reads it, which admits letters beyond
;; ASCII: a shell splits on none of them). A refusal names the source and the
;; character, and the process exits 2 before anything else runs.
;; -> #t, or exits 2 with a line saying which WHAT holds which character
(define (shell-safe-path! what path)
  (let loop ((i 0))
    (if (= i (string-length path))
        #t
        (let ((c (string-ref path i)))
          (if (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\/ #\. #\- #\_)))
              (loop (+ i 1))
              (begin
                (printf "REFUSING: ~a may use only letters, digits, / . - and _ (it holds ~s): ~a\n" what c path)
                (flush-output-port (current-output-port))
                (exit 2)))))))
;; THIS BINDING EXISTS TO RUN THE CHECK AT INCLUDE TIME. The file is included
;; among a fixture's definitions, where an expression would make the include
;; invalid wherever a body or a program expects definitions first; a
;; definition whose value is the check runs it there all the same.
(define shell-roots-checked
  (begin
    (for-each (lambda (name)
                (let ((v (getenv name)))
                  (when (and v (> (string-length v) 0)) (shell-safe-path! name v))))
              '("THEOURGIA_TEST_ROOT" "THEOURGIA_TEST_SOCK" "THEOURGIA_RUN" "THEOURGIA_HOME"
                "THEOURGIA_BASE_LIBDIR" "THEOURGIA_LIBDIR" "TMPDIR" "THEOURGIA_MD_CORPUS_STORE"
                "THEOURGIA_SEED_STORE" "THEOURGIA_TEST_OTHER_VOLUME" "THEOURGIA_DEGENERACY_WITNESS"))
    (for-each (lambda (name)
                (let ((v (getenv name)))
                  (when v
                    (let split ((s v))
                      (let ((i (let find ((k 0))
                                 (cond ((= k (string-length s)) #f)
                                       ((char=? (string-ref s k) #\:) k)
                                       (else (find (+ k 1)))))))
                        (let ((part (if i (substring s 0 i) s)))
                          (when (> (string-length part) 0) (shell-safe-path! (string-append "an entry of " name) part)))
                        (when i (split (substring s (+ i 1) (string-length s)))))))))
              '("CHEZSCHEMELIBDIRS" "CHEZSCHEMELIBEXTS"))
    (shell-safe-path! "the current directory" (current-directory))
    (shell-safe-path! "the fixture's own path" (car (command-line)))))
