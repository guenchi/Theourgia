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

;; A BACKTICK RUN IS MAXIMAL (md.sc parse-inline, find-run, backtick-runs).
;; The opener of a code span is the backticks from the scan's position to the
;; right, as many as there are; the scan stands inside a raw run only right
;; after an escaped backtick, which is text and not part of the opener. The
;; closer is the next raw maximal run of exactly the opener's length, read
;; with no backslash taken as an escape, and the content is the raw text
;; between the two. With no closer the whole opener is text and the scan goes
;; on after it. Before, one backtick was given back and the scan entered the
;; same run again at its second backtick: a span could open inside a run, and
;; N backticks after a letter cost about N squared reads.
;;
;;   EXH-1 every text of 1 to 10 characters over backtick, a, space (88572):
;;         inline-parse's answer equals the second route below
;;   EXH-2 every text of 1 to 8 characters over backtick, backslash, a, space
;;         (87380): the same, the second route taking the escape
;;   CS-1  seven texts, each with its tree written out by hand from the rule
;;   CS-2  the reads the backtick rule makes, through inline-parse's VISIT, for
;;         five shapes at three sizes: each at most three times the text's
;;         length (the line stated from the code, below)
;;   CS-3  over EXH-2's texts, parse, print and parse again gives the tree
(import (chezscheme) (theourgia md))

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
(include "expected.ss")
(define-syntax want
  (syntax-rules ()
    ((_ label got expect)
     (begin (set! rows-run (+ rows-run 1))
            (with-expected label expect (x) (want-1 label (caught got) (caught x)))))))

(define tick #\`)
(define slash #\\)

;; ---- the second route: the rule said plainly ---------------------------------
;; Over these alphabets the only branches of parse-inline that can apply are
;; the escape and the code span; everything else is text. Quadratic, no
;; table, nothing shared with md.sc: at an opener of R backticks, every later
;; position where a raw run begins (its left neighbour not a backtick) is
;; measured to its end, and the first of exactly R closes.
(define (run-at text j)
  (let ((n (string-length text)))
    (let count ((k j))
      (if (and (< k n) (char=? (string-ref text k) tick)) (count (+ k 1)) (- k j)))))
(define (closer-from text from r)
  (let ((n (string-length text)))
    (let search ((j from))
      (cond ((>= j n) #f)
            ((and (char=? (string-ref text j) tick)
                  (not (char=? (string-ref text (- j 1)) tick))
                  (= (run-at text j) r))
             j)
            (else (search (+ j 1)))))))
(define (route text)
  (let ((n (string-length text)))
    (let scan ((i 0) (plain '()) (out '()))
      (define (flushed)
        (if (null? plain) out (cons (list->string (reverse plain)) out)))
      (cond
        ((>= i n) (reverse (flushed)))
        ((and (char=? (string-ref text i) slash) (< (+ i 1) n))
         (scan (+ i 2) (cons (string-ref text (+ i 1)) plain) out))
        ((char=? (string-ref text i) tick)
         (let* ((r (run-at text i)) (close (closer-from text (+ i r) r)))
           (if close
               (scan (+ close r) '() (cons (list 'code (substring text (+ i r) close)) (flushed)))
               (scan (+ i r) (append (string->list (make-string r tick)) plain) out))))
        (else (scan (+ i 1) (cons (string-ref text i) plain) out))))))

;; every text of length 1 to MAX over ALPHABET, shortest first, then in the
;; alphabet's order
(define (texts-over alphabet max)
  (let ((k (string-length alphabet)))
    (let loop ((len 1) (out '()))
      (if (> len max)
          (reverse out)
          (loop (+ len 1)
                (let each ((i 0) (out out))
                  (if (= i (expt k len))
                      out
                      (each (+ i 1)
                            (cons (list->string
                                    (let digits ((j i) (m len) (cs '()))
                                      (if (= m 0) cs
                                          (digits (quotient j k) (- m 1)
                                                  (cons (string-ref alphabet (remainder j k)) cs)))))
                                  out)))))))))
;; -> (compared differing first-difference), the difference as (text parse route)
(define (exhaust texts)
  (let loop ((ts texts) (k 0) (d 0) (first #f))
    (if (null? ts)
        (list k d first)
        (let* ((t (car ts)) (p (inline-parse t)) (r (route t)) (same (equal? p r)))
          (loop (cdr ts) (+ k 1) (if same d (+ d 1)) (or first (and (not same) (list t p r))))))))

(define exh-1-texts (texts-over (string tick #\a #\space) 10))
(want "EXH-1 every text of 1 to 10 characters over backtick, a, space: inline-parse equals the rule said plainly (compared, differing, first difference)"
      (exhaust exh-1-texts)
      '(88572 0 #f))
(define exh-2-texts (texts-over (string tick slash #\a #\space) 8))
(want "EXH-2 every text of 1 to 8 characters over backtick, backslash, a, space: the same, the escape taken as parse-inline takes it"
      (exhaust exh-2-texts)
      '(87380 0 #f))

;; ---- CS-1: seven texts, the trees written by hand from the rule -------------
;; The first four read the same under the rule before this one; they pin the
;; two readings of a run beside a backslash: an opener starts after an
;; escaped backtick, and a closer is a raw run. The last three changed.
(define (s . parts) (apply string-append (map (lambda (p) (if (char? p) (string p) p)) parts)))
(for-each
  (lambda (c)
    (want (format "CS-1 ~s parses to ~s" (car c) (cadr c)) (inline-parse (car c)) (cadr c)))
  (list (list (s slash tick tick "a" tick) (list (s tick) '(code "a")))
        (list (s tick "a" slash tick tick) (list (s tick "a" tick tick)))
        (list (s slash tick "a" tick) (list (s tick "a" tick)))
        (list (s tick "a" slash tick) (list (list 'code (s "a" slash))))
        (list (s tick tick "a" tick) (list (s tick tick "a" tick)))
        (list (s tick tick tick "a" tick) (list (s tick tick tick "a" tick)))
        (list (s tick tick "a" tick "b" tick) (list (s tick tick "a") '(code "b")))))

;; ---- CS-2: the reads, through VISIT ------------------------------------------
;; THE LINE, 3L for a text of length L, from the reads the code makes: the
;; table, backtick-runs, reads each character once (L); an opener of R reads
;; its R backticks and the character after; find-run, when asked, reads each
;; position from the opener's end to the closer, a run's first backtick twice
;; and the character after each run; a letter or a space the scan reaches
;; outside a span is read once by delim-at? for a run of two and once for a
;; run of one. Not every character is read at most three times -- in (e) the
;; space after a closer is read four times: by the table, as the end of the
;; closer's run, and by both delim-at? questions -- so the line is a sum over
;; the shape, each derived here, not a bound per character:
;;   (a) a letter then N backticks: 2 + N + (N + 1) = 2N + 3 = 2L + 1
;;   (b) N backticks then a letter: (N + 1) + (N + 1) = 2N + 2 = 2L
;;   (c) runs of 1 to K, a letter between: L + (L - (K - 1)) + 2 (K - 1) + (K - 1)
;;       = 2L + 2 (K - 1), and K - 1 < L / 2
;;   (d) a backslash then N backticks: (N - 1) + (N + 1) = 2N = 2L - 2
;;   (e) N times backtick, a, backtick, space: 4N + 2N + 4N + (2N - 2)
;;       = 12N - 2 = 3L - 2
(define (rep n x) (apply string-append (make-list n x)))
(define (reads text)
  (let ((k 0)) (inline-parse text (lambda (i) (set! k (+ k 1)))) k))
(define (runs-1-to k)
  (let loop ((r 1) (out '()))
    (if (> r k) (apply string-append (reverse out))
        (loop (+ r 1) (cons (string-append (if (= r 1) "" "a") (rep r (s tick))) out)))))
(define shapes
  (list (list "a letter then N backticks" (lambda (n) (string-append "a" (rep n (s tick)))) '(200 400 800))
        (list "N backticks then a letter" (lambda (n) (string-append (rep n (s tick)) "a")) '(200 400 800))
        (list "runs of 1 to K backticks, a letter between, none closed" runs-1-to '(20 40 80))
        (list "a backslash then N backticks" (lambda (n) (string-append (s slash) (rep n (s tick)))) '(200 400 800))
        (list "N spans that close, each followed by a space" (lambda (n) (rep n (s tick "a" tick " "))) '(200 400 800))))
(for-each
  (lambda (shape)
    (let* ((texts (map (cadr shape) (caddr shape)))
           (counts (map reads texts))
           (lengths (map string-length texts)))
      (printf "CS-2 reading, ~a: sizes ~s lengths ~s reads ~s\n" (car shape) (caddr shape) lengths counts)
      (want (format "CS-2 ~a: the reads at each size at most three times the text's length" (car shape))
            (map (lambda (c l) (and (> c 0) (<= c (* 3 l)))) counts lengths)
            '(#t #t #t))))
  shapes)

;; ---- CS-3: parse, print, parse ------------------------------------------------
(define (erase x)
  (if (pair? x)
      (map erase (filter (lambda (y) (not (and (pair? y) (eq? (car y) 'span)))) x))
      x))
(define (round-trips? text)
  (let ((t (erase (md->blocks (string-append text "\n")))))
    (equal? t (erase (md->blocks (blocks->md (md->blocks (string-append text "\n"))))))))
(want "CS-3 over EXH-2's texts, the tree read from the printed tree is the tree (compared, the texts that differ)"
      (let ((failing (filter (lambda (t) (not (round-trips? t))) exh-2-texts)))
        (list (length exh-2-texts) failing))
      '(87380 ()))

(printf "\n~a failures\nrows: ~a\nmd-code-span complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
