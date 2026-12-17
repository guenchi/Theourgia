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

;; AN EMPHASIS CLOSER IS NOT SEARCHED FOR AGAIN FROM EACH OPENER (md.sc
;; parse-inline, find-delim through remembered-search). For each `*` or `_`
;; opener parse-inline asks where the next closer of its kind is, for a run
;; of two and of one: the same forward search from the next position. Asked
;; bare, N openers with no closer each searched to the end of the paragraph,
;; so the reads grew as N squared. Each of the four closers now goes through
;; a wrapper that keeps its last question and answer. find-delim answers
;; the least passing index AFTER its start, where find-close answers the
;; least AT OR AFTER it; the wrapper's premise names both kinds.
;;
;;   ME-1  the wrapper answers as the bare search does, for `*` and `_` with
;;         runs of one and two, over generated texts and increasing,
;;         decreasing and mixed questions; the bare search is a copy of
;;         find-delim as it is
;;   ME-1c CONTROL: a wrapper that reuses its answer for FROM = R differs
;;         from the bare find-delim on the same questions, and does not
;;         differ from a bare find-close (an answer at or after FROM): the
;;         reuse that is right for one kind is wrong for the other
;;   ME-2  the parse is unchanged: a set of emphasis shapes parses to the
;;         blocks it parsed to before the wrappers (literals, read on 08f5c95)
;;   ME-3  the same over every text of up to five characters from
;;         "*_a \`", by a digest of the printed parses (re-read when a
;;         backtick run became maximal); on a difference it names the first
;;         chunk of 1000 that differs
;;   ME-3c CONTROL: the kept chunk digests agree with this tree's parses
;;   ME-4  the cost by count (inline-parse's VISIT, find-delim's reads): for
;;         N "*a ", "**a ", "_a " and "__a ", the reads at 400 within 2.5
;;         times the reads at 200, and at 800 within 2.5 times the reads at
;;         400; each closer has a shape whose row it alone keeps green
;;   ME-4c CONTROL: the counted entry parses as md->blocks does and counts
;;         reads
;;
;; A TEST OF "AT LEAST K" COUNTS TO K (md.sc delim-at? and find-delim, the
;; loop `same`). Both counted the whole run of the character at every
;; position of it, so a letter then N asterisks read about N squared. The
;; count now stops at K; the answers are the same, and delim-at?'s reads go
;; through VISIT too.
;;   ME-5  a letter then 1 to 12 of `*`, of `_`, of the two alternating and
;;         of `*` then `_`, and each such run then a letter: inline-parse
;;         answers what it answered on 4b1d1da (literals read there)
;;   ME-6  every text of up to seven characters from "*_a " and a line end,
;;         through inline-parse, by a digest of the printed parses (read on
;;         4b1d1da); on a difference it names the first chunk of 10000 that
;;         differs
;;   ME-6c CONTROL: the kept chunk digests agree with this tree's parses
;;   ME-7  the cost by count (inline-parse's VISIT): a letter then N of `*`
;;         and of `_`, and N of them then a letter, the reads at 400 within
;;         2.5 times the reads at 200, and at 800 within 2.5 times the reads
;;         at 400
(import (chezscheme) (theourgia md) (only (theourgia digest) sha256 bytevector->hex))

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

;; ---- inputs (the expectations below were read from these on 08f5c95) ----
(define hand-set
  '("*a*" "**a**" "_a_" "__a__" "***a***" "___a___"
    "**a *b* c**" "*a **b** c*" "__a _b_ c__" "_a __b__ c_" "***a* b**" "***a** b*"
    "* a*" "*a *" "** a**" "**a **" "_ a_" "_a _" "a * b * c" "* * *"
    "*a_ b*" "_a* b_" "*a _b* c_" "**a_ b**" "*_a_*" "_*a*_" "**a__" "__a**"
    "[*a*](u)" "[**a** b](u)" "[a *b*](u)" "*[a](u)*" "**[a](u) b**"
    "*[[x]]*" "**[[x]] y**" "[[*x*]]" "_[[x]]_" "[[x]] *y*"
    "a*b*c" "a**b**c" "a_b_c" "*a*b*c*" "*a**b*" "**a*" "*a**" "***a*" "*a***" "_a__" "__a_"
    "*a\nb*" "**a\nb**" "*a\n\nb*" "\\*a*" "*a\\*" "\\_a_" "`*a*`" "*`a`*" "*a `b* c`"
    "&amp;*a*" "*a&amp;*" "**" "*" "_" "__" "*a" "a*"))
(define small-alphabet "*_a \\`")
;; every text of length 1 to 5 over small-alphabet, in a fixed order
(define small-set
  (let ((k (string-length small-alphabet)))
    (let loop ((len 1) (out '()))
      (if (> len 5)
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
                                                  (cons (string-ref small-alphabet (remainder j k)) cs)))))
                                  out)))))))))
(define (parse s) (caught (md->blocks (string-append s "\n"))))
;; ---- end inputs ----

;; THE REFERENCES: find-delim and find-close as md.sc has them, searched bare
(define (bare-delim text from c k)
  (let ((n (string-length text)))
    (let loop ((i from))
      (cond
        ((>= (+ i k) (+ n 1)) #f)
        ((>= i n) #f)
        ((and (char=? (string-ref text i) c)
              (let same ((j i) (m 0))
                (if (and (< j n) (char=? (string-ref text j) c))
                    (same (+ j 1) (+ m 1))
                    (>= m k)))
              (> i from)
              (not (memv (string-ref text (- i 1)) '(#\space #\newline))))
         i)
        (else (loop (+ i 1)))))))
(define (bare-close text from close)
  (let ((n (string-length text)) (m (string-length close)))
    (let loop ((i from))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring text i (+ i m)) close) i)
            (else (loop (+ i 1)))))))

;; a fixed pseudo-random sequence, so the generated cases are the same every
;; run; every text's questions are drawn once, here, so each wrapper below is
;; asked the same questions in the same order
(define seed 20261217)
(define (rand n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))
(define (generate alphabet count)
  (let loop ((k 0) (out '()))
    (if (= k count)
        (reverse out)
        (loop (+ k 1)
              (let ((text (list->string (map (lambda (_) (string-ref alphabet (rand (string-length alphabet))))
                                             (iota (rand 41))))))
                (cons (cons text
                            (let ((n (string-length text)))
                              (list (iota (+ n 1))
                                    (reverse (iota (+ n 1)))
                                    (map (lambda (_) (rand (+ n 1))) (iota (* 3 (+ n 1)))))))
                      out))))))
(define delim-cases (generate "*_a \n" 300))
(define close-cases (generate "[]]a" 300))
(define delim-searches
  (list (cons "* 1" (lambda (text) (lambda (from) (bare-delim text from #\* 1))))
        (cons "* 2" (lambda (text) (lambda (from) (bare-delim text from #\* 2))))
        (cons "_ 1" (lambda (text) (lambda (from) (bare-delim text from #\_ 1))))
        (cons "_ 2" (lambda (text) (lambda (from) (bare-delim text from #\_ 2))))))
(define close-searches
  (list (cons "]" (lambda (text) (lambda (from) (bare-close text from "]"))))
        (cons "]]" (lambda (text) (lambda (from) (bare-close text from "]]"))))))
;; -> (asked differing first-difference) of WRAP against the bare SEARCHES
(define (compare wrap cases searches)
  (let ((asked 0) (differ 0) (first #f))
    (for-each
      (lambda (tc)
        (for-each
          (lambda (s)
            (for-each
              (lambda (kind questions)
                (let* ((bare ((cdr s) (car tc))) (w (wrap bare)))
                  (for-each
                    (lambda (from)
                      (let ((a (w from)) (b (bare from)))
                        (set! asked (+ asked 1))
                        (unless (eqv? a b)
                          (set! differ (+ differ 1))
                          (unless first (set! first (list (car tc) (car s) kind from a b))))))
                    questions)))
              '(increasing decreasing mixed) (cdr tc)))
          searches))
      cases)
    (list asked differ first)))

(define me1 (compare remembered-search delim-cases delim-searches))
(want "ME-1 the wrapper answers as the bare find-delim does, for * and _ with runs of one and two, over increasing, decreasing and mixed questions"
      (list (> (car me1) 10000) (cadr me1) (caddr me1))
      '(#t 0 #f))
;; reuses R for FROM = R too: right for an answer at or after FROM, wrong
;; for one after it
(define (reuse-at search)
  (let ((lo #f) (r #f))
    (lambda (from)
      (if (and lo (>= from lo) (or (not r) (<= from r)))
          r
          (let ((a (search from))) (set! lo from) (set! r a) a)))))
(want "ME-1c CONTROL: a wrapper reusing its answer for FROM = R differs from the bare find-delim on the same questions, and from the bare find-close on none"
      (let ((d (compare reuse-at delim-cases delim-searches))
            (c (compare reuse-at close-cases close-searches)))
        (list (> (cadr d) 0) (> (car c) 10000) (cadr c)))
      '(#t #t 0))

(want "ME-2 the emphasis shapes parse to the blocks they parsed to on 08f5c95"
      (map parse hand-set)
      '(((para (span 0 4) (em "a")))
        ((para (span 0 6) (strong "a")))
        ((para (span 0 4) (em "a")))
        ((para (span 0 6) (strong "a")))
        ((para (span 0 8) (strong "*a") "*"))
        ((para (span 0 8) (strong "_a") "_"))
        ((para (span 0 12) (strong "a " (em "b") " c")))
        ((para (span 0 12) (em "a *") "b" (em "* c")))
        ((para (span 0 12) (strong "a " (em "b") " c")))
        ((para (span 0 12) (em "a _") "b" (em "_ c")))
        ((para (span 0 10) (strong (em "a") " b")))
        ((para (span 0 10) (strong "*a") " b*"))
        ((list #f 1 (span 0 5) (item (span 0 5) (para (span 0 5) "a*"))))
        ((para (span 0 5) "*a *"))
        ((para (span 0 7) (em "* a") "*"))
        ((para (span 0 7) (em "*a *")))
        ((para (span 0 5) "_ a_"))
        ((para (span 0 5) "_a _"))
        ((para (span 0 10) "a * b * c"))
        ((hr (span 0 6)))
        ((para (span 0 7) (em "a_ b")))
        ((para (span 0 7) (em "a* b")))
        ((para (span 0 10) (em "a _b") " c_"))
        ((para (span 0 9) (strong "a_ b")))
        ((para (span 0 6) (em (em "a"))))
        ((para (span 0 6) (em (em "a"))))
        ((para (span 0 6) "**a__"))
        ((para (span 0 6) "__a**"))
        ((para (span 0 9) (link "u" (em "a"))))
        ((para (span 0 13) (link "u" (strong "a") " b")))
        ((para (span 0 11) (link "u" "a " (em "b"))))
        ((para (span 0 9) (em (link "u" "a"))))
        ((para (span 0 13) (strong (link "u" "a") " b")))
        ((para (span 0 8) (em (ref "[[x]]" "x" (span 1 6)))))
        ((para (span 0 12) (strong (ref "[[x]]" "x" (span 2 7)) " y")))
        ((para (span 0 8) (ref "[[*x*]]" "*x*" (span 0 7))))
        ((para (span 0 8) (em (ref "[[x]]" "x" (span 1 6)))))
        ((para (span 0 10) (ref "[[x]]" "x" (span 0 5)) " " (em "y")))
        ((para (span 0 6) "a" (em "b") "c"))
        ((para (span 0 8) "a" (strong "b") "c"))
        ((para (span 0 6) "a" (em "b") "c"))
        ((para (span 0 8) (em "a") "b" (em "c")))
        ((para (span 0 7) (em "a") (em "b")))
        ((para (span 0 5) (em "*a")))
        ((para (span 0 5) (em "a") "*"))
        ((para (span 0 6) (em "*") "a*"))
        ((para (span 0 6) (em "a") "**"))
        ((para (span 0 5) (em "a") "_"))
        ((para (span 0 5) (em "_a")))
        ((para (span 0 6) (em "a\nb")))
        ((para (span 0 8) (strong "a\nb")))
        ((para (span 0 3) "*a") (para (span 4 7) "b*"))
        ((para (span 0 5) "*a*"))
        ((para (span 0 5) (em "a\\")))
        ((para (span 0 5) "_a_"))
        ((para (span 0 6) (code "*a*")))
        ((para (span 0 6) (em (code "a"))))
        ((para (span 0 10) (em "a `b") " c`"))
        ((para (span 0 9) "&" (em "a")))
        ((para (span 0 9) (em "a&")))
        ((para (span 0 3) "**"))
        ((para (span 0 2) "*"))
        ((para (span 0 2) "_"))
        ((para (span 0 3) "__"))
        ((para (span 0 3) "*a"))
        ((para (span 0 3) "a*"))))

;; THE SECOND, KEPT FORM: one digest per chunk of 1000 texts in the generator's
;; order, read when a backtick run became maximal (the texts holding an
;; unclosed run of two or more backticks no longer parse as on 08f5c95).
;; When the whole digest differs, the row names the first chunk whose digest
;; differs, that chunk's first index, and its first text with that text's
;; parse; #f when every chunk agrees.
(define chunk-size 1000)
(define chunk-digests
  '("6bc352bd4a1b55375a202e34eea5cab6908a6759a0705d9bd0e539ed3e7bbe6c"
    "08ebea7940fa8a6ae547af8320aefde5c0507b32d4f60e58bc0a6ea9fda18bc9"
    "c981a336043282856c0392f47bb36a6c6006e1104eb7bb92e27ca198666463b8"
    "3ead726e26a342b6292d6918f8fb4888565e6bff0dd49bf3f7584acb543f7b4e"
    "ff34b24166a6d92b2f5e8fc3d6654a21c6e0d4413b4c61d4536253ecb916033f"
    "def471f5cacbb9f7d2188effd39123f1dc20dab771a8fd888a413ddbefe2312e"
    "0b54a562872c0febe7b6551729908dfc10ba82d99940c3ae49c0cd869c06ceb1"
    "11c1fd50b58604d78772503e41ca1eee0a32da82174b7966618b1e73a81a8c56"
    "7d21bf4e7633a7b7f98500c03736bdef2e0d135187b28688e1e11d7500213394"
    "53edc3d40a9fe01b44d616d0d91a7b29e24a2fe20e50beff02cf32c76e298590"))
(define (digest-of parses) (bytevector->hex (sha256 (string->utf8 (format "~s" parses)))))
(define (first-differing-chunk parses)
  (let loop ((k 0) (rest parses) (texts small-set) (kept chunk-digests))
    (cond ((null? rest) #f)
          (else
            (let* ((m (min chunk-size (length rest)))
                   (chunk (list-head rest m)))
              (if (and (pair? kept) (equal? (digest-of chunk) (car kept)))
                  (loop (+ k 1) (list-tail rest m) (list-tail texts m) (if (pair? kept) (cdr kept) '()))
                  (list 'chunk k 'first-index (* k chunk-size) 'text (car texts) 'parse (car chunk))))))))
(define small-parses (map parse small-set))
(want "ME-3 every text of up to five characters from \"*_a \\`\" parses as recorded when a backtick run became maximal (count and digest of the printed parses; on a difference, the first chunk that differs)"
      (let ((d (digest-of small-parses)))
        (list (length small-set) d
              (and (not (equal? d "01b88b36619521cd3ba6f973d692e28438897609f3377beb401e6b673cf7404c"))
                   (first-differing-chunk small-parses))))
      '(9330 "01b88b36619521cd3ba6f973d692e28438897609f3377beb401e6b673cf7404c" #f))
(want "ME-3c CONTROL: the kept chunk digests are the parses' own: 10 of them, and no chunk differs"
      (list (length chunk-digests) (first-differing-chunk small-parses))
      '(10 #f))

(define (rep n s) (apply string-append (make-list n s)))
(define (reads text)
  (let ((k 0)) (inline-parse text (lambda (i) (set! k (+ k 1)))) k))
;; "*a " asks `*` with a run of one from every opener, "**a " `*` with a run
;; of two, "_a " and "__a " the same for `_`
(define shapes
  (list (list "\"*a \" repeated" (lambda (n) (rep n "*a ")))
        (list "\"**a \" repeated" (lambda (n) (rep n "**a ")))
        (list "\"_a \" repeated" (lambda (n) (rep n "_a ")))
        (list "\"__a \" repeated" (lambda (n) (rep n "__a ")))))
(for-each
  (lambda (shape)
    (let* ((mk (cadr shape)) (c (map (lambda (n) (reads (mk n))) '(200 400 800))))
      (printf "ME-4 reading, ~a: reads at 200 400 800 ~s\n" (car shape) c)
      (want (format "ME-4 ~a: the reads at 400 within 2.5 times those at 200, and at 800 within 2.5 times those at 400" (car shape))
            (list (> (car c) 0) (<= (cadr c) (* 5/2 (car c))) (<= (caddr c) (* 5/2 (cadr c))))
            '(#t #t #t))))
  shapes)
(want "ME-4c CONTROL: for each shape at 200, inline-parse answers the paragraph md->blocks gives, and counts reads"
      (map (lambda (shape)
             (let ((t ((cadr shape) 200)))
               (list (equal? (inline-parse t) (cddr (car (md->blocks (string-append t "\n")))))
                     (> (reads t) 0))))
           shapes)
      '((#t #t) (#t #t) (#t #t) (#t #t)))

;; ---- a run of at least K counts to K ----------------------------------------
;; inline-parse's answers on 4b1d1da, the whole-run count's tree
(define (inline-or-raised t)
  (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e)) (condition-message e) e))))
    (inline-parse t)))
(define long-run-literals
  '(("a*" ("a*"))
    ("a_" ("a_"))
    ("a**" ("a**"))
    ("a__" ("a__"))
    ("a*_" ("a*_"))
    ("a***" ("a" (em "*")))
    ("a___" ("a" (em "_")))
    ("a*_*" ("a" (em "_")))
    ("a**_" ("a**_"))
    ("a****" ("a" (em "*") "*"))
    ("a____" ("a" (em "_") "_"))
    ("a*_*_" ("a" (em "_") "_"))
    ("a**__" ("a**__"))
    ("a*****" ("a" (strong "*")))
    ("a_____" ("a" (strong "_")))
    ("a*_*_*" ("a" (em "_") "_*"))
    ("a***__" ("a" (em "*") "__"))
    ("a******" ("a" (strong "*") "*"))
    ("a______" ("a" (strong "_") "_"))
    ("a*_*_*_" ("a" (em "_") (em "*")))
    ("a***___" ("a" (em "*") (em "_")))
    ("a*******" ("a" (strong "*") "**"))
    ("a_______" ("a" (strong "_") "__"))
    ("a*_*_*_*" ("a" (em "_") (em "*") "*"))
    ("a****___" ("a" (em "*") "*" (em "_")))
    ("a********" ("a" (strong "*") (em "*")))
    ("a________" ("a" (strong "_") (em "_")))
    ("a*_*_*_*_" ("a" (em "_") (em "*") "*_"))
    ("a****____" ("a" (em "*") "*" (em "_") "_"))
    ("a*********" ("a" (strong "*") (em "*") "*"))
    ("a_________" ("a" (strong "_") (em "_") "_"))
    ("a*_*_*_*_*" ("a" (em "_") (em "*") (em "_")))
    ("a*****____" ("a" (strong "*") (em "_") "_"))
    ("a**********" ("a" (strong "*") (strong "*")))
    ("a__________" ("a" (strong "_") (strong "_")))
    ("a*_*_*_*_*_" ("a" (em "_") (em "*") (em "_") "_"))
    ("a*****_____" ("a" (strong "*") (strong "_")))
    ("a***********" ("a" (strong "*") (strong "*") "*"))
    ("a___________" ("a" (strong "_") (strong "_") "_"))
    ("a*_*_*_*_*_*" ("a" (em "_") (em "*") (em "_") "_*"))
    ("a******_____" ("a" (strong "*") "*" (strong "_")))
    ("a************" ("a" (strong "*") (strong "*") "**"))
    ("a____________" ("a" (strong "_") (strong "_") "__"))
    ("a*_*_*_*_*_*_" ("a" (em "_") (em "*") (em "_") (em "*")))
    ("a******______" ("a" (strong "*") "*" (strong "_") "_"))
    ("*a" ("*a"))
    ("_a" ("_a"))
    ("**a" ("**a"))
    ("__a" ("__a"))
    ("*_a" ("*_a"))
    ("***a" ((em "*") "a"))
    ("___a" ((em "_") "a"))
    ("*_*a" ((em "_") "a"))
    ("**_a" ("**_a"))
    ("****a" ((em "*") "*a"))
    ("____a" ((em "_") "_a"))
    ("*_*_a" ((em "_") "_a"))
    ("**__a" ("**__a"))
    ("*****a" ((strong "*") "a"))
    ("_____a" ((strong "_") "a"))
    ("*_*_*a" ((em "_") "_*a"))
    ("***__a" ((em "*") "__a"))
    ("******a" ((strong "*") "*a"))
    ("______a" ((strong "_") "_a"))
    ("*_*_*_a" ((em "_") (em "*") "a"))
    ("***___a" ((em "*") (em "_") "a"))
    ("*******a" ((strong "*") "**a"))
    ("_______a" ((strong "_") "__a"))
    ("*_*_*_*a" ((em "_") (em "*") "*a"))
    ("****___a" ((em "*") "*" (em "_") "a"))
    ("********a" ((strong "*") (em "*") "a"))
    ("________a" ((strong "_") (em "_") "a"))
    ("*_*_*_*_a" ((em "_") (em "*") "*_a"))
    ("****____a" ((em "*") "*" (em "_") "_a"))
    ("*********a" ((strong "*") (em "*") "*a"))
    ("_________a" ((strong "_") (em "_") "_a"))
    ("*_*_*_*_*a" ((em "_") (em "*") (em "_") "a"))
    ("*****____a" ((strong "*") (em "_") "_a"))
    ("**********a" ((strong "*") (strong "*") "a"))
    ("__________a" ((strong "_") (strong "_") "a"))
    ("*_*_*_*_*_a" ((em "_") (em "*") (em "_") "_a"))
    ("*****_____a" ((strong "*") (strong "_") "a"))
    ("***********a" ((strong "*") (strong "*") "*a"))
    ("___________a" ((strong "_") (strong "_") "_a"))
    ("*_*_*_*_*_*a" ((em "_") (em "*") (em "_") "_*a"))
    ("******_____a" ((strong "*") "*" (strong "_") "a"))
    ("************a" ((strong "*") (strong "*") "**a"))
    ("____________a" ((strong "_") (strong "_") "__a"))
    ("*_*_*_*_*_*_a" ((em "_") (em "*") (em "_") (em "*") "a"))
    ("******______a" ((strong "*") "*" (strong "_") "_a"))))
(want "ME-5 a letter then 1 to 12 of `*`, of `_`, alternating and halved, and each run then a letter: inline-parse answers as on 4b1d1da"
      (filter (lambda (e) (not (equal? (inline-or-raised (car e)) (cadr e)))) long-run-literals)
      '())
(define (texts-over alphabet longest)
  (let ((k (string-length alphabet)))
    (let loop ((len 1) (out '()))
      (if (> len longest)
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
(define seven-set (texts-over "*_a \n" 7))
(define seven-parses (map inline-or-raised seven-set))
(define seven-chunk 10000)
(define seven-kept '(97655 "41b1bb071f70445931c79dd8a4ff71837e8074eb7df8d7fac65f733270435a1f" ("d764fe226444bf3f17ec33e2f80ed5d9e9bafe3f7c6961ce6904c852314a6cbf" "5f26ab726a227e46c8719203ecb922a818a65070c727a3138d4b628216dd6b58" "e50ce1fe43dd902edc518478eef62f70115cd712073088ce67d4ea1fdb8c305d" "a252f4ae3eccbef20edbccb14656419575e73d345d5063d4e4485bfad15c9205" "b0103eaadf30457cbf68d541772e5061911d4d2df5e3524f9f5780de019d7628" "e14672051dce634d8643694c581b0611f109d8740030ac469f8dfafd4ba7e13f" "f3f11e15b70fe1ddd9f6bd24ff6feea21e803863e1f9e565e726a1ec1462e5ef" "7822fbfc3f5087aa6ec1419d5ab3d3412e182fb48d756f454bf18c6319ff11ba" "d661e6036dfff1e065a0baf81e43e20c4c868984b2dc2e0efa15b07bd6824186" "f100e2dbf02c0402fe9f72fc94d27ebc01140faf1c872ee3f5817f01be2b3c8a")))
(define (seven-first-differing)
  (let loop ((k 0) (rest seven-parses) (texts seven-set) (kept (caddr seven-kept)))
    (if (null? rest)
        #f
        (let* ((m (min seven-chunk (length rest)))
               (chunk (list-head rest m)))
          (if (and (pair? kept) (equal? (digest-of chunk) (car kept)))
              (loop (+ k 1) (list-tail rest m) (list-tail texts m) (cdr kept))
              (list 'chunk k 'first-index (* k seven-chunk) 'text (car texts) 'parse (car chunk)))))))
(want "ME-6 every text of up to seven characters from \"*_a \" and a line end parses through inline-parse as on 4b1d1da (count and digest of the printed parses; on a difference, the first chunk that differs)"
      (let ((d (digest-of seven-parses)))
        (list (length seven-set) d (and (not (equal? d (cadr seven-kept))) (seven-first-differing))))
      (list (car seven-kept) (cadr seven-kept) #f))
(want "ME-6c CONTROL: the kept chunk digests are the parses' own: 10 of them, and no chunk differs"
      (list (length (caddr seven-kept)) (seven-first-differing))
      '(10 #f))
(define long-runs
  (list (list "\"a\" then N *" (lambda (n) (string-append "a" (rep n "*"))))
        (list "\"a\" then N _" (lambda (n) (string-append "a" (rep n "_"))))
        (list "N * then \"a\"" (lambda (n) (string-append (rep n "*") "a")))
        (list "N _ then \"a\"" (lambda (n) (string-append (rep n "_") "a")))))
(for-each
  (lambda (shape)
    (let ((c (map (lambda (n) (reads ((cadr shape) n))) '(200 400 800))))
      (printf "ME-7 reading, ~a: reads at 200 400 800 ~s\n" (car shape) c)
      (want (format "ME-7 ~a: the reads at 400 within 2.5 times those at 200, and at 800 within 2.5 times those at 400" (car shape))
            (list (> (car c) 0) (<= (cadr c) (* 5/2 (car c))) (<= (caddr c) (* 5/2 (cadr c))))
            '(#t #t #t))))
  long-runs)

(printf "\n~a failures\nrows: ~a\nmd-emphasis complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
