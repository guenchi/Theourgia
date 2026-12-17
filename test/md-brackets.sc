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

;; AN OPENING BRACKET'S CLOSE IS NOT SEARCHED FOR AGAIN FROM EACH OPENER
;; (md.sc remembered-search). parse-inline asks, for each `[[`, where the
;; next "]]" is, and link-at, for each `[`, where the next "]" is: the same
;; forward search from the next position. Asked bare, N openers with no
;; close each searched to the end of the paragraph, so the reads grew as
;; N squared. Each search now goes through a wrapper that keeps its last
;; question and answer.
;;
;;   MB-1  the wrapper answers as the bare search does, for "]" and "]]",
;;         over generated texts and increasing, decreasing and mixed
;;         questions; the bare search is a copy of find-close as it is
;;   MB-1c CONTROL: a wrapper that reuses its answer one position too far
;;         differs from the bare search on the same questions
;;   MB-2  the parse is unchanged: a set of bracket shapes parses to the
;;         blocks it parsed to before the wrapper (literals, read on 08f5c95)
;;   MB-3  the same over every text of up to five characters from
;;         "[]()`\a ", by a digest of the printed parses (re-read when a
;;         backtick run became maximal); on a difference it names the first
;;         chunk of 1000 that differs
;;   MB-3c CONTROL: the kept chunk digests agree with this tree's parses
;;   MB-4  the cost by count (inline-parse's VISIT, find-close's reads): for
;;         N `[` contiguous or as "[a ", with no `]` or one, the reads at
;;         400 within 2.5 times the reads at 200, and at 800 within 2.5
;;         times the reads at 400
;;   MB-4c CONTROL: the counted entry parses as md->blocks does and counts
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
  '("[a [b] c](u)" "[a [b](u) c]" "[[a [b]] c]" "[a\\](u)" "\\[a](u)" "[a\\]b](u)"
    "[a `]` b](u)" "`[a](u)`" "[a](u `x`)" "`[`a](u)" "[a ` b](u) `"
    "[[x]]" "[[x]" "[[x" "[x]]" "]]x[[" "[[a]] [b](c) [[d" "[[[a]]]" "[[a [[b]] c]]"
    "[[a]]]]" "[[x|y]]" "[[ ]]" "[[a]](u)" "[]()" "[](u)" "[a](u)[b](v)" "[a][b](u)"
    "a ] b [ c" "[x](a) [y" "[y [x](a)" "[a [b [c](u)" "[a] b] c](u)"
    "**[a](u)**" "*[a]*(u)" "[a *b](u)* c" "[a\n b](u)" "[[a\nb]]" "[a\n\n](u)"))
(define small-alphabet "[]()`\\a ")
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

;; THE REFERENCE: find-close as md.sc has it, searched bare
(define (bare-close text from close)
  (let ((n (string-length text)) (m (string-length close)))
    (let loop ((i from))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring text i (+ i m)) close) i)
            (else (loop (+ i 1)))))))

;; a fixed pseudo-random sequence, so the generated cases are the same every run
(define seed 20261216)
(define (rand n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))
(define texts
  (let loop ((k 0) (out '()))
    (if (= k 300)
        (reverse out)
        (loop (+ k 1)
              (cons (list->string (map (lambda (_) (string-ref "[]]a" (rand 4))) (iota (rand 41)))) out)))))
(define (questions kind n)
  (case kind
    ((increasing) (iota (+ n 1)))
    ((decreasing) (reverse (iota (+ n 1))))
    (else (map (lambda (_) (rand (+ n 1))) (iota (* 3 (+ n 1)))))))
;; -> (asked differing first-difference) of WRAP against the bare search
(define (compare wrap)
  (let ((asked 0) (differ 0) (first #f))
    (for-each
      (lambda (text)
        (for-each
          (lambda (close)
            (for-each
              (lambda (kind)
                (let ((w (wrap (lambda (from) (bare-close text from close)))))
                  (for-each
                    (lambda (from)
                      (let ((a (w from)) (b (bare-close text from close)))
                        (set! asked (+ asked 1))
                        (unless (eqv? a b)
                          (set! differ (+ differ 1))
                          (unless first (set! first (list text close kind from a b))))))
                    (questions kind (string-length text)))))
              '(increasing decreasing mixed)))
          '("]" "]]")))
      texts)
    (list asked differ first)))

(define mb1 (compare remembered-search))
(want "MB-1 the wrapper answers as the bare search does, for \"]\" and \"]]\", over increasing, decreasing and mixed questions"
      (list (> (car mb1) 10000) (cadr mb1) (caddr mb1))
      '(#t 0 #f))
;; reuses R up to FROM = R + 1, one position past what the property allows:
;; R is not at or after R + 1
(define (reuse-past search)
  (let ((lo #f) (r #f))
    (lambda (from)
      (if (and lo (>= from lo) (or (not r) (<= from (+ r 1))))
          r
          (let ((a (search from))) (set! lo from) (set! r a) a)))))
(want "MB-1c CONTROL: a wrapper reusing its answer for FROM = R + 1 differs from the bare search on the same questions"
      (> (cadr (compare reuse-past)) 0)
      #t)

(want "MB-2 the bracket shapes parse to the blocks they parsed to on 08f5c95"
      (map parse hand-set)
      '(((para (span 0 13) "[a [b] c](u)"))
        ((para (span 0 13) (link "u" "a [b") " c]"))
        ((para (span 0 12) (ref "[[a [b]]" "a [b" (span 0 8)) " c]"))
        ((para (span 0 8) (link "u" "a\\")))
        ((para (span 0 8) "[a](u)"))
        ((para (span 0 10) "[a]b](u)"))
        ((para (span 0 13) "[a " (code "]") " b](u)"))
        ((para (span 0 9) (code "[a](u)")))
        ((para (span 0 11) "[a](u " (code "x") ")"))
        ((para (span 0 9) (code "[") "a](u)"))
        ((para (span 0 13) (link "u" "a ` b") " `"))
        ((para (span 0 6) (ref "[[x]]" "x" (span 0 5))))
        ((para (span 0 5) "[[x]"))
        ((para (span 0 4) "[[x"))
        ((para (span 0 5) "[x]]"))
        ((para (span 0 6) "]]x[["))
        ((para (span 0 17) (ref "[[a]]" "a" (span 0 5)) " " (link "c" "b") " [[d"))
        ((para (span 0 8) (ref "[[[a]]" "[a" (span 0 6)) "]"))
        ((para (span 0 14) (ref "[[a [[b]]" "a [[b" (span 0 9)) " c]]"))
        ((para (span 0 8) (ref "[[a]]" "a" (span 0 5)) "]]"))
        ((para (span 0 8) (ref "[[x|y]]" "x" (span 0 7))))
        ((para (span 0 6) (ref "[[ ]]" "" (span 0 5))))
        ((para (span 0 9) (ref "[[a]]" "a" (span 0 5)) "(u)"))
        ((para (span 0 5) (link "")))
        ((para (span 0 6) (link "u")))
        ((para (span 0 13) (link "u" "a") (link "v" "b")))
        ((para (span 0 10) "[a]" (link "u" "b")))
        ((para (span 0 10) "a ] b [ c"))
        ((para (span 0 10) (link "a" "x") " [y"))
        ((para (span 0 10) (link "a" "y [x")))
        ((para (span 0 13) (link "u" "a [b [c")))
        ((para (span 0 13) "[a] b] c](u)"))
        ((para (span 0 11) (strong (link "u" "a"))))
        ((para (span 0 9) (em "[a]") "(u)"))
        ((para (span 0 13) (link "u" "a *b") "* c"))
        ((para (span 0 10) (link "u" "a\n b")))
        ((para (span 0 8) (ref "[[a\nb]]" "a\nb" (span 0 7))))
        ((para (span 0 3) "[a") (para (span 4 9) "](u)"))))

;; THE SECOND, KEPT FORM: one digest per chunk of 1000 texts in the generator's
;; order, read when a backtick run became maximal (the texts holding an
;; unclosed run of two or more backticks no longer parse as on 08f5c95).
;; When the whole digest differs, the row names the first chunk whose digest
;; differs, that chunk's first index, and that text with its parse; #f when
;; every chunk agrees.
(define chunk-size 1000)
(define chunk-digests
  '("05f1602b23b9e21ff1552812a01dd2bf1400e35f2cfc2c90945a2deb24d997d1"
    "27c2c56007fe6cd85ba5f36a5b4f099709e4571c09107317afc0f047d26c842c"
    "afff52a59c7c1e70418fec8ea74763e6134c5e8fb2d489a87fd561bec34305b8"
    "95181e0b6b5d3477534f552dee9a14b9abc4fc572cc01dd1a81a76f35ff12d89"
    "fe5620a28c0e0dc1ef0dac459cc962674e4f34a4283ab0dc4c1bb6365fae4bb1"
    "bd98f445ef49ed2ad5eb3777f5ff086df2ba2017c6b8b9835edc1b726207ee1d"
    "1baec85c0912edd349f46335bfe885358d0df5a78771daeb639895000cc60daa"
    "a5cfaefd513df7d2fb87f01ab4edd26ec8660a1c6cfe14076c169434a22453f0"
    "9f86a6d46eb7a7c02d3dbfe19fa08f772713e2ac8fa4b2d7ef6329121e0c1cc6"
    "917415d807a131ada195f3c8f8fc9eab523203806f875da18019886854e91eb0"
    "39583f8605826bbd03ca4b9f2484aa5a1cce05d2b10531fe230a5ee0db20fd0f"
    "7e8e6b094adb38b2461241c4895b5810b2ea39720028e490cada4f6286948f9a"
    "f9e3e87d77101d4a5441fe50596e4f6eaf4c61ed10bb17b082ed58c72f241321"
    "156d2ad088501b30364694b683bf47954612559db9cf1df601e1ebc74b7c27c0"
    "cce9ae9ac79cfb74454ef353b195aa18810f689028e9adb1b63b49a73ee96050"
    "1864be1029f20500ce6efff04c83b9f9edeb7424058620989eca04b2a05cda42"
    "a4b7a5c96fe15cee6d7116d6c81ed09dea56cfad4e6409f8e23f06d0b64bd3af"
    "fa1e5998b6d1896a9344262a43a272d5489030504a596e26540313420de7c4bc"
    "a116e8a434bbede852d68c90322a268dee9d1ec252621c1cffc6f5956024561e"
    "3ff498ba8545a4fc3614d0ff3e30137e3d1d0492a1f050faa98d8b33d2181917"
    "90bdd68d3ccb02ce5be542049cd76c4dcb95013db6eac87fe5eb93238b7515b4"
    "34592a3cd899a301af8d6abca8c9a7ad02efe5dd251c160c1556aacfa3459045"
    "e8aac058c298273a640ba1f2d901a5455350ac55383955548f3be97011850704"
    "8e7fc7c7787466097f944a493c611ed53e9d5902ba0b2145e2915f7a42d84d1e"
    "074c203823e184d5a6652bcb41a34e150e4a87d5fa682412a14e8a4219e6a3b1"
    "a877ecf65d1ae819156e43ca48e568b68a4726f37d6f7d22f872a0e54b473aad"
    "cf5f9cfe9ac4e88be596d5845d115265f47b95684c7b2bb060fcdc73aebd5cf0"
    "aa7f363191f1d52564d79979860ce9ee3812b401c40deabe435911e5c011b6b9"
    "24c611c77be0ebb932b0162899e57bedd08d7fc3055a2665dfa32679bfdcebca"
    "520e47d58c55d8a07f251ed68d1a0b322620330f86bc08fb724bfe6f80c2a43a"
    "1bdf83f3a31383586dcc52d9f6f0dec13e8a145b49c89d8fee25e8b8f5d8f3d6"
    "fffdea53bf2aa4fcf65bab457beb7542a6f12745d7daec734ddc6ede776c9b73"
    "795c1d7de0145461a9dca2b3b4edd28d71d001b969d9eb2a1f6de8a5f1b101c8"
    "5773c0ae35d5ea62dd3c4faa1c4e20c04d5866d45a7ce8f7ee931bafa65051c7"
    "2f914e68c0eef99d998b8c33fba87b7789290a02e783baf9bedcf3e9693b6dd5"
    "2ca6841e98aa3275dc977a31b53e5166156e39fe540716db337ca42b9415f440"
    "e3bc4c2c9d1dc64f6a1eace301fd39bfdcff5956dd9313fd2ac9706188aef580"
    "a3c36272e0ebb84e23fff36664c0880e27d7183c0e00533a78d63915fe302a62"))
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
(want "MB-3 every text of up to five characters from \"[]()`\\a \" parses as recorded when a backtick run became maximal (count and digest of the printed parses; on a difference, the first chunk that differs)"
      (let ((d (digest-of small-parses)))
        (list (length small-set) d
              (and (not (equal? d "28a1e6cd50d9cb26fb8dea28ace57cb0e02f9e6f42854f9dd962b2ad1e71815f"))
                   (first-differing-chunk small-parses))))
      '(37448 "28a1e6cd50d9cb26fb8dea28ace57cb0e02f9e6f42854f9dd962b2ad1e71815f" #f))
(want "MB-3c CONTROL: the kept chunk digests are the parses' own: 38 of them, and no chunk differs"
      (list (length chunk-digests) (first-differing-chunk small-parses))
      '(38 #f))

(define (rep n s) (apply string-append (make-list n s)))
(define (reads text)
  (let ((k 0)) (inline-parse text (lambda (i) (set! k (+ k 1)))) k))
(define shapes
  (list (list "contiguous, no ]" (lambda (n) (rep n "[")))
        (list "contiguous, then one ]" (lambda (n) (string-append (rep n "[") "]")))
        (list "\"[a \" repeated, no ]" (lambda (n) (rep n "[a ")))
        (list "\"[a \" repeated, then one ]" (lambda (n) (string-append (rep n "[a ") "]")))))
(for-each
  (lambda (shape)
    (let* ((mk (cadr shape)) (c (map (lambda (n) (reads (mk n))) '(200 400 800))))
      (printf "MB-4 reading, ~a: reads at 200 400 800 ~s\n" (car shape) c)
      (want (format "MB-4 ~a: the reads at 400 within 2.5 times those at 200, and at 800 within 2.5 times those at 400" (car shape))
            (list (> (car c) 0) (<= (cadr c) (* 5/2 (car c))) (<= (caddr c) (* 5/2 (cadr c))))
            '(#t #t #t))))
  shapes)
(want "MB-4c CONTROL: for each shape at 200, inline-parse answers the paragraph md->blocks gives, and counts reads"
      (map (lambda (shape)
             (let ((t ((cadr shape) 200)))
               (list (equal? (inline-parse t) (cddr (car (md->blocks (string-append t "\n")))))
                     (> (reads t) 0))))
           shapes)
      '((#t #t) (#t #t) (#t #t) (#t #t)))

(printf "\n~a failures\nrows: ~a\nmd-brackets complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
