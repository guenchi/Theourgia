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

;; WHO HOLDS A PATH, AND A BLOCK'S LINKS, BY INDEX (F437 D6-1, D6-2, D6-3).
;;
;;   PH-1  the structure's holder table answers what a walk over every block
;;         answers, for every path a block names, after each kind of change:
;;         a path set, changed, contested by two writers, made absent; a block
;;         deleted and written after; a datum library beside a text file of
;;         one path; a snapshot's rows restored; a clone changed
;;   PH-14 a literal path equal to a contested block's rendering, and a literal
;;         #f path beside an absent one: only the literal's block holds
;;   PH-15 the same two under the switch (path-holders, structure-per-record):
;;         the witness does not fire
;;   PH-2  asked with #f for kind, mode or path, the question refuses
;;   PH-3  duplicated paths are the table's keys of the two judged kinds with
;;         two or more holders, sorted by path and then kind
;;   PH-4  the work counter's `examined` for the holder listing
;;         (state-path-holders) grows with the holders it lists: one path held
;;         by N blocks and by 2N, asked the same number of times on both; and,
;;         exactly, the keys plus every holder on PH-3's store
;;   PH-5  the same for the duplicated paths (state-duplicated-paths): the
;;         keys plus the holders of the sets it lists, not of a set it only
;;         sizes
;;   LI-1  a block's edges, the blocks that point at it, and a link's events,
;;         read by id, equal what the whole link list gives, after links,
;;         unlinks, a snapshot's rows and a clone
;;
;; The walk and the whole list are written here, not taken from the library,
;; so the rows judge the library against a second reading.
(import (chezscheme) (theourgia reduce))
;; state-field-contested? is the library's own answer to "several candidates":
;; a single value shaped (conflict ...) is a value, not a contest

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

;; ---- applying records ------------------------------------------------------
(define seqs (make-hashtable string-hash string=?))
(define (ap! r w payload . deps)
  (let ((seq (+ 1 (hashtable-ref seqs w 0))))
    (hashtable-set! seqs w seq)
    (reduce-apply! r w seq (if (pair? deps) (car deps) '()) payload)
    (block-id w seq)))
(define (file! r w path . kind-mode)
  (let ((kind (if (pair? kind-mode) (car kind-mode) 'file))
        (mode (if (pair? kind-mode) (cadr kind-mode) 'text)))
    (ap! r w (list 'put (list (cons 'kind kind) (cons 'mode mode) (cons 'path path)
                              '(parent . root) (cons 'ord (hashtable-ref seqs w 0)))))))

;; ---- the walk: every block read, a holder alive with the three fields equal,
;; each present and a single value (a contested field's rendering is not a
;; value, an absent field is not #f: PH-14)
(define (walk-holders r kind mode rel)
  (list-sort string<?
    (filter (lambda (id)
              (let ((b (state-read r id)))
                (and b (not (cdr (assq 'deleted b)))
                     (let ((fs (cdr (assq 'fields b))))
                       (define (plain k)
                         (let ((p (assq k fs)))
                           (and p (not (state-field-contested? r id k (cdr p))) (list (cdr p)))))
                       (and (equal? (plain 'kind) (list kind)) (equal? (plain 'mode) (list mode))
                            (equal? (plain 'path) (list rel)))))))
            (state-block-ids-all r))))
;; every block id, deleted ones too: the ids state->rows names
(define (state-block-ids-all r)
  (let loop ((rows (state->rows r)) (out '()))
    (cond ((null? rows) (reverse out))
          ((and (pair? (car rows)) (eq? 'block (car (car rows))) (pair? (cdr (car rows))) (string? (cadr (car rows))))
           (loop (cdr rows) (cons (cadr (car rows)) out)))
          (else (loop (cdr rows) out)))))
;; -> for every key some block names (each field a plain value, none #f: the
;; question refuses #f, PH-2), the walk's holders, and the library's answer to
;; the same question
(define (holders-by-both r)
  (let ((keys '()))
    (for-each (lambda (id)
                (let* ((b (state-read r id))
                       (fs (cdr (assq 'fields b)))
                       (plain (lambda (k) (let ((p (assq k fs)))
                                            (and p (not (state-field-contested? r id k (cdr p))) (list (cdr p))))))
                       (kind (plain 'kind)) (mode (plain 'mode)) (path (plain 'path)))
                  (when (and kind mode path (car kind) (car mode) (car path))
                    (let ((key (list (car kind) (car mode) (car path))))
                      (unless (member key keys) (set! keys (cons key keys)))))))
              (state-block-ids-all r))
    (map (lambda (key)
           (list key (walk-holders r (car key) (cadr key) (caddr key))
                 (state-path-claimants r (car key) (cadr key) (caddr key))))
         (reverse keys))))
;; -> #t when the library answers every key as the walk does; else the keys
;; that differ, each with both answers
(define (table-agrees? r)
  (let ((differ (filter (lambda (row) (not (equal? (cadr row) (caddr row)))) (holders-by-both r))))
    (or (null? differ) differ)))

(printf "== PH-1: the holder table against the walk ==\n")
(define r (reduce-empty))
(define x1 (file! r "a" "x.py"))
(define x2 (file! r "a" "x.py"))
(want "PH-1 two text files at one path: both hold it, the table as the walk"
      (list (state-path-claimants r 'file 'text "x.py") (table-agrees? r))
      (list (list-sort string<? (list x1 x2)) #t))
(ap! r "a" (list 'set x1 'path "y.py"))
(want "PH-1 a path changed: the block leaves the old path and holds the new one"
      (list (state-path-claimants r 'file 'text "x.py") (state-path-claimants r 'file 'text "y.py") (table-agrees? r))
      (list (list x2) (list x1) #t))
(ap! r "b" (list 'set x2 'path "z.py"))
(want "PH-1 a path contested by two writers that did not see each other: the block holds neither, as the walk says"
      (list (state-path-claimants r 'file 'text "x.py") (state-path-claimants r 'file 'text "z.py") (table-agrees? r))
      (list '() '() #t))
(ap! r "a" (list 'set x1 'path))
(want "PH-1 a path made absent: the block holds nothing"
      (list (state-path-claimants r 'file 'text "y.py") (table-agrees? r))
      (list '() #t))
(define x3 (file! r "a" "w.py"))
(ap! r "a" (list 'del x3))
(define held-after-delete (state-path-claimants r 'file 'text "w.py"))
(ap! r "a" (list 'set x3 'path "v.py"))
(want "PH-1 a block deleted holds nothing, and a write to it after does not put it back"
      (list held-after-delete (state-path-claimants r 'file 'text "v.py") (table-agrees? r))
      (list '() '() #t))
(define l1 (file! r "a" "p.sc" 'library 'datum))
(define t1 (file! r "a" "p.sc"))
(want "PH-1 a datum library and a text file of one path are two questions"
      (list (state-path-claimants r 'library 'datum "p.sc") (state-path-claimants r 'file 'text "p.sc") (table-agrees? r))
      (list (list l1) (list t1) #t))
(define restored (rows->state (state->rows r)))
(want "PH-1 a snapshot's rows restored: the same holders, the table as the walk"
      (list (equal? (holders-by-both restored) (holders-by-both r)) (table-agrees? restored))
      '(#t #t))
(define clone (reduce-clone r))
(define before (holders-by-both r))
;; writer a, whose own put of t1 the set sees: a path set by a writer that had
;; not seen the block's put would be contested, and held by nobody
(ap! clone "a" (list 'set t1 'path "q.sc"))
(want "PH-1 a clone changed: the clone's table moves, the original's does not"
      (list (equal? before (holders-by-both r)) (state-path-claimants clone 'file 'text "q.sc")
            (state-path-claimants r 'file 'text "q.sc") (table-agrees? clone))
      (list #t (list t1) '() #t))

;; the stopgap read's cases: kind and mode changed, a key emptied and filled
;; again, and a single value shaped like a contest. Written by writer k: the
;; clone row above took writer a's next sequence number in the clone, so a
;; record of a's here would wait in the original for the one it never saw
(define k1 (file! r "k" "k.py"))
(ap! r "k" (list 'set k1 'kind 'library))
(define after-kind (list (state-path-claimants r 'file 'text "k.py") (state-path-claimants r 'library 'text "k.py")))
(ap! r "k" (list 'set k1 'mode 'datum))
(want "PH-1 kind and then mode changed: the block moves from key to key, as the walk says"
      (list after-kind (state-path-claimants r 'library 'datum "k.py") (table-agrees? r))
      (list (list '() (list k1)) (list k1) #t))
(ap! r "k" (list 'set k1 'path "e.py"))
(define emptied (state-path-claimants r 'library 'datum "k.py"))
(ap! r "k" (list 'set k1 'path "k.py"))
(want "PH-1 a key emptied and filled again: no holder while empty, the block again after"
      (list emptied (state-path-claimants r 'library 'datum "k.py") (table-agrees? r))
      (list '() (list k1) #t))
(define c1 (file! r "k" '(conflict ("x"))))
(want "PH-1 a single path value shaped like a contest is a value: the block holds it, as the walk says"
      (list (state-path-claimants r 'file 'text '(conflict ("x"))) (table-agrees? r))
      (list (list c1) #t))

;; ---- PH-14, PH-15: the two collisions (codex round (f)) -----------------------
;; (a) a block whose path two writers contested renders as a (conflict ...)
;; datum, and another block's literal path is that very datum: the second
;; holds it, the first does not; (b) a literal #f path beside an absent one:
;; the literal holds the key, the absent does not.
(define (collisions!)
  (let* ((r (reduce-empty))
         (c (file! r "ca" "x.py")))
    (ap! r "ca" (list 'set c 'path "y.py"))
    (ap! r "cb" (list 'set c 'path "z.py"))
    (let* ((v (cdr (assq 'path (cdr (assq 'fields (state-read r c))))))
           (l (file! r "ck" v))
           (a (ap! r "ck" (list 'put (list '(kind . file) '(mode . text) '(parent . root) (cons 'ord 99)))))
           (f (ap! r "ck" (list 'put (list '(kind . file) '(mode . text) '(path . #f) '(parent . root) (cons 'ord 100))))))
      (list r c v l a f))))
(define col (collisions!))
(define col-r (car col))
(want "PH-14 (a) a literal path equal to a contested block's rendering: only the literal's block holds it; (b) a literal #f path beside an absent one: only the literal's block holds the key; the table as the walk"
      (let ((v (caddr col)))
        (list (and (pair? v) (eq? (car v) 'conflict))
              (state-path-claimants col-r 'file 'text v)
              (walk-holders col-r 'file 'text v)
              (walk-holders col-r 'file 'text #f)
              (table-agrees? col-r)))
      (list #t (list (cadddr col)) (list (cadddr col)) (list (list-ref col 5)) #t))
;; THE WITNESS ITSELF, under the switch in a child (degeneracy-check is
;; decided when the library is expanded): the same two collisions, every
;; record followed by the whole-table comparison (structure-per-record) and
;; the question asked (path-holders); a false firing raises.
(define ph15-program
  (string-append
    "(import (chezscheme) (theourgia reduce))\n"
    "(define seqs (make-hashtable string-hash string=?))\n"
    "(define (ap! r w payload) (let ((seq (+ 1 (hashtable-ref seqs w 0)))) (hashtable-set! seqs w seq) (reduce-apply! r w seq '() payload) (block-id w seq)))\n"
    "(define (put! r w fields) (ap! r w (list 'put (append fields (list '(parent . root) (cons 'ord (hashtable-ref seqs w 0)))))))\n"
    "(define r (reduce-empty))\n"
    "(define c (put! r \"ca\" '((kind . file) (mode . text) (path . \"x.py\"))))\n"
    "(ap! r \"ca\" (list 'set c 'path \"y.py\"))\n"
    "(ap! r \"cb\" (list 'set c 'path \"z.py\"))\n"
    "(define v (cdr (assq 'path (cdr (assq 'fields (state-read r c))))))\n"
    "(define l (put! r \"ck\" (list '(kind . file) '(mode . text) (cons 'path v))))\n"
    "(put! r \"ck\" '((kind . file) (mode . text)))\n"
    "(put! r \"ck\" '((kind . file) (mode . text) (path . #f)))\n"
    "(write (list (state-path-claimants r 'file 'text v) l))\n"))
(define ph15-dir
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (string-append (if (and (string? v) (> (string-length v) 0)) v "/tmp/theourgia-test")
                   "/path-holders-" (number->string (get-process-id)))))
(system (string-append "mkdir -p '" ph15-dir "'"))
(call-with-output-file (string-append ph15-dir "/child.ss") (lambda (p) (display ph15-program p)) 'replace)
(define ph15-rc
  (system (string-append "THEOURGIA_DEGENERACY=only:path-holders,structure-per-record scheme --script '"
                         ph15-dir "/child.ss' > '" ph15-dir "/out' 2> '" ph15-dir "/err'")))
(define ph15-out (guard (e (#t #f)) (call-with-input-file (string-append ph15-dir "/out") read)))
(define ph15-err (call-with-input-file (string-append ph15-dir "/err") get-string-all))
(printf "PH-15 the child: rc ~s, answer ~s, error port ~s\n" ph15-rc ph15-out ph15-err)
(want "PH-15 under the switch (path-holders, structure-per-record) the two collisions raise no witness, and the literal's block alone holds the contest-shaped path"
      (list ph15-rc (and (pair? ph15-out) (equal? (car ph15-out) (list (cadr ph15-out)))))
      (list 0 #t))
(system (string-append "rm -rf '" ph15-dir "'"))

(printf "== PH-2: #f is refused ==\n")
(want "PH-2 a #f kind, mode or path refuses by name"
      (map (lambda (args) (caught (apply state-path-claimants r args)))
           '((#f text "x.py") (file #f "x.py") (file text #f)))
      '((RAISED "kind is #f") (RAISED "mode is #f") (RAISED "path is #f")))

(printf "== PH-3: duplicated paths ==\n")
(define d (reduce-empty))
(define m1 (file! d "m" "b.sc" 'library 'datum))
(define m2 (file! d "m" "b.sc" 'library 'datum))
(define m3 (file! d "m" "b.sc"))
(define m4 (file! d "m" "b.sc"))
(define m5 (file! d "m" "a.py"))
(define m6 (file! d "m" "a.py"))
(define m7 (file! d "m" "c.md" 'doc 'text))
(define m8 (file! d "m" "c.md" 'doc 'text))
(want "PH-3 duplicated paths: the two judged kinds only, sorted by path and then kind (file before library)"
      (state-duplicated-paths d)
      (list (list 'duplicate-path "a.py" (list 'ids (list-sort string<? (list m5 m6))))
            (list 'duplicate-path "b.sc" (list 'ids (list-sort string<? (list m3 m4))))
            (list 'duplicate-path "b.sc" (list 'ids (list-sort string<? (list m1 m2))))))

(printf "== PH-4, PH-5: examined grows with the holders listed ==\n")
;; -> the `examined` the counter is told of while THUNK runs
(define (examined-by thunk)
  (let ((n 0))
    (parameterize ((pending-work-counter (lambda (kind k) (when (eq? kind 'examined) (set! n (+ n k))))))
      (thunk))
    n))
;; -> a store where N text files by writer W hold the one path "p.sc"; each
;; store has a writer of its own, since sequence numbers are counted per
;; writer across every store here
(define (holders-store w n)
  (let ((s (reduce-empty)))
    (do ((i 0 (+ i 1))) ((= i n) s) (file! s w "p.sc"))))
;; -> PROC asked K times on S, under one counter
(define (examined-asked k proc s)
  (examined-by (lambda () (do ((i 0 (+ i 1))) ((= i k)) (proc s)))))
(define holders-n (holders-store "pn" 50))
(define holders-2n (holders-store "p2n" 100))
;; -> (on N, on 2N, on PH-3's store): ten askings on each of the two stores,
;; one on PH-3's, printed under LABEL
(define (examined-reading label proc)
  (let ((x (list (examined-asked 10 proc holders-n) (examined-asked 10 proc holders-2n)
                 (examined-asked 1 proc d))))
    (printf "~a examined, ten askings on N = 50 and 2N = 100 holders, one on PH-3's store: ~s\n" label x)
    x))
;; -> (grows? on-d): whether 2N's reading is above 1.8 times N's
(define (examined-judged x)
  (list (> (/ (cadr x) (car x)) 1.8) (caddr x)))
(want "PH-4 state-path-holders: examined on 2N holders is above 1.8 times that on N; on PH-3's store, its 4 keys and 8 holders"
      (examined-judged (examined-reading "PH-4" state-path-holders))
      (list #t 12))
(want "PH-5 state-duplicated-paths: examined on 2N holders is above 1.8 times that on N; on PH-3's store, its 4 keys and the 6 holders of the 3 sets it lists"
      (examined-judged (examined-reading "PH-5" state-duplicated-paths))
      (list #t 10))

(printf "== LI-1: links by id against the whole list ==\n")
;; -> per block: its edges, its referrers, and each of its edges' events, by
;; the library's index and by the whole list (state-edges)
(define (links-by-both r)
  (let ((edges (state-edges r)))
    (map (lambda (id)
           (list id
                 (cdr (assq 'edges (state-read r id)))
                 (list-sort (lambda (x y) (if (eq? (car x) (car y)) (string<? (cdr x) (cdr y))
                                              (string<? (symbol->string (car x)) (symbol->string (car y)))))
                            (map (lambda (e) (cons (cadr e) (caddr e))) (filter (lambda (e) (equal? (car e) id)) edges)))
                 (state-refs r id)
                 (list-sort (lambda (x y) (if (string=? (car x) (car y))
                                              (string<? (symbol->string (cdr x)) (symbol->string (cdr y)))
                                              (string<? (car x) (car y))))
                            (map (lambda (e) (cons (car e) (cadr e))) (filter (lambda (e) (equal? (caddr e) id)) edges)))
                 (map (lambda (e) (state-link-events r (car e) (cadr e) (caddr e))) (filter (lambda (e) (equal? (car e) id)) edges))
                 (map cdddr (filter (lambda (e) (equal? (car e) id)) edges))))
         (state-block-ids-all r))))
(define (links-agree? r)
  (let ((differ (filter (lambda (row) (not (and (equal? (list-ref row 1) (list-ref row 2))
                                                (equal? (list-ref row 3) (list-ref row 4))
                                                (equal? (list-ref row 5) (list-ref row 6)))))
                        (links-by-both r))))
    (or (null? differ) differ)))
(define g (reduce-empty))
(define g1 (file! g "g" "g1.py"))
(define g2 (file! g "g" "g2.py"))
(define g3 (file! g "g" "g3.py"))
(ap! g "g" (list 'link g1 'relates g2))
(ap! g "g" (list 'link g1 'relates g3))
(ap! g "g" (list 'link g2 'relates g3))
(ap! g "h" (list 'link g1 'relates g2))
(want "LI-1 links made, one twice by two writers: by id as by the whole list"
      (list (links-agree? g) (cdr (assq 'edges (state-read g g1))) (length (state-link-events g g1 'relates g2)))
      (list #t (list-sort (lambda (x y) (string<? (cdr x) (cdr y))) (list (cons 'relates g2) (cons 'relates g3))) 2))
(ap! g "g" (list 'unlink g1 'relates g3))
(ap! g "g" (list 'unlink g2 'relates g1))
(want "LI-1 an unlink of a link, and of one that does not exist: by id as by the whole list"
      (list (links-agree? g) (cdr (assq 'edges (state-read g g1))) (state-refs g g3))
      (list #t (list (cons 'relates g2)) (list (cons g2 'relates))))
;; an unlink by a writer that had not seen the link leaves it (its past does
;; not cover the link's event)
(ap! g "u" (list 'unlink g1 'relates g2))
(want "LI-1 an unlink that did not see the link leaves it, by id as by the whole list"
      (list (links-agree? g) (cdr (assq 'edges (state-read g g1))))
      (list #t (list (cons 'relates g2))))
(define g-restored (rows->state (state->rows g)))
(define g-clone (reduce-clone g))
;; a writer of its own: the sequence numbers are counted per writer across
;; every reduction here, and a writer seen elsewhere would leave a gap
(ap! g-clone "z" (list 'link g3 'relates g1))
(want "LI-1 a snapshot's rows restored, and a clone given a link the original has not: each by id as by its whole list"
      (list (links-agree? g-restored) (equal? (links-by-both g-restored) (links-by-both g))
            (links-agree? g-clone) (state-refs g g1) (state-refs g-clone g1))
      (list #t #t #t '() (list (cons g3 'relates))))

(printf "\n~a failures\nrows: ~a\npath-holders complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
