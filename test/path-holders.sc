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
;; AN UNLINK DOES NOT WALK EVERY LINK (reduce.sc do-unlink!,
;; links-drop-removed!). It records the links it removes, and the next
;; enumeration of the whole list drops them.
;;   LI-2  equality with today's rule: generated sequences of links, unlinks
;;         that remove, that remove nothing, and that do not see the link,
;;         clones given different records on each side, a snapshot's rows
;;         restored, and a rebuild forced by a reversal; at every point the
;;         rows' links, the edges and the hash equal a model kept by a copy
;;         of the old do-unlink! on a plain list, and by id equals the whole
;;         list
;;   LI-3  two unlinks and a link with no read between, then each reader
;;         once: the links left in the order they were made
;;   LI-4  a clone taken between an unlink and the next read, read after its
;;         original, and the original read after an unlink on the clone
;;   LI-5  the cost by count on a chain in one reduce: examined during N
;;         unlinks, and during the first whole-list read after them, at 200,
;;         400 and 800, each within 2.5 times per doubling; a hub's reading
;;         printed and not judged
;;   LI-6  exactly: a whole-list read, a link, and a second read examine the
;;         list once, not the removed links' pass again
;;
;; The walk and the whole list are written here, not taken from the library,
;; so the rows judge the library against a second reading.
(import (chezscheme) (theourgia reduce))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")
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

(printf "== LI-2 to LI-6: an unlink records, the next enumeration drops ==\n")
;; A SIDE is one reduction with the model the old rule keeps for it: the
;; links newest first, and the last sequence number of each writer applied
;; to it (a clone continues its original's numbers).
(define (make-side r model seqs) (vector r model seqs))
(define (side-r s) (vector-ref s 0))
(define (side-model s) (vector-ref s 1))
(define (side-seqs s) (vector-ref s 2))
(define (side-copy s r) (vector r (side-model s) (side-seqs s)))
(define (side-ap! s w payload deps)
  (let* ((seq (+ 1 (cond ((assoc w (side-seqs s)) => cdr) (else 0))))
         (a (reduce-apply! (side-r s) w seq deps payload)))
    (unless (eq? a 'accepted) (error 'side-ap! "not accepted" w seq a))
    (vector-set! s 2 (cons (cons w seq) (remp (lambda (e) (equal? (car e) w)) (side-seqs s))))
    (cons w seq)))
;; THE OLD RULE, on the plain list: an unlink removes every link with its
;; from, rel and to whose event its past covers. The past is the library's
;; (state-event-past); the covering test is written here.
(define (old-unlink model from rel to past)
  (remp (lambda (l)
          (and (equal? (car l) from) (eq? (cadr l) rel) (equal? (caddr l) to)
               (let ((e (assoc (car (cadddr l)) past))) (and e (>= (cdr e) (cdr (cadddr l)))))))
        model))
(define (side-link! s w from rel to)
  (let ((ev (side-ap! s w (list 'link from rel to) '())))
    (vector-set! s 1 (cons (list from rel to ev) (side-model s)))))
;; -> how many links the old rule removed
(define (side-unlink! s w from rel to deps)
  (let* ((ev (side-ap! s w (list 'unlink from rel to) deps))
         (past (state-event-past (side-r s) ev))
         (before (side-model s)))
    (unless past (error 'side-unlink! "no past for the unlink" ev))
    (vector-set! s 1 (old-unlink before from rel to past))
    (- (length before) (length (side-model s)))))
;; the edges as state-edges groups them, from the model, oldest first
(define (model-edges model)
  (let loop ((ls (reverse model)) (order '()) (by '()))
    (if (null? ls)
        (map (lambda (e) (append e (reverse (cdr (assoc e by))))) (reverse order))
        (let* ((l (car ls)) (e (list (car l) (cadr l) (caddr l))) (seen (assoc e by)))
          (if seen
              (loop (cdr ls) order (cons (cons e (cons (cadddr l) (cdr seen))) (remp (lambda (p) (equal? (car p) e)) by)))
              (loop (cdr ls) (cons e order) (cons (list e (cadddr l)) by)))))))
(define (row-links r) (map cadr (filter (lambda (row) (eq? (car row) 'link)) (state->rows r))))
;; -> #f when every reader agrees, else what differs
(define (side-differs s)
  (let ((r (side-r s)) (m (side-model s)))
    (cond ((not (equal? (row-links r) (reverse m))) (list 'rows (row-links r) 'model (reverse m)))
          ((not (equal? (state-edges r) (model-edges m))) (list 'edges (state-edges r) 'model (model-edges m)))
          ((not (eq? #t (links-agree? r))) (list 'by-id (links-agree? r)))
          ((not (equal? (state-hash r) (state-hash (rows->state (state->rows r))))) (list 'hash))
          (else #f))))
(define (side-blocks! s w n)
  (map (lambda (i)
         (let ((ev (side-ap! s w (list 'put (list '(kind . file) '(mode . text)
                                                  (cons 'path (format "k~a.py" i))
                                                  '(parent . root) (cons 'ord i)))
                             '())))
           (block-id (car ev) (cdr ev))))
       (iota n)))
;; A REVERSAL FORCES rebuild-request-state! (consumption-index's CI-08): two
;; records claiming one single identity, the second gating the first,
;; already applied. -> whether both read plan-conflict, the rebuild's mark.
(define (side-rebuild! s k)
  (let ((a (string-append "kaa" (number->string (+ 10000 k))))
        (b (string-append "kbb" (number->string (+ 10000 k))))
        (identity (cons "other000" (string-append "k" (number->string k)))))
    (for-each (lambda (w)
                (reduce-apply! (side-r s) w 1 '()
                               (list 'put (list (cons 'kind 'section) (cons 'title "s") '(parent . root) '(ord . 1)))
                               (list "test" identity 'single "fp" #f (cons "other000" 0))))
              (list a b))
    (map (lambda (w) (let ((p (assoc (cons w 1) (reduce-gates (side-r s))))) (and p (cdr p)))) (list a b))))

(define (lcg seed)
  (let ((x seed))
    (lambda (k)
      (set! x (mod (+ (* x 1103515245) 12345) 2147483648))
      (mod (quotient x 65536) k))))
(define (pick rand ls) (list-ref ls (rand (length ls))))
;; -> (#f <counts>) when every side agrees with its model at every point,
;; else where it first differed. A GROUP is one or two records and, for a
;; clone, a restore or a rebuild, that step too, with no read inside it; the
;; readers are asked of every side after every group.
(define (li2 seed groups)
  (let* ((rand (lcg seed))
         (s0 (make-side (reduce-empty) '() '()))
         (ids (side-blocks! s0 "kg" 5))
         (writers '("kg" "kh"))
         (rels '(relates cites))
         (sides (list s0))
         (removed 0) (nothing 0) (not-seen 0) (clones 0) (restores 0) (rebuilds 0) (points 0) (bad-rebuild #f))
    (define (random-triple) (list (pick rand ids) (pick rand rels) (pick rand ids)))
    (define (unlink-one! s w triple deps)
      (let ((n (side-unlink! s w (car triple) (cadr triple) (caddr triple) deps)))
        (cond ((> n 0) (set! removed (+ removed 1)))
              ((exists (lambda (l) (equal? (list-head l 3) triple)) (side-model s)) (set! not-seen (+ not-seen 1)))
              (else (set! nothing (+ nothing 1))))))
    (define (unlink-existing! s)
      (if (null? (side-model s))
          (let ((t (random-triple))) (side-link! s (pick rand writers) (car t) (cadr t) (caddr t)))
          (let* ((w (pick rand writers))
                 (other (if (string=? w "kg") "kh" "kg"))
                 (seen (assoc other (side-seqs s)))
                 (deps (if (and seen (= 0 (rand 3))) (list seen) '())))
            (unlink-one! s w (list-head (pick rand (side-model s)) 3) deps))))
    (let loop ((g 0))
      (if (= g groups)
          (list #f (list 'points points 'removed removed 'nothing nothing 'not-seen not-seen
                         'clones clones 'restores restores 'rebuilds rebuilds 'bad-rebuild bad-rebuild))
          (let* ((i (rand (length sides))) (s (list-ref sides i)) (op (rand 100)))
            (cond
              ((< op 40) (let ((t (random-triple))) (side-link! s (pick rand writers) (car t) (cadr t) (caddr t))))
              ((< op 65) (unlink-existing! s))
              ((< op 72) (unlink-one! s (pick rand writers) (random-triple) '()))
              ((< op 80) (unlink-existing! s)
                         (let ((t (random-triple))) (side-link! s (pick rand writers) (car t) (cadr t) (caddr t))))
              ((and (< op 86) (< (length sides) 4))
               (unlink-existing! s)
               (set! sides (append sides (list (side-copy s (reduce-clone (side-r s))))))
               (set! clones (+ clones 1)))
              ((< op 92)
               (unlink-existing! s)
               (vector-set! s 0 (rows->state (state->rows (side-r s))))
               (set! restores (+ restores 1)))
              ;; A REBUILD FOLDS THE RECORDS AGAIN IN THE QUEUE'S ORDER (by writer,
              ;; then sequence, as their premises allow), not in the order they
              ;; arrived, so the links come back in another order. The set the old
              ;; rule leaves does not depend on it: an unlink waits for the records
              ;; its past covers in either order. The row compares the sets here,
              ;; then takes the rebuilt order as the model's.
              ((and (< op 95) (< rebuilds 3))
               (unlink-existing! s)
               (let ((marks (side-rebuild! s (+ (* seed 100) rebuilds)))
                     (in-order (lambda (ls) (list-sort (lambda (x y) (string<? (format "~s" x) (format "~s" y))) ls))))
                 (unless (equal? marks '(plan-conflict plan-conflict)) (set! bad-rebuild marks))
                 (let ((rebuilt (row-links (side-r s))))
                   (if (equal? (in-order rebuilt) (in-order (side-model s)))
                       (vector-set! s 1 (reverse rebuilt))
                       (set! bad-rebuild (list 'set rebuilt 'model (reverse (side-model s)))))))
               (set! rebuilds (+ rebuilds 1)))
              (else
               (let ((t (random-triple)) (w (pick rand writers)))
                 (side-link! s w (car t) (cadr t) (caddr t))
                 (unlink-one! s w t '()))))
            (set! points (+ points 1))
            (let check ((k 0) (ss sides))
              (cond ((null? ss) (loop (+ g 1)))
                    ((side-differs (car ss)) => (lambda (d) (list 'group g 'op op 'side k d)))
                    (else (check (+ k 1) (cdr ss))))))))))
(for-each
  (lambda (seed)
    (let ((x (li2 seed 300)))
      (printf "LI-2 reading, seed ~a: ~s\n" seed (if (car x) x (cadr x)))
      (want (format "LI-2 seed ~a: 300 groups, every side's rows, edges and hash equal the old rule's model at every point, by id as by the whole list; each kind of step taken" seed)
            (if (car x)
                x
                (let ((c (cadr x)))
                  (list #f (map (lambda (k) (> (cadr (memq k c)) 0)) '(points removed nothing not-seen clones restores rebuilds))
                        (cadr (memq 'bad-rebuild c)))))
            '(#f (#t #t #t #t #t #t #t) #f))))
  '(1 2))

(define (triples r) (map (lambda (l) (list-head l 3)) (row-links r)))
(define (chain-side n)
  (let* ((s (make-side (reduce-empty) '() '()))
         (v (list->vector (side-blocks! s "kg" (+ n 1)))))
    (values s v)))
(let-values (((s v) (chain-side 5)))
  (for-each (lambda (i) (side-link! s "kg" (vector-ref v i) 'relates (vector-ref v (+ i 1)))) (iota 5))
  (state-edges (side-r s))
  (side-unlink! s "kg" (vector-ref v 1) 'relates (vector-ref v 2) '())
  (side-unlink! s "kg" (vector-ref v 3) 'relates (vector-ref v 4) '())
  (side-link! s "kg" (vector-ref v 5) 'relates (vector-ref v 0))
  (want "LI-3 two unlinks and a link with no read between: each reader once, the links left in the order they were made"
        (list (triples (side-r s)) (side-differs s))
        (list (list (list (vector-ref v 0) 'relates (vector-ref v 1)) (list (vector-ref v 2) 'relates (vector-ref v 3))
                    (list (vector-ref v 4) 'relates (vector-ref v 5)) (list (vector-ref v 5) 'relates (vector-ref v 0)))
              #f)))

(let-values (((o v) (chain-side 4)))
  (define (t i j) (list (vector-ref v i) 'relates (vector-ref v j)))
  (for-each (lambda (i) (side-link! o "kg" (vector-ref v i) 'relates (vector-ref v (+ i 1)))) (iota 4))
  (state-edges (side-r o))
  (side-unlink! o "kg" (vector-ref v 1) 'relates (vector-ref v 2) '())
  (let* ((c (side-copy o (reduce-clone (side-r o))))
         (o1 (triples (side-r o)))
         (c1 (triples (side-r c))))
    (side-unlink! c "kg" (vector-ref v 2) 'relates (vector-ref v 3) '())
    (let ((c2 (triples (side-r c))))
      (side-link! o "kg" (vector-ref v 4) 'relates (vector-ref v 0))
      (want "LI-4 a clone taken between an unlink and the next read: the original read first, then the clone; an unlink on the clone, then the original read again"
            (list o1 c1 c2 (triples (side-r o)) (side-differs o) (side-differs c))
            (list (list (t 0 1) (t 2 3) (t 3 4)) (list (t 0 1) (t 2 3) (t 3 4)) (list (t 0 1) (t 3 4))
                  (list (t 0 1) (t 2 3) (t 3 4) (t 4 0)) #f #f)))))

(define (examined-during thunk)
  (let ((n 0))
    (parameterize ((pending-work-counter (lambda (kind k) (when (eq? kind 'examined) (set! n (+ n k))))))
      (thunk))
    n))
;; -> (during the N unlinks, during the first whole-list read after them)
(define (unlink-cost shape n)
  (let-values (((s v) (chain-side n)))
    (define (pair i) (if (eq? shape 'chain)
                         (cons (vector-ref v i) (vector-ref v (+ i 1)))
                         (cons (vector-ref v (+ i 1)) (vector-ref v 0))))
    (for-each (lambda (i) (side-link! s "kg" (car (pair i)) 'relates (cdr (pair i)))) (iota n))
    (state-edges (side-r s))
    (let* ((u (examined-during (lambda () (for-each (lambda (i) (side-unlink! s "kg" (car (pair i)) 'relates (cdr (pair i)) '())) (iota n)))))
           (f (examined-during (lambda () (state-edges (side-r s))))))
      (list u f))))
(define (within-2.5 c) (list (> (car c) 0) (<= (cadr c) (* 5/2 (car c))) (<= (caddr c) (* 5/2 (cadr c)))))
(let ((chain (map (lambda (n) (unlink-cost 'chain n)) '(200 400 800)))
      (hub (map (lambda (n) (unlink-cost 'hub n)) '(200 400 800))))
  (printf "LI-5 reading, chain: examined during the N unlinks at 200 400 800 ~s, during the first read after ~s\n"
          (map car chain) (map cadr chain))
  (printf "LI-5 reading (not judged), hub: examined during the N unlinks at 200 400 800 ~s, during the first read after ~s\n"
          (map car hub) (map cadr hub))
  (want "LI-5 a chain's N unlinks in one reduce: examined during them, and during the first whole-list read after them, within 2.5 times per doubling"
        (list (within-2.5 (map car chain)) (within-2.5 (map cadr chain)))
        '((#t #t #t) (#t #t #t))))

(let-values (((s v) (chain-side 200)))
  (for-each (lambda (i) (side-link! s "kg" (vector-ref v i) 'relates (vector-ref v (+ i 1)))) (iota 200))
  (for-each (lambda (i) (when (even? i) (side-unlink! s "kg" (vector-ref v i) 'relates (vector-ref v (+ i 1)) '()))) (iota 200))
  (state-edges (side-r s))
  (side-link! s "kg" (vector-ref v 200) 'relates (vector-ref v 0))
  (want "LI-6 a whole-list read after a link examines the 101 links once: the removed links' pass is not run again"
        (examined-during (lambda () (state-edges (side-r s))))
        101))

(printf "\n~a failures\nrows: ~a\npath-holders complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
