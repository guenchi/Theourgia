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

;; THE STRUCTURE'S REFERENCE BUILDS ITS LOOKUPS ONCE PER CALL (reduce.sc
;; structure-recomputed, under the degeneracy switch). It found each block by
;; an assoc over the whole block list and took the list's length at every step
;; of every walk, so one sibling question cost the square of the store and an
;; import its cube. It now reads a table and a count made once per call. The
;; computation it replaced is kept here VERBATIM, as 306ec74 held it: it is the
;; specification, and the library's copy is a faster form of it.
;;
;;   SR-0  the library's definition is found, read as a datum from reduce.sc,
;;         and it is not the verbatim text (an unchanged library, or a read
;;         that found nothing, cannot pass as equal)
;;   SR-1  the two answer alike over named block lists: each shape alone (a
;;         cycle, a cycle through a tombstone, an orphan of a missing parent,
;;         an orphan of a tombstoned parent, an unplaced block, a nested
;;         document, none), all at once, and the shape of growth's small store
;;   SR-2  the two answer alike over EVERY list of 4 blocks whose settled
;;         parent is the root, one of the 4, an id not in the list, or none (a
;;         block with two position candidates, which is how a block is
;;         unplaced), tombed or not, a document or not: 7^4 x 2^4 x 2^4 =
;;         614656 lists; the count of lists holding a cycle, an orphan, an
;;         unplaced block, a nested document, each above 0
;;   SR-3  the cost, counted: a child under only:sibling-order imports N and
;;         2N files with pending-work-counter installed; the reference's work
;;         (kind `reference`) per sibling question (`reference-question`) at
;;         2N is under 2.2 times that at N
;;   SR-3b the cost of the TEXT, counted: the library's text evaluated over
;;         growth's small and large store shapes (2000 and 4000 blocks) with
;;         counting stand-ins for assoc, length and member as well as work!,
;;         so a walk over the list counts wherever it is; one call's count at
;;         4000 blocks is under 2.2 times that at 2000 (the verbatim text's
;;         ratio printed beside it, about 4)
;;   SR-4  the check still refuses: a child under only:sibling-order, against a
;;         copy of the library whose state-sibling-last-ord answers one past
;;         the last sibling's ord, raises "the siblings differ from the
;;         outline's"; the copy is shown mutated first, and the same child
;;         against the copy unmutated answers ok. The verb's guard makes the
;;         raise an error answer; the child's error port, read here as text,
;;         holds degeneracy-check's failure line for it all the same
;;
;; THE STAND-INS' LIMIT: SR-0 to SR-2 see the reference's TEXT, evaluated over
;; block lists this fixture makes with stand-ins for reduction-blocks and the
;; block accessors, not the product's state; structure-graph SG-1, which
;; compares the reference with the kept structure after every record under
;; the full switch, is what ties it to the product.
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

(define script-dir
  (let* ((self (car (command-line)))
         (cut (let loop ((i (- (string-length self) 1)))
                (cond ((< i 0) #f)
                      ((char=? (string-ref self i) #\/) i)
                      (else (loop (- i 1)))))))
    (if cut (substring self 0 cut) ".")))
(define tree (string-append script-dir "/.."))

;; ---- the verbatim text: structure-recomputed as 306ec74 held it ------------
(define old-text "    (define (structure-recomputed r)
      (let* ((blocks (reduction-blocks r))
             (alive (filter (lambda (e) (not (blk-tomb (cdr e)))) blocks))
             (parent-of (lambda (id)
                          (let ((e (assoc id blocks)))
                            (and e (settled-parent (cdr e))))))
             (tombed? (lambda (id)
                        (let ((e (assoc id blocks))) (and e (blk-tomb (cdr e)) #t))))
             ;; A CYCLE IS FOUND BY WALKING UP, and the walk is bounded by
             ;; the number of blocks: anything longer has revisited a name.
             (on-cycle?
               (lambda (id)
                 (let loop ((cur id) (steps 0) (seen '()))
                   (cond
                     ((> steps (length blocks)) #t)
                     ((member cur seen) (equal? cur id))
                     (else
                      (let ((p (parent-of cur)))
                        (cond
                          ((not p) #f)
                          ((symbol? p) #f)
                          ((equal? p id) #t)
                          (else (loop p (+ steps 1) (cons cur seen)))))))))))
        (list
          (cons 'conflicts
                (list-sort string<?
                           (map car (filter (lambda (e)
                                              (and (not (blk-tomb (cdr e)))
                                                   (on-cycle? (car e))))
                                            alive))))
          ;; A DELETE DOES NOT CASCADE. The child is still there and still
          ;; readable; what it has lost is a place to be shown.
          ;;
          ;; A PARENT THAT IS NOT HERE AT ALL LEAVES THE CHILD IN THE SAME
          ;; position as one that was deleted: nothing to hang it under.
          ;; The local verbs refuse an unknown parent, so this arrives from
          ;; a writer whose record named a block this store has not
          ;; received -- which is exactly when a reader most needs telling.
          (cons 'orphans
                (list-sort string<?
                           (map car (filter (lambda (e)
                                              (let ((p (settled-parent (cdr e))))
                                                (and p (string? p)
                                                     (or (tombed? p)
                                                         (not (assoc p blocks))))))
                                            alive))))
          (cons 'unplaced
                (list-sort string<?
                           (map car (filter (lambda (e)
                                              (not (= 1 (length (blk-position (cdr e))))))
                                            alive))))
          ;; A DOCUMENT IS A FILE, AND A FILE IS NOT INSIDE ANOTHER FILE.
          ;; The write path refuses to put one there, so this arrives only
          ;; from history written before that rule, or from another store.
          ;; It is reported rather than repaired: the record exists and
          ;; says what it says, and a reader that silently moved the block
          ;; would be inventing a history nobody wrote.
          ;;
          ;; IT IS NOTICED WHERE IT IS MADE AND WHERE IT IS SEEN: the
          ;; three write refusals in store.sc, and this report, which
          ;; `conflicts` answers as `nested-document` for each, so a malformed
          ;; store is loud. Readers do not branch on it: to `read --recursive`,
          ;; `grep --under` and the markdown export it is a block like any other
          ;; under its parent, written into the file of the top-level document
          ;; above it when that one is written.
          (cons 'nested-documents
                (list-sort string<?
                           (map car (filter (lambda (e)
                                              (and (eq? 'doc (blk-kind (cdr e)))
                                                   (let ((p (settled-parent (cdr e))))
                                                     (and p (string? p)))))
                                            alive)))))))
")

;; ---- the library's text, read as data -----------------------------------
(define (read-all path)
  (call-with-input-file path
    (lambda (p) (let loop ((out '())) (let ((x (read p))) (if (eof-object? x) (reverse out) (loop (cons x out))))))))
;; -> the first (define (structure-recomputed r) ...) anywhere in X, or #f
(define (find-definition x)
  (cond ((and (pair? x) (eq? (car x) 'define) (pair? (cdr x)) (equal? (cadr x) '(structure-recomputed r))) x)
        ((pair? x) (or (find-definition (car x)) (find-definition (cdr x))))
        (else #f)))
(define new-def (find-definition (read-all (string-append tree "/reduce.sc"))))
(define old-def (read (open-string-input-port old-text)))
(want "SR-0 the library's structure-recomputed is found in reduce.sc, and its text is not the verbatim one"
      (list (and new-def #t) (equal? (find-definition old-def) old-def) (and new-def (not (equal? new-def old-def))))
      '(#t #t #t))

;; ---- the stand-ins: a block is #(position tomb kind); a list is the alist --
;; a position is the list of candidates, each ((parent . ord)), as the
;; product's settled-parent reads it (its text is the product's, reduce.sc)
(define (sb-position b) (vector-ref b 0))
(define (sb-tomb b) (vector-ref b 1))
(define (sb-kind b) (vector-ref b 2))
(define (sb-settled-parent b)
  (let ((cs (sb-position b)))
    (and (= 1 (length cs)) (car (car (car cs))))))
(define (instantiate def)
  ((eval `(lambda (reduction-blocks blk-tomb blk-position blk-kind settled-parent work!)
            ,def
            structure-recomputed)
         (environment '(chezscheme)))
   (lambda (r) r) sb-tomb sb-position sb-kind sb-settled-parent (lambda (kind n) #f)))
(define old-sr (and old-def (instantiate old-def)))
(define new-sr (and new-def (instantiate new-def)))
(define (placed p) (list (list (cons p 0))))
(define unplaced-position (list (list (cons 'root 0)) (list (cons 'root 1))))
(define (blk p tomb kind) (vector (if (eq? p 'none) unplaced-position (placed p)) tomb kind))

;; ---- SR-1: named shapes -----------------------------------------------------
(define shapes
  (list
    (cons "a cycle" (list (cons "c0" (blk "c1" #f 'section)) (cons "c1" (blk "c0" #f 'section))))
    (cons "a cycle through a tombstone" (list (cons "t0" (blk "t1" #f 'section)) (cons "t1" (blk "t0" #t 'section))))
    (cons "an orphan of a missing parent" (list (cons "m0" (blk "zz" #f 'section))))
    (cons "an orphan of a tombstoned parent" (list (cons "o0" (blk "o1" #f 'section)) (cons "o1" (blk 'root #t 'section))))
    (cons "an unplaced block" (list (cons "u0" (blk 'none #f 'section))))
    (cons "a nested document" (list (cons "d0" (blk 'root #f 'doc)) (cons "d1" (blk "d0" #f 'doc))))
    (cons "none of these" (list (cons "n0" (blk 'root #f 'section)) (cons "n1" (blk "n0" #f 'section))))))
(define all-at-once (apply append (map cdr shapes)))
(define small-store
  (let loop ((k 999) (out '()))
    (if (< k 0) out
        (let ((f (string-append "f" (number->string k))) (c (string-append "c" (number->string k))))
          (loop (- k 1) (cons (cons f (blk 'root #f 'section)) (cons (cons c (blk f #f 'section)) out)))))))
(want "SR-1 the library's reference answers as the verbatim one over each named shape, all at once, and growth's small store's shape (the names that differ)"
      (map car (filter (lambda (s) (not (equal? (old-sr (cdr s)) (new-sr (cdr s)))))
                       (append shapes (list (cons "all at once" all-at-once) (cons "growth's small store, 2000 blocks" small-store)))))
      '())

;; ---- SR-2: every list of 4 blocks ------------------------------------------
(define ids '("b0" "b1" "b2" "b3"))
(define parents (list 'root "b0" "b1" "b2" "b3" "bx" 'none))
(define choices
  (apply append
    (map (lambda (p) (apply append (map (lambda (t) (map (lambda (k) (blk p t k)) '(section doc))) '(#f #t)))) parents)))
(define t0 (real-time))
(define exhaustive
  (let ((n 0) (differ 0) (cyc 0) (orph 0) (unpl 0) (nest 0) (first #f))
    (for-each
      (lambda (a)
        (for-each
          (lambda (b)
            (for-each
              (lambda (c)
                (for-each
                  (lambda (d)
                    (let* ((bl (map cons ids (list a b c d))) (o (old-sr bl)) (w (new-sr bl)))
                      (set! n (+ n 1))
                      (unless (equal? o w) (set! differ (+ differ 1)) (unless first (set! first (list bl o w))))
                      (unless (null? (cdr (assq 'conflicts o))) (set! cyc (+ cyc 1)))
                      (unless (null? (cdr (assq 'orphans o))) (set! orph (+ orph 1)))
                      (unless (null? (cdr (assq 'unplaced o))) (set! unpl (+ unpl 1)))
                      (unless (null? (cdr (assq 'nested-documents o))) (set! nest (+ nest 1)))))
                  choices))
              choices))
          choices))
      choices)
    (list n differ first cyc orph unpl nest)))
(printf "SR-2 reading: ~a lists in ~a ms; holding a cycle ~a, an orphan ~a, an unplaced block ~a, a nested document ~a\n"
        (car exhaustive) (- (real-time) t0) (list-ref exhaustive 3) (list-ref exhaustive 4) (list-ref exhaustive 5) (list-ref exhaustive 6))
(want "SR-2 the library's reference answers as the verbatim one over every list of 4 blocks (lists, differing, first difference; each of the four shapes reached)"
      (list (car exhaustive) (cadr exhaustive) (caddr exhaustive)
            (map (lambda (k) (> (list-ref exhaustive k) 0)) '(3 4 5 6)))
      '(614656 0 #f (#t #t #t #t)))

;; ---- the children ----------------------------------------------------------
(define (quoted a)
  (string-append "'" (apply string-append (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list a))) "'"))
(define root
  (string-append (let ((v (getenv "THEOURGIA_TEST_ROOT"))) (if (and (string? v) (> (string-length v) 0)) v "/tmp"))
                 "/structure-reference-" (number->string (get-process-id))))
(when (file-exists? root) (assertion-violation 'structure-reference "scratch directory already exists" root))
(system (string-append "mkdir -p " (quoted root)))
(define (put! p text) (call-with-output-file p (lambda (o) (put-string o text)) 'replace))
(define (text-of p) (if (file-exists? p) (let ((t (call-with-input-file p get-string-all))) (if (eof-object? t) "" t)) ""))
(define (has-substring? text needle)
  (let ((n (string-length needle)) (m (string-length text)))
    (let loop ((i 0)) (cond ((> (+ i n) m) #f) ((string=? (substring text i (+ i n)) needle) #t) (else (loop (+ i 1)))))))
(define (count-of text needle)
  (let ((n (string-length needle)) (m (string-length text)))
    (let loop ((i 0) (k 0)) (cond ((> (+ i n) m) k) ((string=? (substring text i (+ i n)) needle) (loop (+ i n) (+ k 1))) (else (loop (+ i 1) k))))))
;; a child: CHILD-TEXT run with LIBDIRS under only:sibling-order -> (rc out err).
;; WITNESS, when given, is a degeneracy witness directory of the child's own:
;; a child that violates on purpose writes its line there, not into the one
;; the runner named for this fixture, and its row judges what landed there.
(define (child name child-text libdirs . witness)
  (let ((script (string-append root "/" name ".ss")) (out (string-append root "/" name ".out")) (err (string-append root "/" name ".err")))
    (put! script child-text)
    (let ((rc (system (string-append "THEOURGIA_DEGENERACY=only:sibling-order THEOURGIA_HOME=" (quoted (string-append root "/home-" name))
                                     (if (pair? witness) (string-append " THEOURGIA_DEGENERACY_WITNESS=" (quoted (car witness))) "")
                                     " CHEZSCHEMELIBDIRS=" (quoted libdirs) " CHEZSCHEMELIBEXTS='.sc::.no-obj:.sls::.no-obj:.scm::.no-obj'"
                                     " scheme --script " (quoted script) " > " (quoted out) " 2> " (quoted err) " < /dev/null"))))
      (list rc (text-of out) (text-of err)))))
;; a child that imports FILES generated Scheme files into a new store under
;; ROOT/NAME, with pending-work-counter counting, and writes its counts
(define (import-child-text name files)
  (string-append
    "(import (chezscheme) (theourgia rpc) (only (theourgia reduce) pending-work-counter))\n"
    "(define st " (format "~s" (string-append root "/" name "-store")) ")\n"
    "(define src " (format "~s" (string-append root "/" name "-src")) ")\n"
    "(mkdir src)\n"
    "(do ((k 0 (+ k 1))) ((= k " (number->string files) "))\n"
    "  (call-with-output-file (string-append src \"/f\" (number->string k) \".scm\")\n"
    "    (lambda (p) (fprintf p \"(define (f~a x) (+ x ~a))\\n\" k k)) 'replace))\n"
    "(rpc-dispatch st '(init) \"test\")\n"
    "(define counts (make-eq-hashtable))\n"
    "(define answer (parameterize ((pending-work-counter (lambda (kind n) (hashtable-update! counts kind (lambda (v) (+ v n)) 0))))\n"
    "  (rpc-dispatch st (list 'import-code src) \"test\")))\n"
    "(write (list (if (and (pair? answer) (eq? 'ok (car answer))) 'ok answer) (hashtable-ref counts 'reference 0) (hashtable-ref counts 'reference-question 0)))\n"))
(define (libdirs-of-env) (or (getenv "CHEZSCHEMELIBDIRS") ""))

;; ---- SR-3: the cost, counted ------------------------------------------------
(define (counted name files)
  (let* ((r (child name (import-child-text name files) (libdirs-of-env)))
         (d (guard (e (#t (list 'UNREADABLE (cadr r) (caddr r)))) (read (open-string-input-port (cadr r))))))
    d))
(define at-n (counted "count-n" 200))
(define at-2n (counted "count-2n" 400))
(printf "SR-3 reading: at 200 files ~s, at 400 files ~s (answer, reference work, questions)\n" at-n at-2n)
(want "SR-3 the reference's work per sibling question at twice the files is under 2.2 times that at N (both imports ok, questions counted)"
      (and (list? at-n) (list? at-2n) (= 3 (length at-n)) (= 3 (length at-2n))
           (list (car at-n) (car at-2n) (> (caddr at-n) 0) (> (caddr at-2n) 0)
                 (< (/ (/ (cadr at-2n) (caddr at-2n)) (/ (cadr at-n) (caddr at-n))) 2.2)))
      '(ok ok #t #t #t))

;; ---- SR-3b: the cost of the text, counted ------------------------------------
;; -> the count of one call of DEF over BLOCKS: every element assoc, length
;; and member step over, and every unit of work! the text reports
(define (text-cost def blocks)
  (let* ((visits 0)
         (step! (lambda () (set! visits (+ visits 1))))
         (c-assoc (lambda (x l) (let loop ((l l)) (cond ((null? l) #f) (else (step!) (if (equal? (car (car l)) x) (car l) (loop (cdr l))))))))
         (c-length (lambda (l) (let loop ((l l) (n 0)) (if (null? l) n (begin (step!) (loop (cdr l) (+ n 1)))))))
         (c-member (lambda (x l) (let loop ((l l)) (cond ((null? l) #f) (else (step!) (if (equal? (car l) x) l (loop (cdr l))))))))
         (sr ((eval `(lambda (reduction-blocks blk-tomb blk-position blk-kind settled-parent work! assoc length member)
                       ,def
                       structure-recomputed)
                    (environment '(chezscheme)))
              (lambda (r) r) sb-tomb sb-position sb-kind sb-settled-parent
              (lambda (kind n) (set! visits (+ visits n))) c-assoc c-length c-member)))
    (sr blocks)
    visits))
(define (store-shape files)
  (let loop ((k (- files 1)) (out '()))
    (if (< k 0) out
        (let ((f (string-append "f" (number->string k))) (c (string-append "c" (number->string k))))
          (loop (- k 1) (cons (cons f (blk 'root #f 'section)) (cons (cons c (blk f #f 'section)) out)))))))
(define new-cost (map (lambda (n) (text-cost new-def (store-shape n))) '(1000 2000)))
(define old-cost (map (lambda (n) (text-cost old-def (store-shape n))) '(1000 2000)))
(printf "SR-3b reading: one call over 2000 and 4000 blocks: the library's text ~s, ratio ~,2f; the verbatim text ~s, ratio ~,2f\n"
        new-cost (/ (inexact (cadr new-cost)) (car new-cost)) old-cost (/ (inexact (cadr old-cost)) (car old-cost)))
(want "SR-3b one call of the library's text over 4000 blocks costs under 2.2 times one over 2000, every walk over the list counted"
      (list (> (car new-cost) 0) (< (/ (cadr new-cost) (car new-cost)) 2.2))
      '(#t #t))

;; ---- SR-4: the check still refuses ------------------------------------------
;; the tree's library copied into ROOT/lib/theourgia, the test directory and
;; git's left out; igropyr is the directory beside the tree's library
(define copy (string-append root "/lib/theourgia"))
(system (string-append "mkdir -p " (quoted copy) " && cd " (quoted tree)
                       " && tar --exclude ./test --exclude ./.git -cf - . | (cd " (quoted copy) " && tar -xf -)"))
(define igropyr
  (let loop ((ds (let split ((s (libdirs-of-env)) (acc '()))
                   (let ((i (let find ((k 0)) (cond ((= k (string-length s)) #f) ((char=? (string-ref s k) #\:) k) (else (find (+ k 1)))))))
                     (if i (split (substring s (+ i 1) (string-length s)) (cons (substring s 0 i) acc)) (reverse (cons s acc)))))))
    (cond ((null? ds) #f)
          ((file-directory? (string-append (car ds) "/igropyr")) (string-append (car ds) "/igropyr"))
          (else (loop (cdr ds))))))
(when igropyr (system (string-append "ln -s " (quoted igropyr) " " (quoted (string-append root "/lib/igropyr")))))
(define control (child "refuse-control" (import-child-text "refuse-control" 2) (string-append root "/lib")))
(define target "(answer (and last (car last))))")
(define mutated "(answer (and last (+ (car last) 1))))")
(let ((p (string-append copy "/reduce.sc")))
  (put! p (let ((t (text-of p))) (let ((i (let find ((k 0)) (if (string=? (substring t k (+ k (string-length target))) target) k (find (+ k 1))))))
                                    (string-append (substring t 0 i) mutated (substring t (+ i (string-length target)) (string-length t)))))))
(define applied
  (let ((src (text-of (string-append tree "/reduce.sc"))) (cp (text-of (string-append copy "/reduce.sc"))))
    (list (count-of src target) (count-of cp target) (count-of cp mutated))))
(define refused-witness (string-append root "/refuse-mutant.degeneracy-witness"))
(system (string-append "mkdir -p " (quoted refused-witness)))
(define refused (child "refuse-mutant" (import-child-text "refuse-mutant" 2) (string-append root "/lib") refused-witness))
(define refused-witness-text
  (apply string-append (map (lambda (f) (text-of (string-append refused-witness "/" f))) (directory-list refused-witness))))
(define refusal-line "the siblings differ from the outline's")
(printf "SR-4 reading: control rc ~a out ~s; mutant rc ~a, the line in its answer ~a, on its error port ~a\n"
        (car control) (cadr control) (car refused)
        (has-substring? (cadr refused) refusal-line) (has-substring? (caddr refused) refusal-line))
(want "SR-4 the check still refuses: the copy is mutated in that one place (the source holds the line once, the copy not at all and the mutated line once), the control child answers ok, and the mutant child does not answer ok, says the siblings differ from the outline's in its answer, and writes the check's failure line on its error port although the verb's guard made the raise an answer; its own degeneracy witness directory holds sibling-order's failure lines and no other"
      (list applied
            (let ((d (guard (e (#t 'UNREADABLE)) (read (open-string-input-port (cadr control)))))) (and (pair? d) (car d)))
            (let ((d (guard (e (#t 'UNREADABLE)) (read (open-string-input-port (cadr refused))))))
              (not (and (pair? d) (eq? (car d) 'ok))))
            (has-substring? (cadr refused) refusal-line)
            (has-substring? (caddr refused) (string-append "FAIL degeneracy: sibling-order: " refusal-line))
            (let ((all (count-of refused-witness-text "\n")) (own (count-of refused-witness-text "FAIL degeneracy: sibling-order: ")))
              (and (> own 0) (= all own))))
      '((1 0 1) ok #t #t #t #t))

(system (string-append "rm -rf " (quoted root)))
(printf "\n~a failures\nrows: ~a\nstructure-reference complete\n" bad rows-run)
(exit (if (= bad 0) 0 1))
