#!r6rs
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

;;; (theourgia degeneracy) -- the test-only switch under which a maintained
;;; structure is checked against the computation it replaces.
;;;
;;; THEOURGIA_DEGENERACY IN THE PROCESS THAT EXPANDS A LIBRARY (as
;;; THEOURGIA_INJECT is read, ffi.sc) says which checks exist: the
;;; expressions a library wraps in `(degeneracy-check <name> ...)` run only
;;; when the check <name> is on, and `(degeneracy-value <name> <on> <off>)`
;;; is <on> when it is on and <off> when it is not, the other expression not
;;; compiled at all. The forms a library wraps in `degeneracy-definitions` are
;;; definitions when any check is on; unset, all of it expands to nothing, and
;;; nothing it holds is compiled or run. The point (SDF 3.9, degeneracy): the
;;; old computation runs beside the new one, and a difference is red where it
;;; appears.
;;;
;;; THE VARIABLE TAKES THREE FORMS:
;;;   1                     every check;
;;;   only:<name>,<name>    those checks and no other;
;;;   all-but:<name>,<name> every check but those.
;;; Unset, empty or 0, no check is on: those are how an environment says off.
;;; A whole-suite gate names what it leaves out (all-but), so a check added
;;; later is on in the gate unless someone writes its name there. A name this
;;; library does not know, in the variable or at a use, an empty one (a
;;; trailing comma's too), and any value of the variable but those above,
;;; refuse at expansion, naming it: a misspelt name must not turn
;;; a check off in silence. A name given twice is that name once.
;;;
;;; THE CHECKS, in the order a reading lists them:
;;;   structure-per-record      reduce.sc: the structure recomputed and compared
;;;                             after every applied record
;;;   structure-restored        reduce.sc: the same, once per restore
;;;   siblings-list             reduce.sc: a parent's sibling list recomputed
;;;   sibling-order             reduce.sc: a sibling's neighbour recomputed
;;;   children-list             reduce.sc: a parent's children from the
;;;                             structure against state-outline's rows under it
;;;                             (what an export walks, once per file)
;;;   path-holders              reduce.sc: a path's holders from the structure's
;;;                             table against the walk over every block
;;;   replay-scan               log.sc: every replay of a remembered segment
;;;                             against scan-segment of the same bytes, and
;;;                             every delivery watched
;;;   kept-prefix               log.sc: after each committed append that keeps
;;;                             a prefix, the writer's log validated in full
;;;                             and compared field by field
;;;   verdict-discoveries       log.sc: each discovery a write's verdict takes from
;;;                             the session's load against a fresh one, every field
;;;   admission-judgements      admission.sc: the indexed judgement against the
;;;                             whole-bucket one, request.sc's identity-gates/full
;;;                             being that reference (one check, two places)
;;;   changed-files-reference   landing-files.sc: changed-files against its
;;;                             materialised reference
;;;   slot-classified-once      request.sc: no slot classified twice in a run
;;;   index-fork                store.sc: in a write session's verdict, no record
;;;                             the index files quarantined is within the
;;;                             session's delivered cut
;;; TWO ARE LEFT OUT OF A WHOLE-SUITE GATE FOR THEIR COST and judged in their
;;; own fixtures, whose children set the variable to 1 whatever the pass sets:
;;; structure-per-record costs records times blocks in a load (structure-graph
;;; SG-1 judges it), kept-prefix a pass over the writer's log per write
;;; (append-prefix AP-D judges it). Each witness's child reports that check
;;; on by name and its row reads it, and the degeneracy-switch fixture's
;;; census pins that both are so.
;;;
;;; A VIOLATION IS A FAILURE LINE WHATEVER THE CALLER DOES: a condition
;;; leaving a check's expressions is written on the console's error port as
;;; `FAIL degeneracy: <check>: ...` and passed on unchanged (degeneracy-check
;;; below). AND A WITNESS LINE: when THEOURGIA_DEGENERACY_WITNESS names a
;;; directory, the same line goes into a file of the process's own there, so
;;; the runner counts a violation in a child whose error port nobody reads.
;;; It is the one file this library writes outside a store, and only under the
;;; switch. WHATEVER THE ERROR PORT, THE DIRECTORY OR THE VIOLATION'S OWN TEXT
;;; DOES, the violation's own object reaches the caller and the witness write is
;;; attempted: a print or a write that fails is dropped, never raised in the
;;; violation's place, and a violation whose text cannot be written is announced
;;; as `FAIL degeneracy: <check>: (the violation's text could not be written)`.
;;; THAT IS WHY THIS LIBRARY IMPORTS ONE NAME OF (theourgia ffi),
;;; file-append-unrecorded!: every file this core writes goes through ffi.sc,
;;; and that one writes with no note in a scope's mutation record and no
;;; injected fault, so the witness cannot change the write it watches.
;;;
;;; `(degeneracy-active)` is #t when any check is on, `(degeneracy-active
;;; <name>)` when that one is, and `(degeneracy-checks-on)` is the list of the
;;; checks on, so a reading can print the instrument it was taken with.

(library (theourgia degeneracy)
  (export degeneracy-definitions degeneracy-check degeneracy-active degeneracy-value
          degeneracy-checks-on degeneracy-known-checks)
  (import (chezscheme) (only (theourgia ffi) file-append-unrecorded!))

  (meta define degeneracy-known
    '(structure-per-record structure-restored siblings-list sibling-order children-list path-holders replay-scan kept-prefix verdict-discoveries
      admission-judgements changed-files-reference slot-classified-once index-fork))

  ;; -> the names in TEXT, separated by commas, each a symbol; an empty name
  ;; or an unknown one refuses
  (meta define (degeneracy-names text form)
    (let loop ((i 0) (start 0) (out '()))
      (if (or (= i (string-length text)) (char=? (string-ref text i) #\,))
          (let* ((piece (substring text start i))
                 (name (string->symbol piece))
                 (out (cond ((string=? piece "")
                             (assertion-violation 'theourgia-degeneracy
                               "THEOURGIA_DEGENERACY names an empty check" form))
                            ((memq name degeneracy-known) (cons name out))
                            (else
                             (assertion-violation 'theourgia-degeneracy
                               "THEOURGIA_DEGENERACY names a check this library does not know"
                               piece degeneracy-known)))))
            (if (= i (string-length text))
                (reverse out)
                (loop (+ i 1) (+ i 1) out)))
          (loop (+ i 1) start out))))

  (meta define (degeneracy-prefix? prefix v)
    (and (>= (string-length v) (string-length prefix))
         (string=? (substring v 0 (string-length prefix)) prefix)))

  ;; THE CHECKS ON, in the known order, read once at this library's expansion
  (meta define degeneracy-on
    (let ((v (getenv "THEOURGIA_DEGENERACY")))
      (cond
        ((or (not v) (string=? v "") (string=? v "0")) '())
        ((string=? v "1") degeneracy-known)
        ((degeneracy-prefix? "only:" v)
         (let ((names (degeneracy-names (substring v 5 (string-length v)) v)))
           (filter (lambda (n) (memq n names)) degeneracy-known)))
        ((degeneracy-prefix? "all-but:" v)
         (let ((names (degeneracy-names (substring v 8 (string-length v)) v)))
           (filter (lambda (n) (not (memq n names))) degeneracy-known)))
        (else
         (assertion-violation 'theourgia-degeneracy
           "THEOURGIA_DEGENERACY is 1, only:<names> or all-but:<names>" v)))))

  ;; -> whether the check NAME (an identifier at a use) is on; an unknown name
  ;; refuses the use
  (meta define (degeneracy-named-on? form name)
    (let ((n (syntax->datum name)))
      (unless (memq n degeneracy-known)
        (syntax-violation #f "a degeneracy check this library does not know" form name))
      (and (memq n degeneracy-on) #t)))

  ;; (degeneracy-definitions <definition> ...): the definitions, when any
  ;; check is on
  (define-syntax degeneracy-definitions
    (lambda (x)
      (syntax-case x ()
        ((_ form ...) (if (pair? degeneracy-on) #'(begin form ...) #'(begin))))))

  ;; (degeneracy-check <name> <expression> ...): evaluated for effect when the
  ;; check <name> is on.
  ;;
  ;; A CONDITION LEAVING THE EXPRESSIONS IS A RED LINE WHATEVER THE CALLER
  ;; DOES WITH IT. The verbs guard what they call (rpc-dispatch answers a raise
  ;; as an error answer, the verdict's routes as a conservative one), so a
  ;; violation raised alone reads as an ordinary refusal. Here, in the one
  ;; place every check passes through, the condition is first written on the
  ;; console's error port as a line the runner counts as a failure (a line
  ;; beginning FAIL, run-fixtures.sh), and then passed on unchanged: the same
  ;; object, by raise-continuable, so a continuable raise stays continuable
  ;; and a guard outside receives what it received before. Anything raised
  ;; there counts, a file error while a reference is computed too: the body
  ;; runs only under the switch, so it is a raise the product alone would not
  ;; have made. The check's name is written into the handler by the
  ;; expansion, not looked up through a parameter: a parameter is shared by
  ;; the actors of one scheduler, and a body can yield (its file I/O does).
  ;; Off, the use expands to the same `(if #f #f)` as before.
  (define-syntax degeneracy-check
    (lambda (x)
      (syntax-case x ()
        ((_ name e ...)
         (identifier? #'name)
         (if (degeneracy-named-on? x #'name)
             #'(begin (degeneracy-announcing 'name (lambda () e ... (if #f #f))) (if #f #f))
             #'(if #f #f))))))

  ;; -> THUNK's value; a condition raised in it is announced as check NAME's
  ;; and passed on (degeneracy-check above).
  ;; NOTHING THE ANNOUNCE DOES CAN LEAVE IN THE VIOLATION'S PLACE: the promise
  ;; is kept here, where it is made, and not print by print. The text is built
  ;; from the violation's message and irritants, and writing them can raise (a
  ;; record whose writer raises, a message that is not a string); then the
  ;; check's fallback line is announced in its place, so the violation is still
  ;; a failure line and a witness line with its check's name. The fallback is
  ;; made of a symbol's name and a literal, and goes through the same two
  ;; guarded writes, so it cannot raise.
  (define (degeneracy-announcing name thunk)
    (with-exception-handler
      (lambda (c)
        (guard (e (#t (degeneracy-announce-lost! name)))
          (degeneracy-announce! name c))
        (raise-continuable c))
      thunk))

  ;; the line of a violation whose own text could not be written
  (define (degeneracy-announce-lost! name)
    (let ((line (string-append "FAIL degeneracy: " (symbol->string name)
                               ": (the violation's text could not be written)")))
      (degeneracy-print! (string-append "\n" line "\n"))
      (degeneracy-witness! line)))

  ;; THE LINE: a newline first, so it begins a line whatever the process's
  ;; other port left unfinished where the two are merged into one output;
  ;; then `FAIL degeneracy: <check>: <message> <irritant> ...`, the irritants
  ;; written, any newline in it made a space, so one violation is one line;
  ;; then a newline and a flush. A raised object that is not a condition with
  ;; a message is written in the message's place.
  (define (degeneracy-announce! name c)
    (let* ((text (call-with-string-output-port
                   (lambda (o)
                     (display "FAIL degeneracy: " o)
                     (display name o)
                     (display ": " o)
                     (if (and (condition? c) (message-condition? c))
                         (display (condition-message c) o)
                         (write c o))
                     (when (and (condition? c) (irritants-condition? c))
                       (for-each (lambda (i) (display " " o) (write i o)) (condition-irritants c))))))
           (line (list->string (map (lambda (ch) (if (char=? ch #\newline) #\space ch)) (string->list text)))))
      (degeneracy-print! (string-append "\n" line "\n"))
      (degeneracy-witness! line)))

  ;; THE ANNOUNCE'S PRINTS CANNOT REPLACE THE VIOLATION. TEXT is put on the
  ;; console's error port and flushed; a port that fails drops the text, and
  ;; nothing is raised: whatever the port does, the violation's own object is
  ;; what reaches the caller, and the witness write after the line is still
  ;; attempted. Both prints of the announce go through here, the line and the
  ;; diagnostic of a lost witness copy.
  (define (degeneracy-print! text)
    (guard (e (#t #f))
      (let ((port (console-error-port)))
        (put-string port text)
        (flush-output-port port))))

  ;; THE WITNESS: when THEOURGIA_DEGENERACY_WITNESS names a directory (the
  ;; runner names a fresh one per fixture, and a child inherits it), the same
  ;; line is also written into a file of this process's own there, named by
  ;; its process id, so a violation in a child whose error port nobody reads
  ;; is still counted by the runner. Read at the violation, not at expansion.
  ;; ONE WRITE PER VIOLATION (ffi's file-append-unrecorded!: the file opened
  ;; in append mode, the whole line put at once with no buffer, the file
  ;; closed, nothing noted); a second violation of the
  ;; process is a second line of the same file, and no two processes share a
  ;; file. A WRITE THAT FAILS DOES NOT LEAVE THE HANDLER and does not replace
  ;; the violation's condition: the guard drops the extra copy and says so in
  ;; one more line beginning FAIL on the console's error port, so the one case
  ;; in which a child's line is lost is not also silent; the printed line and
  ;; the raise stand.
  (define (degeneracy-witness! line)
    (let ((dir (getenv "THEOURGIA_DEGENERACY_WITNESS")))
      (when (and (string? dir) (> (string-length dir) 0))
        (guard (e (#t (degeneracy-print! (string-append "\nFAIL degeneracy: the witness could not be written: "
                                                        (call-with-string-output-port (lambda (o) (write dir o)))
                                                        "\n"))))
          (file-append-unrecorded! (string-append dir "/" (number->string (get-process-id)))
                                   (string->utf8 (string-append line "\n")))))))

  ;; (degeneracy-value <name> <on> <off>): <on> when the check is on; the other
  ;; is not compiled
  (define-syntax degeneracy-value
    (lambda (x)
      (syntax-case x ()
        ((_ name on off)
         (identifier? #'name)
         (if (degeneracy-named-on? x #'name) #'on #'off)))))

  ;; (degeneracy-active): any check on; (degeneracy-active <name>): that one
  (define-syntax degeneracy-active
    (lambda (x)
      (syntax-case x ()
        ((_) (if (pair? degeneracy-on) #'#t #'#f))
        ((_ name)
         (identifier? #'name)
         (if (degeneracy-named-on? x #'name) #'#t #'#f)))))

  ;; (degeneracy-checks-on): the names of the checks on, a quoted list
  (define-syntax degeneracy-checks-on
    (lambda (x)
      (syntax-case x ()
        ((k) (with-syntax ((names (datum->syntax #'k degeneracy-on))) #''names)))))

  ;; (degeneracy-known-checks): every name this library knows, a quoted list
  (define-syntax degeneracy-known-checks
    (lambda (x)
      (syntax-case x ()
        ((k) (with-syntax ((names (datum->syntax #'k degeneracy-known))) #''names)))))
)
