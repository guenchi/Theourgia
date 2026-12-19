#!r6rs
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

;; The MCP shell, driven the way a client drives it: a real process, JSON
;; lines in on stdin, JSON lines out on stdout.
;;
;; KEY: EVERY ROW HERE TALKS TO A CHILD PROCESS. A row that called the
;; shell's procedures would be testing the library and would say nothing
;; about framing, about stdio, or about what a client actually receives.

(import (chezscheme) (theourgia json)
        ;; NOTE: THE PRODUCT'S OWN SPAWN, used by MC-11's control to make a
        ;; child that nothing waits for -- the only way this fixture can
        ;; produce one, measured.
        (only (theourgia ffi) spawn-detached! reap-children!)
        ;; The catalogue itself, to say the stream verb is in it.
        (only (theourgia rpc) rpc-dispatch)
        ;; The P7 rows: the key directory the client derives.
        (only (theourgia client) socket-path store-key)
        ;; The shell's own option table, probed as data.
        (only (theourgia arguments) parse-arguments))
;; THE SHELL-PATH GUARD (expected.ss): the paths this file takes from outside are
;; checked before any shell command is built from them.
(include "expected.ss")

(define bad 0)
(define rows 0)
(define (want-1 label got expected)
  (set! rows (+ rows 1))
  (if (equal? got expected)
      (printf "ok ~a\n" label)
      (begin (set! bad (+ bad 1)) (printf "FAIL ~a: ~s WANT ~s\n" label got expected))))
;; NEVER: A RAISE INSIDE A ROW IS THAT ROW FAILING, not the file ending: a
;; fixture whose sixth row raises reports five passes and no failures.
(define-syntax caught
  (syntax-rules ()
    ((_ e0)
     (guard (e (#t (list 'RAISED (if (and (condition? e) (message-condition? e))
                                     (condition-message e) e))))
       e0))))
(include "signal-send.ss")
(define-syntax want
  (syntax-rules ()
    ((_ label got expect) (with-expected label expect (x) (want-1 label (caught got) (caught x))))))
;; A ROW WHOSE INSTRUMENT FAILED ITS OWN CONTROL IS NOT A READING OF THE
;; PRODUCT. It is counted, so the file's row count does not move with the
;; instrument, and it is printed VOID with the reason; it is not a failure.
(define (void-row label why)
  (set! rows (+ rows 1))
  (printf "VOID ~a: ~a\n" label why))

(define pid-text (number->string (get-process-id)))

;; SCRATCH PATHS LIVE UNDER THE RUNNER'S TWO ROOTS: files and
;; directories under THEOURGIA_TEST_ROOT, socket paths under
;; THEOURGIA_TEST_SOCK, which is short enough for one. Run alone, without
;; them, a path falls back to /tmp as it always did.
(define scratch-base
  (let ((v (getenv "THEOURGIA_TEST_ROOT")))
    (if (and (string? v) (> (string-length v) 0)) v "/tmp")))
(define socket-base
  (let ((v (getenv "THEOURGIA_TEST_SOCK")))
    (if (and (string? v) (> (string-length v) 0)) v "/tmp")))

(define here (string-append scratch-base "/mcpshell-" pid-text))
(define sock-here (string-append socket-base "/mcpshell-" pid-text))
(define libs (getenv "CHEZSCHEMELIBDIRS"))
(define exts (getenv "CHEZSCHEMELIBEXTS"))
(define shell "../mcp/server.sc")

;; The canonical path of a directory, asked of the shell rather than of
;; the library whose answer this file is checking.
(define (resolved-by-the-shell dir)
  (let ((out (string-append scratch-base "/mcpshell-resolve-" (number->string (get-process-id)) ".txt")))
    (system (string-append "cd " dir " && pwd -P > " out))
    (let ((t (call-with-input-file out get-string-all)))
      (if (and (string? t) (> (string-length t) 0))
          (substring t 0 (- (string-length t) 1))
          dir))))

(define (file-text path)
  (if (not (file-exists? path))
      ""
      (let ((t (call-with-input-file path get-string-all))) (if (string? t) t ""))))

(define (contains? text needle)
  (let ((n (string-length needle)) (m (string-length text)))
    (let loop ((i 0))
      (cond ((> (+ i n) m) #f)
            ((string=? (substring text i (+ i n)) needle) #t)
            (else (loop (+ i 1)))))))

;; ---- driving the shell -------------------------------------------------------
;;
;; NOTE: THE CHILD IS KEPT OPEN. Several rows need to send one frame, look at
;; what came back, and only then decide what to send next -- a helper that
;; wrote everything and read everything could not ask those questions.
(define (start-shell . options)
  (start-shell* (if (pair? options) (car options) (string-append here "/store"))
                (and (pair? options) (pair? (cdr options)) (cadr options))
                "" ""))

;; NOTE: `launch` goes before `scheme` (an `env ...` prefix: which
;; THEOURGIA_WRITER the shell sees), `extra` after the options the fixture
;; always passes. The shell is EXEC'd, so the pid the port answers is the
;; shell's own, which a derived writer carries.
(define (start-shell* store socket launch extra)
  (let* ((store store)
         ;; NEVER: THE RUN ROOT IS THE FIXTURE'S, NOT THE USER'S. The shell
         ;; now starts a daemon when it cannot reach one, and a daemon
         ;; puts its socket and its log under the run root -- which
         ;; defaults to `$HOME/.theourgia/run`. Measured before this
         ;; line existed: five runs of this file left THIRTY-THREE
         ;; directories in the real one, and fifteen daemons alive.
         ;; A fixture may not write there, and must not leave anything
         ;; running when it is done.
         (command (string-append
                    "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                    "THEOURGIA_RUN=" sock-here "/run exec " launch
                    "scheme --script " shell " --store " store
                    (if socket (string-append " --socket " socket) "")
                    extra
                    " 2>>" here "/shell.err")))
    (let-values (((to from errs pid) (open-process-ports command 'line (native-transcoder))))
      (list to from pid))))

(define (shell-in s) (car s))
(define (shell-pid s) (caddr s))
(define (shell-out s) (cadr s))

(define (send-frame! s text)
  (put-string (shell-in s) text)
  (put-string (shell-in s) "\n")
  (flush-output-port (shell-in s)))

(define (read-frame s) (get-line (shell-out s)))

(define (close-input! s) (close-port (shell-in s)))

;; One conversation: write these frames, close stdin, read every line.
(define (talk frames . options)
  (drain (apply start-shell options) frames))

(define (talk* frames store socket launch extra)
  (drain (start-shell* store socket launch extra) frames))

(define (drain s frames)
  (for-each (lambda (f) (send-frame! s f)) frames)
  (close-input! s)
  (let loop ((out '()))
    (let ((line (read-frame s)))
      (if (eof-object? line)
          (reverse out)
          (loop (cons line out))))))

(define hello
  (string-append "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":"
                 "{\"protocolVersion\":\"2025-11-25\",\"capabilities\":{},"
                 "\"clientInfo\":{\"name\":\"probe\",\"version\":\"1\"}}}"))
(define ready "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")

(define (parse line) (guard (e (#t 'unparseable)) (string->json line)))

;; What is left of an answer after the first occurrence of `marker`; the
;; part before it carries a store-specific writer name.
(define (tail-after text marker)
  (let ((n (string-length marker)) (m (string-length text)))
    (let loop ((i 0))
      (cond ((> (+ i n) m) text)
            ((string=? (substring text i (+ i n)) marker) (substring text (+ i n) m))
            (else (loop (+ i 1)))))))

(define (starts-with-text? text prefix)
  (and (string? text)
       (let ((n (string-length prefix)))
         (and (>= (string-length text) n) (string=? (substring text 0 n) prefix)))))

(define (field line . path)
  (let loop ((v (parse line)) (ks path))
    (cond ((eq? v 'unparseable) 'unparseable)
          ((null? ks) v)
          ((not v) #f)
          (else (loop (json-ref* v (car ks)) (cdr ks))))))

(define (code-of line) (field line "error" "code"))
;; isError AS WRITTEN, or `absent` (found in review): `field` answers #f
;; both for `"isError":false` and for no isError at all, so a row expecting
;; false would pass a result that dropped the member.
(define (is-error-of line)
  (let ((r (field line "result")))
    (if (and (pair? r) (assoc "isError" r)) (cdr (assoc "isError" r)) 'absent)))
(define (id-of line) (field line "id"))

(system (string-append "rm -rf " here " " sock-here "; mkdir -p " here "/store " sock-here))
(system (string-append
          "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
          "scheme --script ../core.sc init --store " here "/store > /dev/null 2>&1"))
(system (string-append
          "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
          "THEOURGIA_LOCAL=1 scheme --script ../core.sc insert --title MC-CANARY --store "
          here "/store > /dev/null 2>&1"))

;; ---- MC-lifecycle ------------------------------------------------------------
;;
;; NEVER: NOTHING IS SERVED BEFORE THE HANDSHAKE IS FINISHED, and the
;; handshake has two steps, not one. A shell that answered `tools/list`
;; after `initialize` but before the client's `notifications/initialized`
;; would be answering a client that has not said it is ready.
(let ((out (talk (list "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/list\"}"))))
  (want "MC-lifecycle tools/list before initialize is refused"
        (list (length out) (code-of (car out)))
        '(1 -32600)))

(let ((out (talk (list hello "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/list\"}"))))
  (want "MC-lifecycle and still refused between initialize and the ready notification"
        (list (length out) (code-of (cadr out)))
        '(2 -32600)))

(let ((out (talk (list hello))))
  (want "MC-lifecycle initialize pins the protocol version and offers tools"
        (list (field (car out) "result" "protocolVersion")
              (if (json-ref* (field (car out) "result" "capabilities") "tools") 'offers-tools 'no-tools))
        '("2025-11-25" offers-tools)))

(let ((out (talk (list hello ready "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/list\"}"))))
  (want "MC-lifecycle after the notification the catalogue is served"
        (list (length out)
              (if (vector? (field (cadr out) "result" "tools")) 'a-list-of-tools 'no-tools))
        '(2 a-list-of-tools)))

;; NEVER: AND THE NOTIFICATION ITSELF IS NEVER ANSWERED. Two frames in, two
;; answers out -- the middle one produced nothing, which is what the row
;; above counts.
(let ((out (talk (list hello ready hello))))
  (want "MC-lifecycle a second initialize is refused"
        (list (length out) (code-of (cadr out)))
        '(2 -32602)))

;; ---- MC-04 the envelope ------------------------------------------------------
;;
;; NEVER: SIX WAYS TO BE MALFORMED, AND NONE OF THEM DISPATCHES ANYTHING. Each
;; is refused by the shell, in the JSON-RPC error channel, before the
;; core is asked anything at all.
(define (call-with-arguments text)
  (string-append "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\"name\":"
                 "\"theourgia_outline\",\"arguments\":" text "}}"))

(let ((out (talk (list hello ready
                       (call-with-arguments "{}")
                       (call-with-arguments "{\"argv\":\"x\"}")
                       (call-with-arguments "{\"argv\":[],\"extra\":1}")
                       (call-with-arguments "{\"argv\":[4]}")
                       "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":4}"
                       "{\"jsonrpc\":\"2.0\",\"id\":true,\"method\":\"tools/list\"}"))))
  (want "MC-04 six malformed envelopes are each refused by the shell"
        (map code-of out)
        '(#f -32602 -32602 -32602 -32602 -32602 -32600)))

;; NEVER: AN UNKNOWN METHOD IS -32601, which is a different fact from a
;; malformed one and has to stay different.
(let ((out (talk (list hello ready "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"no/such\"}"))))
  (want "MC-04 an unknown method is method-not-found, not invalid-params"
        (code-of (cadr out)) -32601))

;; NEVER: A BROKEN LINE IS A PARSE ERROR, and the shell keeps going.
(let ((out (talk (list hello ready "{not json" "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"ping\"}"))))
  (want "MC-04 a line that is not JSON is a parse error and the session survives"
        (list (code-of (cadr out)) (id-of (caddr out)))
        '(-32700 8)))

;; NOTE: AN ID COMES BACK AS IT WENT OUT, in its own type. A client matches
;; replies by it, and a string that came back as a number would match
;; nothing.
(let ((out (talk (list hello ready
                       "{\"jsonrpc\":\"2.0\",\"id\":\"s-1\",\"method\":\"ping\"}"
                       "{\"jsonrpc\":\"2.0\",\"id\":42,\"method\":\"ping\"}"))))
  (want "MC-04 ids are echoed in the type they arrived in"
        (list (id-of (cadr out)) (id-of (caddr out)))
        '("s-1" 42)))

;; ---- MC-03 a core refusal is a successful result -----------------------------
;;
;; NEVER: THE COMMAND RAN AND WAS REFUSED, which is an answer. A shell that
;; turned it into a JSON-RPC error would be telling the client its
;; command could not be run.
;; The text a tool returned, dug out of the MCP result envelope.
(define (text-of line)
  (let ((content (field line "result" "content")))
    (if (and (vector? content) (> (vector-length content) 0))
        (let ((first (vector-ref content 0)))
          (or (json-ref* first "text") 'no-text))
        'no-content)))

(define (call-tool name argv)
  (string-append "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":"
                 (json->string name) ",\"arguments\":{\"argv\":" (json->string (list->vector argv)) "}}}"))

(let ((out (talk (list hello ready (call-tool "theourgia_read" '("nope.1"))))))
  (want "MC-03 a core refusal comes back as a successful text result"
        (list (is-error-of (cadr out))
              (if (contains? (text-of (cadr out)) "unknown-id") 'the-core-refusal
                  (list 'said (text-of (cadr out)))))
        '(#f the-core-refusal)))

;; ---- MC-03b the third route answers with the same items ---------------------
;;
;; NEVER: AND NOT BYTE FOR BYTE, BECAUSE IT CANNOT BE. The command line and
;; the thin client hand back the same bytes and a row elsewhere says so; the
;; shell wraps the same text in a JSON envelope, so the comparison that can
;; be made here is that the ITEMS are the ones the core produced -- an id and
;; a line number in a `match`. Claiming byte-for-byte across an envelope
;; would be a row that passed by measuring the envelope.
;;
;; The payload is required to be non-empty first. Three routes agreeing that
;; nothing was found is not agreement about anything.
(let* ((made (talk (list hello ready
                         (call-tool "theourgia_insert"
                                    (list "--title" "MCPSEEK" "--text" "a line holding mcpseek")))))
       (found (talk (list hello ready (call-tool "theourgia_grep" '("mcpseek"))))))
  (want "MC-03b CONTROL: the block was written through the shell"
        (if (contains? (text-of (cadr made)) "(ok") 'written
            (list 'said (text-of (cadr made))))
        'written)

  (want "MC-03b the shell answers grep with the core's items, id and line number"
        (let ((t (text-of (cadr found))))
          (list (contains? t "(match ")
                (contains? t "mcpseek")
                (contains? t "(items)")))
        (list #t #t #f)))

;; NEVER: AND IT BRANCHES ON THE TRANSPORT'S TAG, NOT ON THE TEXT. A core
;; answer whose text happens to READ like a transport failure is still an
;; answer -- this one is produced on purpose, and a shell that matched on
;; the words would turn it into a JSON-RPC error.
(let ((out (talk (list hello ready
                       (call-tool "theourgia_insert"
                                  '("--title" "(error transport-unknown (reason lost-answer))"))))))
  (want "MC-03 TWIN: a payload that reads like a transport failure is still a result"
        (list (is-error-of (cadr out))
              (if (starts-with-text? (text-of (cadr out)) "(ok") 'still-a-result
                  (list 'said (text-of (cadr out)))))
        '(#f still-a-result)))

;; ---- MC-argv-verbatim --------------------------------------------------------
;;
;; NEVER: EVERY BYTE OF EVERY ARGUMENT ARRIVES AS IT WAS SENT: leading and
;; trailing spaces, an empty string, a newline inside an argument, shell
;; metacharacters -- NEVER: nothing trimmed, normalised, split or expanded,
;; and NEVER: nothing handed to a shell on the way.
;;
;; NOTE: THE ORACLE IS THE COMMAND LINE, NEVER: NOT MY IDEA OF THE ANSWER.
;; Measured by getting it wrong first: this row compared the argument
;; against the listing and failed, because the core renders non-ASCII
;; with its own `\x…;` escapes -- the argument HAD arrived intact and the
;; expectation was a guess about somebody else's printer. The CLI runs
;; the same dispatcher, so "the same bytes as the CLI" is a question the
;; tree can answer.
(define (cli-answer-on store socket argv)
  (let ((out (string-append here "/cli-out2.txt")))
    (system (string-append
              "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
              "scheme --script ../core.sc " (car argv)
              (apply string-append (map (lambda (a) (string-append " " (shell-quote a))) (cdr argv)))
              " --store " store " --socket " socket " --wire > " out " 2>&1"))
    (file-text out)))

(define (cli-answer store argv)
  (let ((out (string-append here "/cli-out.txt")))
    (system (string-append
              "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' THEOURGIA_LOCAL=1 "
              "scheme --script ../core.sc " (car argv)
              (apply string-append
                     (map (lambda (a) (string-append " " (shell-quote a))) (cdr argv)))
              " --store " store " --wire > " out " 2>&1"))
    (file-text out)))

;; NOTE: SINGLE QUOTES, WITH THE ONE ESCAPE THAT WORKS INSIDE THEM. This is
;; the fixture handing bytes to a shell, NEVER: which is exactly what the
;; shell under test must never do -- the row would be worthless if the
;; comparison side mangled them.
(define (shell-quote a)
  (string-append "'"
                 (apply string-append
                        (map (lambda (c) (if (char=? c #\') "'\\''" (string c)))
                             (string->list a)))
                 "'"))

(let* ((odd "  \x6C49;\x5B57;\x1F600;  ")
       (meta "${MC_SENTINEL} $(printf changed) ; \"quoted\"")
       (newlined "one\ntwo")
       (cases (list odd meta newlined ""))
       (store2 (string-append here "/store2"))
       (store3 (string-append here "/store3")))
  (for-each
    (lambda (st)
      (system (string-append "rm -rf " st "; mkdir -p " st))
      (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                             "scheme --script ../core.sc init --store " st " > /dev/null 2>&1")))
    (list store2 store3))
  ;; KEY: `read <arg>` ON A FRESH STORE ECHOES THE ARGUMENT AND NOTHING
  ;; ELSE: `(error unknown-id "<arg>" (nearest ()))`. No writer name, no
  ;; hash, no sequence number -- so two routes into two different stores
  ;; are comparable, which is what an answer carrying ids is not.
  ;; Measured by trying the other way first: comparing `insert` answers
  ;; across two stores fails on the hashes, for a reason that has nothing
  ;; to do with argv.
  (let* ((through-mcp
           (let ((out (talk (cons hello
                                  (cons ready
                                        (map (lambda (a) (call-tool "theourgia_read" (list a)))
                                             cases)))
                            store2)))
             (map text-of (cdr out))))
         (through-cli (map (lambda (a) (cli-answer store3 (list "read" a))) cases)))
    (want "MC-argv-verbatim four awkward arguments reach the core as the CLI's do"
          (map (lambda (m c) (if (equal? m c) 'same-as-the-cli (list 'differ m c)))
               through-mcp through-cli)
          '(same-as-the-cli same-as-the-cli same-as-the-cli same-as-the-cli))
    ;; NEVER: AND ONE OF THEM IS PINNED LITERALLY. Two routes that agree can
    ;; agree about something wrong -- they share a dispatcher. The
    ;; expectation here comes from outside both: it is what the argument
    ;; is, spelled the way the core spells it back.
    ;; NOTE: THE SPELLING CHANGED WHEN ANSWERS BEGAN TO CARRY NON-ASCII
    ;; CHARACTERS THEMSELVES, AND THIS ROW IS THE RECORD OF IT.
    ;; It used to expect `\x6C49;\x5B57;\x1F600;`, because that is how the
    ;; core spelled a non-ASCII character back. Answers now carry the
    ;; characters themselves -- so this expectation is, more directly
    ;; than before, "what the argument is". A user-visible change, and
    ;; the one cell in this suite that states it literally.
    (want "MC-argv-verbatim and the echoed argument is exactly what was sent"
          (car through-mcp)
          "(error unknown-id \"  \x6c49;\x5b57;\x1f600;  \" (nearest ()))\n")
    ;; NEVER: NOBODY LET A SHELL SEE IT. `${MC_SENTINEL}` has a value in this
    ;; fixture's environment that would be visible if any layer had.
    (want "MC-argv-verbatim TWIN: no layer let a shell expand the argument"
          (if (exists (lambda (t) (and (string? t) (contains? t "EXPANDED-BY-A-SHELL")))
                      through-mcp)
              'A-SHELL-SAW-IT
              'nobody-expanded-it)
          'nobody-expanded-it)))

;; ---- MC-05 eval is a tool ----------------------------------------------------
;;
;; NEVER: `eval` IS LISTED, AND CALLING IT ANSWERS AN EVALUATION, which is not
;; what calling a verb that does not exist answers. Both halves changed when
;; the shell began to carry eval out as its own child: this row used to pin
;; that eval was absent and indistinguishable from nothing.
(let ((out (talk (list hello ready
                       "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/list\"}"
                       (call-tool "theourgia_eval" '("(+ 1 1)"))
                       (call-tool "theourgia_no_such_verb_at_all" '())))))
  (want "MC-05 eval is listed, calling it answers an evaluation as a result, and calling nothing is still unknown tool"
        (let ((names (let ((tools (field (cadr out) "result" "tools")))
                       (if (vector? tools)
                           (map (lambda (i) (json-ref* (vector-ref tools i) "name"))
                                (let loop ((i 0) (acc '()))
                                  (if (= i (vector-length tools)) (reverse acc)
                                      (loop (+ i 1) (cons i acc)))))
                           '()))))
          (list (if (member "theourgia_eval" names) 'listed 'ABSENT)
                (is-error-of (caddr out))
                (if (starts-with-text? (text-of (caddr out)) "(ok (values (2))") 'an-evaluation
                    (list 'said (text-of (caddr out))))
                (code-of (cadddr out))))
        '(listed #f an-evaluation -32602)))

;; ---- MC-05s the stream verb is in the catalogue and is not a tool ------------
;;
;; ONE ASSERTION, TWO HALVES: the shell lists only verbs routed
;; daemon or child, and `subscribe` is routed stream. "No subscribe tool"
;; alone is green on a tree without the verb at all; with the entry in the
;; catalogue it says the shell filters it.
(let* ((cat-home (string-append (or (getenv "THEOURGIA_TEST_ROOT") "/tmp") "/mcs-cat-" (number->string (get-process-id))))
       (_ (system (string-append "rm -rf " cat-home "; mkdir -p " cat-home "/store")))
       (_ (rpc-dispatch (string-append cat-home "/store") '(init) "test"))
       (described (rpc-dispatch (string-append cat-home "/store") '(describe) "test"))
       (entry (let ((vs (and (pair? described) (assq 'verbs (cdr described))))) (and vs (assq 'subscribe (cdr vs)))))
       (out (talk (list hello ready "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/list\"}")))
       (names (let ((tools (field (cadr out) "result" "tools")))
                (if (vector? tools)
                    (map (lambda (i) (json-ref* (vector-ref tools i) "name"))
                         (let loop ((i 0) (acc '())) (if (= i (vector-length tools)) (reverse acc) (loop (+ i 1) (cons i acc)))))
                    '()))))
  (want "MC-05s subscribe is in the catalogue, routed stream, and the shell offers no subscribe tool"
        (list (and entry (cadr (assq 'route (cdr entry)))) (if (member "theourgia_subscribe" names) 'OFFERED 'not-offered))
        '(stream not-offered)))

;; ---- MC-06 which route served it ---------------------------------------------
;;
;; NEVER: THREE WAYS FOR A SOCKET NOT TO BE THERE, AND THE SHELL STARTS A
;; DAEMON RATHER THAN SERVING THEM ITSELF. NOTE: THIS ROW USED TO SAY THE
;; OPPOSITE -- "served locally, three ways" -- and it was right about the
;; shell that then existed: with no daemon it dispatched in its own
;; process, which meant every shell loaded the whole core to answer its
;; first call. That is the cost the split exists to avoid, so the shell
;; now starts a daemon the way the command line does (§7.6.50).
;;
;; NOTE: Each answer must still be the real one, so a shell that refused
;; instead of starting one fails on the content rather than on a tag. The
;; path held by a REGULAR FILE is the one that cannot be served at all --
;; a daemon cannot bind there -- so it is the one that must come back
;; unavailable, and its file must survive.
(let* ((nothing (string-append sock-here "/no-socket-here"))
       (regular (string-append sock-here "/a-regular-file"))
       (folder  (string-append sock-here "/a-directory")))
  (system (string-append "printf keep > " regular "; mkdir -p " folder))
  (let ((answers
          (map (lambda (path)
                 (let ((out (talk (list hello ready (call-tool "theourgia_outline" '()))
                                  (string-append here "/store") path)))
                   (text-of (cadr out))))
               (list nothing))))
    (want "MC-06 an empty socket path gets a daemon, and the answer is the real one"
          (map (lambda (t) (if (starts-with-text? t "(ok (text") 'answered (list 'said t)))
               answers)
          '(answered))
    ;; NEVER: AND A PATH A DAEMON CANNOT TAKE IS REPORTED, NOT WORKED AROUND.
    ;; Neither a regular file nor a directory can be bound; the old shell
    ;; answered anyway by running the verb itself, which is exactly the
    ;; fallback that is gone. What must NOT happen is a silent success.
    ;;
    ;; NOTE: BOTH KINDS, because they fail at different places -- the file
    ;; is refused by the daemon's own check on what is already at the
    ;; path, the directory by `bind` itself -- and a build that handled
    ;; one and not the other would pass a row that named only one.
;; ---- MC-07 what the shell says when no server could be started -----------
    ;;
    ;; NEVER: "EXECUTION MAY BE UNKNOWN" IS FALSE HERE, and it is what the
    ;; shell used to say. A server that would not start means the frame
    ;; never went out, so nothing ran -- and the only useful fact anyone
    ;; had, the server's own reason, was thrown away. The command-line
    ;; client relays that reason verbatim; the shell said something untrue
    ;; instead.
    ;;
    ;; NOTE: IT IS `tools/list` THAT SHOWS THIS, not a tool call: the shell
    ;; asks the server for its catalogue before it can turn a tool name
    ;; into a verb, so a server that will not start is met at that step.
    ;; The shape is the shell's ERROR -32000 "core did not
    ;; start", and the server's own reason is the refusal object's kind.
    (want "MC-07 a server that would not start is reported in its own words"
          (let* ((out (talk (list hello ready
                                  "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/list\"}")
                            (string-append here "/store") regular))
                 (line (cadr out)))
            (list (field line "error" "code") (field line "error" "message")
                  (field line "error" "data" "kind")))
          '(-32000 "core did not start" "serve-path-occupied"))

    ;; NEVER: AND THE TWIN: the sentence about an unknown outcome still exists,
    ;; for the case where it is true. Without this row the one above is
    ;; passed by a shell that simply stopped saying "unknown" -- and a
    ;; request that WAS sent and then lost must keep saying so.
    ;;
    ;; NOTE: THE PEER HERE READS THE FRAME AND CLOSES, which is "sent, then
    ;; lost" with nothing else in it. Written first with the fault
    ;; injector that parks a request, this row failed for a reason of the
    ;; injector's own and told me nothing about the shell.
    (let ((lostsock (string-append sock-here "/lost.sock"))
          (lostpeer (string-append here "/lost.sc")))
      (call-with-output-file lostpeer
        (lambda (port)
          (for-each (lambda (l) (display l port) (newline port))
            (list "(import (chezscheme) (theourgia sched) (theourgia net))"
                  "(start-scheduler"
                  "  (lambda ()"
                  (string-append "    (listen! \"" lostsock "\" 16)")
                  "    (let serve ()"
                  "      (receive (after 20000 (exit 0))"
                  "               (`(accepted ,ref) (conn-read-start! ref) (serve))"
                  ;; NEVER: THE BYTES ARE READ AND THEN THE CONNECTION CLOSES.
                  ;; Reading first is what makes this "the request
                  ;; arrived", not "the dial failed".
                  "               (`(data ,r ,bv) (conn-close! r) (serve))"
                  "               (`(eof ,r) (serve))"
                  "               (`#(DOWN ,w ,y) (serve))))))"))))
      (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                             "scheme --script " lostpeer " > /dev/null 2>&1 &"))
      (let up ((k 0))
        (cond ((file-exists? lostsock) 'up)
              ((> k 300) 'never)
              (else (system "sleep 0.05") (up (+ k 1)))))
      (let* ((out (talk (list hello ready
                              "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/list\"}")
                        (string-append here "/store") lostsock))
             (message (field (cadr out) "error" "message")))
        (system (string-append "pkill -f " lostpeer " 2>/dev/null"))
        (want "MC-07 TWIN: an answer lost after the request went out is still unknown"
              (if (and (string? message) (contains? message "may be unknown"))
                  'still-unknown
                  (list 'said message))
              'still-unknown)))

    (want "MC-06 a socket path that a daemon cannot take is not served"
          (map (lambda (path)
                 (let ((out (talk (list hello ready (call-tool "theourgia_outline" '()))
                                  (string-append here "/store") path)))
                   (if (starts-with-text? (text-of (cadr out)) "(ok (text")
                       (list 'SERVED-ANYWAY (text-of (cadr out)))
                       'not-served)))
               (list regular folder))
          '(not-served not-served))
    ;; NEVER: AND THE REGULAR FILE IS STILL THERE. Falling back must not mean
    ;; tidying up something that is not ours.
    (want "MC-06 TWIN: the regular file on the socket path was left alone"
          (file-text regular) "keep")))

;; ---- MC-daemon-reach ---------------------------------------------------------
;;
;; KEY: THIS IS THE ROW THE DAEMON DELIVERIES CARRIED AS A RISK. The Python
;; shell spoke an envelope the Scheme daemon does not answer, so with a
;; daemon running MCP was unavailable -- measured then as
;; `(error transport-invalid-answer)`. This row is what closes it.
;;
;; NEVER: THREE WITNESSES, because the answer alone proves nothing: the same
;; verb answers the same way locally, which is the entire point of having
;; two routes. So the row also reads the DAEMON's own record that it
;; dispatched, and the SHELL's own trace for the absence of a local
;; store open.
(let* ((dstore (string-append here "/dstore"))
       (dsock (string-append sock-here "/d.sock"))
       (runner (string-append here "/serve.sc"))
       (dlog (string-append here "/daemon.log"))
       (shell-err (string-append here "/shell.err")))
  (system (string-append "rm -rf " dstore " " dsock "; mkdir -p " dstore))
  (call-with-output-file runner
    (lambda (port)
      (for-each (lambda (l) (display l port) (newline port))
        (list "(import (chezscheme) (theourgia daemon) (theourgia rpc))"
              (string-append "(rpc-dispatch \"" dstore "\" '(init) \"tester\")")
              (string-append "(rpc-dispatch \"" dstore "\" '(insert \"--title\" \"ONLY-IN-THE-DAEMON\") \"tester\")")
              (string-append "(serve \"" dstore "\" \"" dsock "\")")))))
  (system (string-append "THEOURGIA_TRACE=1 CHEZSCHEMELIBDIRS=" libs
                         " CHEZSCHEMELIBEXTS='" exts "' scheme --script " runner
                         " > " dlog " 2>&1 &"))
  (let up ((k 0))
    (cond ((file-exists? dsock) 'up)
          ((> k 200) 'never)
          (else (system "sleep 0.05") (up (+ k 1)))))
  (system (string-append "rm -f " shell-err))
  (let* ((out (talk (list hello ready (call-tool "theourgia_outline" '())) dstore dsock))
         (text (text-of (cadr out))))
    (system (string-append "pkill -f " runner " 2>/dev/null"))
    (want "MC-daemon-reach the shell reaches a Scheme daemon, and three things say so"
          (list (if (contains? text "ONLY-IN-THE-DAEMON") 'the-daemons-answer (list 'said text))
                (if (contains? (file-text dlog) "daemon-dispatch") 'the-daemon-dispatched-it 'NO-DISPATCH)
                (if (contains? (file-text shell-err) "log-open") 'ALSO-RAN-LOCALLY 'no-local-open))
          '(the-daemons-answer the-daemon-dispatched-it no-local-open))))

;; ---- MC-frame-limit ----------------------------------------------------------
;;
;; NEVER: THE LIMIT IS IN BYTES AND IT COUNTS THE TERMINATOR. A frame of
;; exactly a mebibyte is legal; one byte more is refused -- and refused
;; without being parsed, so nothing is dispatched.
(let* ((big (string-append here "/big.json"))
       (out (string-append here "/big.out")))
  (system (string-append
            "python3 - <<'EOF'\n"
            "pad = 'x' * (1024*1024 - len('{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"pad\":\"\"}') - 1 + 1)\n"
            "open('" big "','w').write('{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"pad\":\"' + pad + '\"}\\n')\n"
            "EOF\n"))
  (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                         "scheme --script " shell " --store " here "/store < " big
                         " > " out " 2>/dev/null"))
  (want "MC-frame-limit a frame past the limit is refused, not parsed"
        (let ((answer (file-text out)))
          (list (if (contains? answer "-32600") 'refused (list 'said answer))
                (if (contains? answer "result") 'AND-ALSO-ANSWERED 'nothing-else)))
        '(refused nothing-else)))

;; ---- a daemon whose first writer request parks ---------------------------
;;
;; NOTE: THE PAUSE HAS TO YIELD, NEVER: not block. A probe that slept on the
;; scheduler's thread would stop everything, and then a shell that
;; answered calls concurrently would look serial too -- the row would
;; pass against the implementation it exists to refuse. The daemon's
;; `writer-hold` seam parks inside a lock with `sleep-ms`, which yields.
(define (start-parking-daemon! tag)
  (let* ((dstore (string-append here "/" tag "-store"))
         (dsock (string-append sock-here "/" tag ".sock"))
         (runner (string-append here "/" tag ".sc"))
         (dlog (string-append here "/" tag ".log")))
    (system (string-append "rm -rf " dstore " " dsock "; mkdir -p " dstore))
    (call-with-output-file runner
      (lambda (port)
        (for-each (lambda (l) (display l port) (newline port))
          (list "(import (chezscheme) (theourgia daemon) (theourgia rpc))"
                (string-append "(rpc-dispatch \"" dstore "\" '(init) \"tester\")")
                (string-append "(serve \"" dstore "\" \"" dsock "\")")))))
    (system (string-append "THEOURGIA_INJECT=on THEOURGIA_FAULT=writer-hold@conn "
                           "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                           "scheme --script " runner " > " dlog " 2>&1 &"))
    (let up ((k 0))
      (cond ((file-exists? dsock) 'up)
            ((> k 200) 'never)
            (else (system "sleep 0.05") (up (+ k 1)))))
    (list dstore dsock runner dlog)))

(define (now-ms) (real-time))

;; ---- MC-serial ---------------------------------------------------------------
;;
;; NEVER: ONE CALL AT A TIME. Both frames are written before either is
;; answered, and the slow one was sent first: a shell that served them
;; concurrently would answer the fast one first, because the slow one is
;; parked for a second and a half.
(let* ((d (start-parking-daemon! "serial"))
       (s (start-shell (car d) (cadr d))))
  (send-frame! s hello)
  (send-frame! s ready)
  (read-frame s)
  (send-frame! s (call-tool "theourgia_drafts" '("--writer" "w1")))
  (send-frame! s (call-tool "theourgia_outline" '()))
  (let* ((t0 (now-ms))
         (first (read-frame s))
         (t1 (now-ms))
         (second (read-frame s)))
    (close-input! s)
    ;; NEVER: AND SOMEBODY ELSE COULD GET ON WITH IT. While the first call was
    ;; parked, an independent caller reached the same daemon -- so "the
    ;; second answer waited" is a fact about this shell's serialisation,
    ;; NEVER: not about a daemon that had stopped.
    (let ((elsewhere (cli-answer-on (car d) (cadr d) (list "outline"))))
      (system (string-append "pkill -f " (caddr d) " 2>/dev/null"))
      (want "MC-serial the slow call is answered before the fast one is started"
            (list (if (> (- t1 t0) 900) 'the-first-took-its-time (list 'at (- t1 t0)))
                  (if (starts-with-text? (text-of first) "(ok (items") 'the-slow-one-first
                      (list 'first-said (text-of first)))
                  (if (starts-with-text? (text-of second) "(ok (text") 'then-the-fast-one
                      (list 'second-said (text-of second)))
                  (if (starts-with-text? elsewhere "(ok") 'and-the-daemon-served-others
                      (list 'elsewhere elsewhere)))
            '(the-first-took-its-time the-slow-one-first then-the-fast-one
              and-the-daemon-served-others)))))

;; ---- MC-eof-drain ------------------------------------------------------------
;;
;; NEVER: A CALL THAT HAS BEEN ACCEPTED IS ANSWERED, even though the client
;; has gone. NOTE: The row closes stdin while the call is parked -- after the
;; frame is in, before the answer is out -- which is the only window in
;; which "drain" means anything.
(let* ((d (start-parking-daemon! "eofdrain"))
       (s (start-shell (car d) (cadr d))))
  (send-frame! s hello)
  (send-frame! s ready)
  (read-frame s)
  (send-frame! s (call-tool "theourgia_drafts" '("--writer" "w1")))
  (system "sleep 0.3")
  (close-input! s)
  (let* ((answer (read-frame s))
         (after (read-frame s)))
    (system (string-append "pkill -f " (caddr d) " 2>/dev/null"))
    (want "MC-eof-drain a call in flight is answered after stdin closes, then the shell ends"
          (list (if (starts-with-text? (text-of answer) "(ok (items")
                    'the-parked-call-was-answered
                    (list 'said (text-of answer)))
                (if (eof-object? after) 'and-then-it-ended (list 'said-more after)))
          '(the-parked-call-was-answered and-then-it-ended))))

;; ---- MC-envelope-shared ------------------------------------------------------
;;
;; NEVER: THE SHELL AND THE COMMAND LINE SEND THE SAME ENVELOPE, and the row
;; reads the BYTES rather than trusting that both call the same
;; procedure. A controlled listener records what arrives; the two routes
;; are driven at it in turn and what they sent is compared.
;;
;; NOTE: THE CAPTURE IS WHY THIS IS A ROW AND NOT A GREP. "Both call
;; `request-frame`" is a fact about today's source; "both sent these
;; bytes" is a fact about the programs. The seed that proves it: give
;; `request-frame` an extra field, and both captures must change.
(let* ((csock (string-append sock-here "/capture.sock"))
       (cstore (string-append here "/store"))
       (peer (string-append here "/capture.sc"))
       (seen-cli (string-append here "/seen-cli.txt"))
       (seen-mcp (string-append here "/seen-mcp.txt")))
  (define (start-capture! into)
    (system (string-append "rm -f " csock " " into))
    (call-with-output-file peer
      (lambda (port)
        (for-each (lambda (l) (display l port) (newline port))
          ;; NEVER: THE PEER ANSWERS `describe` BEFORE IT CAPTURES ANYTHING.
          ;; The shell asks for the catalogue before it can turn a tool
          ;; name into a verb, so the FIRST frame it sends is always
          ;; `describe` -- and a peer that recorded the first frame and
          ;; hung up recorded that, then never saw the tool request at
          ;; all. Measured: this row compared the CLI's `read` envelope
          ;; against the shell's `describe` envelope and reported that
          ;; the two routes disagreed, which was true and about nothing.
          ;;
          ;; NOTE: The catalogue it answers with is the smallest one that
          ;; contains the tool this row calls. It is a STAND-IN for the
          ;; server, and the rows about what the real catalogue holds are
          ;; in `describe.sc`; what is being measured here is only the
          ;; bytes of the request that follows.
          (list "(import (chezscheme) (theourgia sched) (theourgia net))"
                (string-append
                  ;; NOTE: THE STUB CARRIES EVERY FIELD THE SHELL READS, and
                  ;; `route` was added to that list after this was written.
                  ;; Without it the shell correctly dropped the verb --
                  ;; a tool it cannot carry out is not offered -- so no
                  ;; tool call followed and the capture came back empty.
                  ;; A stand-in stops standing in the moment the thing it
                  ;; models grows a field.
                  "(define catalogue-reply (string->utf8 "
                  "\"(answer (stdout \\\"(ok (verbs (read (usage (read <id>)) "
                  "(description \\\\\\\"Read a block.\\\\\\\") (protocol #f) "
                  "(route daemon))) "
                  "(protocol \\\\\\\"P\\\\\\\"))\\n\\\") (stderr \\\"\\\") "
                  "(exit 0))\n\"))")
                ;; NEVER: WHICH FRAME TO ANSWER IS DECIDED BY WHAT IT IS, not
                ;; by whether it is the first. Written as "answer the
                ;; first, record the second" this swallowed the COMMAND
                ;; LINE's request: the CLI never asks for a catalogue, so
                ;; its first frame is the one that was supposed to be
                ;; recorded, and the capture came back empty while the
                ;; shell's side looked fine.
                "(define (asks-to-describe? bv)"
                "  (let* ((t (utf8->string bv)) (n (string-length t)))"
                "    (let loop ((i 0))"
                "      (cond ((> (+ i 8) n) #f)"
                "            ((string=? (substring t i (+ i 8)) \"describe\") #t)"
                "            (else (loop (+ i 1)))))))"
                "(start-scheduler"
                "  (lambda ()"
                (string-append "    (listen! \"" csock "\" 16)")
                "    (let serve ((answered #f))"
                "      (receive (after 20000 (exit 0))"
                "               (`(accepted ,ref) (conn-read-start! ref) (serve answered))"
                (string-append
                  "               (`(data ,r ,bv)"
                  "                (if (asks-to-describe? bv)"
                  "                    (begin (conn-write! r catalogue-reply 'last)"
                  "                           (serve #t))"
                  "                    (begin (call-with-output-file \"" into
                  "\" (lambda (p) (put-string p (utf8->string bv))) 'truncate)"
                  "                           (conn-close! r) (serve answered))))")
                "               (`(written ,r ,t ,st) (conn-close! r) (serve answered))"
                "               (`(eof ,r) (serve answered))"
                "               (`#(DOWN ,w ,y) (serve answered))))))")))
      'truncate)
    (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                           "scheme --script " peer " > /dev/null 2>&1 &"))
    (let up ((k 0))
      (cond ((file-exists? csock) 'up)
            ((> k 200) 'never)
            (else (system "sleep 0.05") (up (+ k 1))))))

  ;; NOTE: BOTH ROUTES NAME THE WRITER `w`, EACH THE WAY IT TAKES ONE. The
  ;; shell never sends writer #f: without a writer it derives one for its
  ;; session, which the command line does not, and the two envelopes would
  ;; differ in that one field for a reason this row is not about. The
  ;; command line's envelope carries only its `--writer` option (it does not
  ;; read THEOURGIA_WRITER), and that option stays in its arguments; so the
  ;; command line is given `--writer w`, and the shell is started with
  ;; `--writer w` and called with the same arguments.
  (start-capture! seen-cli)
  (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                         "scheme --script ../core.sc read x.1 --writer w --wire --store " cstore
                         " --socket " csock " > /dev/null 2>&1"))
  (system (string-append "pkill -f " peer " 2>/dev/null"))
  (start-capture! seen-mcp)
  (talk* (list hello ready (call-tool "theourgia_read" '("x.1" "--writer" "w"))) cstore csock "env -u THEOURGIA_WRITER " " --writer w")
  (system (string-append "pkill -f " peer " 2>/dev/null"))

;; NOTE: THE COMMAND LINE IS DRIVEN WITH `--wire` HERE, and that is not a
  ;; convenience. The envelope now carries the MODE the caller wants its
  ;; answer rendered in, and the shell always wants `wire` because it
  ;; parses what comes back. A CLI run without `--wire` therefore sends a
  ;; genuinely different envelope -- measured, the two differed in that
  ;; one field and in nothing else -- and comparing them would be asking
  ;; two callers who want different things to say the same thing.
  ;; NOTE: ALL BUT THE VERSION, UNTIL 2b. The shell asks for version 2 (a
  ;; client that understands keepalives); the command line here is core.sc's
  ;; forwarding, which stays at version 1 until Landing 2b moves it to 2.
  ;; The bytes are compared whole but for that one digit: the command line's
  ;; must be "(request 1 " and the shell's "(request 2 ", and everything
  ;; after those eleven characters, the terminator included, must be the
  ;; same. The tag is in the compared prefix, so a datum under another tag
  ;; fails, and so does one cut short; the two forged cases are run through
  ;; the same comparison here and must fail. When 2b lands, core = 1 goes
  ;; red: that is this row's reminder to compare the bytes whole again.
  (want "MC-envelope-shared the shell and the command line put the same envelope on the wire, but for the version: the shell's 2, the command line's (core forwarding's) 1 until 2b"
        (let* ((a (file-text seen-cli)) (b (file-text seen-mcp))
               (n 11)
               (same-but-version?
                 (lambda (cli shell)
                   (and (>= (string-length cli) n) (>= (string-length shell) n)
                        (string=? (substring cli 0 n) "(request 1 ")
                        (string=? (substring shell 0 n) "(request 2 ")
                        (string=? (substring cli n (string-length cli)) (substring shell n (string-length shell))))))
               (tail (if (>= (string-length b) n) (substring b n (string-length b)) "")))
          (list (if (> (string-length a) 0) 'the-cli-sent-something (list 'cli a))
                (if (same-but-version? a b) 'and-the-rest-is-the-same (list 'differ a b))
                (same-but-version? (string-append "(wrong 1 " tail) b)
                (same-but-version? (string-append "(request 1 " (if (> (string-length tail) 0) (substring tail 0 (- (string-length tail) 1)) "")) b)))
        '(the-cli-sent-something and-the-rest-is-the-same #f #f))

  ;; NEVER: AND IT IS THE ENVELOPE THE DAEMON PARSES, spelled out here once so
  ;; that "both sent the same thing" cannot be satisfied by both sending
  ;; the same wrong thing.
  ;; NOTE: THE FIELDS ARE SPELLED OUT, INCLUDING THE ONE THAT IS #f.
  ;; `stdin` is absent here as a VALUE and not by being left out: an
  ;; envelope whose length varied with what the caller happened to
  ;; have would be one the reader had to guess about. The writer is the one
  ;; both routes were given, `w`, and a build that started omitting the
  ;; field would fail here rather than at the far end of a parse.
  ;; NOTE: THE STORE TRAVELS BY ITS RESOLVED NAME, so the expectation is the
  ;; resolved one -- and it is resolved by the SHELL, not by the library
  ;; under test. Asking `client.sc` what it would produce would compare
  ;; this file's copy of the rule with the rule itself and agree with any
  ;; answer. (`/tmp` is a symlink on this platform, which is what makes
  ;; the two spellings differ at all.)
  ;; NOTE: THE DIRECTORY IS IN THE ENVELOPE NOW, and it is this fixture's own,
  ;; resolved by the shell rather than by the library under test.
  (want "MC-envelope-shared and the bytes are the request envelope, terminator and all"
        (file-text seen-mcp)
        (string-append "(request 2 \"" (resolved-by-the-shell cstore) "\" \""
                       (or (getenv "THEOURGIA_ACTOR") (getenv "USER") "cli")
                       "\" \"w\" wire \"" (resolved-by-the-shell ".") "\" #f read \"x.1\" \"--writer\" \"w\")\n")))

;; ---- MC-08 two ways a well-formed request was mishandled --------------------
;;
;; NEVER: "PRESENT AND false" IS NOT "ABSENT". The parser answered #f for both
;; a missing `params` key and one whose value is `false`, so
;; `params: false` -- which the protocol does not allow -- was read as no
;; params and the call SUCCEEDED.
(let ((out (talk (list hello ready
                       "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/list\",\"params\":false}"))))
  (want "MC-08 params given as false is refused, not read as absent"
        (code-of (cadr out))
        -32602))

;; NEVER: AND THE TWIN: no params at all is still fine, which is how every
;; ordinary listing arrives.
(let ((out (talk (list hello ready
                       "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/list\"}"))))
  (want "MC-08 TWIN: a listing with no params is still served"
        (if (field (cadr out) "result" "tools") 'served (list 'said (cadr out)))
        'served))

;; ONLY A CURSOR ASKS FOR A PAGE: a client may send params with no cursor (an
;; empty object, or a cursor that is null), and that is the whole listing; a
;; cursor with a value is refused, there being one page.
(let ((out (talk (list hello ready
                       "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/list\",\"params\":{}}"
                       "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/list\",\"params\":{\"cursor\":null}}"
                       "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/list\",\"params\":{\"cursor\":\"x\"}}"
                       "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"progressToken\":1}}}"))))
  (want "MC-08b a listing whose params are {} is served"
        (if (field (list-ref out 1) "result" "tools") 'served (list 'said (list-ref out 1)))
        'served)
  (want "MC-08b a listing whose cursor is null is served"
        (if (field (list-ref out 2) "result" "tools") 'served (list 'said (list-ref out 2)))
        'served)
  (want "MC-08b a listing with a cursor value is refused -32602, no pagination"
        (list (code-of (list-ref out 3)) (field (list-ref out 3) "error" "message"))
        '(-32602 "Pagination is not available"))
  (want "MC-08b a listing whose params carry other members and no cursor is served"
        (if (field (list-ref out 4) "result" "tools") 'served (list 'said (list-ref out 4)))
        'served))


;; ---- MC-11 collecting the children a start leaves behind -----------------
;;
;; NEVER: WHAT THIS ROW CAN ESTABLISH, AND WHAT IT CANNOT. `spawn-detached!`
;; answers a pid and nothing waits for it, so a started process that exits
;; stays in the table until someone collects it -- measured by the review
;; on the primitive itself, with `/usr/bin/true` and `waitpid`. The shell
;; now collects before every call.
;;
;; NEVER: THE SHELL'S OWN ACCUMULATION COULD NOT BE PRODUCED FROM OUTSIDE, and
;; a row claiming it would be green for a reason that is not the claim.
;; Measured twice while writing this, sampling every two seconds across a
;; whole call: the shell had NO children at all. A start happens only when
;; the connect fails with an errno that means "nobody is listening"; a
;; socket path holding a regular file answers ENOTSOCK, which is `not-sent`
;; and starts nothing, and a path the client cannot use is refused before
;; spawning. When a start does happen the daemon binds and stays alive,
;; so it is a child and not a corpse. The case that leaves corpses is the
;; lock race -- two starts, the loser exiting at once -- which this fixture
;; cannot hold still.
;;
;; NOTE: SO THE ROW BELOW IS ABOUT THE COUNTING, NOT ABOUT THE SHELL. It
;; proves the instrument can see an uncollected child; the claim that the
;; shell does not accumulate them rests on the review's measurement of the
;; primitive and on reading `ask`, and is written up as such in the
;; delivery notes rather than dressed as a measurement here.
(begin
  ;; NOTE: THE INSTRUMENT IS `reap-children!` ITSELF, not a `ps` line. Asked
  ;; as `ps -o stat=,ppid=`, the listing covers only the processes of the
  ;; asking terminal, so in a suite with no terminal it answered zero while
  ;; a child was demonstrably there -- measured, this row read BLIND in the
  ;; same run in which collecting took one away. A reading that depends on
  ;; where the suite was started from is not a reading.
  (want "MC-11 a child that nothing waited for is collected, and counted"
        (begin
          (spawn-detached! (list "/usr/bin/true"))
          (system "sleep 1")
          (let* ((took (reap-children!))
                 (again (reap-children!)))
            (list (if (> took 0) 'collected-it (list 'took took))
                  (if (= again 0) 'and-nothing-was-left (list 'still-there again)))))
        '(collected-it and-nothing-was-left))

  ;; NEVER: AND IT ANSWERS ZERO WHEN THERE IS NOTHING, which is what makes the
  ;; count above evidence rather than a number that is always positive.
  (want "MC-11 CONTROL: with no child of its own it collects nothing"
        (reap-children!)
        0))


;; ---- MC-09 a tool call that could not be sent says whose id it answers ----
;;
;; NEVER: MEASURED DEFECT. `catalogue` carries `start-failed` and `not-sent`
;; out of itself deliberately -- the comment where it does says the
;; reason would otherwise be lost one layer before the place that reports
;; it -- and `tools/call` checked only for `unavailable`. The other two
;; fell through to `assoc` on an error datum, which raised, and the guard
;; around the request answered `-32603 "Core transport unavailable"` with
;; `"id": null`. So the client could not match the failure to the request
;; that caused it, and the reason the catalogue had preserved was thrown
;; away exactly where it was meant to be used.
;;
;; NOTE: MC-06 CANNOT SAY THIS: it asks only that no outline result came
;; back, which is true of a null-id internal error as well.
(let* ((badsock (string-append sock-here "/not-a-socket-file"))
       (out (begin
              (system (string-append "printf keep > " badsock))
              (talk (list hello ready
                          "{\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"tools/call\",\"params\":{\"name\":\"theourgia_outline\",\"arguments\":{\"argv\":[]}}}")
                    (string-append here "/store") badsock)))
       (reply (cadr out))
       (message (field reply "error" "message")))
  (want "MC-09 a tool call that could not be sent is answered under its own id"
        (if (contains? reply "\"id\":41") 'echoed (list 'said reply))
        'echoed)
  ;; NEVER: AND IT SAYS THE TOOL DID NOT RUN. "Something went wrong" leaves
  ;; the caller to decide whether to try again, which is the one thing it
  ;; must not have to guess about.
  ;; The shape is the shell's tools/call RESULT with isError, and
  ;; "it did not run" is its refusal: a start that failed, in the datum.
  (want "MC-09 and it says the request was not carried out: a RESULT with isError whose refusal is a failed start"
        (list (field reply "result" "isError")
              (let ((d (field reply "result" "_meta" "refusal" "datum")))
                (and (string? d) (starts-with-text? d "(error serve-start-failed"))))
        '(#t #t))
  ;; NEVER: THE TWIN: tools/list, the same failure, the same shape. The two
  ;; branched differently for a whole release -- one of them handled all
  ;; three outcomes and the other did not -- so the rows have to compare
  ;; them rather than check each alone.
  (let* ((lout (talk (list hello ready
                           "{\"jsonrpc\":\"2.0\",\"id\":42,\"method\":\"tools/list\"}")
                     (string-append here "/store") badsock))
         (lmessage (field (cadr lout) "error" "message")))
    ;; tools/list's ERROR -32000 names the same kind as the
    ;; tool call's refusal, so the two still say the same thing.
    (want "MC-09 TWIN: tools/list fails the same way for the same reason"
          (list (if (contains? (cadr lout) "\"id\":42") 'echoed (list 'said (cadr lout)))
                (field (cadr lout) "error" "code") lmessage
                (let ((k (field (cadr lout) "error" "data" "kind")))
                  (and (string? k) (equal? k (field reply "result" "_meta" "refusal" "kind")))))
          '(echoed -32000 "core did not start" #t))))

;; ---- MC-10 who refused: the core, or the daemon carrying the request -----
;;
;; NEVER: §7.6.4 SAYS A CORE `(error ...)` IS A SUCCESSFUL TOOL CALL whose text
;; is a refusal -- the agent asked, and the answer is no. A daemon that is
;; draining, or that lost the process serving the request, refuses in the
;; SAME envelope with the SAME shape, and those are not answers to the
;; question at all. Read as tool results they came back `isError: false`
;; with the refusal as their text, so a caller was told its request had
;; been carried out and answered when it had not been carried out at all.
;;
;; NOTE: THE ENVELOPE NOW CARRIES `origin`, and these two rows are the two
;; sides of it. A stand-in peer answers, because a real daemon cannot be
;; made to produce both on demand.
(let* ((osock (string-append sock-here "/origin.sock"))
       (opeer (string-append here "/origin.sc"))
       (ostore (string-append here "/store")))
  (define (peer-answering body)
    (call-with-output-file opeer
      (lambda (port)
        (for-each (lambda (l) (display l port) (newline port))
          (list "(import (chezscheme) (theourgia sched) (theourgia net))"
                "(define catalogue-reply (string->utf8 "
                "\"(answer (stdout \\\"(ok (verbs (outline (usage (outline)) "
                "(description \\\\\\\"Outline.\\\\\\\") (protocol #f) "
                "(route daemon))) "
                "(protocol \\\\\\\"P\\\\\\\"))\\n\\\") (stderr \\\"\\\") "
                "(exit 0) (origin core))\n\"))"
                (string-append "(define tool-reply (string->utf8 \"" body "\n\"))")
                "(define (asks-to-describe? bv)"
                "  (let* ((t (utf8->string bv)) (n (string-length t)))"
                "    (let loop ((i 0))"
                "      (cond ((> (+ i 8) n) #f)"
                "            ((string=? (substring t i (+ i 8)) \"describe\") #t)"
                "            (else (loop (+ i 1)))))))"
                "(start-scheduler"
                "  (lambda ()"
                (string-append "    (listen! \"" osock "\" 16)")
                "    (let serve ()"
                "      (receive (after 20000 (exit 0))"
                "               (`(accepted ,ref) (conn-read-start! ref) (serve))"
                "               (`(data ,r ,bv)"
                "                 (conn-write! r (if (asks-to-describe? bv) catalogue-reply tool-reply) 'last)"
                "                 (serve))"
                "               (`(written ,r ,t ,st) (conn-close! r) (serve))"
                "               (`(eof ,r) (serve))"
                "               (`#(DOWN ,w ,y) (serve))))))")))
      'truncate)
    (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                           "scheme --script " opeer " > /dev/null 2>&1 &"))
    (let up ((k 0))
      (cond ((file-exists? osock) 'up)
            ((> k 300) 'never)
            (else (system "sleep 0.05") (up (+ k 1))))))

  (define (call-through) 
    (cadr (talk (list hello ready (call-tool "theourgia_outline" '())) ostore osock)))

  (peer-answering "(answer (stdout \\\"(error draining)\\\") (stderr \\\"\\\") (exit 1) (origin transport))")
  (let ((reply (call-through)))
    (system (string-append "pkill -f " opeer " 2>/dev/null"))
    (system (string-append "rm -f " osock))
    ;; The daemon's refusal is the shell's tools/call RESULT with
    ;; isError, and origin transport says who refused. It is never a result
    ;; the tool gave: isError is true and the refusal is the daemon's.
    (want "MC-10 a daemon that declined to carry the request is a RESULT with isError, its refusal the daemon's (origin transport)"
          (list (field reply "result" "isError") (field reply "result" "_meta" "refusal" "kind")
                (field reply "result" "_meta" "refusal" "origin"))
          '(#t "draining" "transport")))

  ;; NEVER: THE TWIN, AND IT IS THE RULE THAT MUST NOT BREAK. A core refusal
  ;; is a SUCCESSFUL call: the tool ran and its answer is no. A build that
  ;; turned every non-zero exit into an error would pass the row above and
  ;; fail this one -- which is exactly what §7.6.4 forbids.
  (peer-answering "(answer (stdout \\\"(error unknown-id \\\\\\\"x.1\\\\\\\")\\\") (stderr \\\"\\\") (exit 1) (origin core))")
  (let ((reply (call-through)))
    (system (string-append "pkill -f " opeer " 2>/dev/null"))
    (system (string-append "rm -f " osock))
    ;; isError false TOO: the daemon's refusal is now a RESULT
    ;; as well, so "not a JSON-RPC error" no longer tells the two apart.
    (want "MC-10 TWIN: a core refusal is still a successful tool call (isError false)"
          (list (if (field reply "error" "message") 'AN-ERROR 'a-result)
                ;; IN THE RESULT'S TEXT (found in review), not anywhere in
                ;; the frame: a reply with no content could carry the words in
                ;; another member.
                (let ((t (text-of reply))) (if (and (string? t) (contains? t "unknown-id")) 'carries-the-refusal (list 'said reply)))
                (is-error-of reply))
          '(a-result carries-the-refusal #f)))

  ;; NEVER: AND THE FIELD IS WHAT DECIDES, NOT THE WORDS. The two rows above
  ;; use a transport refusal that SAYS `draining` and a core refusal that
  ;; says `unknown-id`, so a shell that read the text and recognised names
  ;; would pass both. These two send the SAME words under the two
  ;; provenances: a build that classifies by reading them gets one wrong.
  (peer-answering "(answer (stdout \\\"(error draining)\\\") (stderr \\\"\\\") (exit 1) (origin core))")
  (let ((reply (call-through)))
    (system (string-append "pkill -f " opeer " 2>/dev/null"))
    (system (string-append "rm -f " osock))
    (want "MC-10 the same words marked as the core's are a successful call (isError false), carrying the core's words"
          (list (if (field reply "error" "message") 'AN-ERROR 'a-result) (is-error-of reply)
                (let ((t (text-of reply))) (if (and (string? t) (contains? t "(error draining)")) 'carries-the-words (list 'said reply))))
          '(a-result #f carries-the-words)))

  (peer-answering "(answer (stdout \\\"(error draining)\\\") (stderr \\\"\\\") (exit 1) (origin transport))")
  (let ((reply (call-through)))
    (system (string-append "pkill -f " opeer " 2>/dev/null"))
    (system (string-append "rm -f " osock))
    (want "MC-10 and the same words marked as the transport's are a refusal the daemon made (isError, origin transport)"
          (list (field reply "result" "isError") (field reply "result" "_meta" "refusal" "origin"))
          '(#t "transport"))))

;; NEVER: AN INTEGER-VALUED ID IS AN ID, HOWEVER IT WAS SPELLED. Requiring an
;; exact integer rejected `2.0` -- ordinary JSON for the number two -- and
;; answered with `id: null`, so a client matching replies by id could not
;; match its own.
(let ((out (talk (list hello ready "{\"jsonrpc\":\"2.0\",\"id\":2.0,\"method\":\"ping\"}"))))
  (want "MC-08 an id written 2.0 is answered, not refused"
        (if (contains? (cadr out) "\"error\"") (list 'refused (cadr out)) 'answered)
        'answered))

;; NOTE: AND THE ID COMES BACK AS IT WAS WRITTEN.
;;
;; NEVER: "NOT NULL" WAS NOT ENOUGH, and this row used to ask only that. A
;; reply carrying `3`, or `"2.0"`, or an id of a different type passed it
;; -- every answer except the one failure it was named for. What a client
;; matches on is the id's exact text, so that is what is compared.
;;
;; NEVER: AND ONE OF THESE CANNOT BE PRINTED BACK FROM THE PARSED NUMBER.
;; `9007199254740993` is not representable as a double: parsing rounds it
;; to ...992, so a reply built by printing the parsed value answers a
;; DIFFERENT id (measured: `9.007199254740992e15`) and the client that
;; sent it cannot match its own reply. `2e0` is the same failure in a
;; smaller form -- it came back as `2.0`, which is the same number
;; spelled differently, and a client comparing text would miss it.
(define (echoes-id? spelling)
  (let ((out (talk (list hello ready
                         (string-append "{\"jsonrpc\":\"2.0\",\"id\":" spelling
                                        ",\"method\":\"ping\"}")))))
    (if (and (pair? out) (pair? (cdr out))
             (contains? (cadr out) (string-append "\"id\":" spelling ",")))
        'echoed
        (list spelling 'came-back-as (and (pair? out) (pair? (cdr out)) (cadr out))))))

(want "MC-08 and the id it sent is the id it gets back, as written"
      (map echoes-id? '("2.0" "2e0" "9007199254740993.0"))
      '(echoed echoed echoed))

;; NEVER: THE TWIN: an ordinary integer and a string id are unchanged by all
;; of this. Without them, "echo the token you were sent" is satisfied by a
;; build that has stopped parsing ids at all.
(want "MC-08 TWIN: an ordinary integer id and a string id still echo"
      (list (echoes-id? "7")
            (let ((out (talk (list hello ready
                                   "{\"jsonrpc\":\"2.0\",\"id\":\"abc\",\"method\":\"ping\"}"))))
              (if (contains? (cadr out) "\"id\":\"abc\"") 'echoed (list 'said (cadr out)))))
      '(echoed echoed))


;; ---- MC-12 a key is what it means, and a reply is always JSON ------------
;;
;; NEVER: `"id"` IS JSON FOR `id`. The scan that finds the id's own token
;; compared the key's SPELLING against `"id"`, so a host that escaped a
;; character in the key -- which JSON allows anywhere -- was not
;; recognised, and the reply fell back to printing the parsed value: the
;; one path the token echo exists to avoid.
;;
;; KEY: AND THE FALLBACK COULD WRITE SOMETHING THAT WAS NOT JSON. Chez
;; prints a flonum with fewer significant bits than a full mantissa as
;; `5e-324|1`, and that bar is not JSON, so the whole line stopped being
;; parseable -- measured on the previous build:
;;
;;   {"jsonrpc":"2.0","id":5e-324|1,"result":{}}
;;
;; NOTE: SO THE ROW ASKS THE STRONGEST QUESTION AVAILABLE: not "does the text
;; look right" but "does this line parse at all". A client that cannot
;; read the frame has lost the session, not one answer.
(define (ping-keyed key id)
  (let ((out (talk (list hello ready
                         (string-append "{\"jsonrpc\":\"2.0\",\"" key "\":" id
                                        ",\"method\":\"ping\"}")))))
    (and (pair? out) (pair? (cdr out)) (cadr out))))

(want "MC-12 an id whose key is spelled with an escape is still that request's id"
      (let ((line (ping-keyed "i\\u0064" "5e-324")))
        (list (if (eq? 'unparseable (parse line)) 'NOT-JSON 'parses)
              (if (and (string? line) (contains? line "\"id\":5e-324,")) 'echoed
                  (list 'said line))))
      '(parses echoed))

;; NEVER: AND THE SAME VALUE WITH THE ORDINARY KEY, which reaches the printer
;; by a different road: here the echo succeeds, so this row is about the
;; value surviving at all. Both spellings must answer the same line.
(want "MC-12 and the ordinary spelling of the key answers the same line"
      (let ((a (ping-keyed "id" "5e-324"))
            (b (ping-keyed "i\\u0064" "5e-324")))
        (list (if (eq? 'unparseable (parse a)) 'NOT-JSON 'parses)
              (if (and (string? a) (string? b) (string=? a b)) 'same-answer
                  (list 'differ a b))))
      '(parses same-answer))

;; NEVER: TWIN: A KEY THAT MEANS SOMETHING ELSE IS STILL SOMETHING ELSE.
;; Decoding the key must not turn the comparison into one that matches
;; anything: `"ie"` is `ie`, not `id`, and a request with no id is a
;; notification, which is answered with nothing at all.
(want "MC-12 TWIN: a key that decodes to a different name is not the id"
      (let ((out (talk (list hello ready
                             "{\"jsonrpc\":\"2.0\",\"i\\u0065\":5,\"method\":\"ping\"}"))))
        (if (and (pair? out) (pair? (cdr out)))
            (list 'answered-anyway (cadr out))
            'treated-as-a-notification))
      'treated-as-a-notification)

;; ---- P7, the shell's refusals ------------------------------------------------
;;
;; Brief v7's P7 rows, WITHOUT the transport-refusal row, which is dropped as
;; unreachable (ruling, brief :876-881): H6 measures `origin` from a
;; constructed refusal. Each store lives under this run's directory, so the
;; teardown below takes down any daemon a row started.
(printf "== P7: the shell's refusals ==\n")
(putenv "THEOURGIA_RUN" (string-append sock-here "/run"))
(system (string-append "mkdir -p " sock-here "/run"))
(define p7-n 0)
(define (p7-store!)
  (set! p7-n (+ p7-n 1))
  (let* ((d (string-append here "/p7-" (number->string p7-n)))
         (s (string-append d "/parent/store")))
    (system (string-append "mkdir -p " s))
    (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                           "scheme --script ../core.sc init --store " s " > /dev/null 2>&1"))
    s))
(define (p7-parent s) (substring s 0 (- (string-length s) (string-length "/store"))))
(define (p7-key-dir s) (let ((p (socket-path s))) (substring p 0 (- (string-length p) (string-length "/socket")))))
;; The P6 setup: meta.sexp at 000; with pre-create? the key directory and
;; its lock are made first, so neither the client nor main records one of
;; them. MAIN'S RECORD IS STILL NOT EMPTY: a start reserves its endpoint's
;; namespace before the store's load (claim-namespace-and-reserve!,
;; daemon.sc) -- `<key>/socket.d.reserve`, the directory `<key>/socket.d.<pid>`,
;; its `.endpoint` created and written, and the link `<key>/socket.d` -- so
;; the store's unreadable is promoted to incomplete with that record.
;; -> the reservation's entries as the refusal renders them, the pid
;; directory's digits spelled <pid>.
(define (p7-reservation-written kd)
  (let ((dir (string-append kd "/socket.d.<pid>")))
    (list (vector "create" (string-append kd "/socket.d.reserve"))
          (vector "mkdir" dir)
          (vector "create" (string-append dir "/.endpoint"))
          (vector "write" (string-append dir "/.endpoint"))
          (vector "symlink" (string-append kd "/socket.d")))))
;; THE PID IS READ AS ITS SHAPE, as the 16-hex token is, AND IT IS ONE PID.
;; A pid spelling is `.d.` followed by digits and then `/` or the end. The
;; first one in a refusal names the pid, and only that pid reads `.d.<pid>`
;; wherever it recurs; a second, different pid reads as itself, so a marker
;; written into another directory than the one made does not match the want
;; (found in review). The CONTROL row below is the mask's own red cell.
;; -> the digits of a pid spelling at I in T, or #f.
(define (p7-pid-run t i)
  (let ((n (string-length t)))
    (and (<= (+ i 3) n) (string=? (substring t i (+ i 3)) ".d.")
         (let scan ((j (+ i 3)))
           (cond
             ((and (< j n) (char-numeric? (string-ref t j))) (scan (+ j 1)))
             ((and (> j (+ i 3)) (or (= j n) (char=? (string-ref t j) #\/)))
              (substring t (+ i 3) j))
             (else #f))))))
(define (p7-first-pid x)
  (cond ((string? x)
         (let loop ((i 0))
           (cond ((>= i (string-length x)) #f)
                 ((p7-pid-run x i) => values)
                 (else (loop (+ i 1))))))
        ((pair? x) (or (p7-first-pid (car x)) (p7-first-pid (cdr x))))
        ((vector? x) (p7-first-pid (vector->list x)))
        (else #f)))
(define (p7-mask-pid-string t pid)
  (let ((n (string-length t)))
    (let loop ((i 0) (acc '()))
      (cond
        ((>= i n) (list->string (reverse acc)))
        ((let ((p (p7-pid-run t i))) (and p (string=? p pid)))
         (loop (+ i 3 (string-length pid)) (append (reverse (string->list ".d.<pid>")) acc)))
        (else (loop (+ i 1) (cons (string-ref t i) acc)))))))
(define (p7-mask-pid x)
  (let ((pid (p7-first-pid x)))
    (let walk ((x x))
      (cond ((not pid) x)
            ((string? x) (p7-mask-pid-string x pid))
            ((pair? x) (cons (walk (car x)) (walk (cdr x))))
            ((vector? x) (vector-map walk x))
            (else x)))))
(want "CONTROL p7-mask-pid reads one pid: a second, different pid in the same refusal is not masked"
      (p7-mask-pid (vector (vector "mkdir" "/r/socket.d.101") (vector "create" "/r/socket.d.202/.endpoint")
                           (vector "write" "/r/socket.d.101/.endpoint")))
      (vector (vector "mkdir" "/r/socket.d.<pid>") (vector "create" "/r/socket.d.202/.endpoint")
              (vector "write" "/r/socket.d.<pid>/.endpoint")))
(define (p7-unreadable! pre-create?)
  (let ((s (p7-store!)))
    (when pre-create?
      (system (string-append "mkdir -p " (p7-key-dir s) " && touch " (p7-key-dir s) "/.socket.lock")))
    (system (string-append "chmod 000 " s "/meta.sexp"))
    s))
(define (p7-restore! s) (system (string-append "chmod 644 " s "/meta.sexp")))
(define (call-frame id) (string-append "{\"jsonrpc\":\"2.0\",\"id\":" (number->string id)
                                       ",\"method\":\"tools/call\",\"params\":{\"name\":\"theourgia_read\",\"arguments\":{\"argv\":[\"root\"]}}}"))
(define (list-frame id) (string-append "{\"jsonrpc\":\"2.0\",\"id\":" (number->string id) ",\"method\":\"tools/list\"}"))
(define (refusal-of line) (field line "result" "_meta" "refusal"))
(define (member-of* obj key) (and (pair? obj) (let ((m (assoc key obj))) (and m (cdr m)))))
(define (hex16? t) (and (string? t) (= 16 (string-length t))
                        (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) (string->list t))))
;; After the handshake the store's parent is made 000, then one request.
(define (after-handshake-000 s frame)
  (let ((sh (start-shell s)))
    (send-frame! sh hello) (read-frame sh)
    (send-frame! sh ready)
    (system (string-append "chmod 000 " (p7-parent s)))
    (send-frame! sh frame)
    (let ((line (read-frame sh)))
      (system (string-append "chmod 755 " (p7-parent s)))
      (close-input! sh)
      (let drain () (unless (eof-object? (read-frame sh)) (drain)))
      line)))

;; local, tools/call: no daemon, the parent at 000; the server's argv cannot
;; be derived, and the table's answer is a tool RESULT (point 7, E11).
(let* ((s (p7-store!)) (line (after-handshake-000 s (call-frame 51))) (r (refusal-of line)))
  (want "P7 local tools/call: a RESULT with isError and _meta.refusal {kind unreadable, path <store>, reason, errno EACCES}, id 51"
        (list (field line "id") (field line "result" "isError")
              (member-of* r "kind") (member-of* r "path") (member-of* r "reason") (member-of* r "errno"))
        (list 51 #t "unreadable" s "Permission denied" "EACCES")))
;; local, tools/list (E11): the same setup answers the tools/list ERROR.
(let* ((s (p7-store!)) (line (after-handshake-000 s (list-frame 52))))
  (want "P7 local tools/list: ERROR -32000 \"core did not start\" with data.kind unreadable and data.path <store>, id 52"
        (list (field line "id") (field line "error" "code") (field line "error" "message")
              (field line "error" "data" "kind") (field line "error" "data" "path"))
        (list 52 -32000 "core did not start" "unreadable" s)))
;; tools/list start-failed: the P6 store, the key directory and its lock
;; pre-created; main's record is the reservation alone.
(let* ((s (p7-unreadable! #t))
       (out (talk (list hello ready (list-frame 53)) s))
       (line (and (pair? (cdr out)) (cadr out)))
       (data (and line (field line "error" "data"))))
  (p7-restore! s)
  (want "P7 tools/list start-failed: ERROR -32000 with data {kind incomplete, path meta.sexp, reason, errno EACCES, written the reservation, a 16-hex attempt, exit 75}"
        (list (field line "error" "code") (field line "error" "message")
              (member-of* data "kind") (member-of* data "path") (member-of* data "reason")
              (member-of* data "errno") (p7-mask-pid (member-of* data "written"))
              (hex16? (member-of* data "attempt")) (member-of* data "exit"))
        (list -32000 "core did not start" "incomplete" (string-append s "/meta.sexp") "Permission denied" "EACCES"
              (list->vector (p7-reservation-written (p7-key-dir s))) #t 75)))
;; tools/call, the catalogue site: the same store; the catalogue's own start fails.
(let* ((s (p7-unreadable! #t))
       (out (talk (list hello ready (call-frame 54)) s))
       (line (and (pair? (cdr out)) (cadr out)))
       (r (and line (refusal-of line))))
  (p7-restore! s)
  (want "P7 tools/call at the catalogue site: a RESULT, isError, _meta.refusal.kind incomplete, written the reservation, a 16-hex attempt"
        (list (field line "result" "isError") (member-of* r "kind") (p7-mask-pid (member-of* r "written"))
              (hex16? (member-of* r "attempt")))
        (list #t "incomplete" (list->vector (p7-reservation-written (p7-key-dir s))) #t)))
;; two starts, one shell (E9): two tools/call on the P6-unreadable store.
(let* ((s (p7-unreadable! #t))
       (out (talk (list hello ready (call-frame 55) (call-frame 56)) s))
       (r1 (and (>= (length out) 3) (refusal-of (cadr out))))
       (r2 (and (>= (length out) 3) (refusal-of (caddr out)))))
  (p7-restore! s)
  (want "P7 two starts in one shell: two RESULT refusals whose attempts are 16-hex and differ"
        (list (hex16? (member-of* r1 "attempt")) (hex16? (member-of* r2 "attempt"))
              (and (string? (member-of* r1 "attempt")) (not (equal? (member-of* r1 "attempt") (member-of* r2 "attempt")))))
        '(#t #t #t)))
;; client-written rendered: the P6-incomplete store (the key directory
;; absent, the run root present), so the client makes the key directory and
;; main makes the lock, then reserves.
(let* ((s (p7-unreadable! #f)) (kd (p7-key-dir s))
       (out (talk (list hello ready (call-frame 57)) s))
       (r (and (pair? (cdr out)) (refusal-of (cadr out)))))
  (p7-restore! s)
  (want "P7 client-written rendered: _meta.refusal client-written [[mkdir <key>]] and written [[create <key>/.socket.lock]] then the reservation"
        (list (member-of* r "kind") (member-of* r "client-written") (p7-mask-pid (member-of* r "written")))
        ;; the opener's own mkdir, made under the run root's resolution
        (list "incomplete" (vector (vector "mkdir" (let loop ((i (- (string-length kd) 1)))
                                                     (if (char=? (string-ref kd i) #\/)
                                                         (string-append (resolved-by-the-shell (substring kd 0 i))
                                                                        (substring kd i (string-length kd)))
                                                         (loop (- i 1))))))
              (list->vector (cons (vector "create" (string-append kd "/.socket.lock"))
                                  (p7-reservation-written kd))))))

;; ---- a stub daemon that answers `describe` once --------------------------
;;
;; It listens on the store's socket path, reads one request frame (up to its
;; newline), and answers with an envelope whose stdout is the given text. With
;; unlink-first (the J2 tool-site row) it closes its listener and unlinks the
;; socket BEFORE writing the answer, so no second connection can be accepted
;; and lost. It appends one line to its log per answer, BEFORE it sends the
;; answer: a row counts the log as soon as the shell has answered, so an
;; append after the send can be read as no answer on a slow runner. Then it
;; exits.
(define stub-py (string-append here "/stub.py"))
(call-with-output-file stub-py
  (lambda (o)
    (put-string o (string-append
      "import os, socket, sys\n"
      "path, text_file, log, unlink_first = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4] == '1'\n"
      "text = open(text_file).read()\n"
      "esc = text.replace('\\\\', '\\\\\\\\').replace('\"', '\\\\\"')\n"
      "env = '(answer (stdout \"' + esc + '\") (stderr \"\") (exit 0) (origin core))\\n'\n"
      "s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)\n"
      "s.bind(path); s.listen(1)\n"
      "open(log, 'a').write('listening\\n')\n"
      "c, _ = s.accept()\n"
      "buf = b''\n"
      "while not buf.endswith(b'\\n'):\n"
      "    chunk = c.recv(65536)\n"
      "    if not chunk: break\n"
      "    buf += chunk\n"
      "if unlink_first:\n"
      "    s.close(); os.unlink(path)\n"
      "with open(log, 'a') as f: f.write('answered\\n')\n"
      "c.sendall(env.encode()); c.close()\n"
      "if not unlink_first:\n"
      "    s.close(); os.unlink(path)\n")))
  'truncate)
(define (start-stub! s name text unlink-first?)
  (let ((tf (string-append here "/" name ".stdout")) (log (string-append here "/" name ".log")))
    (call-with-output-file tf (lambda (o) (put-string o text)) 'truncate)
    ;; THE KEY DIRECTORY FIRST: a store without the P6 setup has none, and a
    ;; bind there fails, so the shell would start a real daemon and the stub
    ;; would never be asked (the base reading showed it: 0 answers).
    (system (string-append "mkdir -p " (p7-key-dir s)))
    (system (string-append "python3 " stub-py " " (socket-path s) " " tf " " log " " (if unlink-first? "1" "0") " &"))
    (let up ((k 0))
      (cond ((file-exists? (socket-path s)) #t)
            ((> k 100) #f)
            (else (system "sleep 0.05") (up (+ k 1)))))
    log))
(define (log-lines log) (let ((t (file-text log))) (length (filter (lambda (l) (string=? l "answered")) (let split ((cs (string->list t)) (cur '()) (acc '()))
                                                                                                        (cond ((null? cs) (reverse (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
                                                                                                              ((char=? (car cs) #\newline) (split (cdr cs) '() (cons (list->string (reverse cur)) acc)))
                                                                                                              (else (split (cdr cs) (cons (car cs) cur) acc))))))))

;; tools/call, the tool site (D20, E1, J2): the stub answers the catalogue
;; once and is gone; the tool's own request finds no socket and starts one
;; on the P6-unreadable store, which fails. The stub's log shows ONE answer,
;; so the refusal came from the tool request, not the catalogue.
(let* ((s (p7-unreadable! #t))
       (log (start-stub! s "j2" "(ok (verbs (read (route daemon) (description \"r\"))) (protocol \"p\"))" #t))
       (out (talk (list hello ready (call-frame 58)) s))
       (line (and (pair? (cdr out)) (cadr out)))
       (r (and line (refusal-of line))))
  (p7-restore! s)
  (want "P7 tools/call at the tool site: the stub answered the catalogue once, and the tool's start failure is a RESULT with kind incomplete, written the reservation, and an attempt"
        (list (log-lines log) (field line "result" "isError") (member-of* r "kind")
              (p7-mask-pid (member-of* r "written")) (hex16? (member-of* r "attempt")))
        (list 1 #t "incomplete" (list->vector (p7-reservation-written (p7-key-dir s))) #t)))
;; broken catalogue (PR-12 cat): exactly the unavailable object.
(let* ((s (p7-store!))
       (log (start-stub! s "cat" "(ok (verbs (read (usage (read <id>))" #f))
       (out (talk (list hello ready (list-frame 59)) s))
       (line (and (pair? (cdr out)) (cadr out))))
  (want "P7 broken catalogue: tools/list ERROR -32000 whose data is exactly {kind unavailable, datum (unavailable)}"
        (list (log-lines log) (field line "error" "code")
              (let ((d (field line "error" "data")))
                (and (pair? d) (list-sort (lambda (a b) (string<? (car a) (car b))) d))))
        (list 1 -32000 '(("datum" . "(unavailable)") ("kind" . "unavailable")))))
;; a PARSED core error (E12): describe answered with (error describe-refused
;; (path "/x")) is refused with its own kind, not flattened to unavailable.
(let* ((s (p7-store!))
       (log (start-stub! s "perr" "(error describe-refused (path \"/x\"))" #f))
       (out (talk (list hello ready (list-frame 60)) s))
       (line (and (pair? (cdr out)) (cadr out))))
  (want "P7 a parsed core error from describe: tools/list ERROR -32000 with data.kind describe-refused and data.path /x"
        (list (log-lines log) (field line "error" "code") (field line "error" "data" "kind") (field line "error" "data" "path"))
        (list 1 -32000 "describe-refused" "/x")))

;; ---- F for the shell: no record on success -----------------------------------
;;
;; On success inputs the shell's answers carry no record: no written, no
;; client-written, and no _meta -- in the JSON text (the keys, quoted), and in
;; the parsed result object, which has no _meta member and no isError set
;; true (ruling Q-M3b-2), so a shell that moved a refusal out of the text into
;; a member cannot pass.
;; THE WHOLE PARSED RESULT IS WALKED (found in review): member names are
;; compared AFTER the parser has decoded them, so an escaped spelling such as
;; "\u0077ritten" is the name it spells, at any depth. The substring
;; checks stay as a second, textual reading.
(define (record-member-anywhere? v)
  (cond
    ((and (pair? v) (list? v) (for-all (lambda (m) (and (pair? m) (string? (car m)))) v))
     (exists (lambda (m) (or (member (car m) '("written" "client-written" "_meta"))
                             (record-member-anywhere? (cdr m))))
             v))
    ((vector? v) (exists record-member-anywhere? (vector->list v)))
    (else #f)))
(define (no-record-member? line)
  (let ((r (field line "result")))
    (and (string? line)
         (not (contains? line "\"written\""))
         (not (contains? line "\"client-written\""))
         (not (contains? line "\"_meta\""))
         (pair? r)
         (not (record-member-anywhere? r))
         (not (eq? #t (and (assoc "isError" r) (cdr (assoc "isError" r))))))))
;; AND IN THE ANSWER ITSELF (found in review): a tool result's text is the
;; core's Scheme answer, and a record there is a clause of that datum, not a
;; JSON key.
;; EVERY content item's text is decoded (found in review), not only the
;; first, and none may carry a written or client-written clause.
(define (text-carries-record? line)
  (let ((content (field line "result" "content")))
    (and (vector? content)
         (exists (lambda (item)
                   (let* ((t (and (pair? item) (json-ref* item "text")))
                          (d (and (string? t) (guard (e (#t #f)) (read (open-string-input-port t))))))
                     (and (list? d)
                          (exists (lambda (c) (and (pair? c) (memq (car c) '(written client-written)) #t)) (cdr d)))))
                 (vector->list content)))))
(let* ((out (talk (list hello ready (list-frame 61) (call-tool "theourgia_outline" '()))))
       (listing (and (>= (length out) 3) (cadr out)))
       (called (and (>= (length out) 3) (caddr out))))
  (want "F the MCP shell on success: tools/list and a tools/call answer carry no written, client-written or _meta, no isError true, and the tool's answer datum no record clause"
        (list (and listing (vector? (field listing "result" "tools")) (no-record-member? listing))
              (and called (starts-with-text? (text-of called) "(ok (text") (no-record-member? called)
                   (not (text-carries-record? called))))
        '(#t #t)))

;; ---- MW: whose drafts a session writes -----------------------------------------
;;
;; NEVER: THE SHELL NEVER SENDS writer #f. Without THEOURGIA_WRITER a session
;; could not write drafts unless each call carried `--writer`, and the one
;; remedy on offer gave every session of a host one writer. The writer is
;; decided once at start -- the variable, else `--writer`, else one derived
;; from the actor, the start instant and the pid -- said in `instructions`,
;; carried on every frame, and checked at start.

;; The three sentences the shell answers with, byte for byte. The third said
;; "Eval is available only in the local CLI." until the shell began to carry
;; eval out as its own child; it now says where eval runs and what gates it.
(define base-instructions
  (string-append
    "Tools return the unmodified core command answer as S-expression text. "
    "Core refusals are successful transport results. "
    "Eval runs on the store's machine as a child of this shell; a language other than Scheme runs only where the operator has set THEOURGIA_RUNNERS=on for it."))
(define writer-sentence-head " This session's writer is ")
(define writer-sentence-tail
  "; drafts left by an earlier session are read with `drafts --writer <that session's writer>`.")

;; The writer the initialize answer names, or #f when the instructions are
;; not the three sentences followed by exactly the writer sentence.
(define (announced line)
  (let ((t (field line "result" "instructions"))
        (head (string-append base-instructions writer-sentence-head)))
    (and (string? t) (starts-with-text? t head)
         (let* ((rest (substring t (string-length head) (string-length t)))
                (n (string-length rest)) (m (string-length writer-sentence-tail)))
           (and (> n m)
                (string=? (substring rest (- n m) n) writer-sentence-tail)
                (substring rest 0 (- n m)))))))

;; `<actor>-<base 36>-<pid>` split at its last two "-", or #f.
(define (name-parts name)
  (let* ((cs (string->list name))
         (dashes (let loop ((i 0) (cs cs) (out '()))
                   (cond ((null? cs) out)
                         ((char=? (car cs) #\-) (loop (+ i 1) (cdr cs) (cons i out)))
                         (else (loop (+ i 1) (cdr cs) out))))))
    (and (>= (length dashes) 2)
         (let ((last (car dashes)) (before (cadr dashes)))
           (list (substring name 0 before)
                 (substring name (+ before 1) last)
                 (substring name (+ last 1) (string-length name)))))))

(define (epoch-ms)
  (let ((t (current-time 'time-utc)))
    (+ (* (time-second t) 1000) (quotient (time-nanosecond t) 1000000))))

;; working.sc's rule for a writer id, COPIED: a row that asked the product's
;; own predicate would agree with any change to it.
(define (writer-id-copy? x)
  (and (string? x) (> (string-length x) 0) (<= (string-length x) 128)
       (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9)
                                (memv c '(#\- #\_ #\.)))) (string->list x))
       (not (member x '("." "..")))))

(define no-writer "env -u THEOURGIA_WRITER ")

;; A store of its own, with one block to write drafts on.
(define wstore (string-append here "/wstore"))
(system (string-append "mkdir -p " wstore))
(system (string-append
          "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
          "scheme --script ../core.sc init --store " wstore " > /dev/null 2>&1"))
(cli-answer wstore '("insert" "--title" "MW-BLOCK" "--text" "mwblock line"))
(cli-answer wstore '("insert" "--title" "MW-SECOND" "--text" "mwsecond line"))
(define (block-by-grep word)
  (let ((answer (guard (e (#t #f)) (read (open-input-string (cli-answer wstore (list "grep" word)))))))
    (let find ((x answer))
      (cond ((and (pair? x) (eq? (car x) 'match) (pair? (cdr x)) (string? (cadr x))) (cadr x))
            ((pair? x) (or (find (car x)) (find (cdr x))))
            (else #f)))))
(define wblock (block-by-grep "mwblock"))
(define wblock2 (block-by-grep "mwsecond"))

;; A PEER THAT ANSWERS EVERY FRAME AND RECORDS EVERY FRAME, describe
;; included, and counts the connections it accepted. The envelope rows'
;; capture stub answers describe without recording it and answers nothing
;; else, so a session could not go on past its first call.
(define wsock (string-append sock-here "/mw.sock"))
(define wpeer (string-append here "/mw-peer.sc"))
(define wframes (string-append here "/mw-peer.frames"))
(define wconns (string-append here "/mw-peer.conns"))
(define (reply-text stdout)
  (string-append (format "~s" (list 'answer (list 'stdout stdout) (list 'stderr "") (list 'exit 0))) "\n"))
(define wcatalogue
  (reply-text
    (string-append
      "(ok (verbs "
      "(read (usage (read <id>)) (description \"Read a block.\") (protocol #f) (route daemon)) "
      "(write (usage (write <id> <text>)) (description \"Write a draft.\") (protocol #f) (route daemon)) "
      "(drafts (usage (drafts)) (description \"List drafts.\") (protocol #f) (route daemon))) "
      "(protocol \"P\"))\n")))
(define (start-wpeer!)
  (system (string-append "pkill -f " wpeer " 2>/dev/null; rm -f " wsock " " wframes " " wconns))
  (call-with-output-file wpeer
    (lambda (port)
      (for-each (lambda (l) (display l port) (newline port))
        (list "(import (chezscheme) (theourgia sched) (theourgia net))"
              (string-append "(define catalogue-reply (string->utf8 " (format "~s" wcatalogue) "))")
              (string-append "(define ok-reply (string->utf8 " (format "~s" (reply-text "(ok)\n")) "))")
              "(define (asks-to-describe? bv)"
              "  (let* ((t (utf8->string bv)) (n (string-length t)))"
              "    (let loop ((i 0))"
              "      (cond ((> (+ i 8) n) #f)"
              "            ((string=? (substring t i (+ i 8)) \"describe\") #t)"
              "            (else (loop (+ i 1)))))))"
              "(start-scheduler"
              "  (lambda ()"
              (string-append "    (listen! \"" wsock "\" 16)")
              "    (let serve ()"
              "      (receive (after 20000 (exit 0))"
              (string-append
                "               (`(accepted ,ref)"
                " (call-with-output-file \"" wconns "\" (lambda (p) (put-string p \"c\\n\")) 'append)"
                " (conn-read-start! ref) (serve))")
              (string-append
                "               (`(data ,r ,bv)"
                " (call-with-output-file \"" wframes "\" (lambda (p) (put-string p (utf8->string bv))) 'append)"
                " (conn-write! r (if (asks-to-describe? bv) catalogue-reply ok-reply) 'last)"
                " (serve))")
              "               (`(written ,r ,t ,st) (conn-close! r) (serve))"
              "               (`(eof ,r) (serve))"
              "               (`#(DOWN ,w ,y) (serve))))))")))
    'truncate)
  (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                         "scheme --script " wpeer " > /dev/null 2>&1 &"))
  (let up ((k 0))
    (cond ((file-exists? wsock) 'up)
          ((> k 200) 'never)
          (else (system "sleep 0.05") (up (+ k 1))))))
(define (stop-wpeer!) (system (string-append "pkill -f " wpeer " 2>/dev/null")))
;; Every frame the peer recorded, as data: (request <n> <store> <actor>
;; <writer> <mode> <cwd> <stdin> <verb> <arg> ...).
(define (recorded-frames)
  (let ((p (open-input-string (file-text wframes))))
    (let loop ((out '()))
      (let ((d (guard (e (#t (eof-object))) (read p))))
        (if (eof-object? d) (reverse out) (loop (cons d out)))))))
(define (frame-writer f) (and (list? f) (> (length f) 8) (list-ref f 4)))
(define (frame-verb f) (and (list? f) (> (length f) 8) (list-ref f 8)))
(define (line-count path)
  (let ((t (file-text path)))
    (let loop ((cs (string->list t)) (n 0))
      (cond ((null? cs) n) ((char=? (car cs) #\newline) (loop (cdr cs) (+ n 1))) (else (loop (cdr cs) n))))))

;; W1 (a): the derived writer is named and carried on every frame.
(start-wpeer!)
(let* ((t0 (epoch-ms))
       (s (start-shell* wstore wsock no-writer " --actor alpha")))
  (send-frame! s hello)
  (let ((init (read-frame s)))
    (send-frame! s ready)
    (send-frame! s (call-tool "theourgia_write" '("x.1" "t")))
    (read-frame s)
    (system "sleep 0.01")
    (send-frame! s (call-tool "theourgia_drafts" '()))
    (read-frame s)
    (close-input! s)
    (let loop () (unless (eof-object? (read-frame s)) (loop)))
    (let* ((t1 (epoch-ms))
           (name (announced init))
           (parts (and name (name-parts name)))
           (frames (recorded-frames)))
      (stop-wpeer!)
      (want "W1 (a) with no THEOURGIA_WRITER and no --writer the shell names alpha-<start in base 36>-<its pid> after the three sentences, and describe, write and drafts all carry it"
            (list (and parts (car parts))
                  (and parts (equal? (caddr parts) (number->string (shell-pid s))))
                  (and parts (let ((ms (string->number (cadr parts) 36))) (and ms (<= t0 ms t1))))
                  (map frame-verb frames)
                  (and name (for-all (lambda (f) (equal? (frame-writer f) name)) frames)))
            (list "alpha" #t #t '(describe write describe drafts) #t)))))

;; W1 (b): the draft round trip against the real daemon.
(let* ((out (talk* (list hello ready
                         (call-tool "theourgia_write" (list wblock "mw1b bytes"))
                         (call-tool "theourgia_drafts" '()))
                   wstore #f no-writer " --actor alpha")))
  (want "W1 (b) the derived session writes a draft and its drafts list it"
        (list (and (>= (length out) 3) (starts-with-text? (text-of (cadr out)) "(ok"))
              (and (>= (length out) 3) (string? wblock) (contains? (text-of (caddr out)) wblock)))
        '(#t #t)))

;; The `(version ...)` clause a write answered with, or #f.
(define (answered-version text)
  (let ((d (and (string? text) (guard (e (#t #f)) (read (open-input-string text))))))
    (let find ((x d))
      (cond ((and (pair? x) (eq? (car x) 'version) (pair? (cdr x))) (cadr x))
            ((pair? x) (or (find (car x)) (find (cdr x))))
            (else #f)))))

;; W2: two sessions, one actor, alive at once.
(let* ((a (start-shell* wstore #f no-writer " --actor alpha")))
  (send-frame! a hello)
  (let* ((a-init (read-frame a))
         (crossed (let ((t (epoch-ms))) (let wait () (if (= (epoch-ms) t) (wait) 'crossed))))
         (b (start-shell* wstore #f no-writer " --actor alpha")))
    (send-frame! b hello)
    (let* ((b-init (read-frame b))
           (na (announced a-init)) (nb (announced b-init))
           (pa (and na (name-parts na))) (pb (and nb (name-parts nb))))
      (send-frame! a ready) (send-frame! b ready)
      (send-frame! a (call-tool "theourgia_write" (list wblock "mw2 bytes of A")))
      (let ((wa (read-frame a)))
        (send-frame! b (call-tool "theourgia_write" (list wblock "mw2 bytes of B")))
        (let ((wb (read-frame b)))
          (send-frame! a (call-tool "theourgia_read" (list wblock "--working")))
          (let ((ra (read-frame a)))
            (send-frame! b (call-tool "theourgia_read" (list wblock "--working")))
            (let ((rb (read-frame b)))
              (close-input! a) (close-input! b)
              (let loop () (unless (eof-object? (read-frame a)) (loop)))
              (let loop () (unless (eof-object? (read-frame b)) (loop)))
              (want "W2 two sessions of one actor get writers that differ in instant and in pid, and each writes and reads back its own draft of one block"
                    (list (and pa pb (string=? (car pa) "alpha") (string=? (car pb) "alpha"))
                          (and pa pb (not (string=? (cadr pa) (cadr pb))))
                          (and pa pb (not (string=? (caddr pa) (caddr pb))))
                          (starts-with-text? (text-of wa) "(ok")
                          (starts-with-text? (text-of wb) "(ok")
                          (let ((va (answered-version (text-of wa))) (vb (answered-version (text-of wb))))
                            (and va vb (not (equal? va vb))))
                          (contains? (text-of ra) "mw2 bytes of A")
                          (contains? (text-of rb) "mw2 bytes of B"))
                    '(#t #t #t #t #t #t #t #t)))))))))

;; W3: precedence, read from the frames.
(define (session-with launch extra)
  (start-wpeer!)
  (let* ((out (talk* (list hello ready (call-tool "theourgia_write" '("x.1" "t"))) wstore wsock launch extra))
         (frames (recorded-frames)))
    (stop-wpeer!)
    (list (and (pair? out) (announced (car out)))
          (map frame-writer frames))))
(want "W3 THEOURGIA_WRITER wins over --writer: the sentence and every frame name w1"
      (session-with "env THEOURGIA_WRITER=w1 " " --writer w2 --actor alpha")
      '("w1" ("w1" "w1")))
(want "W3 --writer alone is the session's writer: w2"
      (session-with no-writer " --writer w2 --actor alpha")
      '("w2" ("w2" "w2")))
(want "W3 with neither, the derived writer, and the frames carry it"
      (let* ((r (session-with no-writer " --actor alpha")) (name (car r)) (parts (and name (name-parts name))))
        (list (and parts (car parts)) (and name (equal? (cadr r) (list name name)))))
      '("alpha" #t))

;; W4: the derived writer is a writer id, whatever the actor.
(for-each
  (lambda (actor prefix)
    (let* ((out (talk* (list hello ready (call-tool "theourgia_write" (list wblock "mw4")))
                       wstore #f no-writer (string-append " --actor " (shell-quote actor))))
           (name (and (pair? out) (announced (car out)))))
      (want (string-append "W4 the actor " (format "~s" (if (> (string-length actor) 20) (substring actor 0 20) actor))
                           " gives a writer id of at most 128 characters starting " prefix ", and a write under it succeeds")
            (list (writer-id-copy? name)
                  (and name (<= (string-length name) 128))
                  (and name (starts-with-text? name prefix))
                  (and (>= (length out) 2) (starts-with-text? (text-of (cadr out)) "(ok")))
            '(#t #t #t #t))))
  (list "Louis de Guenchy!" "" "!!!" ".." (make-string 200 #\a))
  (list "louis-de-guenchy-" "agent-" "agent-" "agent-" (string-append (make-string 40 #\a) "-")))

;; W5: an ended session's drafts, from another session.
(let* ((a-out (talk* (list hello ready (call-tool "theourgia_write" (list wblock "mw5 from A")))
                     wstore #f no-writer " --actor alpha"))
       (a-name (and (pair? a-out) (announced (car a-out))))
       (b-out (talk* (list hello ready
                           (call-tool "theourgia_drafts" (list "--writer" (or a-name "none")))
                           (call-tool "theourgia_write" (list (or wblock2 "none") "mw5 from B"))
                           (call-tool "theourgia_drafts" '()))
                     wstore #f no-writer " --actor alpha"))
       (b-name (and (pair? b-out) (announced (car b-out))))
       (c-out (talk* (list hello ready (call-tool "theourgia_drafts" '()))
                     wstore #f (string-append "env THEOURGIA_WRITER=" (or a-name "none") " ") " --actor gamma")))
  (want "W5 a later session reads an ended one's drafts with drafts --writer, keeps its own writer after that call (its own draft listed under its own name, not the other's), and a session started as that writer lists them"
        (list (and a-name b-name (not (string=? a-name b-name)))
              (and (>= (length b-out) 4) (string? wblock) (contains? (text-of (cadr b-out)) wblock))
              (and (>= (length b-out) 4) (string? wblock) (string? wblock2)
                   (starts-with-text? (text-of (caddr b-out)) "(ok")
                   (starts-with-text? (text-of (cadddr b-out)) "(ok")
                   (contains? (text-of (cadddr b-out)) wblock2)
                   (string? b-name) (contains? (text-of (cadddr b-out)) b-name)
                   (not (contains? (text-of (cadddr b-out)) wblock)))
              (and (pair? c-out) (equal? (announced (car c-out)) a-name))
              (and (>= (length c-out) 2) (string? wblock) (contains? (text-of (cadr c-out)) wblock)))
        '(#t #t #t #t #t)))

;; W6: a writer that cannot be one is refused at start, before any frame.
;; -> (exit-status stdout stderr connections)
(define (run-shell-once launch extra)
  (let ((in (string-append here "/mw6.in")) (out (string-append here "/mw6.out"))
        (err (string-append here "/mw6.err")) (rc (string-append here "/mw6.rc")))
    (start-wpeer!)
    (call-with-output-file in
      (lambda (p) (for-each (lambda (f) (put-string p f) (newline p))
                            (list hello ready (call-tool "theourgia_read" '("x.1")))))
      'truncate)
    (system (string-append "rm -f " out " " err " " rc "; "
                           "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                           "THEOURGIA_RUN=" sock-here "/run " launch
                           "scheme --script " shell " --store " wstore " --socket " wsock extra
                           " < " in " > " out " 2> " err "; echo $? > " rc))
    (stop-wpeer!)
    (list (let ((t (file-text rc))) (if (> (string-length t) 0) (substring t 0 (- (string-length t) 1)) t))
          (file-text out) (file-text err) (line-count wconns))))
(define (refused-at-start r)
  (list (car r) (cadr r) (contains? (caddr r) "usage: theourgia-mcp") (cadddr r)))
(want "W6 --writer \"Bad Id\" is refused at start: exit 2, the usage line, no frame, no connection"
      (refused-at-start (run-shell-once no-writer " --writer 'Bad Id'"))
      '("2" "" #t 0))
(want "W6 --writer with no value is refused at start the same way"
      (refused-at-start (run-shell-once no-writer " --writer"))
      '("2" "" #t 0))
(want "W6 THEOURGIA_WRITER=\"Bad Id\" with no option is refused at start the same way"
      (refused-at-start (run-shell-once "env 'THEOURGIA_WRITER=Bad Id' " ""))
      '("2" "" #t 0))
(want "W6 a bad --writer is refused even when THEOURGIA_WRITER would have won"
      (refused-at-start (run-shell-once "env THEOURGIA_WRITER=w1 " " --writer 'Bad Id'"))
      '("2" "" #t 0))
(want "W6 an empty THEOURGIA_WRITER is unset, not bad: the shell starts, derives, and reaches its socket"
      (let* ((r (run-shell-once "env THEOURGIA_WRITER= " " --actor alpha"))
             (first-line (let ((t (cadr r))) (let loop ((i 0)) (cond ((>= i (string-length t)) t) ((char=? (string-ref t i) #\newline) (substring t 0 i)) (else (loop (+ i 1)))))))
             (name (announced first-line)))
        (list (car r) (and name (name-parts name) (car (name-parts name))) (> (cadddr r) 0)))
      '("0" "alpha" #t))
(want "W6 a valid --writer starts normally, is named in the instructions (which the base does not do), and reaches its socket"
      (let* ((r (run-shell-once no-writer " --writer w6"))
             (first-line (let ((t (cadr r))) (let loop ((i 0)) (cond ((>= i (string-length t)) t) ((char=? (string-ref t i) #\newline) (substring t 0 i)) (else (loop (+ i 1))))))))
        (list (car r) (announced first-line) (> (cadddr r) 0)))
      '("0" "w6" #t))

;; W6 PINS: every other parse error answers as it always did -- the -32600
;; frame on stdout, exit 2 -- and an option the daemon's table declares is
;; still parsed as one: the shell's table declares everything serve's did.
(define (answered-frame r)
  (list (car r) (contains? (cadr r) "\"code\":-32600") (contains? (caddr r) "usage: theourgia-mcp") (cadddr r)))
(want "W6 PIN --actor without a value answers the -32600 frame, not the usage line, and exits 2"
      (answered-frame (run-shell-once no-writer " --actor"))
      '("2" #t #f 0))
(want "W6 PIN --detach given twice is still a duplicate option: the -32600 frame, exit 2"
      (answered-frame (run-shell-once no-writer " --detach --detach"))
      '("2" #t #f 0))

;; W6: the writer is checked before the store is looked at. Resolving the
;; default socket stats the store, and a store under a directory that cannot
;; be searched makes that raise; the bad writer is still answered with the
;; usage line.
(want "W6 a bad --writer with no --socket and a store under an unsearchable directory is still refused at start with the usage line, exit 2"
      (let* ((denied (string-append here "/mw6-denied")) (store (string-append denied "/child"))
             (err (string-append here "/mw6d.err")) (rc (string-append here "/mw6d.rc")))
        (system (string-append "mkdir -p " store "; chmod 000 " denied))
        (system (string-append "rm -f " err " " rc "; "
                               "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                               "THEOURGIA_RUN=" sock-here "/run " no-writer
                               "scheme --script " shell " --store " store " --writer 'Bad Id'"
                               " < /dev/null > /dev/null 2> " err "; echo $? > " rc))
        (system (string-append "chmod 755 " denied))
        (list (let ((t (file-text rc))) (if (> (string-length t) 0) (substring t 0 (- (string-length t) 1)) t))
              (contains? (file-text err) "usage: theourgia-mcp")))
      '("2" #t))

;; The shell's parser, asked through the library's environment: a name the
;; base does not export would stop this whole file from loading there, and a
;; base run has to read row by row.
(define (parse-shell-arguments args)
  ((eval 'parse-shell-arguments (environment '(theourgia arguments))) args))

;; W7: the shell's own parser, beside the verb tables, not in them. The
;; command line and the RPC route parse a request's options before they ask
;; whether its verb exists, so a key in the verb tables would answer a request
;; for the unknown verb `mcp` from the shell's options.
;; NOTE: THE OPTION IS GIVEN TWICE, WITH VALUES. cli-answer appends --store
;; and --wire after the argv, so a lone "--log" would take "--store" as its
;; value under a verb key and parse cleanly; only a second occurrence makes
;; a key for mcp answer before the verb is judged (duplicate-option).
(want "W7 PIN a request for the unknown verb mcp, with --log or --writer given twice, is answered unknown-verb as on the base, not duplicate-option"
      (list (contains? (cli-answer wstore '("mcp" "--log" "a" "--log" "b")) "(error unknown-verb")
            (contains? (cli-answer wstore '("mcp" "--writer" "a" "--writer" "b")) "(error unknown-verb"))
      '(#t #t))
(want "W7 --writer is an option of the shell's parser, a positional of serve's table and of the verb mcp, and the daemon's usage is unchanged"
      (list (parse-shell-arguments '("--writer" "w"))
            (parse-arguments 'serve '("--writer" "w"))
            (parse-arguments 'mcp '("--writer" "w"))
            (call-with-input-file "../theourgiad.sc"
              (lambda (p)
                (let loop ()
                  (let ((d (read p)))
                    (cond ((eof-object? d) 'no-serve-usage)
                          ((and (pair? d) (eq? (car d) 'define) (pair? (cdr d)) (eq? (cadr d) 'serve-usage))
                           (cadr (caddr d)))
                          (else (loop))))))))
      (list '((option "--writer" "w"))
            '((pos "--writer") (pos "w"))
            '((pos "--writer") (pos "w"))
            '(serve [<store>] ["--socket" <path>]
                    ["--detach" "--log" <path> (started-by-a-client-not-by-hand)]
                    ["--attempt" <token> (started-by-a-client-not-by-hand)]
                    ["--session-size" <entries>]
                    ["--idle-exit" <seconds>] ["--idle-grace-ms" <milliseconds>]
                    ["--memory-limit" <bytes>])))

;; ---- X: eval, carried out as the shell's own child ----------------------------
;;
;; KEY: THE SHELL RUNS `core.sc eval <argv>` AS ITS CHILD, the program the
;; command line execs for `theourgia eval`, and returns the answer byte for
;; byte. Most rows below replace that program with a STUB: a directory D in
;; which D/mcp/server.sc and D/theourgiad.sc are links to the real programs and
;; D/core.sc is the row's own script, so the shell -- which finds core.sc beside
;; itself -- runs the stub. Every stub first appends one line, its pid and the
;; clock in milliseconds, to a counter file the row names: "no child ran" is
;; zero lines, "ran once" is one. The wrapper stub then execs the real core.sc
;; with its own argv, keeping its environment, so it counts real evaluations.

;; A ROW FAMILY THAT RAISES OUTSIDE ITS ROWS IS ONE RED ROW, not the end of
;; the file: on a tree whose shell cannot start, or under a mutant that stops
;; it, the next write to its input is a broken pipe, and every family after
;; it would otherwise go unread. The rows the family printed before the raise
;; stay printed.
(define-syntax x-family
  (syntax-rules ()
    ((_ name body ...)
     (guard (e (#t (want-1 (string-append name " family raised outside its rows")
                           (list 'RAISED (if (and (condition? e) (message-condition? e))
                                             (condition-message e) e))
                           'no-raise)))
       body ...))))

(define repo (string-append (current-directory) "/.."))

(define (scheme-literal x) (call-with-string-output-port (lambda (p) (write x p))))

(define (wall-ms)
  (let ((t (current-time 'time-utc)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))

;; The stub's first act: one counter line, "<pid> <wall ms>".
(define (stub-text counter body)
  (string-append
    "(import (chezscheme))\n"
    "(let ((p (open-file-output-port " (scheme-literal counter)
    " (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder)))"
    " (t (current-time 'time-utc)))\n"
    "  (put-string p (string-append (number->string (get-process-id)) \" \""
    " (number->string (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))) \"\\n\"))\n"
    "  (close-port p))\n"
    body "\n"))

;; -> (D counter-path). A #f body leaves D without core.sc.
(define (stub-dir! name body)
  (let ((d (string-append here "/stub-" name))
        (counter (string-append here "/stub-" name ".count")))
    (system (string-append "rm -rf " d " " counter " " d ".err; mkdir -p " d "/mcp"
                           "; ln -s " repo "/mcp/server.sc " d "/mcp/server.sc"
                           "; ln -s " repo "/theourgiad.sc " d "/theourgiad.sc"))
    (when body
      (call-with-output-file (string-append d "/core.sc")
        (lambda (p) (put-string p (stub-text counter body))) 'truncate))
    (list d counter)))

(define (stub-err d) (string-append (car d) ".err"))

(define (lines-of-text t)
  (let loop ((i 0) (start 0) (out '()))
    (cond ((= i (string-length t)) (reverse (if (< start i) (cons (substring t start i) out) out)))
          ((char=? (string-ref t i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring t start i) out)))
          (else (loop (+ i 1) start out)))))

(define (counter-lines counter) (lines-of-text (file-text counter)))

;; (pid ms) of the first counter line, or #f.
(define (first-counter counter)
  (let ((ls (counter-lines counter)))
    (and (pair? ls)
         (let ((p (open-input-string (car ls))))
           (let* ((pid (read p)) (ms (read p))) (list pid ms))))))

;; The shell at `shell-path`, its stderr appended to `err`.
(define (start-at-shell shell-path store socket launch extra err)
  (let ((command (string-append
                   "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
                   "THEOURGIA_RUN=" sock-here "/run exec " launch
                   "scheme --script " shell-path " --store " store
                   (if socket (string-append " --socket " socket) "")
                   extra
                   " 2>>" err)))
    (let-values (((to from errs pid) (open-process-ports command 'line (native-transcoder))))
      (list to from pid))))

(define xstore (string-append here "/store"))

(define (stub-shell d launch . extra)
  (start-at-shell (string-append (car d) "/mcp/server.sc") xstore #f
                  launch (if (pair? extra) (car extra) "") (stub-err d)))

(define (stub-talk d launch frames) (drain (stub-shell d launch) frames))

(define (call-tool-stdin name argv stdin)
  (string-append "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":"
                 (json->string name) ",\"arguments\":{\"argv\":" (json->string (list->vector argv))
                 ",\"stdin\":" (json->string stdin) "}}}"))

(define describe-frame (call-tool "theourgia_describe" '()))
(define tools-list-frame "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/list\"}")
(define (eval-call argv) (call-tool "theourgia_eval" argv))

(define (tool-names line)
  (let ((tools (field line "result" "tools")))
    (if (vector? tools)
        (let loop ((i 0) (acc '()))
          (if (= i (vector-length tools)) (reverse acc)
              (loop (+ i 1) (cons (json-ref* (vector-ref tools i) "name") acc))))
        '())))

(define (tool-description line name)
  (let ((tools (field line "result" "tools")))
    (and (vector? tools)
         (let loop ((i 0))
           (cond ((= i (vector-length tools)) #f)
                 ((equal? (json-ref* (vector-ref tools i) "name") name)
                  (json-ref* (vector-ref tools i) "description"))
                 (else (loop (+ i 1))))))))

(define (reason-of line) (field line "error" "data" "reason"))
(define (diag-of line) (field line "error" "data" "diag"))
(define (message-of line) (field line "error" "message"))

(define (text-datum line)
  (let ((t (text-of line)))
    (if (string? t) (guard (e (#t 'unreadable)) (read (open-input-string t))) t)))

;; The command line's own answer bytes for an eval, with the environment the
;; shell gives its child: THEOURGIA_STORE and THEOURGIA_WIRE=1.
(define (cli-eval-bytes store env argv)
  (let ((out (string-append here "/cli-eval.txt")))
    ;; The runner gate is off for the command line, whatever the fixture's own
    ;; environment holds, as it is for the shell in the rows that compare.
    (system (string-append
              "env -u THEOURGIA_RUNNERS "
              "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' "
              "THEOURGIA_RUN=" sock-here "/run THEOURGIA_STORE=" store " THEOURGIA_WIRE=1 " env
              " scheme --script ../core.sc eval"
              (apply string-append (map (lambda (a) (string-append " " (shell-quote a))) argv))
              " > " out " 2>/dev/null < /dev/null"))
    (file-text out)))

;; Whole seconds apart from the rest: a time-duration's nanoseconds must be
;; below one second, and 3500 ms written as nanoseconds alone is refused.
(define (pause-ms ms) (sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (div ms 1000))))

;; Until `ok?` answers true or `ms` pass; -> its last answer.
(define (within ms ok?)
  (let ((end (+ (wall-ms) ms)))
    (let loop ()
      (let ((v (ok?)))
        (cond (v v) ((> (wall-ms) end) #f) (else (pause-ms 50) (loop)))))))

(define (ps-stat pid)
  (let ((out (string-append here "/ps.txt")))
    (system (string-append "ps -o stat= -p " (number->string pid) " > " out " 2>/dev/null"))
    (let ((t (file-text out)))
      (let loop ((i 0))
        (cond ((= i (string-length t)) "")
              ((char-whitespace? (string-ref t i)) (loop (+ i 1)))
              (else (substring t i (string-length t))))))))

;; The call directories this shell pid left under the run root, by name.
(define (call-dirs-of pid)
  (let ((out (string-append here "/calls.txt")))
    (system (string-append "find " sock-here "/run -maxdepth 2 -name 'mcp-" (number->string pid)
                           "-*' > " out " 2>/dev/null"))
    (lines-of-text (file-text out))))

;; ONE STUB, MANY BEHAVIOURS, chosen by its first argument. Each mode is one
;; of the child endings the rows below are about. `calldir` finds the call's
;; own directory: the shell is the stub's parent, and its directories are
;; named after its pid under the run root, which the stub inherits.
(define STUB-MODES
  (string-append
    "(define mode (if (pair? (cddr (command-line))) (caddr (command-line)) \"\"))\n"
    "(define (out! s) (put-string (current-output-port) s) (flush-output-port (current-output-port)))\n"
    "(define (err! s) (put-string (current-error-port) s) (flush-output-port (current-error-port)))\n"
    "(define (calldir)\n"
    "  (let ((f (string-append (getenv \"THEOURGIA_RUN\") \"/../calldir-\" (number->string (get-process-id)))))\n"
    "    (system (string-append \"ls -d \\\"$THEOURGIA_RUN\\\"/*/mcp-$(ps -o ppid= -p \" (number->string (get-process-id))"
    " \" | tr -d ' ')-* | tail -1 > \" f))\n"
    "    (let ((t (call-with-input-file f get-string-all))) (substring t 0 (- (string-length t) 1)))))\n"
    "(cond\n"
    " ((string=? mode \"ok\") (out! \"(ok (stub))\\n\") (exit 0))\n"
    " ((string=? mode \"empty\") (exit 0))\n"
    " ((string=? mode \"exit2\") (out! \"(ok x)\\n\") (exit 2))\n"
    " ((string=? mode \"err1\") (out! \"(error x)\\n\") (exit 1))\n"
    " ((string=? mode \"open\") (out! \"(ok\") (exit 0))\n"
    " ((string=? mode \"fffe\") (let ((o (standard-output-port))) (put-bytevector o (bytevector 255 254)) (flush-output-port o)) (exit 0))\n"
    " ((string=? mode \"forever\") (let loop () (sleep (make-time 'time-duration 0 1)) (loop)))\n"
    " ((string=? mode \"late\") (sleep (make-time 'time-duration 0 2)) (out! \"(ok late)\\n\") (exit 0))\n"
    " ((string=? mode \"slow\") (sleep (make-time 'time-duration 0 3)) (out! \"(ok slow)\\n\") (exit 0))\n"
    " ((string=? mode \"exit-in-3\") (sleep (make-time 'time-duration 0 3)) (exit 0))\n"
    " ((string=? mode \"sigkill\") (out! \"half\") (err! \"diag line\\n\")"
    " (system (string-append \"kill -9 \" (number->string (get-process-id)))) (sleep (make-time 'time-duration 0 5)))\n"
    " ((or (string=? mode \"bigdiag0\") (string=? mode \"bigdiag2\"))"
    " (err! (make-string (- 1048576 4096) #\\a))"
    " (err! (let loop ((i 0) (acc '())) (if (= i 4096) (list->string (reverse acc)) (loop (+ i 1) (cons (string-ref \"0123456789\" (mod i 10)) acc)))))"
    " (out! \"(ok big)\\n\") (exit (if (string=? mode \"bigdiag0\") 0 2)))\n"
    " ((string=? mode \"unlinkanswer\") (out! \"(ok gone)\\n\")"
    " (let ((d (calldir))) (system (string-append \"rm -f '\" d \"/answer'; mkdir '\" d \"/answer'\"))) (exit 0))\n"
    " ((string=? mode \"unlinkdiag\") (err! \"diag gone\\n\")"
    " (let ((d (calldir))) (system (string-append \"rm -f '\" d \"/diag'; mkdir '\" d \"/diag'\"))) (exit 2))\n"
    " ((string=? mode \"cutdiag\") (let ((e (standard-error-port))) (put-bytevector e (string->utf8 (make-string 2000 (integer->char #x20AC)))) (flush-output-port e)) (exit 2))\n"
    " ((string=? mode \"extrafile\")"
    " (let ((d (calldir))) (system (string-append \"touch '\" d \"/extra'\"))) (out! \"(ok x)\\n\") (exit 0))\n"
    " (else (out! \"(ok (mode unknown))\\n\") (exit 0)))\n"))

(define STUB-ECHO
  (string-append
    "(write (list 'ok (list 'argv (cddr (command-line)))"
    " (list 'env (getenv \"THEOURGIA_STORE\") (getenv \"THEOURGIA_WIRE\") (getenv \"THEOURGIA_WRITER\"))))"
    " (newline) (flush-output-port (current-output-port)) (exit 0)"))

(define STUB-WRAPPER
  (string-append
    "(import (only (theourgia ffi) exec-argv!))"
    " (exec-argv! (append (list \"scheme\" \"--script\" " (scheme-literal (string-append repo "/core.sc"))
    ") (cdr (command-line))))"))

(define modes (stub-dir! "modes" STUB-MODES))
(define (mode-call mode . more) (eval-call (cons mode more)))

;; Make sure the store's daemon is up before rows that assume it.
(talk (list hello ready tools-list-frame))

;; ---- X1 the catalogue ---------------------------------------------------------
(x-family "X1"
(let ((out (talk (list hello ready tools-list-frame))))
  (let ((names (tool-names (cadr out))))
    (want "X1 tools/list holds theourgia_eval once, no theourgia_init and no theourgia_serve, and eval's description names --lang"
          (list (length (filter (lambda (n) (equal? n "theourgia_eval")) names))
                (and (member "theourgia_init" names) #t)
                (and (member "theourgia_serve" names) #t)
                (let ((d (tool-description (cadr out) "theourgia_eval"))) (and (string? d) (contains? d "--lang"))))
          '(1 #f #f #t))
    ;; THE DESCRIPTIONS SAY WHAT A MODEL WOULD OTHERWISE GUESS: every tool is
    ;; bound to one store and actor (a model called a tool with --store and
    ;; got a bare refusal), and the query tool shows a goal, not a word.
    (want "X1 every tool's description says it is bound to one store and actor and names the four options"
          (let ((ds (map (lambda (n) (tool-description (cadr out) n)) names)))
            (list (> (length names) 10)
                  (filter (lambda (n) (let ((d (tool-description (cadr out) n)))
                                        (not (and (string? d)
                                                  (contains? d "This tool is bound to one store and actor; --store, --actor, --socket and --wire are not accepted here.")))))
                          names)))
          '(#t ()))
    (want "X1 the query tool's description shows a goal form: (score ?b \"<text>\" ?s)"
          (let ((d (tool-description (cadr out) "theourgia_query"))) (and (string? d) (contains? d "(score ?b \"<text>\" ?s)")))
          #t)
    (want "X1 initialize's instructions no longer say eval is only in the local CLI"
          (let ((t (field (car out) "result" "instructions")))
            (if (string? t) (contains? t "only in the local CLI") 'no-instructions))
          #f))))

;; ---- X2 a child, not this process ----------------------------------------------
;; An exec would have ended the session; an in-process load would not have
;; run the stub.
(x-family "X2"
(let* ((c (string-append (cadr modes)))
       (_ (system (string-append "rm -f " c)))
       (out (stub-talk modes "" (list hello ready (mode-call "ok") describe-frame))))
  (want "X2 the stub's answer is eval's text, the next frame is answered, and the stub ran once"
        (list (is-error-of (cadr out)) (text-of (cadr out))
              (starts-with-text? (text-of (caddr out)) "(ok")
              (length (counter-lines c)))
        '(#f "(ok (stub))\n" #t 1))))

;; ---- X3 byte fidelity, with the real core ----------------------------------------
(x-family "X3"
(let* ((cases (list '("(+ 1 2)")
                    '("--timeout-ms" "0" "(+ 1 2)")
                    '("--lang" "shell" "echo hi")
                    '("--timeout-ms" "1" "(let loop () (loop))")
                    '("(begin (display \"(error transport-unknown x)\") 0)")))
       (through-mcp (let ((out (talk* (append (list hello ready) (map eval-call cases))
                                      xstore #f "env -u THEOURGIA_RUNNERS " "")))
                      (map (lambda (l) (list (is-error-of l) (text-of l))) (cdr out))))
       (through-cli (map (lambda (argv) (cli-eval-bytes xstore "" argv)) cases)))
  (want "X3 each answer is the command line's bytes for the same argv and environment, isError false"
        (map (lambda (m c)
               (cond ((not (eq? (car m) #f)) (list 'is-error (car m)))
                     ((equal? (cadr m) c) 'same-bytes)
                     (else (list 'differ (cadr m) c))))
             through-mcp through-cli)
        '(same-bytes same-bytes same-bytes same-bytes same-bytes))
  (want "X3 CONTROL: the five answers are the five kinds the row is about"
        (map (lambda (m) (let ((t (cadr m)))
                           (cond ((not (string? t)) t)
                                 ((starts-with-text? t "(ok (values (3))") 'ok)
                                 ((contains? t "eval-arguments") 'eval-arguments)
                                 ((contains? t "runners-disabled") 'runners-disabled)
                                 ((contains? t "eval-limit") 'eval-limit)
                                 ((contains? t "(stdout \"(error transport-unknown x)\")") 'printed)
                                 (else t))))
             through-mcp)
        '(ok eval-arguments runners-disabled eval-limit printed))))

(x-family "X3"
(let* ((d (stub-dir! "x3f" "(put-string (current-output-port) \"(error transport-unknown x)\\n\") (flush-output-port (current-output-port)) (exit 1)"))
       (out (stub-talk d "" (list hello ready (eval-call '("x"))))))
  (want "X3 a stub whose whole answer reads like a transport failure comes back as that text, isError false"
        (list (is-error-of (cadr out)) (text-of (cadr out)))
        '(#f "(error transport-unknown x)\n"))))

;; ---- X4 the transport is not the caller's to name ------------------------------------
(x-family "X4"
(let* ((d (stub-dir! "x4" STUB-ECHO))
       (refused (stub-talk d "" (list hello ready
                                      (eval-call '("--store" "elsewhere" "(+ 1 2)"))
                                      (eval-call '("--actor" "someone" "(+ 1 2)"))
                                      (eval-call '("--wire" "(+ 1 2)"))
                                      (eval-call '("--socket" "elsewhere.sock" "(+ 1 2)")))))
       (lines-then (length (counter-lines (cadr d))))
       (passed (stub-talk d "" (list hello ready
                                     (eval-call '("(display \"--store y\")"))
                                     (eval-call '("--" "--store")))))
       (daemon-route (talk (list hello ready
                                 (call-tool "theourgia_read" '("--store" "elsewhere" "x.1"))
                                 (call-tool "theourgia_read" '("--actor" "someone" "x.1"))
                                 (call-tool "theourgia_read" '("--wire" "x.1"))
                                 (call-tool "theourgia_read" '("--socket" "elsewhere.sock" "x.1")))))
       (named (lambda (o) (string-append "(error bad-request transport-option-in-rpc (option \"" o "\") (belongs-to shell))\n")))
       (four '("--store" "--actor" "--wire" "--socket")))
  ;; THE REFUSAL NAMES THE OPTION AND WHERE IT BELONGS, the same datum on both
  ;; routes: a bare `transport-option-in-rpc` left a model to guess which
  ;; argument to drop.
  (want "X4 --store, --actor, --wire and --socket each answer the refusal naming that option as a result, and no child ran"
        (list (map (lambda (l) (list (is-error-of l) (text-of l))) (cdr refused)) lines-then)
        (list (map (lambda (o) (list #f (named o))) four) 0))
  (want "X4 the daemon route answers each of the four with the same datum, byte for byte"
        (map (lambda (l) (text-of l)) (cdr daemon-route))
        (map named four))
  ;; AND --help AND -h, WHICH THE COMMAND LINE ANSWERS ITSELF: through
  ;; the shell, on the child's route and the daemon's, each is refused by name
  ;; and nothing runs -- a help request is never carried out as the verb.
  (want "X4 --help and -h are the command line's: each is refused by name on the child route and the daemon route, and no child ran"
        (let* ((before (length (counter-lines (cadr d))))
               (child (stub-talk d "" (list hello ready (eval-call '("--help" "(+ 1 2)")) (eval-call '("-h" "(+ 1 2)")))))
               (ran (- (length (counter-lines (cadr d))) before))
               (daemon (talk (list hello ready (call-tool "theourgia_read" '("--help" "x.1"))
                                   (call-tool "theourgia_read" '("-h" "x.1"))))))
          (list (map text-of (cdr child)) ran (map text-of (cdr daemon))))
        (list (list (named "--help") (named "-h")) 0 (list (named "--help") (named "-h"))))
  (want "X4 the first transport option written is the one named"
        (text-of (cadr (talk (list hello ready (call-tool "theourgia_read" '("--wire" "--store" "elsewhere" "x.1"))))))
        (named "--wire"))
  (want "X4 a positional that only spells --store, and --store after --, reach the child as the caller wrote them"
        (map (lambda (l) (let ((dt (text-datum l)))
                           (and (pair? dt) (let ((a (assq 'argv (cdr dt)))) (and a (cadr a))))))
             (cdr passed))
        '(("(display \"--store y\")") ("--" "--store")))))

;; ---- DT the daemon's rendered text: the shell reads it with plain-datum ---------
;;
;; NEVER: describe's catalogue and a transport's refusal are the daemon's
;; rendered text, read with plain-datum (theourgia client), as every reader of
;; that text is. The shape check they used refused what `write` prints -- a
;; character, a bytevector -- and the catalogue then read as unavailable. A
;; fake daemon answers every request (tools/list asks describe) with bytes
;; read from a file.
(x-family "DT"
(let* ((dsock (string-append sock-here "/dt.sock"))
       (dpeer (string-append here "/dt-peer.sc"))
       (dreply (string-append here "/dt.reply"))
       (dstore (string-append here "/store"))
       (answering
         (lambda (reply)
           (call-with-output-file dreply (lambda (p) (display reply p)) 'truncate)
           (call-with-output-file dpeer
             (lambda (port)
               (for-each (lambda (l) (display l port) (newline port))
                 (list "(import (chezscheme) (theourgia sched) (theourgia net))"
                       (string-append "(define reply (call-with-port (open-file-input-port \"" dreply "\") get-bytevector-all))")
                       "(start-scheduler"
                       "  (lambda ()"
                       (string-append "    (listen! \"" dsock "\" 16)")
                       "    (let serve ()"
                       "      (receive (after 20000 (exit 0))"
                       "               (`(accepted ,ref) (conn-read-start! ref) (serve))"
                       "               (`(data ,r ,bv) (conn-write! r reply 'last) (serve))"
                       "               (`(written ,r ,t ,st) (conn-close! r) (serve))"
                       "               (`(eof ,r) (serve))"
                       "               (`#(DOWN ,w ,y) (serve))))))")))
             'truncate)
           (system (string-append "rm -f " dsock))
           (system (string-append "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' scheme --script " dpeer " > /dev/null 2>&1 &"))
           (let up ((k 0))
             (cond ((file-exists? dsock) 'up) ((> k 300) 'never) (else (system "sleep 0.05") (up (+ k 1)))))))
       (stop (lambda () (system (string-append "pkill -f " dpeer " 2>/dev/null")) (system (string-append "rm -f " dsock))))
       (envelope (lambda (stdout exit origin)
                   (string-append "(answer (stdout " (format "~s" stdout) ") (stderr \"\") (exit " (number->string exit)
                                  ") (origin " origin "))\n")))
       (catalogue-with (lambda (extra)
                         (envelope (string-append "(ok (verbs (outline (usage (outline)) (description \"Outline.\") "
                                                  "(protocol #f) (route daemon) " extra ")) (protocol \"P\"))\n")
                                   0 "core")))
       (listing (lambda (reply)
                  (answering reply)
                  ;; A HARD BOUND ON THE SHELL: a reader stuck on a reply would hold
                  ;; this drain until EOF, and nothing else ends it.
                  (let* ((t0 (wall-ms))
                         (out (talk* (list hello ready tools-list-frame) dstore dsock
                                     "perl -e 'alarm shift; exec @ARGV' 20 " ""))
                         (ms (- (wall-ms) t0)))
                    (stop)
                    (list (cadr out) ms)))))
  (want "DT-mcp a catalogue holding a character is read: the tool is listed (the old shape check made it unavailable)"
        (tool-names (car (listing (catalogue-with "(note #\\a)"))))
        '("theourgia_outline"))
  (want "DT-mcp and one holding a bytevector"
        (tool-names (car (listing (catalogue-with "(note #vu8(1 2))"))))
        '("theourgia_outline"))
  (want "DT-mcp a catalogue whose datum label shares structure is refused: unavailable"
        (field (car (listing (envelope "(ok (verbs #0=(x) #0#) (protocol \"P\"))\n" 0 "core"))) "error" "data" "kind")
        "unavailable")
  (want "DT-mcp a catalogue holding #e1e100000 is refused, unavailable, and quickly"
        (let ((r (listing (catalogue-with "(note #e1e100000)"))))
          (list (field (car r) "error" "data" "kind") (< (cadr r) 15000)))
        '("unavailable" #t))
  (want "DT-mcp a transport's refusal holding a character is read: its own kind, not unavailable"
        (field (car (listing (envelope "(error draining (note #\\a))\n" 1 "transport"))) "error" "data" "kind")
        "draining")
  (want "DT-mcp a transport's refusal whose datum label shares structure is refused: unavailable"
        (field (car (listing (envelope "(error draining #0=(x) #0#)\n" 1 "transport"))) "error" "data" "kind")
        "unavailable")))

;; ---- X4b the child's argv is the caller's, and its parse is the command line's --------
(x-family "X4b"
(let* ((d (stub-dir! "x4b" STUB-WRAPPER))
       (argvs (list '("--" "(+ 1 2)")
                    '("--store" "X" "--store" "Y")
                    '("--store")
                    '("--timeout-ms")))
       (out (stub-talk d "env -u THEOURGIA_RUNNERS " (append (list hello ready) (map eval-call argvs))))
       (cli (map (lambda (argv) (cli-eval-bytes xstore "" argv)) argvs)))
  (want "X4b each answers the command line's bytes for the same argv, and the child answered every one"
        (list (map (lambda (l c) (if (equal? (text-of l) c) 'same-bytes (list 'differ (text-of l) c)))
                   (cdr out) cli)
              (length (counter-lines (cadr d))))
        (list '(same-bytes same-bytes same-bytes same-bytes) 4))
  (want "X4b CONTROL: -- then a source is an ok answer in wire form; the three bad argvs are eval-arguments"
        (map (lambda (l) (let ((t (text-of l)))
                           (cond ((starts-with-text? t "(ok (values (3))") 'ok)
                                 ((contains? t "eval-arguments") 'eval-arguments)
                                 (else t))))
             (cdr out))
        '(ok eval-arguments eval-arguments eval-arguments))))

(x-family "X4b"
(let* ((d (stub-dir! "x4c" STUB-ECHO))
       (out (stub-talk d "" (list hello ready (eval-call '("--timeout-ms" "5" "(+ 1 2)" "")))))
       (dt (text-datum (cadr out))))
  (want "X4b the child's argv is exactly the caller's: nothing prepended, nothing appended"
        (and (pair? dt) (let ((a (assq 'argv (cdr dt)))) (and a (cadr a))))
        '("--timeout-ms" "5" "(+ 1 2)" ""))))

;; ---- X5 the writer: the session's, replacing the variable -----------------------------
;; A store of its own with one code block; three writers draft it.
(define x5store (string-append here "/x5store"))
(define x5src (string-append here "/x5src"))
(system (string-append "mkdir -p " x5store " " x5src))
(call-with-output-file (string-append x5src "/a.sh") (lambda (p) (put-string p "echo x5 committed\n")) 'truncate)
(cli-answer x5store '("init"))
(cli-answer x5store (list "import-code" x5src))
(define x5block
  (let ((answer (guard (e (#t #f)) (read (open-input-string (cli-answer x5store '("grep" "x5 committed")))))))
    (let find ((x answer))
      (cond ((and (pair? x) (eq? (car x) 'match) (pair? (cdr x)) (string? (cadr x))) (cadr x))
            ((pair? x) (or (find (car x)) (find (cdr x))))
            (else #f)))))
(for-each (lambda (w)
            (cli-answer x5store (list "write" "--writer" w (or x5block "none")
                                      (string-append "echo x5 draft of " w "\n"))))
          '("w5" "v5"))
(define x5-source (string-append "(block \"" (or x5block "none") "\")"))
(define (x5-reads line)
  (let ((t (text-of line)))
    (list (and (string? t) (starts-with-text? t "(ok"))
          (and (string? t) (contains? t "draft of w5"))
          (and (string? t) (contains? t "draft of v5")))))

(x-family "X5"
(let ((out (talk* (list hello ready
                        (eval-call (list "--working" x5-source))
                        (eval-call (list "--working" "--latest" x5-source))
                        (eval-call (list "--lang" "shell" "--working" "cat a.sh"))
                        (eval-call (list "--working" "--writer" "v5" x5-source)))
                  x5store #f "env THEOURGIA_WRITER=w5 THEOURGIA_RUNNERS=on " "")))
  (want "X5 a shell started with THEOURGIA_WRITER=w5: the cut, the view and a runner's projection read w5's draft; --writer v5 reads v5's"
        (map x5-reads (cdr out))
        '((#t #t #f) (#t #t #f) (#t #t #f) (#t #f #t)))))

(x-family "X5"
(let ((out (talk* (list hello ready (eval-call (list "--working" x5-source)))
                  x5store #f "env THEOURGIA_WRITER= " " --writer w5")))
  (want "X5 a shell started with --writer w5 and no variable: eval --working reads w5's draft"
        (x5-reads (cadr out))
        '(#t #t #f))))

;; A derived writer writes its own draft through the daemon route, then its
;; eval --working reads it: the child's writer is the session's.
(x-family "X5"
(let ((out (talk* (list hello ready
                        (call-tool "theourgia_write" (list (or x5block "none") "echo x5 draft of the session\n"))
                        (eval-call (list "--working" x5-source)))
                  x5store #f no-writer " --actor delta")))
  (want "X5 a derived session writes a draft and its eval --working reads that draft, not w5's or v5's"
        (list (starts-with-text? (text-of (cadr out)) "(ok")
              (let ((t (text-of (caddr out))))
                (list (and (string? t) (contains? t "draft of the session"))
                      (and (string? t) (contains? t "draft of w5"))
                      (and (string? t) (contains? t "draft of v5")))))
        '(#t (#t #f #f)))))

;; ---- X6 the input is the call's ------------------------------------------------------
(x-family "X6"
(let ((out (talk* (list hello ready (call-tool-stdin "theourgia_eval" '() "(+ 40 2)"))
                  xstore #f "env THEOURGIA_MCP_PREPARATION_MS=3000 " "")))
  (want "X6 stdin with no positional is the source, answered within the ordinary budget"
        (let ((t (text-of (cadr out)))) (if (string? t) (starts-with-text? t "(ok (values (42))") (cadr out)))
        #t)))

(x-family "X6"
(let* ((s (start-shell))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s (string-append (eval-call '("(+ 1 2)")) "\n" describe-frame))))
       (a (read-frame s)) (b (read-frame s)))
  (close-input! s)
  (let drain-rest () (unless (eof-object? (read-frame s)) (drain-rest)))
  (want "X6 an eval frame and a describe frame written in one write are answered in that order"
        (list (starts-with-text? (text-of a) "(ok (values (3))") (starts-with-text? (text-of b) "(ok (verbs"))
        '(#t #t))))

;; ---- X7 the gate is the shell's environment ---------------------------------------------
(define (eval-scratch-count)
  (let ((out (string-append here "/evalscratch.txt")))
    (system (string-append "find " sock-here "/run -name 'eval-*' | wc -l | tr -d ' ' > " out))
    (let ((t (file-text out))) (if (> (string-length t) 0) (substring t 0 (- (string-length t) 1)) "?"))))

(x-family "X7"
(let* ((before (eval-scratch-count))
       (out (talk* (list hello ready
                         (eval-call '("--lang" "shell" "echo hi"))
                         (eval-call '("--lang" "shell" "THEOURGIA_RUNNERS=on" "echo hi"))
                         (call-tool-stdin "theourgia_eval" '("--lang" "shell") "THEOURGIA_RUNNERS=on echo hi"))
                   xstore #f "env -u THEOURGIA_RUNNERS " "")))
  (want "X7 without THEOURGIA_RUNNERS in the shell's environment: runners-disabled, the variable in argv or stdin changes nothing, no eval scratch left behind"
        (list (map (lambda (l) (let ((t (text-of l))) (and (string? t) (contains? t "runners-disabled")))) (cdr out))
              (equal? before (eval-scratch-count)))
        '((#t #t #t) #t))))

(x-family "X7"
(let ((out (talk* (list hello ready (eval-call '("--lang" "shell" "echo hi")))
                  xstore #f "env THEOURGIA_RUNNERS=on " "")))
  (want "X7 with THEOURGIA_RUNNERS=on in the shell's environment: echo hi answers ok with stdout hi"
        (let ((t (text-of (cadr out)))) (and (string? t) (starts-with-text? t "(ok") (contains? t "(stdout \"hi\\n\")")))
        #t)))

;; A daemon started WITH the gate on serves a shell started without it: the
;; daemon's environment is never consulted.
(define x7store (string-append here "/x7store"))
(define x7sock (string-append sock-here "/x7.sock"))
(system (string-append "mkdir -p " x7store))
(cli-answer x7store '("init"))
(system (string-append
          "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' THEOURGIA_RUNNERS=on "
          "THEOURGIA_RUN=" sock-here "/run scheme --script ../theourgiad.sc serve " x7store
          " --socket " x7sock " > " here "/x7.log 2>&1 &"))
(within 10000 (lambda () (file-exists? x7sock)))
(x-family "X7"
(let ((out (talk* (list hello ready (eval-call '("--lang" "shell" "echo hi")))
                  x7store x7sock "env -u THEOURGIA_RUNNERS " "")))
  (want "X7 a daemon started with THEOURGIA_RUNNERS=on, a shell without it: runners-disabled"
        (let ((t (text-of (cadr out)))) (and (string? t) (contains? t "runners-disabled")))
        #t)))

;; ---- X8 past the socket's deadline (opt-in) ----------------------------------------------
;; The answer deadline for a daemon call is 30 s; an evaluation's budget is its
;; own. 33 s of sleep is too long for every suite run, so this row runs only
;; with THEOURGIA_MCP_X8=1 and says so when it does not. The budget's own
;; discriminators are X9 and X9b, which run always.
(if (equal? (getenv "THEOURGIA_MCP_X8") "1")
    (want "X8 --lang shell --timeout-ms 40000 on sleep 33 answers ok past the socket's 30 s"
          (let* ((out (talk* (list hello ready (eval-call '("--lang" "shell" "--timeout-ms" "40000" "sleep 33")))
                             xstore #f "env THEOURGIA_RUNNERS=on " ""))
                 (t (text-of (cadr out))))
            (and (string? t) (starts-with-text? t "(ok")))
          #t)
    (printf "SKIP X8: set THEOURGIA_MCP_X8=1 to run the 33 s row (an opt-in, not a failure)\n"))

;; ---- X9 the budget ----------------------------------------------------------------------
(x-family "X9"
(let* ((c (cadr modes)) (_ (system (string-append "rm -f " c)))
       (s (stub-shell modes "env THEOURGIA_MCP_PREPARATION_MS=1000 "))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s (mode-call "forever" "--timeout-ms" "1"))))
       (answer (read-frame s))
       (arrived (wall-ms))
       (started (first-counter c))
       (gone (and started (within 2000 (lambda () (string=? "" (ps-stat (car started)))))))
       (_ (send-frame! s describe-frame))
       (next (read-frame s)))
  (close-input! s)
  (let drain-rest () (unless (eof-object? (read-frame s)) (drain-rest)))
  (want "X9 the deadline error arrives within 1002 ms plus 3 s of the stub's start, the stub is gone within 2 s, the next frame is answered"
        (list (let ((r (reason-of answer))) (and (string? r) (starts-with-text? r "deadline")))
              (and started (<= (- arrived (cadr started)) (+ 1002 3000)))
              (and gone #t)
              (starts-with-text? (text-of next) "(ok"))
        '(#t #t #t #t))))

(x-family "X9b"
(let ((out (stub-talk modes "env THEOURGIA_MCP_PREPARATION_MS=1000 "
                      (list hello ready (mode-call "late" "--timeout-ms" "1")))))
  (want "X9b preparation is bounded by the seam: a child that answers after 2 s is past the deadline, not an answer"
        (list (code-of (cadr out)) (let ((r (reason-of (cadr out)))) (and (string? r) (starts-with-text? r "deadline"))))
        '(-32603 #t))))

;; M18: an invalid --timeout-ms is not the budget; the child refuses it at once.
(x-family "X9"
(let ((out (talk (list hello ready (eval-call '("--timeout-ms" "-100000" "(+ 1 2)"))))))
  (want "X9 an invalid --timeout-ms is answered by the child's eval-arguments refusal, not a deadline"
        (let ((t (text-of (cadr out)))) (and (string? t) (contains? t "eval-arguments")))
        #t)))

;; ---- X10 a child that died by a signal ------------------------------------------------------
(x-family "X10"
(let* ((c (cadr modes)) (_ (system (string-append "rm -f " c)))
       (s (stub-shell modes ""))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s (mode-call "sigkill"))))
       (answer (read-frame s))
       (lines-now (length (counter-lines c)))
       (_ (pause-ms 500))
       (lines-later (length (counter-lines c)))
       (_ (send-frame! s describe-frame))
       (next (read-frame s)))
  (close-input! s)
  (let drain-rest () (unless (eof-object? (read-frame s)) (drain-rest)))
  (want "X10 signal 9 with the diagnostics in the data, one run and no replay, and the session goes on"
        (list (reason-of answer)
              (let ((d (diag-of answer))) (and (string? d) (contains? d "diag line")))
              lines-now lines-later
              (starts-with-text? (text-of next) "(ok"))
        '("signal 9" #t 1 1 #t))))

;; ---- X11 exit codes ---------------------------------------------------------------------------
(x-family "X11"
(let ((out (stub-talk modes "" (list hello ready (mode-call "empty") (mode-call "exit2")
                                     (mode-call "err1") (mode-call "fffe")))))
  (want "X11 exit 0 with nothing written, exit 2, exit 1 with an answer, and bytes that are not UTF-8"
        (list (reason-of (cadr out))
              (reason-of (caddr out))
              (list (is-error-of (cadddr out)) (text-of (cadddr out)))
              (reason-of (car (cddddr out))))
        '("empty-answer" "exit 2" (#f "(error x)\n") "not-utf8"))))

;; ---- X12 the diagnostics stay out of the answer, and only their tail is read ---------------------
(define x12-tail
  (let loop ((i 0) (acc '()))
    (if (= i 4096) (list->string (reverse acc))
        (loop (+ i 1) (cons (string-ref "0123456789" (mod i 10)) acc)))))

(x-family "X12"
(let ((out (stub-talk modes "" (list hello ready (mode-call "bigdiag0")))))
  (want "X12 1 MiB on stderr and an answer: the answer intact, the diagnostics not in it"
        (list (is-error-of (cadr out)) (text-of (cadr out)))
        '(#f "(ok big)\n"))))

(x-family "X12b"
(let* ((d modes)
       (_ (system (string-append "rm -f " (stub-err d))))
       (out (stub-talk d "env THEOURGIA_TRACE=1 " (list hello ready (mode-call "bigdiag2"))))
       (trace-lines (filter (lambda (l) (contains? l "(trace diag-read "))
                            (lines-of-text (file-text (stub-err d))))))
  (want "X12b exit 2: the diag is exactly the last 4096 bytes, and only that range was read: offset size-4096, length 4096"
        (list (reason-of (cadr out))
              (equal? (diag-of (cadr out)) x12-tail)
              (length trace-lines)
              (and (= 1 (length trace-lines))
                   (contains? (car trace-lines) " (1044480 4096))")))
        '("exit 2" #t 1 #t))))

;; ---- X13 every outcome removes the call's files, and leaks no descriptor --------------------------
;; The instrument is lsof on macOS, procstat on FreeBSD; neither is a red, not
;; a skip. The shell's regular files and pipes are counted as a multiset of
;; (type name) with descriptors 0-2 (the MCP stdio) left out; sockets are not
;; files or pipes, so the daemon's is not counted.
(define (descriptor-tool)
  (cond ((= 0 (system "command -v lsof > /dev/null 2>&1")) 'lsof)
        ((= 0 (system "command -v procstat > /dev/null 2>&1")) 'procstat)
        (else #f)))

;; NEVER: A READING THAT FAILED IS NOT AN EMPTY ONE. A tool that exits
;; non-zero, or prints nothing at all -- a live process always has lines --
;; gives #f, never the empty list a process holding nothing would.
(define (descriptors pid)
  (let ((out (string-append here "/fds.txt")))
    (define (read-with command)
      (and (= 0 (system (string-append command " > " out " 2>/dev/null")))
           (> (string-length (file-text out)) 0)))
    (case (descriptor-tool)
      ((lsof)
       (and (read-with (string-append "lsof -n -P -p " (number->string pid) " -F ftn"))
       ;; f<fd>, t<type>, n<name> lines, one group per descriptor. Only
       ;; numbered descriptors: the executable and its libraries are listed
       ;; as txt, and they are not what a call could leak.
       (let loop ((ls (lines-of-text (file-text out))) (fd #f) (type #f) (name #f) (acc '()))
         (define (flush)
           (if (and fd type (string->number fd) (> (string->number fd) 2)
                    (member type '("REG" "PIPE" "FIFO")))
               (cons (if (string=? type "REG") (string-append type " " (or name "")) (string-append type " " fd)) acc)
               acc))
         (define (rest-of l) (substring l 1 (string-length l)))
         (cond ((null? ls) (list-sort string<? (flush)))
               ((= 0 (string-length (car ls))) (loop (cdr ls) fd type name acc))
               ((char=? #\f (string-ref (car ls) 0)) (loop (cdr ls) (rest-of (car ls)) #f #f (flush)))
               ((char=? #\t (string-ref (car ls) 0)) (loop (cdr ls) fd (rest-of (car ls)) name acc))
               ((char=? #\n (string-ref (car ls) 0)) (loop (cdr ls) fd type (rest-of (car ls)) acc))
               (else (loop (cdr ls) fd type name acc))))))
      ((procstat)
       (and (read-with (string-append "procstat -f " (number->string pid)))
       ;; PID COMM FD T V FLAGS REF OFFSET PRO NAME: a vnode counts with its
       ;; name, the last field; a pipe by its type.
       (list-sort string<?
                  (let loop ((ls (cdr (append (lines-of-text (file-text out)) '("")))) (acc '()))
                    (cond ((null? ls) acc)
                          ((guard (e (#t #f))
                             (let* ((words (let split ((cs (string->list (car ls))) (w '()) (out '()))
                                             (cond ((null? cs) (reverse (if (null? w) out (cons (list->string (reverse w)) out))))
                                                   ((char-whitespace? (car cs))
                                                    (split (cdr cs) '() (if (null? w) out (cons (list->string (reverse w)) out))))
                                                   (else (split (cdr cs) (cons (car cs) w) out)))))
                                    (fd (and (>= (length words) 4) (string->number (list-ref words 2))))
                                    (t (and fd (list-ref words 3))))
                               (and fd (> fd 2) (member t '("v" "p"))
                                    (if (string=? t "v")
                                        (string-append t " " (list-ref words (- (length words) 1)))
                                        (string-append t " " (number->string fd))))))
                           => (lambda (t) (loop (cdr ls) (cons t acc))))
                          (else (loop (cdr ls) acc)))))))
      (else 'no-instrument))))

;; The command a process is running now, by ps, which both platforms have.
(define (command-of pid)
  (let ((out (string-append here "/comm.txt")))
    (system (string-append "ps -o comm= -p " (number->string pid) " > " out " 2>/dev/null"))
    (let ((t (file-text out)))
      (let trim ((e (string-length t)))
        (if (and (> e 0) (char-whitespace? (string-ref t (- e 1)))) (trim (- e 1)) (substring t 0 e))))))
(define (running-sleep? pid)
  (let* ((c (command-of pid)) (n (string-length c)))
    (and (>= n 5) (string=? (substring c (- n 5) n) "sleep"))))

;; THE INSTRUMENT SEES ONE MORE: two sleeping processes, one holding an extra
;; regular file open. Both live long enough for the reading and are stopped
;; after it; the row is red, not the file ended, if either did not start.
;;
;; NEVER: READ ONLY ONCE BOTH ARE `sleep`. The pid is written by the shell
;; just before it execs sleep, so a reading taken the moment the pid appears
;; can land in the exec. This row read 0 where 1 was wanted, twice, inside
;; the whole fixture; 200 readings of the same arrangement on its own, idle
;; and with every core busy, all read 1 -- so which window it was is not
;; measured, and this closes the exec one whatever it was.
(define x13-control
      (let* ((pa (string-append here "/pa.pid")) (pb (string-append here "/pb.pid"))
             (_ (system (string-append "rm -f " pa " " pb)))
             ;; The pid is written only after the extra file is open, so a
             ;; pid on disk means the descriptor is there to be seen.
             (_ (system (string-append "sh -c 'echo $$ > " pa "; exec sleep 60' > /dev/null 2>&1 &")))
             (_ (system (string-append "sh -c 'exec 7< /etc/hosts; echo $$ > " pb "; exec sleep 60' > /dev/null 2>&1 &")))
             (ready (within 5000 (lambda () (and (> (string-length (file-text pa)) 1) (> (string-length (file-text pb)) 1)))))
             (pid-a (and ready (started! (read (open-input-string (file-text pa))))))
             (pid-b (and ready (started! (read (open-input-string (file-text pb))))))
             (execed (and (number? pid-a) (number? pid-b)
                          (within 5000 (lambda () (and (running-sleep? pid-a) (running-sleep? pid-b))))))
             (a (and execed (descriptors pid-a)))
             (b (and execed (descriptors pid-b))))
        (for-each (lambda (p) (when (number? p) (signal! p "TERM")))
                  (list pid-a pid-b))
        (list (descriptor-tool) (and (list? a) (list? b) (- (length b) (length a))))))
(want "X13 CONTROL: the descriptor instrument (lsof or procstat) sees the one extra file a process holds"
      x13-control
      (list (descriptor-tool) 1))
(define x13-instrument-ok (equal? x13-control (list (descriptor-tool) 1)))

;; Six kinds of outcome, each answered as it should be, and afterwards no call
;; directory and no descriptor left behind. VOID, not red, when the
;; instrument did not see its own control above.
(define x13-label "X13 after twenty-three outcomes of six kinds -- ok, signal 9, deadline, core-missing, answer-unreadable, not-utf8 -- no call directory is left and the shell's descriptors are those it had")
(if (not x13-instrument-ok)
    (void-row x13-label (format "the descriptor instrument did not see its own control: ~s" x13-control))
(want "X13 after twenty-three outcomes of six kinds -- ok, signal 9, deadline, core-missing, answer-unreadable, not-utf8 -- no call directory is left and the shell's descriptors are those it had"
      (let* ((d (stub-dir! "x13" STUB-MODES))
             (s (stub-shell d "env THEOURGIA_MCP_PREPARATION_MS=1000 "))
             (pid (shell-pid s))
             (ask! (lambda (frame) (send-frame! s frame) (read-frame s)))
             (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)))
             (_ (ask! tools-list-frame))
             (before (descriptors pid))
             (core (string-append (car d) "/core.sc"))
             (kinds
               (append
                 (map (lambda (i) (text-of (ask! (mode-call "ok")))) '(1 2 3 4 5 6 7 8 9 10))
                 (map (lambda (i) (reason-of (ask! (mode-call "sigkill")))) '(1 2 3 4 5))
                 (map (lambda (i) (let ((r (reason-of (ask! (mode-call "forever" "--timeout-ms" "1")))))
                                    (if (and (string? r) (starts-with-text? r "deadline")) "deadline" r)))
                      '(1 2 3))
                 (begin (system (string-append "mv " core " " core ".away"))
                        (let ((r (map (lambda (i) (let ((m (message-of (ask! (mode-call "ok")))))
                                                    (if (and (string? m) (contains? m "core-missing")) "core-missing" m)))
                                      '(1 2))))
                          (system (string-append "mv " core ".away " core))
                          r))
                 (map (lambda (i) (reason-of (ask! (mode-call "unlinkanswer")))) '(1 2))
                 (list (reason-of (ask! (mode-call "fffe"))))))
             (after (descriptors pid))
             (left (call-dirs-of pid)))
        (close-input! s)
        (let dr () (unless (eof-object? (read-frame s)) (dr)))
        (list kinds left (and (list? before) (list? after) (equal? before after)) (descriptor-tool)))
      (list (append (map (lambda (i) "(ok (stub))\n") '(1 2 3 4 5 6 7 8 9 10))
                    (map (lambda (i) "signal 9") '(1 2 3 4 5))
                    (map (lambda (i) "deadline") '(1 2 3))
                    (map (lambda (i) "core-missing") '(1 2))
                    (map (lambda (i) "answer-unreadable") '(1 2))
                    (list "not-utf8"))
            '() #t (descriptor-tool))))

;; ---- X14 a call in flight at EOF is answered, then the shell ends ---------------------------------
(x-family "X14"
(let* ((frames (string-append here "/x14.in")) (out (string-append here "/x14.out")) (rc (string-append here "/x14.rc")))
  (call-with-output-file frames
    (lambda (p) (for-each (lambda (f) (put-string p f) (newline p)) (list hello ready (mode-call "slow"))))
    'truncate)
  (system (string-append
            "CHEZSCHEMELIBDIRS=" libs " CHEZSCHEMELIBEXTS='" exts "' THEOURGIA_RUN=" sock-here "/run "
            "scheme --script " (car modes) "/mcp/server.sc --store " xstore
            " < " frames " > " out " 2>> " (stub-err modes) "; echo $? > " rc))
  (let ((lines (lines-of-text (file-text out))))
    (want "X14 the eval written before EOF is answered, then the shell exits 0"
          (list (length lines) (and (= 2 (length lines)) (text-of (cadr lines))) (file-text rc))
          '(2 "(ok slow)\n" "0\n")))))

;; ---- X15 two shells, one store: evaluations overlap ------------------------------------------------
;; The two sends are required to be within 100 ms of each other, so a delay
;; between them cannot pass a serialized pair; the bound after them is
;; 3.5 s from the first send, where one-after-the-other needs over 4.
(want "X15 two shells' sleep 2, sent within 100 ms of each other, both answer ok within 3.5 s of the first send"
      ;; THE POOL IS SET TO TWO, explicitly: the overlap is about the shells,
      ;; and on a machine with one processor the default pool would be one.
      (let* ((a (start-shell* xstore #f "env THEOURGIA_RUNNERS=on THEOURGIA_EVAL_SLOTS=2 " ""))
             (b (start-shell* xstore #f "env THEOURGIA_RUNNERS=on THEOURGIA_EVAL_SLOTS=2 " ""))
             (open! (lambda (s) (send-frame! s hello) (read-frame s) (send-frame! s ready)
                            (send-frame! s (eval-call '("(+ 1 1)"))) (read-frame s)))
             (_ (begin (open! a) (open! b)))
             ;; THE CLOCK IS READ BEFORE EACH SEND, and the answers are timed
             ;; from the first: a pause between a send and its reading could
             ;; otherwise hide a serialized pair.
             (sent-a (let ((t (wall-ms))) (send-frame! a (eval-call '("--lang" "shell" "sleep 2"))) t))
             (sent-b (let ((t (wall-ms))) (send-frame! b (eval-call '("--lang" "shell" "sleep 2"))) t))
             (ra (read-frame a)) (rb (read-frame b))
             (done (wall-ms)))
        (for-each (lambda (s) (close-input! s) (let dr () (unless (eof-object? (read-frame s)) (dr)))) (list a b))
        (list (starts-with-text? (text-of ra) "(ok") (starts-with-text? (text-of rb) "(ok")
              (<= (- sent-b sent-a) 100) (< (- done sent-a) 3500)))
      '(#t #t #t #t))

;; ---- X26 two shells, a pool of one: evaluations take turns -----------------------------------------
;; The inverse of X15. With THEOURGIA_EVAL_SLOTS=1 the second evaluation waits
;; for the first's slot. Observed directly, not by elapsed time: each source
;; leaves a marker of its own for the 2 s it runs and counts the markers
;; there twenty times while it runs, every 0.1 s -- always one when they took
;; turns; two, within 0.1 s of the later start, when both were let in. (Two
;; sources started more than 2 s apart would not overlap without any pool;
;; the sends are made back to back, so only a stall of that length hides it.
;; A brief overlap at the ends is also missed: the later source marking
;; after the earlier one's last count, and counting first after the earlier
;; marker is gone.)
(want "X26 two shells, THEOURGIA_EVAL_SLOTS=1: two sleep 2 sent together take turns, neither running while the other runs"
      (let* ((m (string-append here "/x26"))
             (_ (system (string-append "rm -rf " m "; mkdir -p " m)))
             (src (string-append "touch " m "/in.$$; i=0; while [ $i -lt 20 ]; do ls " m " | grep -c '^in[.]' >> " m "/seen.$$; sleep 0.1; i=$((i+1)); done; rm -f " m "/in.$$"))
             (a (start-shell* xstore #f "env THEOURGIA_RUNNERS=on THEOURGIA_EVAL_SLOTS=1 " ""))
             (b (start-shell* xstore #f "env THEOURGIA_RUNNERS=on THEOURGIA_EVAL_SLOTS=1 " ""))
             (open! (lambda (s) (send-frame! s hello) (read-frame s) (send-frame! s ready)
                            (send-frame! s (eval-call '("(+ 1 1)"))) (read-frame s)))
             (_ (begin (open! a) (open! b)))
             (_ (send-frame! a (eval-call (list "--lang" "shell" "--timeout-ms" "10000" src))))
             (_ (send-frame! b (eval-call (list "--lang" "shell" "--timeout-ms" "10000" src))))
             (ra (read-frame a)) (rb (read-frame b)))
        (for-each (lambda (s) (close-input! s) (let dr () (unless (eof-object? (read-frame s)) (dr)))) (list a b))
        (system (string-append "cat " m "/seen.* > " m "/all 2>/dev/null"))
        (let ((counts (filter (lambda (l) (> (string-length l) 0)) (lines-of-text (file-text (string-append m "/all"))))))
          (list (starts-with-text? (text-of ra) "(ok") (starts-with-text? (text-of rb) "(ok")
                (>= (length counts) 40) (for-all (lambda (l) (string=? l "1")) counts))))
      '(#t #t #t #t))

;; ---- X16 the reaper does not run while a child is owned ------------------------------------------------
;; Deterministic: the shell holds after the spawn and before its first poll;
;; the row waits for the hold, then for the stub to be a zombie (exited, not
;; collected), then releases. A shell that reaped any child inside its wait
;; would collect it there, and its own waitpid would find no child.
;;
;; NEVER: EVERY STEP OF THE ROW IS INSIDE ITS GUARD. On a tree whose ffi does
;; not know the hold stage the shell refuses at load; that is this row's red,
;; and the next write to its closed input must not end the file.
(want "X16 held before the first poll, the stub a zombie, then released: the stub's answer, and no hold expired"
      (let* ((d (stub-dir! "x16" STUB-MODES))
             (release (string-append here "/x16.release"))
             (_ (system (string-append "rm -f " release " " release ".held")))
             (s (stub-shell d (string-append "env THEOURGIA_INJECT=on THEOURGIA_HOLD=mcp-child-wait:" release " ")))
             (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                       (send-frame! s (mode-call "ok"))))
             (held (within 10000 (lambda () (file-exists? (string-append release ".held")))))
             (started (within 10000 (lambda () (first-counter (cadr d)))))
             (zombie (and started (within 10000 (lambda () (starts-with-text? (ps-stat (car started)) "Z")))))
             (_ (system (string-append "touch " release)))
             (answer (read-frame s)))
        (close-input! s)
        (let dr () (unless (eof-object? (read-frame s)) (dr)))
        (list (and held #t) (and zombie #t) (text-of answer)
              (contains? (file-text (stub-err d)) "hold-expired")))
      '(#t #t "(ok (stub))\n" #f))

;; ---- X17 preflight: nothing is sent when nothing can run -------------------------------------------------
;; The store's daemon is started first, by the real shell, so the catalogue
;; is served whatever the stub shell could or could not start.
(talk (list hello ready tools-list-frame))
(x-family "X17"
(let* ((d (stub-dir! "x17" #f))
       (out (stub-talk d "" (list hello ready (eval-call '("(+ 1 2)")) describe-frame))))
  (want "X17 no core.sc beside the shell: not sent, core-missing, the session goes on, nothing ran"
        (list (code-of (cadr out))
              (let ((m (message-of (cadr out)))) (and (string? m) (contains? m "was not sent") (contains? m "core-missing")))
              (starts-with-text? (text-of (caddr out)) "(ok")
              (length (counter-lines (cadr d))))
        '(-32603 #t #t 0))))

(talk (list hello ready tools-list-frame))
(x-family "X17"
(let* ((c (cadr modes)) (_ (system (string-append "rm -f " c)))
       (out (stub-talk modes "env THEOURGIA_SCHEME=/nonexistent " (list hello ready (mode-call "ok")))))
  (want "X17 a scheme that cannot be started, with the daemon already up: not sent, spawn-failed, nothing ran"
        (list (code-of (cadr out))
              (let ((m (message-of (cadr out)))) (and (string? m) (contains? m "spawn-failed")))
              (length (counter-lines c)))
        '(-32603 #t 0))))

;; ---- X18 a name already taken is left alone ------------------------------------------------------------
(define (key-dir-of store)
  (string-append (resolved-by-the-shell (string-append sock-here "/run")) "/" (store-key store)))

(x-family "X18"
(let* ((x18 (stub-dir! "x18" STUB-MODES))
       (s (stub-shell x18 ""))
       (pid (number->string (shell-pid s)))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s tools-list-frame) (read-frame s)))
       (kd (key-dir-of xstore))
       (n (lambda (i) (string-append kd "/mcp-" pid "-" (number->string i))))
       (other (string-append here "/x18-other"))
       (_ (system (string-append "mkdir -p " (n 0) " " other "; echo kept > " (n 0) "/kept"
                                 "; ln -s " other " " (n 1) "; echo file > " (n 2))))
       (_ (send-frame! s (mode-call "ok")))
       (answer (read-frame s)))
  (close-input! s)
  (let d () (unless (eof-object? (read-frame s)) (d)))
  ;; A call that reused a taken name could not remove it afterwards -- it
  ;; holds the row's own file -- and would say so on the shell's stderr.
  (want "X18 three taken names are untouched, the call used the fourth and removed it, and no directory was left behind"
        (list (text-of answer)
              (file-text (string-append (n 0) "/kept"))
              (file-symbolic-link? (n 1))
              (file-text (n 2))
              (file-exists? (n 3))
              (contains? (file-text (stub-err x18)) "call-directory-left"))
        '("(ok (stub))\n" "kept\n" #t "file\n" #f #f))))

(x-family "X18"
(let* ((c (cadr modes)) (_ (system (string-append "rm -f " c)))
       (s (stub-shell modes ""))
       (pid (number->string (shell-pid s)))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s tools-list-frame) (read-frame s)))
       (kd (key-dir-of xstore))
       (_ (for-each (lambda (i) (system (string-append "mkdir -p " kd "/mcp-" pid "-" (number->string i))))
                    '(0 1 2 3 4 5 6 7)))
       (_ (send-frame! s (mode-call "ok")))
       (answer (read-frame s)))
  (close-input! s)
  (let d () (unless (eof-object? (read-frame s)) (d)))
  (want "X18 eight names taken: not sent, scratch-unavailable, nothing ran"
        (list (code-of answer)
              (let ((m (message-of answer))) (and (string? m) (contains? m "scratch-unavailable")))
              (length (counter-lines c)))
        '(-32603 #t 0))))

;; ---- X19 a NUL cannot reach a C argv -----------------------------------------------------------------
(x-family "X19"
(let* ((c (cadr modes)) (_ (system (string-append "rm -f " c)))
       (out (stub-talk modes "" (list hello ready
                                      (eval-call (list (string-append "ok" (string #\nul) "x")))
                                      (call-tool-stdin "theourgia_eval" '("ok") (string-append "a" (string #\nul) "b"))))))
  (want "X19 a NUL in an argument or in stdin answers nul-in-argument as a result, and nothing ran"
        (list (map (lambda (l) (list (is-error-of l) (text-of l))) (cdr out)) (length (counter-lines c)))
        (list '((#f "(error bad-request nul-in-argument)\n") (#f "(error bad-request nul-in-argument)\n")) 0))))

;; ---- X20 a wait or a signal that fails ----------------------------------------------------------------
;; Each row has its own stub directory and counter, and every step is inside
;; the row's guard: on a tree whose ffi does not know the fault the shell
;; refuses at load, and that is the row's red.
(want "X20 a poll whose waitpid fails: the transport error, wait-failed 5, the call directory gone, the next frame answered"
      (let* ((d (stub-dir! "x20a" STUB-MODES))
             (s (stub-shell d "env THEOURGIA_INJECT=on THEOURGIA_FAULT=waitpid-fail@mcp-wait "))
             (pid (shell-pid s))
             (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                       (send-frame! s (mode-call "ok"))))
             (answer (read-frame s))
             (left (call-dirs-of pid))
             (_ (send-frame! s describe-frame))
             (next (read-frame s)))
        (close-input! s)
        (let dr () (unless (eof-object? (read-frame s)) (dr)))
        (list (code-of answer) (reason-of answer) left (starts-with-text? (text-of next) "(ok")))
      '(-32603 "wait-failed 5" () #t))

(want "X20 a deadline whose signal fails: signal-failed 5, the directory gone, and the stub collected by a later call's reap once it exited"
      (let* ((d (stub-dir! "x20b" STUB-MODES))
             (s (stub-shell d "env THEOURGIA_INJECT=on THEOURGIA_FAULT=kill-fail@mcp-signal THEOURGIA_MCP_PREPARATION_MS=1000 "))
             (pid (shell-pid s))
             (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                       (send-frame! s (mode-call "exit-in-3" "--timeout-ms" "1"))))
             (answer (read-frame s))
             (left (call-dirs-of pid))
             (stub (first-counter (cadr d)))
             (_ (pause-ms 3500))
             (_ (send-frame! s describe-frame))
             (next (read-frame s))
             (collected (and stub (within 3000 (lambda () (string=? "" (ps-stat (car stub))))))))
        (close-input! s)
        (let dr () (unless (eof-object? (read-frame s)) (dr)))
        (list (code-of answer) (reason-of answer) left (starts-with-text? (text-of next) "(ok") (and collected #t)))
      '(-32603 "signal-failed 5" () #t #t))

;; ---- X21 files that cannot be read --------------------------------------------------------------------
(x-family "X21"
(let ((out (stub-talk modes "" (list hello ready (mode-call "unlinkanswer") (mode-call "unlinkdiag")
                                     (mode-call "cutdiag")))))
  (want "X21 an answer file replaced by a directory: answer-unreadable; a diag replaced so: diag null; a diag cut inside a character: diag null"
        (list (reason-of (cadr out))
              (list (reason-of (caddr out)) (diag-of (caddr out)))
              (list (reason-of (cadddr out)) (diag-of (cadddr out))))
        '("answer-unreadable" ("exit 2" null) ("exit 2" null)))))

;; ---- X22 the answer is not parsed ------------------------------------------------------------------------
(x-family "X22"
(let ((out (stub-talk modes "" (list hello ready (mode-call "open")))))
  (want "X22 an answer that is only \"(ok\" comes back as that text, isError false"
        (list (is-error-of (cadr out)) (text-of (cadr out)))
        '(#f "(ok"))))

;; ---- X23 the environment's bindings are replaced, not appended -------------------------------------------
(x-family "X23"
(let* ((d (stub-dir! "x23" STUB-ECHO))
       (s (start-at-shell (string-append (car d) "/mcp/server.sc") xstore #f
                          "env THEOURGIA_STORE=/elsewhere THEOURGIA_WIRE=0 THEOURGIA_WRITER= " " --writer wx"
                          (stub-err d)))
       (out (drain s (list hello ready (eval-call '("x")))))
       (dt (text-datum (cadr out))))
  (want "X23 the child sees the shell's store, wire 1 and the session's writer, whatever the shell's own environment held"
        (and (pair? dt) (let ((e (assq 'env (cdr dt)))) (and e (cdr e))))
        (list xstore "1" "wx"))))

;; ---- X24 a call directory that cannot be removed ----------------------------------------------------------
(x-family "X24"
(let* ((d modes) (_ (system (string-append "rm -f " (stub-err d))))
       (s (stub-shell d ""))
       (pid (shell-pid s))
       (_ (begin (send-frame! s hello) (read-frame s) (send-frame! s ready)
                 (send-frame! s (mode-call "extrafile"))))
       (answer (read-frame s))
       (left (call-dirs-of pid))
       (_ (send-frame! s (mode-call "ok")))
       (next (read-frame s)))
  (close-input! s)
  (let dr () (unless (eof-object? (read-frame s)) (dr)))
  (want "X24 the answer is returned, the shell's stderr names that directory once, the directory is left with only the extra file, the next call succeeds"
        (list (text-of answer)
              ;; Every call-directory-left line, and exactly this one: the
              ;; shell writes the path under the run root it resolved (/tmp
              ;; is /private/tmp on macOS), so the row resolves it the same way.
              (let ((lines (filter (lambda (l) (contains? l "call-directory-left"))
                                   (lines-of-text (file-text (stub-err d))))))
                (and (pair? left)
                     (equal? lines (list (string-append "(theourgia-mcp call-directory-left \""
                                                        (resolved-by-the-shell (car left)) "\")")))
                     1))
              (length left)
              (and (= 1 (length left))
                   (let ((out (string-append here "/x24ls.txt")))
                     (system (string-append "ls -A " (car left) " > " out))
                     (file-text out)))
              (text-of next))
        '("(ok x)\n" 1 1 "extra\n" "(ok (stub))\n"))))

;; ---- M13's row: the route comes from the catalogue, not from the name ------------------------------------
;; A peer that serves a catalogue routing eval to the DAEMON: the shell must
;; send it there, and run no child. A shell that dispatched on the verb's name
;; would spawn.
(x-family "X25"
(let* ((saved wcatalogue)
       (_ (set! wcatalogue
                (reply-text
                  (string-append
                    "(ok (verbs "
                    "(eval (usage (eval <source>)) (description \"Evaluate.\") (protocol #f) (route daemon)) "
                    "(describe (usage (describe)) (description \"Describe.\") (protocol #f) (route daemon))) "
                    "(protocol \"p\"))\n"))))
       (_ (start-wpeer!))
       (d (stub-dir! "m13" STUB-ECHO))
       (out (drain (start-at-shell (string-append (car d) "/mcp/server.sc") xstore wsock "" "" (stub-err d))
                   (list hello ready (eval-call '("(+ 1 2)")))))
       (sent (filter (lambda (f) (and (pair? f) (memq 'eval f))) (recorded-frames))))
  (stop-wpeer!)
  (set! wcatalogue saved)
  (want "X25 a catalogue routing eval to the daemon: the shell sends it there, and no child runs"
        (list (text-of (cadr out)) (length sent) (length (counter-lines (cadr d))))
        '("(ok)\n" 1 0))))

;; ---- teardown ---------------------------------------------------------------
;;
;; NEVER: EVERY DAEMON THIS FILE CAUSED TO EXIST IS TAKEN DOWN. The shell
;; starts one when it cannot reach one, so a run of this file leaves
;; daemons behind that no row mentions -- measured, fifteen of them after
;; five runs, each holding a socket and a log.
;;
;; NOTE: THE PATTERN IS THIS RUN'S OWN DIRECTORY, which carries this
;; process's pid. A pattern like `serve` or `theourgiad.sc` would also match the
;; daemons of a suite running beside this one, and of another session
;; entirely.
;;
;; NEVER: A DAEMON GIVEN TERM DRAINS, for up to its drain budget (5000 ms,
;; daemon.sc), so a count taken after a fixed pause measured the drain and
;; not a survivor. The row polls until nothing matches, up to 10 s, and ends
;; as soon as that is so; what is still there then is named by its command
;; line, which also shows a process that matched without being this file's.
;; ONE PATTERN FOR THE KILL AND THE COUNT, ending at the "/" after the run's
;; directory: without it the pkill also stops the daemons of a run whose pid
;; begins with this one's digits, and a count on the looser pattern than the
;; kill's would list that run's daemons as this one's survivors.
(define mc-daemons (string-append "serve " here "/"))
(system (string-append "pkill -f '" mc-daemons "' 2>/dev/null"))
(let ((left (string-append here "/left.txt")))
  (define (survivors)
    (system (string-append "pgrep -fl '" mc-daemons "' > " left " 2>/dev/null"))
    (lines-of-text (file-text left)))
  (let loop ((waited 0))
    (let ((alive (survivors)))
      (if (or (null? alive) (>= waited 10000))
          (want "MC-teardown no daemon this run started is still alive once its drain is over (up to 10 s); a survivor is named"
                alive '())
          (begin (pause-ms 100) (loop (+ waited 100)))))))

(printf "rows: ~a\n~a failures\nmcp-shell complete\n" rows bad)
(exit (if (zero? bad) 0 1))
