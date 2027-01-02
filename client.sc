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

;;; (theourgia client) -- what a caller needs to reach a store, and
;;; nothing about what a store holds.
;;;
;;; NEVER: THIS LIBRARY IMPORTS NEITHER THE CORE NOR THE ACTOR SYSTEM. A
;;; client that had to load them would pay for the server it is trying to
;;; talk to; `f0-ondemand.sc` measured that cost at 200ms from source.
;;; The only things here are a path rule, a digest and the filesystem.
(library (theourgia client)
  (export socket-path run-root missing-home store-key resolved-name
          call! call-child! answer-limit no-daemon-errno? silence-window-ms unknown-outcome
          old-version-refusal-of? frame-at-version-1
          socket-path-fits? path-too-long socket-path-fits-to-serve? serve-path-too-long
          close-noting-failure join-bytes
          ensure-daemon! serve-log-path start-budget-ms socket-dir-refusal
          request-frame envelope-version answer-field readable-shape? plain-datum
          exit-code? symbol-char? wire-safe-spelling? verb-spelling-error
          next-attempt-token select-report program-launch store-here? store-absent? exited-without-report
          directory-of base-of in-directory digits? folds-case? same-spelling? backing-suffix? lock-spelling
          namespace-spelling namespace-candidate directory-to-make make-judged!)
  (import (rnrs base) (rnrs control) (rnrs bytevectors) (rnrs unicode) (rnrs hashtables)
          ;; NOTE: `write` AND `call-with-string-output-port` ARE HERE FOR ONE
          ;; REASON: `wire-safe-spelling?` asks the writer whether a symbol
          ;; prints as its own spelling, rather than carrying a second
          ;; model of when Chez escapes one.
          (only (chezscheme) getenv guard raise sleep make-time remp member exists for-all
                write call-with-string-output-port
                read open-string-input-port eof-object? eof-object with-exception-handler
                parameterize char-whitespace? get-process-id
                process close-port get-string-all)
          (only (theourgia ffi)
                real-path env-or machine-home wall-clock-ms file-size sun-path-max
                path-case-sensitive? theourgia-stage
                unix-socket-connect fd-read fd-close write-all!
                monotonic-ms socket-send-within! socket-read-within socket-expired? theourgia-silence-ms
                spawn-detached! spawn-piped! child-wait! trace-event! fs-error? fs-error-errno
                unreadable-entry? unreadable-entry-path unreadable-entry-reason unreadable-entry-errno
                entry-type read-entry entry-name-type mkdir-exclusive!
                ;; The pid wait, the hold seam, the record.
                waitpid-status hold-point! theourgia-fault
                with-mutation-record mutation-record)
          (only (theourgia platform-numbers) platform-number)
          (only (theourgia answers) classify-failure errno-clause)
          (only (theourgia render) render-wire)
          (only (theourgia digest) sha256 bytevector->hex))

  ;; ---- where a daemon's socket goes ----------------------------------------
  ;;
  ;; KEY: ONE FUNCTION, AND BOTH SIDES IMPORT IT. The daemon creates the
  ;; socket and every client looks for it; if the rule is written twice
  ;; they are two rules, and the day they differ a client starts a second
  ;; daemon for a store that already has one.
  ;;
  ;; NOTE: NOT BESIDE THE STORE, and this is the reason rather than a
  ;; preference: `sun_path` holds 104 bytes on macOS and FreeBSD. A store
  ;; may sit anywhere and be arbitrarily deep, so `<store>/socket` is a
  ;; path that simply fails to bind for stores that are otherwise fine --
  ;; the daemon then reports `listener-down` and looks broken.
  ;;
  ;; NOTE: AND THE STORE KEEPS NO POINTER FILE, so copying a store does not
  ;; carry a daemon with it.
  ;; NOTE: AN EMPTY VALUE IS NOT A ROOT, and `env-or` is where that rule
  ;; lives -- it was three separate length tests in three files until an
  ;; empty `THEOURGIA_RUN` put this socket directory at the filesystem
  ;; root and the daemon panicked trying to make it.
  ;; NEVER: NO HOME IS NO RUN ROOT, NOT ONE UNDER /tmp, for the reason
  ;; `machine-home` gives: a socket directory another account can make
  ;; first is a socket it can bind, and every request would go to it. With
  ;; neither THEOURGIA_RUN nor HOME this raises its datum.
  (define (run-root)
    (or (env-or "THEOURGIA_RUN")
        (let ((home (env-or "HOME")))
          (if home
              (string-append home "/.theourgia/run")
              (raise '(error no-home (needs "HOME" "THEOURGIA_RUN")))))))

  ;; THE CHECK EACH PROGRAM MAKES AT ITS START: the no-home datum of the
  ;; first of the two homes that is missing, the machine home's first, or
  ;; #f when both are there. A program with either missing does not run,
  ;; whatever its command, so no command finds out half way, after it has
  ;; made a directory or a connection. Only the two datums are caught;
  ;; anything else either definition raises goes on up.
  (define (missing-home)
    (define (asked home)
      (guard (e ((and (pair? e) (eq? (car e) 'error) (pair? (cdr e)) (eq? (cadr e) 'no-home)) e))
        (home)
        #f))
    (or (asked machine-home) (asked run-root)))

  ;; KEY: THE KEY IS THE PATH'S ONE REAL NAME. Several spellings reach one
  ;; directory -- a trailing slash, a `.`, a symlink, a relative path --
  ;; and a key derived from the spelling gives one store several
  ;; identities, which means several daemons and several locks.
  ;;
  ;; NEVER: MEASURED ON WHAT THIS REPLACES. The old key concatenated the
  ;; spelling in front of the device and inode, so `/tmp/x`, `/tmp/x/`, a
  ;; symlink to it and `/tmp/./x` produced FOUR different keys while
  ;; `stat` reported one device and one inode for all four. Its comment
  ;; said two names for one store reach one socket; they reached four.
  ;;
  ;; NOTE: A STORE THAT DOES NOT EXIST YET STILL NEEDS A KEY -- `init` is a
  ;; verb, and `serve` on a fresh directory is a thing people do. So the
  ;; LONGEST EXISTING PREFIX is resolved and the components below it are
  ;; appended.
  ;;
  ;; NEVER: RESOLVING ONLY THE PARENT IS NOT ENOUGH, AND THE WAY IT FAILS IS
  ;; QUIET. This first stopped after one level, and the comment claimed
  ;; the un-resolvable case was "stable for as long as the store does not
  ;; exist" -- true, and beside the point: the key a store gets before it
  ;; is created has to be the key it gets after. It was not. Measured on
  ;; macOS, where /tmp is a symlink to /private/tmp:
  ;;
  ;;   /tmp/probe/a, parent absent: f3b4bbe6ac2bdd72
  ;;   /tmp/probe/a, after mkdir:   a09d8755d6773226
  ;;
  ;; A caller that computed the socket path before `init` and a caller
  ;; that computed it after looked for two different sockets, and the one
  ;; that found nothing ran the store locally instead of saying so.
  ;; Climbing costs one `realpath` per absent level and returns exactly
  ;; what the old code did whenever the old code resolved anything.
  (define (split-last path)
    (let loop ((i (- (string-length path) 1)))
      (cond
        ((< i 0) (values "." path))
        ((char=? (string-ref path i) #\/)
         (values (if (zero? i) "/" (substring path 0 i))
                 (substring path (+ i 1) (string-length path))))
        (else (loop (- i 1))))))

  (define (join-under base parts)
    (if (null? parts)
        base
        (join-under (string-append (if (string=? base "/") "" base)
                                   "/"
                                   (car parts))
                    (cdr parts))))

  ;; NEVER: `.` AND `..` BELOW THE RESOLVED PREFIX ARE NOT FOLDED LEXICALLY.
  ;; Appended verbatim, `<dir>/x/a`, `<dir>/x/./a` and `<dir>/x/y/../a`
  ;; hashed to three different keys while the store did not exist, and
  ;; agreed the moment `realpath` could fold them -- a key that depends on
  ;; the spelling until the store appears.
  ;;
  ;; NEVER: AND THE FIRST FIX FOR IT WAS JUSTIFIED BY A CLAIM THAT IS FALSE.
  ;; It folded `.` and `..` as text, on the reasoning that "the prefix
  ;; came from realpath so it holds no symlinks, and the components below
  ;; it do not exist and therefore cannot be any". The second half does
  ;; not follow: folding `x/y/..` away can put back a component that DOES
  ;; exist and may be a symlink, which lexical folding then never
  ;; resolves. It also let `..` walk above the filesystem root.
  ;;
  ;; KEY: SO EACH COMPONENT IS APPLIED TO A PATH THAT IS REAL AS FAR AS IT
  ;; GOES, and resolved again as it is applied:
  ;;
  ;;   `.`   is dropped -- it names the same directory, whatever it is.
  ;;   `..`  is applied to the accumulated path and the result RESOLVED,
  ;;         so it means what the filesystem says it means, and cannot
  ;;         climb past the root.
  ;;   other is appended, and resolved if it now names something -- which
  ;;         is what picks up a symlink that came back into the path.
  ;;
  ;; What cannot be resolved stays as written: that is the part that does
  ;; not exist yet, and it is the same text whichever spelling was used.
  (define (split-on-slash text)
    (let walk ((i 0) (word '()) (out '()))
      (cond
        ((= i (string-length text))
         (reverse (if (null? word) out (cons (list->string (reverse word)) out))))
        ((char=? (string-ref text i) #\/)
         (walk (+ i 1) '() (if (null? word) out (cons (list->string (reverse word)) out))))
        (else (walk (+ i 1) (cons (string-ref text i) word) out)))))

  (define (parent-of path)
    (let-values (((dir base) (split-last path)))
      (if (string=? base "") path dir)))

  (define (step-onto here part)
    (cond
      ((string=? part ".") here)
      ((string=? part "..")
       (let ((up (parent-of here)))
         (or (real-path up) up)))
      (else
       (let ((joined (join-under here (list part))))
         (or (real-path joined) joined)))))

  (define (walk-down base parts)
    (let step ((here base) (rest parts))
      (if (null? rest)
          here
          (step (step-onto here (car rest)) (cdr rest)))))

  (define (resolved-name store)
    (or (real-path store)
        (let climb ((dir store) (tail '()))
          (let-values (((parent base) (split-last dir)))
            (cond
              ;; A trailing slash: nothing named here, keep climbing.
              ((string=? base "")
               (if (string=? parent dir) store (climb parent tail)))
              ((real-path parent)
               => (lambda (resolved)
                    (walk-down resolved (split-on-slash
                                          (join-under "" (cons base tail))))))
              ;; Reached the top without resolving anything at all.
              ((string=? parent dir) store)
              (else (climb parent (cons base tail))))))))

  ;; NEVER: THE KEY MUST NOT CHANGE WHEN THE STORE APPEARS, and on a
  ;; case-insensitive filesystem it did. `resolved-name` resolves as far
  ;; as the path exists and keeps the caller's spelling for the rest, so
  ;; while the store is absent `.../Foo` and `.../foo` produce two names
  ;; -- and once it exists `realpath` answers the filesystem's spelling
  ;; for both, so one of those two keys changes under a client that is
  ;; still running. Measured on macOS, which is one of the two platforms
  ;; this ships to.
  ;;
  ;; NEVER: AND IT IS ASKED OF THE FILESYSTEM, NOT ASSUMED FROM THE PLATFORM.
  ;; A case-sensitive volume mounted on a case-insensitive machine is
  ;; ordinary, and folding there would give one key to two stores that
  ;; really are different -- the worse direction of the two. `unknown`
  ;; therefore folds nothing.
  ;;
  ;; NOTE: THE QUESTION IS PUT TO THE NEAREST EXISTING DIRECTORY, because a
  ;; path that is not there yet has no filesystem to answer for it, and
  ;; the absent store is the whole case this exists for.
  ;; THROUGH THE DOOR: absent climbs, as before; a stat that fails
  ;; for any other reason raises instead of climbing past a directory it
  ;; could not see into.
  (define (nearest-existing path)
    (if (not (eq? (entry-type path) 'absent))
        path
        (let-values (((parent base) (split-last path)))
          (if (string=? parent path) path (nearest-existing parent)))))

  (define (key-name store)
    (let ((name (resolved-name store)))
      (if (eq? #f (path-case-sensitive? (nearest-existing name)))
          (string-downcase name)
          name)))

  (define (store-key store)
    (substring (bytevector->hex (sha256 (string->utf8 (key-name store)))) 0 16))

  ;; HOW A SIBLING PROGRAM IS STARTED: SOURCE is the resolved path of its
  ;; `.sc` (each caller finds it as before, beside the running program or
  ;; one directory up). -> ("--program" <the same path with .so>) when that
  ;; object is a regular file, else ("--script" SOURCE). The caller puts the
  ;; executable in front and its own arguments after, unchanged.
  ;;
  ;; KEY: A BUILT TREE RUNS OBJECTS, A SOURCE TREE RUNS SOURCES. build.ss
  ;; writes a program object beside each program's source; a development
  ;; tree has none, so it starts sources exactly as before. Run as a
  ;; script, a program is expanded and compiled again at every start.
  ;;
  ;; NEVER: THIS IS THE ONE PLACE A SIBLING'S MODE IS CHOSEN. The six
  ;; launch sites (theourgia.sc, mcp/server.sc, eval-supervise.sc) call it
  ;; and spell no "--script" of their own; a static row holds them to that.
  (define (program-launch source)
    (let ((n (string-length source)))
      (if (and (> n 3) (string=? (substring source (- n 3) n) ".sc"))
          (let ((object (string-append (substring source 0 (- n 3)) ".so")))
            (if (eq? (entry-type object) 'regular)
                (list "--program" object)
                (list "--script" source)))
          (list "--script" source))))

  (define (socket-path store)
    (string-append (run-root) "/" (store-key store) "/socket"))
  ;; ---- one call: connect, send a frame, read one answer, close -------------
  ;;
  ;; NEVER: THIS IS ALL THE CLIENT KNOWS ABOUT THE PROTOCOL. It does not read
  ;; the answer, does not know which verbs exist and does not know what
  ;; any of them mean; it hands back the bytes between the frame it sent
  ;; and the newline that ended the reply.
  ;;
  ;; NOTE: ONE CONNECTION PER CALL, AND THAT IS NOT A SIMPLIFICATION TO BE
  ;; OPTIMISED AWAY LATER. The daemon closes an idle connection after its
  ;; frame timeout, so a client that held one open to reuse would race
  ;; that close on every call after the first and lose whichever request
  ;; it sent into the gap.

  ;; The same ceiling the listener applies to a frame. An answer that
  ;; passes it is not truncated and used -- it is refused, because a
  ;; truncated s-expression read back as a smaller one is a wrong answer
  ;; rather than a missing one.
  ;; THE ONE TEST SEAM ON IT: THEOURGIA_TEST_ANSWER_LIMIT, a positive integer
  ;; of bytes, read once when this library loads. Its only reader is
  ;; test/opener-route.sc's envelope row (W1j), which needs an answer past the
  ;; ceiling without building one of 32 MiB for every case. Anything else in
  ;; it is refused at load, as a hold's length is: a seam that read a typo as
  ;; "no limit" would pass the row it exists for.
  (define answer-limit-value
    (let ((v (getenv "THEOURGIA_TEST_ANSWER_LIMIT")))
      (if (not v)
          (* 32 1024 1024)
          (let ((n (string->number v 10)))
            (unless (and n (exact? n) (integer? n) (> n 0))
              (assertion-violation 'theourgia-client
                "THEOURGIA_TEST_ANSWER_LIMIT must be a positive integer of bytes" v))
            n))))
  (define (answer-limit) answer-limit-value)

  ;; KEY: "NOBODY IS LISTENING" IS THREE libc ERRNO VALUES, and they are
  ;; the running platform's row in (theourgia platform-numbers): nothing at
  ;; the path, something that is not a socket, a socket whose daemon has
  ;; gone. They differ between platforms -- ECONNREFUSED is 61 on macOS
  ;; and FreeBSD and 111 on Linux, ENOTSOCK 38 and 88 -- and a literal
  ;; here once made every request after an unclean daemon exit on Linux
  ;; answer connect-failed instead of starting a daemon.
  ;;
  ;; NEVER: rpc.sc asks the same question of libuv's statuses, which are
  ;; these errnos negated, and it asks it through no-daemon-errno? below,
  ;; so the answer lives in one place.
  (define ENOENT (platform-number 'ENOENT))
  (define ECONNREFUSED (platform-number 'ECONNREFUSED))
  (define ENOTSOCK (platform-number 'ENOTSOCK))
  ;; A WRITE TO A CHILD THAT CLOSED ITS INPUT (call-child!).
  (define EPIPE (platform-number 'EPIPE))

  (define (no-daemon-errno? code)
    (or (equal? code ENOENT)
        (equal? code ECONNREFUSED)
        (equal? code ENOTSOCK)))

  ;; The three shapes of outcome, and the caller can tell them apart:
  ;;   (answer <bytevector>)      a whole reply
  ;;   (no-daemon <errno>)        nothing is listening; starting one is
  ;;                              a reasonable next move
  ;;   (transport-error <what>)   something else went wrong, and
  ;;                              NEVER: retrying locally is NOT a reasonable
  ;;                              next move: the request may have been
  ;;                              taken and acted on.
;; NEVER: A PATH THAT CANNOT FIT IS AN ANSWER, NOT AN EXCEPTION. `sockaddr-un`
  ;; refuses a path longer than `sun_path`, correctly and loudly -- but it
  ;; refuses by raising, and nothing above caught it, so a run root long
  ;; enough to push the socket past 104 bytes ended the client with
  ;;
  ;;   Exception in sockaddr-un: socket path does not fit in sun_path
  ;;
  ;; on stderr and no answer at all. This program's whole contract is that
  ;; stdout carries the answer and the exit code is the verdict; a raw
  ;; condition is neither.
  ;;
  ;; NOTE: CHECKED BEFORE CONNECTING, not caught afterwards. The length is
  ;; knowable without touching the system, and reading it here means no
  ;; guess about which raised condition was which.
  (define (socket-path-fits? path)
    (< (bytevector-length (string->utf8 path)) (sun-path-max)))

  (define (path-too-long path)
    (list 'error 'socket-path-too-long
          (list 'path path)
          (list 'length (bytevector-length (string->utf8 path)))
          (list 'max (sun-path-max))))

  ;; THE STARTER'S PREDICATE. A daemon binds its private file `<socket>.d/<pid>`
  ;; and publishes the public path as a link to it, so a start needs room for
  ;; the suffix as well. Whoever starts one -- serve's argument check, the
  ;; shell -- checks the public path plus the longest suffix (`.d/` and ten
  ;; digits) BEFORE spawning, so the daemon's own refusal of its private path
  ;; is never reached through a start. A client CONNECTING keeps
  ;; socket-path-fits? on the public path: a daemon already listening there is
  ;; reached whatever its private name.
  (define private-suffix-max (string-length ".d/0000000000"))

  (define (socket-path-fits-to-serve? path)
    (< (+ (bytevector-length (string->utf8 path)) private-suffix-max) (sun-path-max)))

  ;; The refusal, with the largest public length a start accepts: the
  ;; predicate is strict, so that is one less than the room left.
  (define (serve-path-too-long path)
    (list 'error 'socket-path-too-long
          (list 'path path)
          (list 'length (bytevector-length (string->utf8 path)))
          (list 'max (- (sun-path-max) private-suffix-max 1))))

  ;; THE SILENCE WINDOW, W: a socket client gives up when nothing has moved
  ;; for this long -- no byte read and, while sending, no byte written. There
  ;; is no total bound: a request whose work keeps reporting progress, and
  ;; whose daemon keeps the connection alive with keepalive bytes, is waited
  ;; for. ONE DEFINITION; every product caller uses it. A build with
  ;; injection on can shorten it for rows (THEOURGIA_SILENCE_MS); nothing
  ;; else can.
  (define silence-window-ms (or (theourgia-silence-ms) 30000))

  ;; THE OUTCOMES A CALLER RENDERS AS UNKNOWN, rendered in one place: the
  ;; request may have been carried out. A silent one keeps its window and
  ;; how long it had run, so a caller can tell a silent daemon from a lost
  ;; connection. -> (error transport-unknown (reason <why>) ...)
  (define (unknown-outcome outcome)
    (if (and (pair? outcome) (pair? (cdr outcome)) (eq? 'silent (cadr outcome)))
        (append (list 'error 'transport-unknown '(reason silent)) (cddr outcome))
        (list 'error 'transport-unknown (list 'reason (cadr outcome)))))

  ;; -> (answer <bytes>), (not-sent <error>), (no-daemon <errno>) or
  ;; (transport-error <reason> ...), as it always answered; what the reading
  ;; found besides the answer stays here.
  (define (call! path frame)
    (let* ((first (call-once path frame))
           (final (if (old-version-refusal? first frame)
                      (begin
                        (trace-event! 'version-retry 1 #f)
                        (call-once path (frame-at-version-1 frame)))
                      first)))
      (if (and (pair? final) (eq? 'answer (car final)))
          (list 'answer (cadr final))
          final)))

  ;; A DAEMON THAT PREDATES VERSION 2 REFUSES THE FRAME BEFORE DISPATCH, and
  ;; the request is sent once more at version 1, on a new connection,
  ;; differing in nothing else. ONLY ON THAT REFUSAL, recognised exactly: an
  ;; answer that is one complete envelope, origin transport, exit 1, empty
  ;; stderr, its stdout the wire refusal (error bad-request (reason
  ;; malformed-envelope)), no keepalive byte before it and no byte after it
  ;; (the daemon closes after a refusal, so end of file follows under the
  ;; window). NEVER on silence, a lost transport, an origin-core lookalike, a
  ;; generic bad-request, or a new daemon's refusal of a version-2 frame,
  ;; which names the version and so is never these bytes.
  (define (old-version-refusal? outcome frame)
    (and (pair? outcome) (eq? 'answer (car outcome))
         (pair? (cddr outcome)) (eq? 'refusal-then-eof (caddr outcome))))
  ;; The refusal's bytes, judged by the reader and then held to the exact
  ;; rendering of what it read, so no byte more or less passes.
  (define (old-refusal-bytes? bytes)
    (let* ((text (guard (e (#t #f)) (utf8->string bytes)))
           (datum (and text (readable-shape? text)
                       (guard (e (#t #f)) (read (open-string-input-port text))))))
      (and (equal? datum
                   (list 'answer
                         (list 'stdout (render-wire '(error bad-request (reason malformed-envelope))))
                         '(stderr "") '(exit 1) '(origin transport)))
           (string=? text (render-wire datum)))))
  ;; THE ONE RECOGNISER, for every client: BYTES, one complete answer line,
  ;; are exactly the old refusal, and FRAME, the one they answered, was a
  ;; version-2 frame. Each transport adds what only it can see: no keepalive
  ;; byte before the line, and the end of the connection after it, read
  ;; under the window.
  (define (old-version-refusal-of? bytes frame)
    (and (old-refusal-bytes? bytes) (eqv? 2 (frame-version frame))))
  ;; The version a frame this client built carries, read from its own bytes
  ;; by the reader; #f for bytes that are not such a frame.
  (define (frame-version frame)
    (guard (e (#t #f))
      (let ((d (read (open-string-input-port (utf8->string frame)))))
        (and (list? d) (>= (length d) 2) (eq? 'request (car d)) (cadr d)))))
  (define (frame-at-version-1 frame)
    (let ((d (read (open-string-input-port (utf8->string frame)))))
      (string->utf8 (render-wire (cons 'request (cons 1 (cddr d)))))))

  ;; IS NOTHING AT PATH? Asked as channel.sc and core.sc ask before they connect
  ;; (entry-type, which follows a link): a link that leads nowhere is nothing,
  ;; as a connect to it says. A path that cannot be asked about is not known to
  ;; be empty, and is not.
  (define (nothing-at? path)
    (guard (e ((unreadable-entry? e) #f))
      (eq? 'absent (entry-type path))))

  ;; A PATH TOO LONG TO CONNECT TO IS ASKED WHETHER ANYTHING IS THERE. Nothing:
  ;; nobody is listening at it under any spelling of its directory, which is what
  ;; a connect answering ENOENT says of a short path, and the outcome is the
  ;; same no-daemon. Anything: a daemon started under a shorter spelling may be
  ;; listening there and this one cannot reach it, so the request is refused.
  ;; A STREAM'S CONNECT (stream-client.sc stream-on) DOES NOT ASK: a stream needs
  ;; a daemon and none can be started at such a path, so the path's refusal says
  ;; more there than no-daemon would.
  (define (call-once path frame)
    (cond
      ((socket-path-fits? path) (call-on-socket path frame))
      ((nothing-at? path) (list 'no-daemon ENOENT))
      ;; NEVER: `not-sent`, NOT `transport-error`. Nothing went out, so the
      ;; outcome is not unknown -- it is known, and it is that this
      ;; request did not happen. Reported as a transport error the
      ;; caller was told "execution may be unknown", which is the same
      ;; untrue sentence the MCP shell used to produce for a server that
      ;; would not start.
      (else (list 'not-sent (path-too-long path)))))

  ;; NEVER: ONLY A FAILURE TO CONNECT MAY BE CALLED `no-daemon`, or a path that
  ;; cannot be connected to and holds no entry (call-once above). The guard
  ;; used to enclose the exchange as well, so an error raised AFTER the
  ;; frame had gone out could be classified as "nothing was listening" --
  ;; and the caller answers that by starting a server and sending again.
  ;; A request whose outcome is unknown would have been repeated.
  ;;
  ;; NOTE: Whether an errno in that list can actually occur after a
  ;; successful connect is beside the point: the classification must be
  ;; scoped to the step it describes, not to whatever the guard happens to
  ;; enclose.
  (define (call-on-socket path frame)
    ;; NEVER: EVERYTHING THAT FAILS HERE FAILED BEFORE ANYTHING WAS SENT, and
    ;; that is decided by WHERE the failure happened, not by which errno
    ;; it carried. Classified by errno, a connect failure outside the
    ;; three-name list was reported as a transport error -- which the
    ;; callers render as "execution may be unknown" -- for a request that
    ;; provably never left. EACCES on the socket's directory is the
    ;; ordinary way to reach that.
    ;;
    ;; NOTE: THE ERRNO STILL DECIDES ONE THING, and only one: whether it is
    ;; worth starting a server. "Was anything sent" and "should I start
    ;; one" are two questions, and they were being answered by one test.
    (let ((fd (guard (e ((fs-error? e)
                         (let ((code (fs-error-errno e)))
                           (if (no-daemon-errno? code)
                               (list 'no-daemon code)
                               (list 'not-sent
                                     (append (list 'error 'connect-failed (list 'path path))
                                             (errno-clause code)))))))
                (unix-socket-connect path silence-window-ms))))
      (if (pair? fd)
          fd
          ;; NOTE: THE STEP HAS A NAME so that a failure in it can be armed.
          ;; `close-fail@client` makes the close below refuse, which is
          ;; the only way to ask what this does when it does -- and what
          ;; it used to do was throw away a complete answer.
          (parameterize ((theourgia-stage 'client))
          ;; NEVER: FROM HERE ON, EVERY FAILURE IS A TRANSPORT ERROR. The bytes
          ;; may have gone out, so the one thing this must never say is
          ;; that nobody was reached.
          (guard (e ((fs-error? e)
                     (close-noting-failure fd)
                     (list 'transport-error (fs-error-errno e))))
            (let ((outcome (exchange-on fd frame path)))
              ;; NEVER: THE ANSWER IS THE RESULT, AND CLOSING CANNOT UNMAKE IT.
              ;; This close used to sit inside the guard with its failure
              ;; treated like any other: a close that raised threw away a
              ;; complete answer, reported `transport-error` -- "it may or
              ;; may not have happened" -- for a request that demonstrably
              ;; had, and then closed a second time from the guard clause,
              ;; where a second failure escaped the guard altogether.
              ;; Measured: close errors 4 then 9 raised 9 and the answer
              ;; was gone.
              (close-noting-failure fd)
              outcome))))))

  ;; A DESCRIPTOR WE ARE DONE WITH. The failure is worth knowing about and
  ;; is worth nothing to the caller, who already has the outcome.
  (define (close-noting-failure fd)
    (guard (e ((fs-error? e)
               (trace-event! 'close-failed (fs-error-errno e) #f)
               #f))
      (fd-close fd)))

  ;; NEVER: A REQUEST THAT DEMONSTRABLY DID NOT LEAVE IS `not-sent`, AND THE
  ;; PROOF IS A COUNT. Every failure from here down used to be classified
  ;; by the guard above as `transport-error` -- "it may have been carried
  ;; out" -- including a write that failed before a single byte went out.
  ;; `write-all!` reports its progress to a callback; a failure with the
  ;; count still at zero is the same situation as a failed connect, and is
  ;; answered the same way. Once any byte has gone, the outcome is
  ;; genuinely unknown and stays so.
  ;; THE CLOCK IS MONOTONIC AND MOVES WITH THE BYTES. The window starts
  ;; when the frame's first byte is offered and is moved to now by every
  ;; byte written; the answer's reading then moves it with every byte read,
  ;; keepalive bytes included. A send that expires with nothing written is
  ;; not-sent; one that wrote part of the frame is silent, and unknown.
  (define (exchange-on fd frame path)
    (let* ((start (monotonic-ms))
           (last start)
           (sent 0)
           (left (lambda () (- (+ last silence-window-ms) (monotonic-ms))))
           (unsent (guard (e ((and (fs-error? e) (= sent 0))
                              (list 'not-sent
                                    (append (list 'error 'write-failed (list 'path path))
                                            (errno-clause (fs-error-errno e)))))
                             ((socket-expired? e) (silent-outcome start)))
                     (socket-send-within! fd frame left (lambda (n) (set! sent n) (set! last (monotonic-ms))))
                     #f)))
      (if unsent
          unsent
          (let ((a (read-socket-answer fd start last)))
            ;; ONLY AN ANSWER THAT ALREADY IS THE OLD REFUSAL'S BYTES, with no
            ;; keepalive before it, from a version-2 frame, is read past: a
            ;; daemon keeps a connection open after an ordinary answer, and
            ;; reading on would wait out the window for nothing.
            (cond
              ((not (eq? 'answer (car a))) a)
              ((and (= 0 (caddr a))
                    (old-version-refusal-of? (cadr a) frame)
                    (eq? 'eof (after-answer fd (cadddr a))))
               (list 'answer (cadr a) 'refusal-then-eof))
              (else (list 'answer (cadr a))))))))

  (define (silent-outcome start)
    (list 'transport-error 'silent (list 'window silence-window-ms)
          (list 'elapsed (- (monotonic-ms) start))))

  ;; A SOCKET'S ANSWER, READ UNDER THE WINDOW. Its terminator is the newline
  ;; that is its last byte, and the ceiling counts every byte of it.
  ;; NEVER: BYTE 32 IS STRIPPED ONLY BEFORE THE ANSWER'S FIRST OTHER BYTE.
  ;; Those are a daemon's keepalives, sent while the request runs; they move
  ;; the window, are not part of the answer and do not count against the
  ;; ceiling. After the first byte of the answer nothing is stripped. A row
  ;; reads how many were stripped from the trace (keepalive-stripped).
  ;; -> (answer <bytes> <stripped> <when>), WHEN being the moment its last
  ;; byte arrived; or the transport error.
  (define (read-socket-answer fd start last)
    (let loop ((chunks '()) (total 0) (last last) (stripped 0))
      (if (> total (answer-limit))
          (list 'transport-error 'answer-too-large)
          (let ((chunk (guard (e ((socket-expired? e) 'expired))
                         (socket-read-within fd 65536 (lambda () (- (+ last silence-window-ms) (monotonic-ms)))))))
            (cond
              ((eq? chunk 'expired) (silent-outcome start))
              ;; NEVER: EOF BEFORE THE TERMINATOR IS NOT AN EMPTY ANSWER. The
              ;; daemon may have taken the request and died after acting on
              ;; it, so the outcome is UNKNOWN -- never that nothing happened.
              ((zero? (bytevector-length chunk)) (list 'transport-error 'lost-answer))
              (else
               (let* ((now (monotonic-ms))
                      (skip (if (null? chunks) (leading-spaces chunk) 0))
                      (stripped (+ stripped skip)))
                 (when (> skip 0) (trace-event! 'keepalive-stripped skip #f))
                 (if (= skip (bytevector-length chunk))
                     (loop chunks total now stripped)
                     (let* ((part (if (zero? skip) chunk (sub-bytevector chunk skip (bytevector-length chunk))))
                            (chunks (cons part chunks))
                            (total (+ total (bytevector-length part))))
                       ;; NEVER: THE CEILING IS CHECKED BEFORE THE ANSWER IS
                       ;; RETURNED, not only at the top of the loop: a final
                       ;; chunk carrying the terminator came back whatever its
                       ;; size when it was tested only there.
                       (cond
                         ((> total (answer-limit)) (list 'transport-error 'answer-too-large))
                         ((= 10 (bytevector-u8-ref part (- (bytevector-length part) 1)))
                          (list 'answer (join-bytes (reverse chunks) total) stripped now))
                         (else (loop chunks total now stripped))))))))))))
  ;; What follows an answer, read only to tell an exact refusal from one
  ;; with bytes after it: eof, more, or silent. The answer is the result
  ;; whatever this finds.
  (define (after-answer fd since)
    (guard (e (#t 'failed))
      (let ((chunk (socket-read-within fd 1 (lambda () (- (+ since silence-window-ms) (monotonic-ms))))))
        (if (zero? (bytevector-length chunk)) 'eof 'more))))
  (define (leading-spaces bv)
    (let loop ((i 0))
      (if (and (< i (bytevector-length bv)) (= 32 (bytevector-u8-ref bv i))) (loop (+ i 1)) i)))
  (define (sub-bytevector bv from to)
    (let ((out (make-bytevector (- to from))))
      (bytevector-copy! bv from out 0 (- to from))
      out))

  ;; THE ANSWER'S BYTES, READ AS THEY COME AND COUNTED AGAINST THE CEILING
  ;; CHUNK BY CHUNK, for both routes. A socket has a deadline and its answer
  ;; ends at the newline that is its last byte; past the ceiling it is given
  ;; up at once. A local child (`deadline` #f) has none -- its request waits
  ;; for the store's lock as long as that takes -- and its answer ends at end
  ;; of file, the child having exited; past the ceiling its output is read
  ;; and discarded to that end, so the child never blocks on a full pipe, and
  ;; what is held never exceeds the ceiling and one read.
  (define (read-answer fd deadline)
      (let loop ((chunks '()) (total 0) (held 0) (peak 0))
        (cond
          ((and deadline (> total (answer-limit)))
           (list 'transport-error 'answer-too-large))
          ((and deadline (>= (wall-clock-ms) deadline))
           (list 'transport-error 'timeout))
          (else
           (let ((chunk (fd-read fd 65536)))
             (cond
               ;; NEVER: EOF BEFORE THE TERMINATOR IS NOT AN EMPTY ANSWER. The
               ;; daemon may have taken the request and died after acting
               ;; on it, so what this reports is that the outcome is
               ;; UNKNOWN -- never that nothing happened.
               ((and deadline (zero? (bytevector-length chunk)))
                (list 'transport-error 'lost-answer))
               ((zero? (bytevector-length chunk))
                (child-answer chunks total peak))
               ((not deadline)
                (let ((total (+ total (bytevector-length chunk))))
                  (if (> total (answer-limit))
                      (loop '() total 0 (max peak (+ held (bytevector-length chunk))))
                      (loop (cons chunk chunks) total (+ held (bytevector-length chunk))
                            (max peak (+ held (bytevector-length chunk)))))))
               (else
                (let ((chunks (cons chunk chunks))
                      (total (+ total (bytevector-length chunk))))
                  ;; NOTE: THE TERMINATOR IS THE LAST BYTE, not "a newline
                  ;; somewhere", which is the weaker rule `datum-line?`
                  ;; applies on the other two paths. Both are safe for
                  ;; the same reason -- the renderer writes a newline
                  ;; inside a string as the two characters \n, so the
                  ;; only raw byte 10 in an answer is the one that ends
                  ;; it -- and this one does not depend on that being
                  ;; true.
                  ;; NEVER: THE CEILING IS CHECKED BEFORE THE ANSWER IS
                  ;; RETURNED, not only at the top of the loop. Tested
                  ;; only there, a final chunk carrying the terminator
                  ;; came back whatever its size: the limit held for
                  ;; answers that arrived in pieces and not for the one
                  ;; that arrived in one.
                  (if (> total (answer-limit))
                      (list 'transport-error 'answer-too-large)
                  (if (= 10 (bytevector-u8-ref chunk (- (bytevector-length chunk) 1)))
                      (list 'answer (join-bytes (reverse chunks) total))
                      (loop chunks total 0 0)))))))))))

  ;; A CHILD'S OUTPUT, AT ITS END: past the ceiling it is the socket's
  ;; refusal; nothing, or bytes that do not end with the terminator, is a lost
  ;; answer (the request may have run); otherwise the answer. The total and
  ;; the most ever held go to the trace, the second being what a row reads to
  ;; know the output was not gathered whole.
  (define (child-answer chunks total peak)
    (trace-event! 'child-answer total peak)
    (cond
      ((> total (answer-limit)) (list 'transport-error 'answer-too-large))
      ((or (null? chunks)
           (not (= 10 (bytevector-u8-ref (car chunks) (- (bytevector-length (car chunks)) 1)))))
       (list 'transport-error 'lost-answer))
      (else (list 'answer (join-bytes (reverse chunks) total)))))

  ;; ---- the local route: one call to a core.sc child -------------------------
  ;;
  ;; KEY: WHEN NOBODY IS LISTENING, THE SAME FRAME GOES TO A CHILD. `argv`
  ;; starts core.sc with `--frame`; the frame the socket would have carried
  ;; is written into the child's standard input, which is then closed, and
  ;; the child's standard output is read by read-answer, the reader the
  ;; socket's answer goes through. The child is waited for however long it
  ;; takes, and reaped. Its environment binds THEOURGIA_LOCAL=1, and the
  ;; binding is traced.
  ;;
  ;; NEVER: A WRITE THE CHILD STOPPED READING ENDS THE WRITING, NOT THE CALL.
  ;; A child that refused the frame before reading all of it -- one past the
  ;; frame's limit -- has closed its input and written its refusal, which is
  ;; read below; the caller ignores SIGPIPE before calling this, so the
  ;; failed write returns EPIPE rather than killing it. A write that fails
  ;; for any other reason is classified by how much of the frame went out.
  ;;
  ;; -> what call! answers, so one rule settles both routes:
  ;;   (answer <bytes>)          a whole answer
  ;;   (not-sent <refusal>)      the child could not be started; nothing ran
  ;;   (transport-error <what>)  answer-too-large, or lost-answer when no
  ;;                             whole answer came back (the request may
  ;;                             have run)
  (define (call-child! argv frame)
    (let-values (((pid in out) (spawn-piped! argv '(("THEOURGIA_LOCAL" . "1")))))
      (if (not pid)
          (list 'not-sent (append (list 'error 'child-start-failed (list 'program (car argv)))
                                  (errno-clause in)))
          ;; NOTE: THE STEP HAS THE SOCKET'S NAME, so `close-fail@client` arms
          ;; the closes of the child's pipe ends as it arms the socket's.
          (parameterize ((theourgia-stage 'client))
          (let* ((sent 0)
                 (_ (trace-event! 'frame-child pid "THEOURGIA_LOCAL=1"))
                 (failed (guard (e ((fs-error? e) (fs-error-errno e)))
                           (write-all! in frame "frame-child" (lambda (n) (set! sent n)))
                           #f)))
            (when failed (trace-event! 'frame-child-write-stopped failed sent))
            (close-child-end in)
            (let* ((answer (guard (e ((fs-error? e) (list 'transport-error 'lost-answer)))
                             (read-answer out #f)))
                   (outcome
                     (cond
                       ((or (not failed) (equal? failed EPIPE)) answer)
                       ;; ANY OTHER FAILED WRITE IS CLASSIFIED AS THE SOCKET'S IS
                       ;; (exchange-on): nothing went out, so nothing ran; once a
                       ;; byte has gone, the outcome is unknown.
                       ((= sent 0) (list 'not-sent (append (list 'error 'write-failed (list 'path "frame-child"))
                                                           (errno-clause failed))))
                       (else (list 'transport-error failed)))))
              (close-child-end out)
              (trace-event! 'frame-child-exit pid (child-wait! pid))
              outcome))))))


  ;; A PIPE END TO THE CHILD WE ARE DONE WITH. fd-close raises fs-error for a
  ;; descriptor it saw written and unreadable-entry for one it did not (the
  ;; read end always, the write end when the first write failed); either
  ;; failure is noted and leaves the outcome alone, and the child is reaped
  ;; after it as after a clean close.
  (define (close-child-end fd)
    (guard (e ((unreadable-entry? e)
               (trace-event! 'close-failed (unreadable-entry-reason e) #f)
               #f))
      (close-noting-failure fd)))

  (define (join-bytes chunks total)
    (let ((out (make-bytevector total)))
      (let place ((chunks chunks) (at 0))
        (if (null? chunks)
            out
            (let ((n (bytevector-length (car chunks))))
              (bytevector-copy! (car chunks) 0 out at n)
              (place (cdr chunks) (+ at n)))))))

  ;; ---- starting the daemon this store has not got yet ---------------------
  ;;
  ;; KEY: READINESS IS A SUCCESSFUL CONNECTION, not a file appearing. The
  ;; socket exists from the moment it is bound, which is before the
  ;; daemon is listening on it, and a client that raced to the file would
  ;; connect into nothing and call the daemon broken.
  (define (start-budget-ms) 10000)

  ;; THE NAME OF ONE START: 16 lowercase hex characters, the
  ;; client's pid then a counter, each 8 digits. The daemon echoes it as the
  ;; last clause of every startup report, so the report this start's daemon
  ;; wrote is told from any other in the shared log. A new one per start:
  ;; two starts from one process (the MCP shell) must not share one (H7, E9).
  (define attempt-counter 0)
  (define (hex8 n)
    (let ((h (number->string (mod n 4294967296) 16)))
      (string-append (make-string (- 8 (string-length h)) #\0) (string-downcase h))))
  (define (next-attempt-token)
    (set! attempt-counter (+ attempt-counter 1))
    (string-append (hex8 (get-process-id)) (hex8 attempt-counter)))

  ;; The daemon's own output, beside its socket. NEVER: THE CLIENT DECIDES
  ;; THIS AND PASSES IT: the daemon does not work the path out for
  ;; itself. Two sides deriving one path separately is the shape that
  ;; already cost a batch here -- a socket path computed before a store
  ;; existed and again after did not agree -- and this path has the same
  ;; ingredients.
  (define (serve-log-path store)
    (string-append (run-root) "/" (store-key store) "/serve.log"))

  ;; NOTE: ONLY WHAT THIS START WROTE. The log is appended to across every
  ;; start against this store, so the error from a previous failure is
  ;; sitting in it: reporting the last error in the whole file would
  ;; answer today's question with last week's answer, and it would look
  ;; entirely plausible. The length is taken BEFORE the spawn and nothing
  ;; before it is ever read.
  ;; THROUGH THE DOOR: absent is 0 as before; otherwise the size is
  ;; taken by OPENING the log (file-size), as the base did, so a log that is
  ;; there and cannot be read raises unreadable-entry and start-one! refuses
  ;; the start naming it (K8). A stat would succeed on a 000 log and let the
  ;; start go ahead: measured, a suite run's K8 row.
  (define (log-length path)
    (if (eq? (entry-type path) 'absent) 0 (file-size path)))

  ;; ONE DEADLINE PER REQUEST, opened at its first start (DEADLINE, a
  ;; wall-clock instant, or absent: now plus the start budget). Inside it, a
  ;; start whose child exits serve-busy met a daemon leaving or resuming: the
  ;; start is tried again after 100 ms, as often as the deadline allows, with
  ;; a connect before each try, so a daemon that resumed is found without a
  ;; start. A caller that makes a second ensure attempt for the same request
  ;; passes the deadline the first one used.
  (define (ensure-daemon! argv store socket . deadline)
    ;; NEVER: ASK BEFORE STARTING ONE. Spawning unconditionally works -- the
    ;; second process loses the daemon's lock and exits, so there is
    ;; still exactly one -- but it costs a process start on every call
    ;; and, worse, it appends that loser's refusal to the log. That line
    ;; is an `(error ...)` form sitting in the file the NEXT failed start
    ;; will be read from; the offset rule is what keeps it from being
    ;; relayed, and a rule that has to keep saving you is one to stop
    ;; leaning on.
    (cond
      ;; NOTE: THE SAME REFUSAL BEFORE STARTING ANYTHING. Spawning a server
      ;; onto a path it cannot bind would leave it to fail in the log and
      ;; report itself as "would not start", which is true and hides the
      ;; one fact that would fix it.
      ((not (socket-path-fits? socket)) (path-too-long socket))
      ((connects? socket) 'ready)
      ;; AND ROOM FOR THE DAEMON'S PRIVATE NAME, before a start: a daemon
      ;; already listening was reached above whatever its private name is.
      ((not (socket-path-fits-to-serve? socket)) (serve-path-too-long socket))
      ;; AND A SOCKET WHOSE DIRECTORY IS NOT THERE, for the same reason: the
      ;; daemon refuses it (theourgiad.sc) and the start would be read back
      ;; out of the log only after the whole start budget. The default
      ;; socket is exempt, because its directory is the run directory this
      ;; client makes in start-one!, before the daemon is spawned.
      ((and (not (string=? socket (socket-path store)))
            (socket-dir-refusal socket))
       => (lambda (refusal) refusal))
      (else
       ;; INJECTION ONLY: held after the connect probe above found nobody,
       ;; before any start, so a row can bring two openers past the probe
       ;; before either daemon listens (two openers starting at once).
       (hold-point! 'opener-after-probe)
       (let ((deadline (if (pair? deadline) (car deadline) (+ (wall-clock-ms) (start-budget-ms)))))
         (let again ()
           (let ((answer (start-one! argv store socket deadline)))
             (cond
               ((and (serve-busy-answer? answer) (< (wall-clock-ms) deadline))
                (sleep (make-time 'time-duration 100000000 0))
                (if (connects? socket) 'ready (again)))
               (else answer))))))))

  ;; -> whether a start's answer is its child's serve-busy report.
  (define (serve-busy-answer? answer)
    (and (pair? answer) (eq? (car answer) 'error)
         (pair? (cdr answer)) (eq? (cadr answer) 'serve-start-failed)
         (pair? (cddr answer)) (equal? (caddr answer) '(kind serve-busy))))

  ;; -> #f when the directory a socket goes in is a directory, otherwise
  ;; the refusal, as a datum. ONE TEXT FOR BOTH PLACES THAT REFUSE: the
  ;; daemon's `serve` (theourgiad.sc, for a --socket given by hand) and the
  ;; start above. A socket is never given a directory by being served: the
  ;; directory is the caller's to make, as export-md's target directory is.
  ;;
  ;;   absent, or a file where the directory must be
  ;;       -> (error socket-dir-missing (dir <dir>))
  ;;   a directory on the way that cannot be searched
  ;;       -> (error unreadable (path <p>) (reason <r>)), R1's naming; it
  ;;          is not "missing", and saying so would send the caller looking
  ;;          for a directory that is there.
  ;;   the directory itself there but not searchable (its parent is)
  ;;       -> (error socket-dir-unreadable (dir <dir>) (reason <r>) (errno <e>)):
  ;;          stat of the directory succeeds through a searchable parent,
  ;;          so the directory is asked through itself, `<dir>/.`, and the
  ;;          unreadable entry that raises is answered with the reason and
  ;;          errno the unreadable answers carry. It used to be admitted,
  ;;          and the bind inside it failed later.
  (define (socket-dir-refusal socket)
    (let ((dir (dirname-of socket)))
      (guard (e ((unreadable-entry? e)
                 (list 'error 'unreadable
                       (list 'path (unreadable-entry-path e))
                       (list 'reason (unreadable-entry-reason e)))))
        (if (eq? (entry-type dir) 'directory)
            (guard (e ((unreadable-entry? e)
                       (append (list 'error 'socket-dir-unreadable (list 'dir dir)
                                     (list 'reason (unreadable-entry-reason e)))
                               (errno-clause (unreadable-entry-errno e)))))
              (entry-type (string-append dir "/."))
              #f)
            (list 'error 'socket-dir-missing (list 'dir dir))))))

  ;; THE ONE ANSWER TO "IS THERE A STORE HERE", asked by this client before it
  ;; starts a daemon, by theourgiad before it detaches, and by the daemon's
  ;; store process before it loads. It lives here because the client may
  ;; not load the daemon's library, and the daemon already imports this one.
  ;; THROUGH THE DOOR: absent is "no store here"; a meta.sexp whose directory
  ;; cannot be searched raises instead of reading as a missing store.
  (define (store-here? store)
    (not (eq? (entry-type (string-append store "/meta.sexp")) 'absent)))

  ;; -> #t only when the store is OBSERVED absent, what a start asks before it
  ;; makes anything. A meta.sexp that cannot be asked about is not absence:
  ;; the start goes on, and the daemon's store process asks store-here?
  ;; again and reports the unreadable entry itself, as it always has.
  (define (store-absent? store)
    (guard (e ((unreadable-entry? e) #f))
      (not (store-here? store))))

  ;; A CHILD THAT EXITED WITH NO REPORT CARRYING ITS TOKEN. When the store is
  ;; absent now, the daemon's own check refused it before it had a log (the
  ;; store went between this client's check and the daemon's), and the
  ;; answer is the one that refusal would have given, relayed as a report
  ;; is; otherwise (kind exited) as before. Exported for its unit row, as
  ;; select-report is.
  (define (exited-without-report store status token)
    (if (store-absent? store)
        (list 'error 'serve-start-failed '(kind store-not-found) (list 'store store) (list 'attempt token) status)
        (list 'error 'serve-start-failed '(kind exited) status (list 'attempt token))))

  ;; ---- starting one, and saying why it did not start ----------------------
  ;;
  ;; A START IS NAMED, WAITED FOR BY ITS PID, AND ANSWERED FROM ITS OWN REPORT.
  ;; - The token (next-attempt-token) is passed as `--attempt`; the daemon
  ;;   echoes it as the last clause of every startup report (item 3).
  ;; - The client's own filesystem work -- the run directory -- is in a
  ;;   record scope of its own. Its entries go ONLY in a `(client-written
  ;;   ...)` clause, present when non-empty; the client never merges them
  ;;   into the report's `written` (item 2, M2b Q-1).
  ;; - The daemon's pid is retained and polled with waitpid-status in the
  ;;   socket wait (item 4). When it has exited before the socket appeared,
  ;;   the log is read -- ONLY THEN, or when the budget is spent -- and the
  ;;   report carrying this start's token is selected (select-report).
  ;; - The answer, item 6: `(error serve-start-failed (kind K) <the report's
  ;;   clauses after its kind, verbatim, attempt included> (exit n | signal
  ;;   n) [(client-written ...)])`; with no report carrying the token,
  ;;   `(kind exited) (exit n | signal n) (attempt T)`; a daemon still alive
  ;;   at the budget with no socket, `(kind timeout) (pid p) (log <path>)`,
  ;;   and the daemon is LEFT ALONE.
  ;; - A failure of the client's own step (the run directory, the log's
  ;;   length, the spawn) is the table's answer over an EMPTY record, in the
  ;;   same `(kind K) <clauses>` shape, with client-written (M2 Q6).
  (define (start-one! argv store socket deadline)
    (let* ((token (next-attempt-token))
           (argv (append argv (list "--attempt" token)))
           (log-path (serve-log-path store))
           (outcome
            (with-mutation-record
              (lambda ()
                (let ((answer
                       (guard (e ((classify-failure e '())
                                  => (lambda (a) (own-start-failure a))))
                         (start-watched! argv store socket log-path token deadline))))
                  (cons answer (mutation-record)))))))
      (with-client-written (car outcome) (cdr outcome))))

  ;; The table's answer for the client's own step, as serve-start-failed.
  (define (own-start-failure a)
    (append (list 'error 'serve-start-failed (list 'kind (cadr a))) (cddr a)))

  ;; client-written, when non-empty, as the last clause of a refusal.
  (define (with-client-written answer entries)
    (if (and (pair? answer) (eq? (car answer) 'error) (pair? entries))
        (append answer (list (list 'client-written entries)))
        answer))

  ;; NEVER: A STORE THAT IS NOT THERE IS REFUSED BEFORE ANYTHING IS MADE. It
  ;; used to make <run>/<key>, spawn a daemon and leave the directory, the
  ;; log and the lock behind for the daemon to refuse it; now nothing is
  ;; created and the answer is the one that refusal gave, without a child's
  ;; status or attempt. Asked here, after ensure-daemon!'s socket branches
  ;; (a reachable daemon still answers ready), by store-absent?: a meta.sexp
  ;; that cannot be asked about is not absence, and the start goes on.
  (define (start-watched! argv store socket log-path token deadline)
    (if (store-absent? store)
        (list 'error 'serve-start-failed '(kind store-not-found) (list 'store store))
        (start-spawned! argv store socket log-path token deadline)))

  ;; THE DEADLINE IS THE REQUEST'S, not this spawn's: a retry after serve-busy
  ;; and a second ensure attempt spend what is left of it.
  (define (start-spawned! argv store socket log-path token deadline)
    ;; THE LOG'S LENGTH IS TAKEN BEFORE THE SPAWN, and nothing before it is
    ;; read (see log-length). NOT under stage `client`: D8 puts the reads
    ;; AFTER the exit there (exited-answer), and a client-stage fault aimed
    ;; at the connection's close (CS-6's close-fail@client) must not fire in
    ;; this length probe.
    (let ((before (log-length log-path)))
      ;; NEVER: MAKING THE LOG'S DIRECTORY IS PART OF STARTING ONE; its
      ;; failure is the client's own (above). It is made through the walk,
      ;; as the daemon makes a socket's directory: a run root spelled as a
      ;; namespace (`<name>.d`) is never made real by an opener while that
      ;; endpoint's reclaim has its link unlinked.
      (cond
        ((make-run-directory! (dirname-of log-path)) => (lambda (refusal) refusal))
        (else (spawn-and-wait! argv socket log-path token deadline before store)))))

  (define (spawn-and-wait! argv socket log-path token deadline before store)
    (begin
      (when (eq? (theourgia-fault) 'client-extra-child) (extra-child!))
      ;; KEY: ONE EVENT PER PROCESS ACTUALLY STARTED, so "did it start
      ;; one?" is a count and not a matter of looking soon enough.
      (let ((pid (spawn-detached! argv)))
        (trace-event! 'spawn pid #f)
        (begin
          (let wait ()
            (cond
              ((connects? socket) 'ready)
              ((waitpid-status pid)
               => (lambda (status) (exited-answer status log-path before token store)))
              ((>= (wall-clock-ms) deadline)
               ;; THE DAEMON IS LEFT ALONE: it may be about to bind (E8).
               (list 'error 'serve-start-failed '(kind timeout) (list 'pid pid) (list 'log log-path)))
              (else
               (sleep (make-time 'time-duration 50000000 0))
               (wait))))))))

  ;; THE RUN DIRECTORY, MADE AS THE DAEMON MAKES A SOCKET'S DIRECTORY: nothing
  ;; when DIR resolves at its one look; otherwise what the walk judged, each
  ;; name made exclusively. EEXIST from make-judged! is, at an opener, another
  ;; opener making the same run directory (two shells starting at once), so
  ;; the walk is taken again and a directory that now resolves is used. AT MOST
  ;; ONCE PER NAME THE FIRST WALK JUDGED: each EEXIST is a peer having made one
  ;; more of those names, so there are no more collisions than names; a single
  ;; retry covered only the first level (found by the forced race, x19g4).
  ;; -> #f when DIR is there, or the refusal: socket-dir-missing when the walk
  ;; refuses, as the daemon's start refuses its socket's directory.
  (define (make-run-directory! dir)
    (let try ((left #f))
      (if (real-path dir)
          #f
          (let ((judged (directory-to-make dir)))
            (if (not judged)
                (list 'error 'socket-dir-missing (list 'dir dir))
                (let* ((left (or left (length (cdr judged))))
                       (stale (make-judged! (car judged) (cdr judged))))
                  (cond ((not stale) #f)
                        ((> left 0) (try (- left 1)))
                        (else stale))))))))

  ;; THE LOG IS READ ONLY HERE, AFTER THE EXIT WAS OBSERVED (item 4), under
  ;; stage `client` (D8), behind the client-scan hold (item 7). A reader
  ;; failure is the table's unreadable naming the log, with the status.
  (define (exited-answer status log-path before token store)
    (hold-point! 'client-scan)
    (let ((bytes (guard (e ((unreadable-entry? e) e))
                   (parameterize ((theourgia-stage 'client))
                     (let ((b (read-entry log-path))) (if (bytevector? b) b (make-bytevector 0)))))))
      (if (unreadable-entry? bytes)
          (append (own-start-failure (classify-failure bytes '())) (list status))
          (let ((report (select-report bytes before token)))
            (if report
                (append (list 'error 'serve-start-failed (list 'kind (cadr report)))
                        (cddr report)
                        (list status))
                (exited-without-report store status token))))))

  ;; INJECTION ONLY (`client-extra-child@client`, G6): a child of this
  ;; process that has exited and not been reaped, observed as a zombie
  ;; before the daemon is spawned, so a wait that collects ANY child would
  ;; take its status for the daemon's (PID2).
  (define (extra-child!)
    (let ((pid (spawn-detached! (list "/bin/sh" "-c" "exit 0"))))
      (let poll ((k 0))
        (unless (or (>= k 100) (zombie? pid))
          (sleep (make-time 'time-duration 20000000 0))
          (poll (+ k 1))))))
  (define (zombie? pid)
    (let* ((p (process (string-append "ps -o stat= -p " (number->string pid))))
           (t (get-string-all (car p))))
      (close-port (car p)) (close-port (cadr p))
      (and (string? t) (> (string-length t) 0)
           (let loop ((i 0))
             (and (< i (string-length t))
                  (or (char=? (string-ref t i) #\Z) (loop (+ i 1))))))))

  ;; ---- the report this start's daemon wrote (item 3) ----------------------
  ;;
  ;; A PURE FUNCTION OF BYTES, AN OFFSET AND A TOKEN, exported for H3.
  ;; - The offset is in BYTES (the log's length before the spawn); the
  ;;   scan starts there if it is 0 or just after a newline, else at the
  ;;   first newline at or after it -- a line begun before the offset is
  ;;   not this start's.
  ;; - Only WHOLE lines are read: an unterminated tail is not a report yet.
  ;; - A line that does not parse is skipped, not fatal.
  ;; - The report is the LAST line whose datum carries `(attempt T)`; none
  ;;   gives #f.
  ;; - Each line is peer text and is read with plain-datum.
  (define (select-report bytes offset token)
    (let* ((n (bytevector-length bytes))
           (start (cond
                    ((or (<= offset 0) (> offset n)) (if (> offset n) n 0))
                    ((= 10 (bytevector-u8-ref bytes (- offset 1))) offset)
                    (else (let find ((i offset))
                            (cond ((>= i n) n)
                                  ((= 10 (bytevector-u8-ref bytes i)) (+ i 1))
                                  (else (find (+ i 1)))))))))
      (let loop ((i start) (from start) (found #f))
        (cond
          ((>= i n) found)
          ((= 10 (bytevector-u8-ref bytes i))
           (loop (+ i 1) (+ i 1) (let ((d (line-datum bytes from i)))
                                   (if (carries-token? d token) d found))))
          (else (loop (+ i 1) from found))))))

  ;; A LINE IS A REPORT ONLY IF IT IS ONE DATUM (found in review): text
  ;; after the datum, even an unmatched parenthesis, makes the whole line
  ;; not a report, so a second read must find the end.
  ;; NO GUARD AROUND THE DECODE (measured): Chez's
  ;; utf8->string never raises on invalid bytes, it gives U+FFFD for a lone
  ;; continuation byte, an overlong form and a truncated sequence. Outside a
  ;; string, plain-datum's shape check refuses a line holding one; inside a string it is
  ;; an ordinary character and the line reads as it did before (found in
  ;; review). A guard with no case behind it is not kept.
  (define (line-datum bytes from to)
    (let ((text (let ((b (make-bytevector (- to from))))
                  (bytevector-copy! bytes from b 0 (- to from))
                  (utf8->string b))))
      ;; A REPORT IS THE DAEMON'S RENDERED TEXT (written with `write`), so it
      ;; is read as every such text is: plain-datum, one datum, plain data.
      (plain-datum text)))

  ;; THE SHAPE THE DAEMON WRITES, AND ONLY IT (found in review):
  ;; `(error <kind> <clause> ...)`, each clause a list headed by a symbol,
  ;; the LAST clause exactly `(attempt T)`. A line carrying the token in any
  ;; other shape is not this start's report: its kind would be relayed as
  ;; whatever stood in the kind's place.
  (define (carries-token? d token)
    (and (list? d) (>= (length d) 3)
         (eq? (car d) 'error) (symbol? (cadr d))
         (let clauses ((cs (cddr d)))
           (cond
             ((null? cs) #t)
             ((and (list? (car cs)) (pair? (car cs)) (symbol? (caar cs))) (clauses (cdr cs)))
             (else #f)))
         (equal? (list-ref d (- (length d) 1)) (list 'attempt token))))

  (define (connects? socket)
    (guard (e ((fs-error? e) #f))
      (let ((fd (unix-socket-connect socket 1000)))
        (fd-close fd)
        #t)))

  (define (dirname-of path)
    (let-values (((dir base) (split-last path))) dir))

  ;; ---- the envelope a request travels in ----------------------------------
  ;;
  ;; NEVER: ONE PLACE, AND THIS IS IT. The client packs it and the daemon
  ;; unpacks it, which are two processes and two libraries; what must not
  ;; be two is the SHAPE. It lives here rather than in `rpc.sc` because
  ;; the client cannot import `rpc.sc` -- loading the dispatcher is the
  ;; cost this whole split exists to avoid -- and `rpc.sc` re-exports this
  ;; name so that nothing which used to get it from there had to change.
  ;;
  ;; NOTE: `(theourgia render)` IMPORTS NOTHING BUT `(chezscheme)`, which is
  ;; why reaching it from here does not undo the point of the split. That
  ;; is a fact about that library today, not a promise it makes; a day it
  ;; grows an import, this import is one of the places to look.
  (define (all-strings? xs)
    (or (null? xs)
        (and (string? (car xs)) (all-strings? (cdr xs)))))

  (define (field key fields default)
    (let look ((fs fields))
      (cond
        ((null? fs) default)
        ((and (pair? (car fs)) (eq? (caar fs) key)) (cdar fs))
        (else (look (cdr fs))))))

  (define (envelope-version) 1)

  ;; NEVER: THE WIRE FORM IS POSITIONAL; THIS PROCEDURE IS NOT, and the
  ;; difference is deliberate. Five of the fields are strings standing
  ;; next to each other -- store, actor, writer, cwd, stdin -- and a
  ;; caller that swapped two of them would produce a frame that parses,
  ;; dispatches, and does the work as somebody else: the actor used as
  ;; the writer writes into another agent's drafts, and nothing anywhere
  ;; reports it. So the caller names its fields and only this procedure
  ;; knows their order.
  ;;
  ;; NOTE: `writer` IS ALWAYS PRESENT AND IS #f WHEN UNBOUND. Not omitted:
  ;; an envelope whose length varies is one the reader has to guess
  ;; about, and "unbound" is a thing to say rather than a thing to leave
  ;; out. The core refuses a draft verb that arrives with #f there.
  ;; NEVER: WHAT THE READER MAY BE HANDED, ASKED BEFORE IT IS HANDED ANYTHING.
  ;; `read` implements the whole of Scheme's lexical syntax, and two parts
  ;; of it are not safe to run on bytes somebody else wrote:
  ;;
  ;;   - a numeric literal builds its value before anything can judge it.
  ;;     `#e1e100000` is eleven characters asking for a 332193-bit integer;
  ;;     measured, 1e5 -> 3.3 ms, 1e6 -> 69 ms, 5e6 -> 756 ms, and the
  ;;     exponent costs the sender one character each time.
  ;;   - a datum label makes a CYCLE. `#0=(answer (x 1) . #0#)` reads
  ;;     perfectly well and then every walk over it runs forever: measured
  ;;     on the field reader below, a timeout at 8 s, no answer, no refusal.
  ;;
  ;; NEVER: SO BOTH DIRECTIONS ARE GUARDED BY THIS ONE RULE. The daemon asks it
  ;; of a request and the three programs that read a reply ask it of a
  ;; reply: a request and a reply are read by the SAME reader, so what it
  ;; must not be handed is one fact and not two.
  ;;
  ;; NEVER: A WHITELIST, AND THE REASON IS TWO ROUNDS OF THE SAME DEFECT. This
  ;; was a blacklist: it knew where a string ends and named the constructs
  ;; that can hide a quote. Twice that list was short by one character.
  ;;
  ;;   round one: a line comment. `; a quote "` turned the scan into
  ;;     "inside a string" and a datum label after it was never looked at.
  ;;   round two: a backslash. Chez allows it to escape a character INSIDE
  ;;     AN IDENTIFIER, so `\"` is an identifier character to the reader
  ;;     and a string opener to this scanner -- measured:
  ;;     `(answer \" . #0=((x 1) . #0#))` passed, and read as a cycle.
  ;;     `(\" #e1e100000)` passed too, which is the allocating literal this
  ;;     guard also exists to refuse.
  ;;
  ;; KEY: THE SECOND TIME IS THE ARGUMENT. A blacklist is a claim to have
  ;; enumerated a language's syntax, and the review that found the
  ;; backslash found it by reading Chez's lexical reference while this
  ;; file had generalised from the cases someone thought of. A third
  ;; character was only ever a matter of time.
  ;;
  ;; NEVER: SO WHAT IS ALLOWED IS LISTED INSTEAD, and the set is deliberately
  ;; SMALLER THAN THE LANGUAGE: an envelope is machine-written and needs
  ;; parentheses, whitespace, strings, `#f`/`#t`, and the characters
  ;; symbols and numbers are spelled with. Anything else is refused
  ;; without being understood. Refusing something Chez would have read is
  ;; safe; reading something this does not model is not.
  ;;
  ;; NOTE: INSIDE A STRING NOTHING IS JUDGED. That is a caller's own text --
  ;; a title, a commit message, a block's body -- and an escape there
  ;; still consumes two characters.
  (define (symbol-char? c)
    (or (and (char<=? #\a c) (char<=? c #\z))
        (and (char<=? #\A c) (char<=? c #\Z))
        (and (char<=? #\0 c) (char<=? c #\9))
        ;; NOTE: SPELLED OUT RATHER THAN `memv`, because this library imports
        ;; a deliberately narrow set of primitives -- see the note on the
        ;; import list -- and a guard is the wrong place to widen it.
        (char=? c #\-) (char=? c #\.) (char=? c #\_) (char=? c #\?)
        (char=? c #\!) (char=? c #\*) (char=? c #\/) (char=? c #\<)
        (char=? c #\>) (char=? c #\=) (char=? c #\+) (char=? c #\:)
        (char=? c #\%) (char=? c #\&) (char=? c #\~) (char=? c #\^)
        (char=? c #\@) (char=? c #\$)))

  ;; NEVER: ONE ALPHABET, TWO USERS. This says whether a name can be written
  ;; as a symbol and read back as the same symbol. `readable-shape?` uses
  ;; the same characters to decide what it will hand to the reader, and
  ;; the dispatcher uses this to decide whether a verb can be printed at
  ;; all -- so the two cannot drift into disagreeing about what a symbol
  ;; is spelled with.
  ;;
  ;; NOTE: EMPTY IS NOT A SPELLING. `(string->symbol "")` is a symbol the
  ;; writer emits as `||`, which this guard refuses on the way back.
  (define (wire-safe-spelling? text)
    (and (string? text)
         (> (string-length text) 0)
         ;; NEVER: THE WRITER IS ASKED, NOT MODELLED. A character test cannot
         ;; answer this: Chez escapes a symbol whose spelling could be
         ;; READ AS SOMETHING ELSE, which is not a property of the
         ;; characters at all. Measured -- `a.b` and `x-` survive, while
         ;; `.`, `-x`, `1`, `1abc`, `+inf.0` and `@` come back as
         ;; `\x2E;`, `\x2D;x`, `\x31;` and so on. Every one of those
         ;; passed the alphabet test alone, and the frame carrying it was
         ;; then refused at the far end for the backslash, so the two
         ;; routes gave different answers for the same verb.
         ;;
         ;; KEY: THIS IS THE BLACKLIST LESSON ONE LEVEL UP. Twice a hand
         ;; model of the language was short by one case; the fix is to
         ;; stop modelling and put the question to the writer itself.
         (string=? text (symbol-written (string->symbol text)))
         ;; NOTE: AND THE ALPHABET STILL APPLIES, because the two conditions
         ;; guard different ends. The writer says the spelling comes out
         ;; unchanged; the alphabet says the characters it comes out as
         ;; are ones `readable-shape?` will hand back to the reader. A
         ;; symbol can round-trip through `write` and still be spelled
         ;; with something the guard refuses.
         (let ok ((i 0))
           (or (>= i (string-length text))
               (and (symbol-char? (string-ref text i)) (ok (+ i 1)))))))

  (define (symbol-written sym)
    (call-with-string-output-port (lambda (port) (write sym port))))

  ;; NEVER: ONE PLACE WORDS THIS REFUSAL, AND THREE CALLERS ASK IT. The
  ;; dispatcher asks it in the layer both routes share; the command line
  ;; and the thin client ask it BEFORE deciding whether to forward,
  ;; because a frame carrying a verb they cannot print would be refused by
  ;; the reader's guard at the far end as `not-a-datum` -- a different
  ;; answer from the one a local call gives for the same input. Measured
  ;; exactly that way while writing this: forwarded said `(error
  ;; bad-request (reason not-a-datum))`, local said the refusal below.
  ;;
  ;; NOTE: IT LIVES HERE AND NOT IN `(theourgia rpc)` because the thin client
  ;; imports neither the core nor the actor system -- that is the whole
  ;; point of it -- and a refusal worded in the core would either be
  ;; copied or would drag the core into a program built to avoid it.
  ;;
  ;; NOTE: IT TAKES THE TEXT, NOT A SYMBOL: every caller has the spelling
  ;; before it has a symbol, and a symbol made from unprintable text is
  ;; the thing being refused.
  (define (verb-spelling-error spelling)
    (and (not (wire-safe-spelling? spelling))
         (list 'error 'bad-request 'unknown-verb (list 'spelling spelling))))

  (define (shape-delimiter? c)
    (or (char-whitespace? c) (char=? c #\() (char=? c #\)) (char=? c #\")))

  ;; ONE DATUM OF PLAIN DATA FROM TEXT, or #f -- THE ONE READER OF A DAEMON'S
  ;; RENDERED TEXT: the review channel, the MCP shell (describe's catalogue,
  ;; a transport refusal) and the thin client's stream lines read with it.
  ;; It was the channel's own, and the other two read with readable-shape?
  ;; and the reader, a shape check of the text that refuses what `write`
  ;; may print and does not see what the reader makes. The renderer is
  ;; `write` (render.sc), so an answer can hold anything a field can: a bytevector,
  ;; a character, a vector, a symbol written with bars. It is read with the
  ;; reader that matches that writer, and what was read is then refused if it
  ;; is not a tree of plain data: a datum label makes shared or cyclic
  ;; structure, which every later walk would follow without end, and the
  ;; reader can also make objects that are not data. Asked of the datum, not
  ;; of the text, so no scanner of the text has to know the reader's syntax.
  ;; NEVER: A WHITELIST, FOR THE REASON readable-shape?'s NOTE GIVES. A scan
  ;; that named what to refuse -- `#e`, the one prefix the reader allocates on
  ;; before anything can judge it (`#e1e100000`: ten characters, a
  ;; hundred-thousand-digit integer) -- was a blacklist, and was short at once:
  ;; a line comment holding a quote, a label in front (`#0=#e...`), a block
  ;; comment in front (`#|c|##e...`) each walked past it. So what `write`
  ;; prints for plain data is listed, and everything else is refused unread:
  ;; whitespace, parentheses, the symbol and number alphabet (symbol-char?),
  ;; the quote abbreviations, a string, a symbol written with bars, and after
  ;; `#` only `t`, `f`, a character (`#\` and the character, whatever it is),
  ;; a vector `#(` and a bytevector `#vu8(`. A label, a comment, `#e`, an
  ;; escape outside a string or bars, a radix prefix: refused. Refusing what
  ;; the reader would have read is safe; reading what this does not model is
  ;; not. The socket is a file any local process can write to.
  (define (plain-shape? text)
    (let ((n (string-length text)))
      (define (at? i s)
        (let ((k (string-length s)))
          (and (<= (+ i k) n) (string=? (substring text i (+ i k)) s))))
      (let scan ((i 0) (mode 'plain))
        (if (>= i n)
            (eq? mode 'plain)
            (let ((c (string-ref text i)))
              (case mode
                ((string) (cond ((char=? c #\\) (scan (+ i 2) 'string))
                                ((char=? c #\") (scan (+ i 1) 'plain))
                                (else (scan (+ i 1) 'string))))
                ((bar) (cond ((char=? c #\\) (scan (+ i 2) 'bar))
                             ((char=? c #\|) (scan (+ i 1) 'plain))
                             (else (scan (+ i 1) 'bar))))
                (else
                 (cond ((or (char-whitespace? c) (char=? c #\() (char=? c #\)) (symbol-char? c)
                            (char=? c #\') (char=? c #\`) (char=? c #\,))
                        (scan (+ i 1) 'plain))
                       ((char=? c #\") (scan (+ i 1) 'string))
                       ((char=? c #\|) (scan (+ i 1) 'bar))
                       ;; AN ESCAPE INSIDE AN IDENTIFIER, ONLY AS WRITE PRINTS ONE:
                       ;; `\x`, hex digits, `;` -- the symbol `.` is written
                       ;; `\x2E;`, and `-x` as `\x2D;x`. Taken whole, so the
                       ;; character it names cannot open a string here; any
                       ;; other backslash outside a string or bars is refused.
                       ((char=? c #\\)
                        (and (< (+ i 1) n) (or (char=? (string-ref text (+ i 1)) #\x) (char=? (string-ref text (+ i 1)) #\X))
                             (let hex ((j (+ i 2)))
                               (cond ((>= j n) #f)
                                     ((char=? (string-ref text j) #\;) (and (> j (+ i 2)) (scan (+ j 1) 'plain)))
                                     ((let ((h (string-ref text j)))
                                        (or (and (char<=? #\0 h) (char<=? h #\9)) (and (char<=? #\a h) (char<=? h #\f))
                                            (and (char<=? #\A h) (char<=? h #\F))))
                                      (hex (+ j 1)))
                                     (else #f)))))
                       ((char=? c #\#)
                        (cond ((at? i "#vu8(") (scan (+ i 5) 'plain))
                              ((at? i "#(") (scan (+ i 2) 'plain))
                              ((at? i "#\\") (and (< (+ i 2) n) (scan (+ i 3) 'plain)))
                              ((or (at? i "#t") (at? i "#f")) (scan (+ i 2) 'plain))
                              (else #f)))
                       (else #f)))))))))

  (define (plain-datum text)
    (let ((d (guard (e (#t (eof-object)))
               (unless (plain-shape? text) (raise 'not-plain-shape))
               (let ((p (open-string-input-port text)))
                 (let ((x (read p)))
                   (if (eof-object? (read p)) x (eof-object)))))))
      (and (not (eof-object? d)) (plain-tree? d) d)))

  (define (plain-tree? d)
    (let ((seen (make-eq-hashtable)))
      (let walk ((todo (list d)))
        (if (null? todo)
            #t
            (let ((x (car todo)) (rest (cdr todo)))
              (cond
                ((or (pair? x) (vector? x))
                 (if (hashtable-ref seen x #f)
                     #f
                     (begin
                       (hashtable-set! seen x #t)
                       (walk (if (pair? x)
                                 (cons (car x) (cons (cdr x) rest))
                                 (append (vector->list x) rest))))))
                ((or (null? x) (boolean? x) (number? x) (char? x) (string? x)
                     (symbol? x) (bytevector? x))
                 (walk rest))
                (else #f)))))))

  (define (readable-shape? text)
    (let ((n (string-length text)))
      (let scan ((i 0) (in-string #f) (seen #f))
        (cond
          ((>= i n) seen)
          (else
           (let ((c (string-ref text i)))
             (cond
               (in-string
                (cond
                  ((char=? c #\\) (scan (+ i 2) #t seen))
                  ((char=? c #\") (scan (+ i 1) #f seen))
                  (else (scan (+ i 1) #t seen))))
               ((char=? c #\") (scan (+ i 1) #t #t))
               ;; NEVER: `#` ONLY AS `#f` OR `#t`, AND ONLY WHEN WHAT FOLLOWS
               ;; ENDS IT. Every other dispatch form either allocates
               ;; before anything can judge it (`#e1e100000`), makes a
               ;; cycle (`#0=`), or hides a quote (`#\"`, `#|`, `#;`).
               ((char=? c #\#)
                (and (< (+ i 1) n)
                     (let ((d (string-ref text (+ i 1))))
                       (or (char=? d #\f) (char=? d #\t)))
                     (or (>= (+ i 2) n) (shape-delimiter? (string-ref text (+ i 2))))
                     (scan (+ i 2) #f #t)))
               ((char-whitespace? c) (scan (+ i 1) #f seen))
               ((or (char=? c #\() (char=? c #\))) (scan (+ i 1) #f #t))
               ((symbol-char? c) (scan (+ i 1) #f #t))
               (else #f))))))))

  ;; NEVER: WHAT THIS PROCESS CAN ACTUALLY LEAVE WITH, and nothing wider.
  ;; The field was checked with `integer?`, which in Scheme is TRUE OF
  ;; `37.0` -- a flonum with an integral value -- and `exit` given that
  ;; leaves with 1. It also admitted numbers past what a status can hold:
  ;; measured, `(exit 4294967337)` leaves with 41, NEVER: silently, because
  ;; the value is truncated somewhere below us. A peer's number that this
  ;; process cannot relay is not a small problem with the answer; it is an
  ;; envelope this version does not understand, and the caller is told
  ;; that rather than handed a status nobody chose.
  ;;
  ;; NOTE: 0..255 IS THE RANGE A PROCESS LEAVES WITH. Our own daemon writes
  ;; only 0 or 1 here, so nothing legitimate is refused by this.
  ;;
  ;; KEY: AND IT IS ONE PROCEDURE, BECAUSE THE LAST ONE WAS NOT. The comment
  ;; above `answer-field` records three copies of a lookup being fixed one
  ;; at a time; this predicate had two, and they were wrong in the same
  ;; way at the same time.
  (define (exit-code? n)
    (and (integer? n) (exact? n) (>= n 0) (<= n 255)))

  ;; NEVER: ONE FIELD READER FOR THE THREE PROGRAMS THAT READ THIS ENVELOPE.
  ;; What comes back was written by a peer, so its shape is not a given:
  ;; `assq` demands a proper list of pairs and raises on anything else, and
  ;; `(answer . broken)` -- a datum that reads perfectly well -- raised
  ;; straight past the refusal that exists for exactly this. Each reader
  ;; had its own copy of the lookup and they were fixed one at a time,
  ;; which is how two of three came to be right. It lives here, beside the
  ;; packer, because a reader and a writer of one shape belong together.
  ;;
  ;; Answers the field's VALUE, or #f when there is no such field, when
  ;; the datum is not an answer, or when what arrived has no shape at all.
  ;; NEVER: THE FIRST FIELD OF THAT NAME DECIDES, and a value that fails the
  ;; check is a refusal rather than a reason to keep looking. Written as
  ;; "scan until something satisfies `ok?`", an envelope carrying the same
  ;; field twice -- `(answer (exit "x") (exit 0))` -- would have been
  ;; refused by the old lookup and accepted by this one, which is a peer
  ;; choosing which of its own values we read.
  (define (answer-field envelope name ok?)
    (and (pair? envelope)
         (eq? 'answer (car envelope))
         (let look ((xs (cdr envelope)))
           (cond
             ((not (pair? xs)) #f)
             ((and (pair? (car xs)) (eq? name (caar xs)))
              (and (pair? (cdar xs))
                   (ok? (cadr (car xs)))
                   (cadr (car xs))))
             (else (look (cdr xs)))))))

  (define (request-frame store verb args fields)
    (let ((version (field 'version fields (envelope-version)))
          (actor (field 'actor fields "rpc"))
          (writer (field 'writer fields #f))
          (mode (field 'mode fields 'wire))
          (cwd (field 'cwd fields #f))
          (stdin (field 'stdin fields #f)))
      (unless (and (string? store) (string? actor) (symbol? verb) (all-strings? args))
        (assertion-violation 'request-frame
          "store and actor are strings, verb a symbol, args strings"
          (list store actor verb args)))
      (unless (or (not writer) (string? writer))
        (assertion-violation 'request-frame "writer is a string or #f" writer))
      (unless (memq-1 mode '(wire human))
        (assertion-violation 'request-frame "mode is wire or human" mode))
      (unless (or (not cwd) (string? cwd))
        (assertion-violation 'request-frame "cwd is a string or #f" cwd))
      (unless (or (not stdin) (string? stdin))
        (assertion-violation 'request-frame "stdin is a string or #f" stdin))
      ;; THE VERSION IS ASKED FOR, NEVER DEFAULTED UPWARD: envelope-version is
      ;; the version-1 envelope, and only a caller that reads keepalives asks
      ;; for 2. So every frame built without asking, every hand-built one in
      ;; the fixtures among them, stays version 1.
      (unless (or (eqv? version 1) (eqv? version 2))
        (assertion-violation 'request-frame "version is 1 or 2" version))
      ;; NEVER: THE STORE TRAVELS BY ITS RESOLVED NAME, and every frame is built
      ;; here so that no caller can forget to. The socket key has always
      ;; been the resolved path -- which is how `--store .` reaches the
      ;; daemon serving `/abs/store` at all -- while the NAME inside the
      ;; envelope was whatever the caller typed, and the daemon compared
      ;; that against its own. So the request arrived at the right daemon
      ;; and was refused by it as being for another store: measured,
      ;; `(error transport-store-mismatch (serving "/tmp/b22A/store")
      ;; (asked "."))`, from inside the store's own directory. Two
      ;; spellings of one store are one store, and one rule decides what
      ;; its name is.
      (string->utf8
        (render-wire
          (append (list 'request version (resolved-name store)
                        actor writer mode cwd stdin verb)
                  args)))))

  (define (memq-1 x xs)
    (and (pair? xs) (or (eq? x (car xs)) (memq-1 x (cdr xs)))))

  ;; ---- the walk: what a start may make for a directory -------------------------
  ;;
  ;; ONE WALK FOR BOTH STARTERS: the daemon judges its socket's directory with
  ;; it before any lock (daemon.sc, reserved-by-another and main), and an
  ;; opener judges its run directory with it before it spawns (start-spawned!).
  ;; It lives here because the opener may not load the daemon's library and
  ;; the daemon already imports this one. Neither makes a directory spelled
  ;; `..`, a namespace's name or one inside a namespace's directory: with the
  ;; endpoint's reclaim between its unlink and its republish, such a directory
  ;; would be made real where that endpoint's link must go.

  (define (directory-of p)
    (let loop ((i (- (string-length p) 1)))
      (cond ((< i 0) ".")
            ((char=? (string-ref p i) #\/) (substring p 0 i))
            (else (loop (- i 1))))))

  (define (base-of p)
    (let loop ((i (- (string-length p) 1)))
      (cond ((< i 0) p)
            ((char=? (string-ref p i) #\/) (substring p (+ i 1) (string-length p)))
            (else (loop (- i 1))))))

  ;; BYTES: "/" is the root's spelling, not a name.
  (define (in-directory dir name)
    (if (string=? dir "/") (string-append "/" name) (string-append dir "/" name)))

  (define (digits? s)
    (and (> (string-length s) 0) (for-all char-numeric? (string->list s))))

  ;; A NAME IN A DIRECTORY IS COMPARED UNDER THAT FILESYSTEM'S CASE RULE: on a
  ;; case-insensitive volume `S.d.7` is a name of the endpoint `s`, as `S`
  ;; and `s` are one socket and one lock there. `unknown` folds nothing.
  (define (folds-case? dir)
    (eq? #f (guard (e (#t 'unknown)) (path-case-sensitive? dir))))

  ;; ---- (4) FOLDING, ONE PLACE -------------------------------------------------
  ;;
  ;; Every comparison of a name in the namespace is same-spelling?, under the
  ;; case rule FOLD? of the directory holding the entry, and every parse of a
  ;; namespace spelling is namespace-spelling: on a folding volume `s.D.7` is
  ;; the endpoint `s`'s, as its link still reaches it (found in review).
  (define (same-spelling? a b fold?) ((if fold? string-ci=? string=?) a b))

  ;; `<digits>` or `<digits>-<digits>`.
  (define (backing-suffix? rest)
    (let ((dash (let loop ((i 0))
                  (cond ((= i (string-length rest)) #f)
                        ((char=? (string-ref rest i) #\-) i)
                        (else (loop (+ i 1)))))))
      (if dash
          (and (digits? (substring rest 0 dash))
               (digits? (substring rest (+ dash 1) (string-length rest))))
          (digits? rest))))

  ;; -> (<base> . link) for `<base>.d`, (<base> . backing) for
  ;; `<base>.d.<digits>` or `<base>.d.<digits>-<digits>`, otherwise #f.
  (define (namespace-spelling name fold?)
    (let ((n (string-length name)))
      (if (and (> n 2) (same-spelling? (substring name (- n 2) n) ".d" fold?))
          (cons (substring name 0 (- n 2)) 'link)
          (let loop ((i (- n 1)))
            (cond
              ((< i 3) #f)
              ((and (char=? (string-ref name i) #\.)
                    (same-spelling? (substring name (- i 2) (+ i 1)) ".d." fold?)
                    (backing-suffix? (substring name (+ i 1) n)))
               (cons (substring name 0 (- i 2)) 'backing))
              (else (loop (- i 1))))))))

  ;; The base name of the endpoint a directory name belongs to, when it is
  ;; spelled `<name>.d` or `<name>.d.<digits>[-<n>]`; otherwise #f.
  (define (namespace-candidate dir-name fold?)
    (let ((p (namespace-spelling dir-name fold?)))
      (and p (car p))))

  ;; THE LOCK NAMES OF AN ENDPOINT whose public base name is <base>, beside it
  ;; in its directory: its lifetime lock `.<base>.lock` and its reservation
  ;; lock `<base>.d.reserve` (daemon.sc). Both are opened and locked through
  ;; whatever entry is at the name, so a public socket spelled as one is met
  ;; by <base>'s start as its own lock. (Its other derived names are not
  ;; refused here: the link `<base>.d` is published by a create that fails on
  ;; any entry, so of a public socket there and <base> the second is refused
  ;; by occupancy; a backing directory is made exclusively under the next
  ;; free name, so a public socket spelled as one only makes <base> take
  ;; another. namespace-spelling.)
  ;; -> (<shape> <base>), the shape lifetime-lock or reservation-lock, when
  ;; NAME is spelled as one of them under the case rule FOLD?, with a <base>
  ;; that is not empty; otherwise #f.
  (define (lock-spelling name fold?)
    (let ((n (string-length name)))
      (cond
        ((and (> n 6) (same-spelling? (substring name 0 1) "." fold?)
              (same-spelling? (substring name (- n 5) n) ".lock" fold?))
         (list 'lifetime-lock (substring name 1 (- n 5))))
        ((and (> n 10) (same-spelling? (substring name (- n 10) n) ".d.reserve" fold?))
         (list 'reservation-lock (substring name 0 (- n 10))))
        (else #f))))

  ;; -> (ANCESTOR . NAMES), what a start makes for DIR, which the caller's one
  ;; real-path did not resolve: the first ancestor that is there, as it
  ;; resolved, and the names below it that the walk judged, in order, each
  ;; made exclusively (make-judged!). #f when DIR may not be
  ;; made by a start: when DIR is something (lstat finds an entry), or when
  ;; making it would make a directory spelled `..`, or spelled `<name>.d` or
  ;; `<name>.d.<digits>[-<n>]` under the case rule of that ancestor, or would
  ;; make it inside a namespace's directory (that ancestor, resolved, is
  ;; spelled so), or would have to pass a prefix that is something but does
  ;; not resolve, or when the walk's floor itself does not resolve. The floor
  ;; is `.` for a relative DIR and the root for an absolute one, whose
  ;; spelling here is "" (directory-of "/s"); DIR "" is the root, which is
  ;; there, and answers ("/"), whose making makes nothing.
  ;; NEVER: DIR IS NOT RESOLVED AGAIN. The walk looks at DIR by lstat only; the
  ;; caller's real-path was the one resolution of DIR. A second one could
  ;; answer what the first did not: an alias of a namespace, dangling at the
  ;; first look while that endpoint's reclaim had its link unlinked, resolves
  ;; at the second once it republished, and the start would be admitted with
  ;; no reservation lock and clear that endpoint's live private socket (found
  ;; in review). Each ancestor is resolved once, and that one look is judged
  ;; by everything it shows.
  ;; NEVER: THE ANSWER IS THE RESOLVED ANCESTOR, NOT THE SPELLING. The
  ;; spelling's prefixes were looked at once, here; made later by the
  ;; spelling, mkdir-p! would look at them again, and a prefix through an
  ;; endpoint's link (`s.d/../new`) that its reclaim unlinked in between would
  ;; be made as a real `s.d`, which that endpoint's publish would refuse from
  ;; then on (found in review). The answer has no `..` and no
  ;; namespace-spelled name: each name in it was judged.
  ;; NEVER: THE ANSWER IS CANONICAL. It is the endpoint's identity (its
  ;; parent, endpoint-identity), and the next start's identity is the
  ;; real-path of what was made; parents compare as bytes. A `.` kept in the
  ;; names recorded `<d>/new/./b` for a socket `<d>/new/./b`, and the restart,
  ;; resolving `<d>/new/b`, refused its own residue (found in review). So `.`
  ;; and an empty name are dropped: they make nothing.
  (define (directory-to-make dir)
    (cond
      ((string=? dir "") (list "/"))
      ((not (eq? (entry-name-type dir) 'absent)) #f)
      (else
       (let walk ((q (directory-of dir)) (made (list (base-of dir))))
         (let ((at (if (string=? q "") "/" q)))
           (cond
             ((real-path at)
              => (lambda (resolved)
                   ;; INJECTION ONLY: held after the ancestor's one resolution,
                   ;; before it is judged.
                   (hold-point! 'walk-after-resolve)
                   (let ((home (directory-of resolved))
                         ;; NEVER: THE CASE RULE OF THE RESOLVED ANCESTOR, NOT OF
                         ;; ITS SPELLING. Read through the spelling it is a second
                         ;; look: a prefix through an endpoint's link that its
                         ;; reclaim unlinked in between fails that look, a failed
                         ;; look reads as not folding, and `t.D` would pass and be
                         ;; made, on a folding volume the endpoint `t`'s namespace
                         ;; (found in review).
                         (fold? (folds-case? resolved)))
                     (and (not (namespace-candidate (base-of resolved)
                                                    (folds-case? (if (string=? home "") "/" home))))
                          (not (exists (lambda (name)
                                         (or (string=? name "..") (namespace-candidate name fold?)))
                                       made))
                          (cons resolved (remp (lambda (name) (member name '("." ""))) made))))))
             ;; THE WALK'S TERMINATOR. It is reached only through a walked
             ;; prefix: DIR itself was looked at by lstat above. `(directory-of
             ;; ".")` is "." again, so without this clause a floor that lstat
             ;; did not find would walk in place for ever. The floor that does
             ;; not resolve is a working directory that was removed (realpath
             ;; fails there while lstat still finds it, measured), and this
             ;; refuses it as the clause after it would, a prefix that is
             ;; something but does not resolve; "" is looked at as "/", which
             ;; resolves.
             ((member q '("" "." "/")) #f)
             ((not (eq? (entry-name-type q) 'absent)) #f)
             (else (walk (directory-of q) (cons (base-of q) made)))))))))

  ;; NEVER: EACH JUDGED NAME IS MADE EXCLUSIVELY, ONE LEVEL AT A TIME. The walk
  ;; judged these names absent; a mkdir that took a name as it found it would
  ;; take what a peer made in between, and on a folding volume `Run` made by
  ;; a peer answers for `run`: the start recorded `<d>/run/b`, the next one
  ;; resolved `<d>/Run/b`, and it refused its own residue (found in review).
  ;; EEXIST here says the judgement is stale, not that the name is wrong:
  ;; nothing is removed (the names made before it are this start's, empty,
  ;; and the next start resolves them), and a retry judges what is there. So
  ;; the answer is serve-busy, which a retry clears, not serve-path-occupied,
  ;; which tells the operator to remove something. -> #f when every name was
  ;; made, or the refusal.
  (define (make-judged! ancestor names)
    (let loop ((at ancestor) (names names))
      (if (null? names)
          #f
          (let ((next (in-directory at (car names))))
            (if (eq? (mkdir-exclusive! next) 'created)
                (loop next (cdr names))
                `(error serve-busy (path ,next)))))))
)
