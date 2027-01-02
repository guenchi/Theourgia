;; The pin for unreadable-census.sc. Each entry is read from the source by
;; that file's scanner; what the scanner cannot read -- the category, the
;; segment and the reason -- is written here by hand, and the rows compare
;; everything else with the source.
;;
;; presence: (file enclosing-definitions name count action segment reason)
;;   action is keep (not a writer-layout path), binding (an import or
;;   export of the name), convert (a writer-layout question the design
;;   converts) or out-of-scope; segment is the one that converts it --
;;   an entry of segment b or c is a question still asked today.
;;
;; handlers: (file enclosing-definitions ordinal kind catches category
;;            segment note body)
;;   ordinal counts the handlers inside the same enclosing definitions in
;;   source order; catches is each guard clause's test, else as #t; body is
;;   the handler's own part of the form, (variable clause ...), read as
;;   data. category is the R1a decision; segment is the one that makes the
;;   body carry it out -- for b and c the body pinned is today's, and that
;;   segment will change it and this entry with it.
;;
;; raw-accessors: the discovery record's fields as written, and for each
;;   raw accessor the one wrapper allowed to use it.

(presence
  ("build.ss" () file-directory? 2 keep a "build.ss: build output and source paths, not writer layout")
  ("build.ss" (libraries) file-directory? 1 keep a "build.ss: build output and source paths, not writer layout")
  ("build.ss" (copy-programs!) file-directory? 1 keep a "build.ss: build output and source paths, not writer layout")
  ("build.ss" (copy-programs!) file-exists? 2 keep a "build.ss: build output and source paths, not writer layout")
  ("build.ss" (copy-tools!) file-directory? 2 keep a "build.ss: build output and source paths, not writer layout")
  ("code-project.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("code-project.sc" () file-is-regular? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("code-project.sc" (directory-files walk) file-is-directory? 1 keep a "not writer layout: import-code input tree")
  ("code-project.sc" (directory-files walk) file-is-regular? 1 keep a "not writer layout: import-code input tree")
  ("code-project.sc" (directory-files) file-is-directory? 1 keep a "not writer layout: import-code input dir")
  ("landing-files.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("landing-files.sc" (volume-insensitivity) entry-name-type 3 keep a "not writer layout: changed-files' volume probe, one name under its three spellings, each asked with an lstat; a failure is probe-failed")
  ("landing-files.sc" (read-tree) entry-name-type 1 keep a "not writer layout: the changed-files reference's own export directory, walked without following a link")
  ("landing-files.sc" (remove-tree!) entry-name-type 1 keep a "not writer layout: the changed-files reference's scratch directory, removed without entering a symbolic link")
  ("tools/publish-landing.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("tools/publish-landing.sc" (type-at) entry-name-type 1 keep a "not writer layout: the git worktree, the scratch directory and the two exports publish-landing reads, checks and removes, each name asked with an lstat; a failure other than absence raises")
  ("tools/edit-export.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("tools/edit-export.sc" (export) entry-name-type 2 keep a "not writer layout: the export directory and its sidecar directory, each name asked with an lstat; anything present refuses export-exists before anything is written")
  ("tools/edit-sync.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("tools/edit-sync.sc" (read-sidecar) entry-name-type 3 keep a "not writer layout: the sidecar file and each pristine copy beside an edited export (a block file's and a new file's), asked with an lstat; one that is not a regular file refuses missing-sidecar or pristine-damaged before any write")
  ("tools/edit-sync.sc" (files-under) entry-name-type 1 keep a "not writer layout: the edited export directory, walked without following a link; an entry that is neither a regular file nor a directory refuses unexpected-entry before any write")
  ("tools/edit-sync.sc" (sync) entry-name-type 1 keep a "not writer layout: the edited export directory itself; one that is not a directory refuses removed-file before any write")
  ("tools/landing-freeze.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("tools/landing-freeze.sc" (tree-sidecar-check!) entry-name-type 1 keep a "not writer layout: the edit directory's sidecar, a file the caller names with --tree, asked with an lstat; anything but a regular file is tree-foreign unreadable")
  ("tools/landing-freeze.sc" (tree-entries) entry-name-type 1 keep a "not writer layout: the frozen tree and the edit directory the caller names, walked with an lstat so a link is a difference, never followed")
  ("tools/landing-freeze.sc" (freeze) entry-name-type 1 keep a "not writer layout: the freeze directory the caller names, asked with an lstat; anything present refuses dump-refused dir-exists before any draft is moved")
  ("daemon.sc" () file-is-regular? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("daemon.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("daemon.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("daemon.sc" (marker-identity) entry-name-type 1 keep a "not writer layout: a namespace marker is read only when lstat says it is a regular file, so a FIFO named .endpoint never blocks the open")
  ("client.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("client.sc" (directory-to-make) entry-name-type 2 keep a "not writer layout: a requested parent that did not resolve, asked with an lstat only (never resolved again), then each absent prefix of it; anything there (a dangling alias) refuses socket-dir-missing, and a failure other than absence raises into main's table")
  ("daemon.sc" (marker-present?) entry-name-type 1 keep a "not writer layout: a socket namespace's marker, asked with an lstat; a failure other than absence raises into main's table")
  ("daemon.sc" (claim-public!) entry-name-type 1 keep a "not writer layout: the public socket path, judged by lstat (a link by its own text); a failure other than absence raises into main's table")
  ("daemon.sc" (claim-namespace!) entry-name-type 1 keep a "not writer layout: the socket namespace link, judged by lstat; a failure other than absence raises into main's table")
  ("daemon.sc" (sweep-residue!) entry-name-type 1 keep a "not writer layout: an entry of a residue directory, asked with an lstat so that a link to a socket elsewhere is not taken for a socket of the residue")
  ("daemon.sc" (sweep-siblings!) entry-name-type 1 keep a "not writer layout: a backing directory beside the socket, asked with an lstat before its marker is read")
  ("derived.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("derived.sc" (clear-derived) entry-name-type 1 keep a "not writer layout: the derived tables' directory, its name asked with an lstat; absent clears nothing, anything but a directory refuses before anything is written")
  ("derived.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("derived.sc" (table-names) file-is-directory? 1 keep a "not writer layout: the derived tables' directory, which may not exist yet")
  ("evidence-index.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("evidence-index.sc" (files) file-is-directory? 1 convert c "evidence inventory lists writer files (R2f)")
  ("ffi.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("ffi.sc" () file-is-regular? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("ffi.sc" (hold-point!) file-exists? 1 keep a "the hold seam's release file (injection only): not writer layout; a test's own marker")
  ("ffi.sc" (file-is-directory?) file-is-directory? 1 convert a "the predicate itself: now entry-type, so an unreadable path raises (R1)")
  ("ffi.sc" (file-is-regular?) file-is-regular? 1 convert a "the predicate itself: now entry-type, so an unreadable path raises (R1)")
  ("ffi.sc" (mkdir-p-body!) file-is-directory? 2 convert a "generic helper mkdir-p! (its body, mkdir-p-body!, shared with mkdir-p-unrecorded!): the predicate is now entry-type and raises on an unreadable path (converted unconditionally)")
  ("ffi.sc" (mkdir-one!) file-is-directory? 1 convert a "generic helper mkdir-one!: the predicate is now entry-type and raises on an unreadable path (R1)")
  ("ffi.sc" (rss-linux) file-exists? 1 keep a "not writer layout: /proc on linux")
  ("ffi.sc" (path-version) file-is-regular? 1 convert a "generic helper path-version: the predicate is now entry-type and raises on an unreadable path (R1)")
  ("log.sc" (ensure-machine-home!) file-is-directory? 1 keep a "not writer layout: machine home")
  ("log.sc" (ensure-directory!) file-is-directory? 1 convert b "ensure-directory! under the writer (incoming/quarantine)")
  ("log.sc" (ensure-writer-directory!) file-is-directory? 1 convert b "ensure-writer-directory! (publish)")
  ("log.sc" (install-snapshot!) file-is-directory? 1 keep a "not writer layout: snapshot directory; creation is refused on an incomplete reduction in c")
  ("log.sc" (select-readable-snapshot) file-is-directory? 1 keep a "not writer layout: the snapshot directory; select-snapshot answers writer-unreadable before this when any writer is unreadable (K8)")
  ("log.sc" (instance-name-present?) entry-name-type 1 keep a "not writer layout: whether the name instance.sexp is present in the store, asked of the name with an lstat; a failure other than absence raises")
  ("project.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("project.sc" (md-files) file-is-directory? 1 keep a "not writer layout: import-md input dir")
  ("project.sc" (require-md-directory) file-is-directory? 1 keep a "not writer layout: export-md/import-md refuse a path that is not a directory")
  ("store.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("working.sc" () file-is-directory? 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("ffi.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("ffi.sc" (entry-name-type) entry-name-type 2 keep a "the predicate itself: the lstat door, a link answered as link and never followed")
  ("eval-runner.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("eval-runner.sc" (remove-tree!) entry-name-type 1 keep a "not writer layout: eval --lang's scratch directory, removed without entering a symbolic link")
  ("store.sc" () entry-name-type 1 binding a "import or re-export of the predicate; row (i) pins bindings")
  ("store.sc" (gitignore-kind) entry-name-type 1 keep a "not writer layout: the store's .gitignore, asked of the name once with an lstat by init and by supply, so a link is refused, never followed; a failure other than absence raises")
  )

(handlers
  ("degeneracy.sc" (degeneracy-witness!) 1 guard
   (#t)
   conservative a
   "a degeneracy violation's witness copy, under the switch only: a write into the witness directory that fails is dropped, the safe branch; what is lost is the extra copy, what stands is the printed failure line, one more failure line saying the witness could not be written, and the violation's raise, unchanged; no failed read becomes a value"
   (e (#t (degeneracy-print! (string-append "\nFAIL degeneracy: the witness could not be written: "
                                            (call-with-string-output-port (lambda (o) (write dir o)))
                                            "\n")))))
  ("degeneracy.sc" (degeneracy-print!) 1 guard
   (#t)
   conservative a
   "a degeneracy violation's printed line, or the diagnostic of a lost witness copy, under the switch only: an error port that fails drops the text, the safe branch; what stands is the violation's own object reaching the caller and the witness write being attempted; no failed read becomes a value, nothing is read"
   (e (#t #f)))
  ("degeneracy.sc" (degeneracy-announcing) 1 with-exception-handler
   any
   propagate a
   "a degeneracy check's body, under the switch only: anything raised in it, an unreadable entry included, is written as the check's failure line and raised on unchanged, the same object by raise-continuable; no failed read becomes a value"
   (lambda (c) (guard (e (#t (degeneracy-announce-lost! name))) (degeneracy-announce! name c)) (raise-continuable c)))
  ("degeneracy.sc" (degeneracy-announcing) 2 guard
   (#t)
   conservative a
   "a degeneracy violation's announce, under the switch only: whatever building or writing its line raises, the check's fallback line is announced in its place (printed and written to the witness), the safe branch; what stands is the violation's own object reaching the caller; no failed read becomes a value, nothing is read"
   (e (#t (degeneracy-announce-lost! name))))
  ("log.sc" (seed-own-prefix) 1 guard
   (#t)
   conservative a
   "the kept prefix's FAILURE RULE: a raise while seeding keeps nothing, and the next append validates the writer's log in full, which states any unreadable entry itself"
   (e (#t #f)))
  ("log.sc" (kept-prefix-current?) 1 guard
   (#t)
   conservative a
   "the kept prefix's FAILURE RULE: a raise in the tail check is a mismatch, and the append validates the writer's log in full, which states any unreadable entry itself"
   (e (#t #f)))
  ("log.sc" (advanced-own-prefix) 1 guard
   (#t)
   conservative a
   "the kept prefix's FAILURE RULE: a raise in the post-write check keeps nothing, the write's own outcome stands, and the next append validates in full"
   (e (#t #f)))
  ("log.sc" (catch-up-and-append!) 1 guard
   (#t)
   propagate a
   "the kept prefix's FAILURE RULE: a raise between the catch-up and the accounting clears the kept prefix and is raised on unchanged"
   (e (#t (session-own-prefix-set! s #f) (raise e))))
  ("build.ss" (declares-a-library?) 1 guard
   (#t)
   unrelated a
   "build.ss: reading a build input"
   (e (#t #f)))
  ("build.ss" () 1 guard
   (#t)
   unrelated a
   "build.ss: build failure bookkeeping"
   (e (#t (sweep (cdr fs) (cons (car fs) deferred) built (cons (cons (name-of (car fs)) (if (and (condition? e) (message-condition? e)) (condition-message e) "?")) errs)))))
  ("build.ss" (compile-programs!) 1 guard
   (#t)
   unrelated a
   "build.ss: a program that does not compile is a failed build, named with its condition, exit 1"
   (e (#t (printf "COULD NOT COMPILE PROGRAM ~a: ~a\n" rel (call-with-string-output-port (lambda (p) (display-condition e p)))) (exit 1))))
  ("core.sc" (forward-then-exit!) 1 guard
   (#t)
   unrelated a
   "socket forwarding"
   (e (#t (quote unreadable))))
  ("code-suggest.sc" (symbols-data) 1 guard
   (#t)
   unrelated a
   "a symbols-file line the datum reader cannot parse: the body reads a string already in memory, not a file, and the line is then refused by name as symbols-malformed"
   (e (#t unread)))
  ("theourgiad.sc" (detach-step) 1 guard
   (#t)
   fact a
   "detach-failed, a named outcome: the step, the log path and the errno, with the scope's record through with-written -- the log's creation when its open failed after it (NO4b), nothing when its directory could not be searched (NO4) -- written on STDERR (E2); exit 71"
   (e (#t (let ((code (detach-errno e))) (trace-event! (quote detach-failed) code #f) (guard (e2 (#t (trace-event! (quote detach-report-failed) #f #f))) (let ((err (current-error-port))) (write (with-written (append (list (quote error) (quote detach-failed) (list (quote step) step) (list (quote path) log-path)) (errno-clause code)) (mutation-record)) err) (newline err) (flush-output-port err)))) (exit 71))))
  ("client.sc" (missing-home asked) 1 guard
   ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (eq? (cadr e) (quote no-home))))
   fact a
   "missing-home's ask of one home: only the no-home datum machine-home or run-root raises is caught and answered as the value, which each program's start check answers and stops on; any other condition, an unreadable entry among them, is not caught and goes on up; no file is read here"
   (e ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (eq? (cadr e) (quote no-home))) e)))
  ("client.sc" (nothing-at?) 1 guard
   ((unreadable-entry? e))
   conservative a
   "nothing-at?: a socket path too long to connect to that cannot be asked about is not observed absence, so the request is refused socket-path-too-long as it was before the question existed, and is never answered beside a daemon that may be listening there"
   (e ((unreadable-entry? e) #f)))
  ("client.sc" (call-on-socket) 1 guard
   ((fs-error? e))
   unrelated a
   "socket"
   (e ((fs-error? e) (let ((code (fs-error-errno e))) (if (no-daemon-errno? code) (list (quote no-daemon) code) (list (quote not-sent) (append (list (quote error) (quote connect-failed) (list (quote path) path)) (errno-clause code))))))))
  ("client.sc" (call-on-socket) 2 guard
   ((fs-error? e))
   unrelated a
   "socket"
   (e ((fs-error? e) (close-noting-failure fd) (list (quote transport-error) (fs-error-errno e)))))
  ("client.sc" (close-noting-failure) 1 guard
   ((fs-error? e))
   unrelated a
   "socket close"
   (e ((fs-error? e) (trace-event! (quote close-failed) (fs-error-errno e) #f) #f)))
  ("client.sc" (close-child-end) 1 guard
   ((unreadable-entry? e))
   unrelated a
   "a pipe end to the local route's core.sc child, closed when done: fd-close raises unreadable-entry for a descriptor never written (the read end, or the write end when the first write failed); the failure is noted and the outcome kept, and the child is reaped after it; a pipe, not a store entry"
   (e ((unreadable-entry? e) (trace-event! (quote close-failed) (unreadable-entry-reason e) #f) #f)))
  ("client.sc" (call-child!) 1 guard
   ((fs-error? e))
   unrelated a
   "the local route's write of the frame into a core.sc child: a failed write ends the writing and its errno is kept; EPIPE (the child refused the frame before reading all of it) leaves the answer read next to decide, any other failure is classified by the bytes sent as the socket's is; a pipe, not a store entry"
   (e ((fs-error? e) (fs-error-errno e))))
  ("client.sc" (call-child!) 2 guard
   ((fs-error? e))
   unrelated a
   "the child's output could not be read: no whole answer came back, so lost-answer (the request may have run); the child is still waited for and reaped; a pipe, not a store entry"
   (e ((fs-error? e) (list (quote transport-error) (quote lost-answer)))))
  ("client.sc" (exchange-on) 1 guard
   ((and (fs-error? e) (= sent 0)) (socket-expired? e))
   unrelated a
   "socket write: a failure with nothing sent is not-sent; a send whose allowance ran out after part of the frame went is silent"
   (e ((and (fs-error? e) (= sent 0)) (list (quote not-sent) (append (list (quote error) (quote write-failed) (list (quote path) path)) (errno-clause (fs-error-errno e))))) ((socket-expired? e) (silent-outcome start))))
  ("client.sc" (read-socket-answer) 1 guard
   ((socket-expired? e))
   unrelated a
   "socket read: the window ran out with no byte, so the answer is silent"
   (e ((socket-expired? e) (quote expired))))
  ("client.sc" (after-answer) 1 guard
   (#t)
   unrelated a
   "the read after an answer, made only to tell the old refusal's exact bytes: any failure means it is not that refusal, and the answer stands"
   (e (#t (quote failed))))
  ("client.sc" (old-refusal-bytes?) 1 guard
   (#t)
   unrelated a
   "an answer's bytes that are not UTF-8 text are not the old refusal; the answer itself is not judged here"
   (e (#t #f)))
  ("client.sc" (old-refusal-bytes?) 2 guard
   (#t)
   unrelated a
   "an answer's text the reader refuses is not the old refusal; the answer itself is not judged here"
   (e (#t #f)))
  ("client.sc" (frame-version) 1 guard
   (#t)
   unrelated a
   "this client's own frame read for its version: bytes that are not such a frame have none (#f)"
   (e (#t #f)))
  ("client.sc" (start-one!) 1 guard
   ((classify-failure e (quote ())))
   refuse a
   "a filesystem failure of the client's own step (the log's length, the run directory, the spawn) is the table's answer over an EMPTY record, as serve-start-failed with (kind K); the client's own entries go only in client-written; anything else propagates"
   (e ((classify-failure e (quote ())) => (lambda (a) (own-start-failure a)))))
  ("client.sc" (connects?) 1 guard
   ((fs-error? e))
   unrelated a
   "socket connect"
   (e ((fs-error? e) #f)))
  ("client.sc" (socket-dir-refusal) 1 guard
   ((unreadable-entry? e))
   refuse a
   "socket-dir-refusal: a --socket whose directory cannot be searched answers (error unreadable (path ...) (reason ...)) before a daemon is started or anything created"
   (e ((unreadable-entry? e) (list (quote error) (quote unreadable) (list (quote path) (unreadable-entry-path e)) (list (quote reason) (unreadable-entry-reason e))))))
  ("client.sc" (socket-dir-refusal) 2 guard
   ((unreadable-entry? e))
   refuse a
   "socket-dir-refusal: the socket's directory there but not searchable through itself (<dir>/.) answers (error socket-dir-unreadable (dir ...) (reason ...) (errno ...)) before a daemon is started or anything created"
   (e ((unreadable-entry? e) (append (list (quote error) (quote socket-dir-unreadable) (list (quote dir) dir) (list (quote reason) (unreadable-entry-reason e))) (errno-clause (unreadable-entry-errno e))))))
  ("client.sc" (store-absent?) 1 guard
   ((unreadable-entry? e))
   conservative a
   "store-absent?: a meta.sexp that cannot be asked about is not observed absence. Before a start (client and theourgiad) the start goes on, and the daemon's store process asks store-here? again and states the unreadable entry itself; after a child exited with no report (exited-without-report) the answer is (kind exited), as before this check existed"
   (e ((unreadable-entry? e) #f)))
  ("stream-client.sc" (stream-on) 1 guard
   ((fs-error? e))
   unrelated a
   "stream socket connect, as call-on-socket's"
   (e ((fs-error? e) (let ((code (fs-error-errno e))) (if (no-daemon-errno? code) (list (quote no-daemon) code) (list (quote not-sent) (append (list (quote error) (quote connect-failed) (list (quote path) path)) (errno-clause code))))))))
  ("stream-client.sc" (stream-on) 2 guard
   ((fs-error? e))
   unrelated a
   "stream socket: a transport failure after the frame may have gone ends the stream as lost-stream"
   (e ((fs-error? e) (list (quote ended) (quote lost-stream)))))
  ("stream-client.sc" (stream-on) 3 guard
   ((and (fs-error? e) (= sent 0)) (socket-expired? e))
   unrelated a
   "stream socket write, as exchange-on's: a failure with nothing sent is not-sent; a send whose allowance ran out after part of the frame went is silent"
   (e ((and (fs-error? e) (= sent 0)) (list (quote not-sent) (append (list (quote error) (quote write-failed) (list (quote path) path)) (errno-clause (fs-error-errno e))))) ((socket-expired? e) (silent-since start))))
  ("stream-client.sc" (bound-receive!) 1 guard
   ((and (fs-error? e) (eqv? (fs-error-errno e) EINVAL)))
   unrelated a
   "stream socket receive bound: only EINVAL is passed over -- setsockopt on a socket whose peer has closed answers it on macOS (measured), and such a peer cannot leave a read blocked; any other failure raises and ends the stream lost-stream"
   (e ((and (fs-error? e) (eqv? (fs-error-errno e) EINVAL)) #f)))
  ("stream-client.sc" (stream-lines) 1 guard
   ((socket-expired? e) (fs-error? e))
   unrelated a
   "stream socket read before the acceptance, under the window: the window running out is silent; any other failed read ends the stream as lost-stream"
   (e ((socket-expired? e) (quote silent)) ((fs-error? e) (quote failed))))
  ("stream-client.sc" (stream-lines) 2 guard
   ((fs-error? e))
   unrelated a
   "stream socket read after the acceptance: a failed or timed-out read ends the stream as lost-stream"
   (e ((fs-error? e) (quote failed))))
  ("daemon.sc" (await-terminal issue!) 1 guard
   (#t)
   unrelated a
   "a keepalive's write that raises: the keepalives stop (keepalive-failed is traced) and the request runs on; a socket write, not a store entry"
   (e (#t #f)))
  ("ffi.sc" (progress!) 1 guard
   (#t)
   unrelated a
   "the progress sink is in-memory bookkeeping (a request's counter); a raise in it is traced as progress-failed and the unit of work it counts stands"
   (e (#t (trace-event! (quote progress-failed) #f #f))))
  ("code-project.sc" (answer) 1 guard
   ((and (list? e) (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "catches error lists only, never a condition"
   (e ((and (list? e) (pair? e) (eq? (car e) (quote error))) e)))
  ("code-project.sc" (capture-import) 1 guard
   ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (memq (cadr e) (quote (symbols-unchecked symbols-unscanned))))
    (and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "error lists only: a file's refusal by its symbols, raised by the cutter from what is already in memory; one that could check no cut (unchecked, unscanned) imports the file whole, listed as symbols-imported-whole, any other is listed as symbols-refused; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (memq (cadr e) (quote (symbols-unchecked symbols-unscanned))))
       (set! whole (cons (list rel e) whole)) input)
      ((and (pair? e) (eq? (car e) (quote error))) (set! refused (cons (list rel e) refused)) #f)))
  ("code-project.sc" (capture-import) 2 guard
   (#t)
   propagate c
   "K2: capture-import lets incomplete-reduction and unreadable-entry through"
   (e (#t (projection-failure (quote unavailable-cut)))))
  ("landing-files.sc" (volume-insensitivity) 1 guard
   (#t)
   refuse a
   "changed-files' volume probe: a spelling that cannot be asked or a probe directory that cannot be made is (error probe-failed (dir ...)), before anything is created or with nothing created"
   (e (#t (quote failed))))
  ("landing-files.sc" (volume-insensitivity) 2 guard
   (#t)
   refuse a
   "changed-files' volume probe: a lookup of the made probe under the other two spellings that raises is probe-failed, after the probe is removed (the third handler)"
   (e (#t #f)))
  ("tools/publish-landing.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "publish-landing's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/edit-export.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "edit-export's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/edit-sync.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "edit-sync's answer: a refusal raised as an error list is printed, with the blocks already written when there are any, and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/edit-sync.sc" (read-sidecar) 1 guard
   (#t)
   refuse a
   "edit-sync's sidecar: a SIDECAR.sexp that does not read as one datum is (error bad-sidecar (path ...) (reason unreadable)), before any write"
   (e (#t (refuse (quote bad-sidecar) (list (quote path) path) (quote (reason unreadable))))))
  ("tools/drafts-dump.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "drafts-dump's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/drafts-restore.sc" (read-manifest) 1 guard
   (#t)
   unrelated a
   "the dump's DRAFTS.sexp, a file the caller names, not a store entry: any failure to read it as one datum is the refusal manifest-unreadable"
   (e (#t #f)))
  ("tools/drafts-restore.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "drafts-restore's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/landing-commit.sc" (read-manifest) 1 guard
   (#t)
   unrelated a
   "the freeze's DRAFTS.sexp, a file the caller names, not a store entry: any failure to read it as one datum is the refusal manifest-unreadable"
   (e (#t #f)))
  ("tools/landing-commit.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "landing-commit's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/landing-freeze.sc" (tree-sidecar-check!) 1 guard
   (#t)
   unrelated a
   "the edit directory's sidecar, a file the caller names with --tree, not a store entry: any failure to read it as one datum is the refusal tree-foreign unreadable"
   (e (#t #f)))
  ("tools/landing-freeze.sc" (frozen-manifest) 1 guard
   (#t)
   unrelated a
   "the freeze's DRAFTS.sexp, a file the caller names, not a store entry: any failure to read it as one datum is the refusal manifest-unreadable"
   (e (#t #f)))
  ("tools/landing-freeze.sc" (frozen-bytes) 1 guard
   ((unreadable-entry? e))
   unrelated a
   "a frozen item's bytes file in the freeze directory the caller names, not a store entry: one that cannot be read is the refusal frozen-damaged naming the item"
   (e ((unreadable-entry? e) #f)))
  ("tools/landing-freeze.sc" (frozen-bytes) 2 guard
   (#t)
   unrelated a
   "a frozen item's version rebuilt from the fields its manifest records, no entry read: fields the rebuild raises on are damaged, the refusal frozen-damaged naming the item"
   (e (#t #f)))
  ("tools/landing-freeze.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "landing-freeze's answer: a refusal raised as an error list is printed and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("tools/import-git.sc" (main) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "import-git's answer: a refusal raised as an error list is printed, a store refusal mid-batch as (error partial ...), and the run exits 1; a condition is not caught"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("landing-files.sc" (volume-insensitivity) 3 guard
   (#t)
   refuse a
   "changed-files' volume probe: a probe directory that cannot be removed is probe-failed rather than a probe left behind unreported"
   (e (#t #f)))
  ("code-suggest.sc" (split-suggest) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "error lists"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("code-suggest.sc" (split-suggest) 2 guard
   (#t)
   unrelated a
   "split-suggest input"
   (e (#t #f)))
  ("daemon.sc" (device-inode) 1 guard
   ((and (unreadable-entry? e) (memq (unreadable-entry-errno e) (quote (ENOENT ENOTDIR)))))
   fact a
   "socket device/inode: only an absent entry (ENOENT, ENOTDIR) is no inode; any other unreadable-entry, and anything else, propagates to the caller's table (P2b)"
   (e ((and (unreadable-entry? e) (memq (unreadable-entry-errno e) (quote (ENOENT ENOTDIR)))) #f)))
  ("daemon.sc" (install-session-provider!) 1 guard
   (#t)
   conservative a
   "the query session provider is taken by eval from (theourgia query) at serve's start; a tree where that fails (the procedure absent) installs none, and every query and context request makes a fresh session, as before the provider existed"
   (e (#t #f)))
  ("daemon.sc" (main) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "main's startup (the socket directory, the lock file, the lock, the socket-path probe) answers a filesystem failure by the one table with main's record; the answer is decided here and reported ONCE outside the scope by report-and-exit!, exit 75 (P9 a-c; found in review); anything else propagates"
   (e ((classify-failure e (mutation-record)) => (lambda (answer) (list (quote refuse) answer)))))
  ("daemon.sc" (watch-loop) 1 guard
   (#t)
   conservative a
   "found in review: a combined startup report that cannot be written is traced, not reported again; the terminal startup-failed clause then writes the exiting line and leaves 75 itself (the startup-exit design)"
   (e (#t (trace-event! (quote startup-report-failed) #f #f))))
  ("client.sc" (folds-case?) 1 guard
   (#t)
   unrelated a
   "socket namespace: a directory whose case rule cannot be asked folds nothing, the stricter reading (unknown)"
   (e (#t (quote unknown))))
  ("daemon.sc" (marker-identity) 1 guard
   (#t)
   unrelated a
   "socket namespace: a marker whose text does not read as a datum names no endpoint, so the directory is not this daemon's; a marker that cannot be read at all raises from read-entry, outside this guard"
   (e (#t #f)))
  ("daemon.sc" (cleanup-step!) 1 guard
   (#t)
   conservative a
   "a controlled exit's two unlinks (the private socket, the public link) are attempted independently; a failure of either is logged (cleanup-failed <path> <errno>) and neither delays nor changes the exit"
   (e (#t (report-quietly (list (quote cleanup-failed) path (cond ((fs-error? e) (errno-name (fs-error-errno e))) ((unreadable-entry? e) (errno-name (unreadable-entry-errno e))) (else (quote unknown))))))))
  ("daemon.sc" (sweep-residue!) 1 guard
   ((or (fs-error? e) (unreadable-entry? e)))
   conservative a
   "socket namespace: a residue sweep that fails answers untouched when it had removed nothing, partial when it had; the caller decides from that answer alone"
   (e ((or (fs-error? e) (unreadable-entry? e)) (if removed (quote partial) (quote untouched)))))
  ("daemon.sc" (claim-namespace-and-reserve!) 1 guard
   (#t)
   conservative a
   "socket namespace, the raise path in one place: whatever raises in the reservation -- a probe, a listing, a step -- rolls the undo log back (roll-back!), releases the reservation lock and goes on to main's table; the release after a completed reservation is outside this guard (window h)"
   (e (#t (roll-back! undo identity) (lock-release! lock) (raise e))))
  ("daemon.sc" (roll-back!) 1 guard
   ((or (fs-error? e) (unreadable-entry? e)))
   conservative a
   "socket namespace, the rollback in one place: each undo step is best effort; a step that fails is not reported, the start's own refusal or failure is what it says, and an unmarked directory left behind never blocks a start"
   (e ((or (fs-error? e) (unreadable-entry? e)) #f)))
  ("daemon.sc" (sweep-siblings!) 1 guard
   ((or (fs-error? e) (unreadable-entry? e)))
   conservative a
   "socket namespace: a sibling that cannot even be asked about (unreadable) reads untouched: it is left, and when it is the directory the namespace link named, the link is put back and the start refused serve-path-occupied"
   (e ((or (fs-error? e) (unreadable-entry? e)) (quote untouched))))
  ("daemon.sc" (clear-stale-socket!) 1 guard
   (#t)
   unrelated a
   "socket"
   (e (#t #f)))
  ("daemon.sc" (probe-for-outside-change!) 1 guard
   (#t)
   fact c
   "refresh guard: a failed snapshot keeps the previous one and is traced probe-failed by name (R1a; a ruling)"
   (e (#t (trace-event! (quote probe-failed) (condition-text e) #f) was)))
  ("daemon.sc" (store-loop) 1 guard
   (#t)
   propagate c
   "the store process's startup scope hands every failure, with the scope's record, to the code after it, which sends (startup-failed <answer> <record>) to main and raises it again (P2-startup and its TWIN); main writes the report. c makes the daemon declare acceptance of an incomplete reduction"
   (e (#t (cons e (mutation-record)))))
  ("daemon.sc" (reload-or-say-why!) 1 guard
   (#t)
   fact c
   "refresh guard: a failed reload keeps the previous publication and is traced reload-failed with the table's answer or the condition's text (R1a; a ruling); the one body of (reload) and of the store process's refresh before a cut read; subscribers are sent (error store-unreadable (reason <the same>)) with no revision"
   (e (#t (let ((why (or (classify-failure e (quote ())) (condition-text e)))) (trace-event! (quote reload-failed) why #f) (stream-notice! (list (quote error) (quote store-unreadable) (list (quote reason) why)))))))
  ("daemon.sc" (stream-run write-failed!) 1 guard
   (#t)
   unrelated a
   "after a failed write: a connection whose state cannot be read is treated as not usable, so no terminal is attempted"
   (e (#t #f)))
  ("daemon.sc" (stream-run issue!) 1 guard
   (#t)
   unrelated a
   "connection write: a write that raises at once ends the stream as write-failed, with no terminal (the transport is not usable)"
   (e (#t (quote raised))))
  ("daemon.sc" (refresh-if-behind!) 1 guard
   (#t)
   conservative a
   "a snapshot that cannot be taken counts as behind: the store process folds before answering a cut read, and that fold names an unreadable writer in its notes or as reload-failed; a failure gone by the time the fold reads leaves no trace"
   (e (#t #f)))
  ("frame.sc" (answer-for) 1 guard
   ((and (pair? e) (eq? (quote error) (car e))) (unreadable-entry? e) #t)
   refuse c
   "K1: the unreadable-entry branch answers (error unreadable (path p) (reason r)), added when unreadable entries got their own answer; it is not (error internal ...)"
   (e ((and (pair? e) (eq? (quote error) (car e))) e) ((unreadable-entry? e) (list (quote error) (quote unreadable) (list (quote path) (unreadable-entry-path e)) (list (quote reason) (unreadable-entry-reason e)))) (#t (list (quote error) (quote internal) (list (quote reason) (condition-text e))))))
  ("daemon.sc" (listener-loop) 1 guard
   ((fs-error? e))
   refuse a
   "socket namespace: a symlink(2) that fails outright at the publish is kept as its condition, its errno the traced reason; the private socket is unlinked, main is sent publish-refused with the condition and writes the start report by the table, exit 75"
   (e ((fs-error? e) e)))
  ("daemon.sc" (listener-loop stop-and-account!) 1 guard
   (#t)
   unrelated a
   "listener stop: a handle the runtime has already retired raises from listener-open?; read as not open, the stop is accounted as listener-exhausted"
   (e (#t #f)))
  ("daemon.sc" (listener-loop stop-and-account!) 2 guard
   (#t)
   unrelated a
   "listener stop: closing a handle the runtime may already have retired; a failed close changes nothing the account reports"
   (e (#t (if #f #f))))
  ("daemon.sc" (listener-loop resume!) 1 guard
   (#t)
   unrelated a
   "listener resume: a bind that fails is reported to main as resume-failed (bind errno), and the listener dies"
   (e (#t (send main-pid (list (quote resume-failed) (list (quote bind) (errno-of e)))) #f)))
  ("daemon.sc" (listener-loop resume!) 2 guard
   (#t)
   unrelated a
   "listener resume: a symlink(2) that fails at the republish answers its errno; anything but created unlinks what this resume bound and is reported as resume-failed (link errno)"
   (e (#t (errno-of e))))
  ("daemon.sc" (listener-loop resume!) 3 guard
   (#t)
   unrelated a
   "listener resume: closing the rebound handle after a failed publish; a failed close changes nothing the resume-failed report says"
   (e (#t (if #f #f))))
  ("daemon.sc" (listener-loop) 2 guard
   (#t)
   unrelated a
   "listener leave: an unlink of our public link that fails answers (failed errno); the attempt is cancelled (idle-cancelled unlink-failed) and the listener keeps listening"
   (e (#t (list (quote failed) (errno-of e)))))
  ("daemon.sc" (ctx-drain!) 1 guard
   (#t)
   unrelated a
   "drain"
   (e (#t (if #f #f))))
  ("frame.sc" (request-shape-error) 1 guard
   (#t)
   unrelated a
   "request shape"
   (e (#t #f)))
  ("frame.sc" (parse-frame) 1 guard
   (#t)
   unrelated a
   "frame parse"
   (e (#t (quote not-a-datum))))
  ("name-use.sc" (block-name-use) 1 guard
   (#t)
   unrelated a
   "a stored block the name-use walk cannot read (a malformed fields list, a definition datum-names raises on): the body reads a row already in the reduction, never a file, and answers (name-use none (reason unreadable-code)), which uses counts under skipped"
   (e (#t (none (quote unreadable-code)))))
  ("premises.sc" (spelling) 1 guard
   (#t)
   unrelated a
   "a premise form the codec cannot print is named <unprintable> in its refusal; the form is the request's own datum, never a file"
   (e (#t "<unprintable>")))
  ("premises.sc" (read-set) 1 guard
   (#t)
   unrelated a
   "a --premises value that does not read as a datum is refused premise-not-understood; the text is the request's argument, never a file"
   (e (#t (not-understood text))))
  ("premises.sc" (current-version) 1 guard
   (#t)
   unrelated a
   "a premised block that cannot be hashed is current (unavailable (reason ...)) in the refusal; the state is already in memory, never a file"
   (e (#t (list (quote unavailable) (list (quote reason) (if (message-condition? e) (condition-message e) "hash"))))))
  ("query.sc" (build) 1 guard
   (#t)
   unrelated a
   "the query language's version fact: a block that cannot be hashed has no version row; the state is already in memory, never a file"
   (e (#t #f)))
  ("query.sc" (fact-tuples) 1 guard
   (#t)
   unrelated a
   "the version fact asked for one bound block: one that cannot be hashed answers no row; the state is already in memory, never a file"
   (e (#t #f)))
  ("query.sc" (render-row) 1 guard
   (#t)
   unrelated a
   "a row whose value the codec cannot render: refused as unrenderable, naming the relation, never dropped; values already in memory"
   (e (#t (let ((bad (let loop ((i 1) (vs vars)) (cond ((null? vs) #f) ((guard (e2 (#t #t)) (sexpr->string-extended (storable-encode (row-prefix row i))) #f) (car vs)) (else (loop (+ i 1) (cdr vs))))))) (refuse (quote error) (quote unrenderable) (list (quote relation) (if bad (relation-binding bad goals) (car (car goals)))) (quote (reason nesting)))))))
  ("query.sc" (render-row) 2 guard
   (#t)
   unrelated a
   "which value of an unrenderable row the codec refuses: a probe over values already in memory"
   (e2 (#t #t)))
  ("query.sc" (session-answer) 1 guard
   ((refusal? e))
   unrelated a
   "a query's refusal, raised as a record from wherever it is found, becomes the answer; nothing else is caught"
   (e ((refusal? e) (refusal-answer e))))
  ("query.sc" (session-advance) 1 guard
   ((refusal? e))
   unrelated a
   "a session advanced: any refusal while the new session is built (the budget, a key's own) is the answer, and no new session exists; nothing else is caught"
   (e ((refusal? e) (refusal-answer e))))
  ("query.sc" (advance-session on-aux) 1 guard
   ((refusal? e))
   unrelated a
   "the auxiliary session at the old state refused: its work is charged to the new session first, so the refusal that goes on counts the advance's whole spend; it is raised again unchanged"
   (e ((refusal? e) (charge-aux!) (raise e))))
  ("query.sc" (query-verb) 1 guard
   (#t)
   unrelated a
   "a goal argument that does not read as a datum answers not-a-goal; the text is the request's argument, never a file"
   (e (#t (quote unreadable))))
  ("context.sc" (version-of) 1 guard
   (#t)
   unrelated a
   "a block that cannot be hashed has no version; a hard one refuses the answer by name; the state is already in memory, never a file"
   (e (#t #f)))
  ("context.sc" (context-verb) 1 guard
   ((refusal? e))
   unrelated a
   "a refusal of one of the five queries, raised as a record from where it is found, becomes the answer; nothing else is caught"
   (e ((refusal? e) (refusal-answer e))))
  ("name-use.sc" (live-kind) 1 guard
   (#t)
   unrelated a
   "a block's kind for the library column of uses: a row already in the reduction, never a file; a kind that cannot be read is no library"
   (e (#t #f)))
  ("datum-code.sc" (discarded-datum) 1 guard
   ((lexical-violation? e))
   unrelated a
   "discard window: a truncated read means grow the window"
   (e ((lexical-violation? e) #f)))
  ("datum-code.sc" (datum-source-read) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))) #t)
   unrelated a
   "reader"
   (e ((and (pair? e) (eq? (car e) (quote error))) (raise e)) (#t (raise (quote (error bad-source (reason reader-rejected)))))))
  ("datum-metadata.sc" (datum-doc-marker?) 1 guard
   (#t)
   unrelated a
   "datum marker"
   (e (#t #f)))
  ("datum-project.sc" (parse-file) 1 guard
   ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (eq? (cadr e) (quote bad-source))))
   unrelated a
   "a bad-source refusal from the lexer is re-raised with (path <rel>) appended so the answer names the file; not about an unreadable entry"
   (e ((and (pair? e) (eq? (car e) (quote error)) (pair? (cdr e)) (eq? (cadr e) (quote bad-source))) (raise (append e (list (list (quote path) rel)))))))
  ("datum-project.sc" (answer) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "error lists"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("datum-project.sc" (control) 1 guard
   ((and (pair? e) (equal? (assq (quote reason) (filter pair? e)) (quote (reason invalid-marker)))))
   unrelated a
   "error lists"
   (e ((and (pair? e) (equal? (assq (quote reason) (filter pair? e)) (quote (reason invalid-marker)))) #f)))
  ("eval-supervise.sc" (first-datum) 1 guard
   (#t)
   unrelated a
   "eval"
   (e (#t #f)))
  ("eval-supervise.sc" (protocol-datums) 1 guard
   (#t)
   unrelated a
   "eval: a protocol line the worker wrote that no reader accepts ends the list of what it said (review r4, A1-1; it was finish's single read)"
   (e (#t (eof-object))))
  ("eval-supervise.sc" (absorb-frames) 1 guard
   (#t)
   unrelated a
   "eval"
   (e (#t #f)))
  ("eval-worker.sc" (answer) 1 guard
   ((and refused (classify-failure refused (mutation-record))) (worker-refusal? e) (classify-failure e (mutation-record)) (condition? e) #t)
   refuse a
   "eval: a load refused in this worker names the answer by its own condition, whatever a catch-all made of it; the worker's own refusals are a private record answered as they are; a filesystem failure -- an entry the worker's load could not read, writers/ itself included, or a durable-error -- answers by the one table with the worker's record; a condition is eval-exception with the fixed message, and any other raised value is carried as data by raised-answer"
   (e ((and refused (classify-failure refused (mutation-record))) => (lambda (a) a)) ((worker-refusal? e) (worker-refusal-answer e)) ((classify-failure e (mutation-record)) => (lambda (a) a)) ((condition? e) (quote (error eval-exception (kind raised) (message "Evaluation raised an exception")))) (#t (raised-answer e))))
  ("eval-worker.sc" (worker-step) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))) (or (worker-refusal? e) (unreadable-entry? e) (fs-error? e) (condition? e)) #t)
   propagate a
   "eval: what the worker's own steps raise (the reader of the source and the cut, the store's load, the library lookup) answers this way: a list headed error is the refusal it names; a worker-refusal, an unreadable-entry, a durable-error or a condition is re-raised to answer's clauses; anything else (log-error, a record) is the fixed-message answer, never a value the source raised (found in review, S)"
   (e ((and (pair? e) (eq? (car e) (quote error))) (refuse! e)) ((or (worker-refusal? e) (unreadable-entry? e) (fs-error? e) (condition? e)) (raise e)) (#t (refuse! (quote (error eval-exception (kind raised) (message "Evaluation raised an exception")))))))
  ("derived.sc" (supply-lines) 1 guard
   (#t)
   unrelated a
   "a line of the supply file the caller named that does not read as one datum; the file was already read, and the line is refused supply-malformed unreadable"
   (e (#t unread)))
  ("derived.sc" (read-table) 1 guard
   (#t)
   unrelated a
   "reads a derived table under <store>/derived/, not a writer file: an unreadable, malformed or tampered table is absent to its consumers as a whole (R2), and a supply rebuilds it"
   (e (#t #f)))
  ("derived.sc" (supply-derived) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "catches error lists only, never a condition"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("derived.sc" (clear-derived) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "catches error lists only, never a condition"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("evidence-index.sc" (load-checkpoint) 1 guard
   (#t)
   unrelated c
   "load-checkpoint reads the store-level index checkpoint, not a writer file"
   (e (#t #f)))
  ("evidence-index.sc" (verified-record) 1 guard
   (#t)
   propagate c
   "verified-record reads a writer segment; unreadable-entry propagates so the index answers unknown (R2f); a failed read of a readable file keeps #f"
   (failure (#t #f)))
  ("ffi.sc" (file-create-exclusive!) 1 guard
   ((i/o-file-already-exists-error? e) (fs-error? e) (unreadable-entry? e) #t)
   propagate a
   "re-raises; an existing name is #f; any other failure of the create is durable-error with the errno mapped from Chez's condition"
   (e ((i/o-file-already-exists-error? e) #f) ((fs-error? e) (raise e)) ((unreadable-entry? e) (raise e)) (#t (raise (fs-err (quote create) path (condition-errno e))))))
  ("ffi.sc" (close-unwritten-port!) 1 guard
   ((unreadable-entry? e) #t)
   propagate a
   "the close of a port Chez opened to create a file and never wrote: its failure is raised again as unreadable-entry naming the path (found in review, D6)"
   (e ((unreadable-entry? e) (raise e)) (#t (chez-unreadable! path e))))
  ("ffi.sc" (file-append-unrecorded!) 1 guard
   (#t)
   propagate a
   "the unrecorded append's write: a write that raises closes the port quietly and raises the write's own condition again"
   (e (#t (guard (quiet (#t (void))) (close-port port)) (raise e))))
  ("ffi.sc" (file-append-unrecorded!) 2 guard
   (#t)
   unrelated a
   "cleanup on an escape only: the close of the port whose write raised is quiet, so the condition already leaving is the write's"
   (quiet (#t (void))))
  ("ffi.sc" (call-with-lock) 1 guard
   (#t)
   unrelated a
   "cleanup on an escape only: the lock's release is quiet so the condition already leaving is the one reported; on a normal exit the release is checked and raises (header obligation a; found in review, D7)"
   (e (#t (void))))
  ("ffi.sc" (rss-linux) 1 guard
   (#t)
   unrelated a
   "/proc"
   (e (#t #f)))
  ("timing.sc" (timing-line!) 1 guard
   (#t)
   unrelated a
   "the timing seam's printer (THEOURGIA_TIMING, test-only): a failure to print is swallowed, as the trace's is, so timing cannot turn a write that worked into one that raised; stderr, not a store entry"
   (e (#t #f)))
  ("timing.sc" (timing-line!) 2 guard
   (#t)
   unrelated a
   "the same printer's write region: the line and its flush are written with interrupts disabled, and the catch-all inside the region keeps a failure local so the region ends by returning; stderr, not a store entry"
   (e (#t #f)))
  ("ffi.sc" (trace-sink-installed) 1 guard
   (#t)
   unrelated a
   "the trace line sink's write region: one put-string and its flush with interrupts disabled; the catch-all inside the region keeps a failure local so the region ends by returning, and a trace failure is swallowed anyway, as trace-event!'s is; stderr, not a store entry"
   (e (#t (if #f #f))))
  ("ffi.sc" (hold-point!) 1 guard
   (#t)
   propagate a
   "the hold notice's write region (injection only): the catch-all inside the region returns the condition so the region ends by returning, and it is raised again after the region; stderr, not a store entry"
   (e (#t e)))
  ("ffi.sc" (redirect-stdio!) 1 guard
   (#t)
   propagate a
   "re-raises after cleanup"
   (e (#t (when null-fd (fd-close null-fd)) (when log-fd (fd-close log-fd)) (raise e))))
  ("ffi.sc" (process-environment) 1 guard
   ((fs-error? e) #t)
   propagate a
   "a failure to read the environment, Chez's own included (the process not started, its output not read), is raised as one fs-error (op environment, EIO) that every caller classifies; an fs-error is raised again as it is"
   (e ((fs-error? e) (raise e)) (#t (raise (fs-err (quote environment) "/usr/bin/env" environment-EIO)))))
  ("ffi.sc" (read-process-environment) 1 guard
   (#t)
   unrelated a
   "the env child's input pipe, closed quietly in the unwind: a process pipe, not a store entry; the wait that follows and the output decide"
   (e (#t #f)))
  ("ffi.sc" (read-process-environment) 2 guard
   (#t)
   unrelated a
   "the env child's output pipe, closed quietly in the unwind: a process pipe, not a store entry; the wait that follows and the output decide"
   (e (#t #f)))
  ("ffi.sc" (read-process-environment) 3 guard
   (#t)
   unrelated a
   "the env child's error pipe, closed quietly in the unwind: a process pipe, not a store entry; the wait that follows and the output decide"
   (e (#t #f)))
  ("ffi.sc" (spawn-captured!) 1 guard
   ((fs-error? e))
   propagate a
   "process-environment's failure to read the environment (fs-error, op environment) is answered as the spawn that did not start, (values #f errno), which every caller already handles; nothing else is caught"
   (e ((fs-error? e) e)))
  ("ffi.sc" (spawn-piped!) 1 guard
   ((fs-error? e))
   propagate a
   "process-environment's failure to read the environment (fs-error, op environment) is answered as the spawn that did not start, (values #f errno), as spawn-captured! answers it; nothing else is caught"
   (e ((fs-error? e) e)))
  ("ffi.sc" (spawn-on-pipes!) 1 guard
   (#t)
   propagate a
   "a close-on-exec flag that could not be set: every pipe end made here is closed and the condition re-raised as fd-close-on-exec! raised it"
   (e (#t (close-all!) (raise e))))
  ("ffi.sc" (spawn-on-pipes!) 2 guard
   (#t)
   propagate a
   "a raise inside the spawn (its allocations are freed by its own unwind): every pipe end made here is closed and the condition re-raised, until the ends are handed over"
   (e (#t (close-all!) (raise e))))
  ("ffi.sc" (unix-socket-connect) 1 guard
   (#t)
   propagate a
   "re-raises after close"
   (e (#t (c-close fd) (raise e))))
  ("ffi.sc" (fault-announced) 1 guard
   (#t)
   unrelated a
   "fault announcement"
   (e (#t (void))))
  ("ffi.sc" (barrier!) 1 guard
   (#t)
   unrelated a
   "barrier injection"
   (e (#t (void))))
  ("ffi.sc" (file-ensure-body!) 1 guard
   ((fs-error? e) (unreadable-entry? e) #t)
   propagate a
   "re-raises; unreadable-entry passes unchanged; the create's own failure is durable-error with the errno mapped from Chez's condition"
   (e ((fs-error? e) (raise e)) ((unreadable-entry? e) (raise e)) (#t (raise (fs-err (quote create) path (and (condition? e) (condition-errno e)))))))
  ("ffi.sc" (path-version) 1 guard
   ((unreadable-entry? e) #t)
   propagate a
   "path-version's times: Chez's condition is raised again as unreadable-entry naming the path, errno mapped (the two-condition rule)"
   (e ((unreadable-entry? e) (raise e)) (#t (let ((code (and (condition? e) (condition-errno e)))) (raise (make-unreadable-entry path (if code (c-strerror code) "the entry's times cannot be read") (and code (errno-reason code))))))))
  ("ffi.sc" (real-path) 1 guard
   (#t)
   unrelated a
   "real-path callers: client.sc store resolution and project.sc file-key (export dir); none under writers/<w>/"
   (e (#t #f)))
  ("ffi.sc" (file-is-socket?) 1 guard
   (#t)
   unrelated a
   "socket type"
   (e (#t #f)))
  ("ffi.sc" (lock-acquire!) 1 guard
   (#t)
   propagate a
   "re-raises"
   (e (#t (close-quietly fd) (raise e))))
  ("ffi.sc" (lock-try-acquire!) 1 guard
   (#t)
   propagate a
   "re-raises"
   (e (#t (close-quietly fd) (raise e))))
  ("log.sc" (present-or-unreadable-skip?) 1 guard
   ((unreadable-entry? e))
   conservative a
   "R2g, by ruling: three sites, one rule -- log.sc's local-writer-name and barrier-artefacts and working.sc's writer-for read an owner.sexp or retired.sexp that cannot be stat'ed as absent, as the native presence test they replace did; the only places an unreadable entry still reads as absent"
   (e ((unreadable-entry? e) #f)))
  ("log.sc" (atomic-replace!) 1 guard
   (#t)
   propagate b
   "atomic-replace!, the one body of atomic-write! and atomic-write-scratch!, re-raises after cleanup"
   (e (#t (when (unbox open?) (set-box! open? #f) (guard (e2 (#t (void))) (fd-close fd))) (guard (e2 (#t (void))) (unlink! tmp)) (raise e))))
  ("log.sc" (atomic-replace!) 2 guard
   (#t)
   unrelated a
   "cleanup inside a re-raising handler"
   (e2 (#t (void))))
  ("log.sc" (atomic-replace!) 3 guard
   (#t)
   unrelated a
   "cleanup inside a re-raising handler"
   (e2 (#t (void))))
  ("log.sc" (atomic-replace!) 4 guard
   (#t)
   unrelated a
   "cleanup"
   (e (#t (void))))
  ("log.sc" (path-snapshot) 1 guard
   ((unreadable-entry? e))
   fact a
   "path-snapshot: an unreadable path is the marker (unreadable path reason) (R2c)"
   (e ((unreadable-entry? e) (unreadable-marker e))))
  ("log.sc" (path-snapshot) 2 guard
   ((fs-error? e2))
   unrelated a
   "an fs-error from path-version after entry-type answered a type: the path went between the two stats, and the answer is #f; unreadable-entry is not an fs-error and reaches the marker clause"
   (e2 ((fs-error? e2) #f)))
  ("log.sc" (directory-snapshot) 1 guard
   ((unreadable-entry? e))
   fact a
   "directory-snapshot: the marker (unreadable path reason) (R2c)"
   (e ((unreadable-entry? e) (unreadable-marker e))))
  ("log.sc" (store-state-snapshot) 1 guard
   ((unreadable-entry? e))
   fact a
   "store-state-snapshot: a writer that cannot be read is the marker, whole (R2c)"
   (e ((unreadable-entry? e) (unreadable-marker e))))
  ("log.sc" (read-manifest) 1 guard
   (#t)
   unrelated a
   "read-manifest: guards the utf8 decode of bytes already read; the read (read-entry) is outside and raises"
   (e (#t (list (quote unreadable) (unreadable-reason e)))))
  ("log.sc" (read-manifest) 2 guard
   (#t)
   unrelated a
   "read-manifest: guards the parse of bytes already read; bad raises the manifest integrity error"
   (e (#t (quote bad))))
  ("log.sc" (snapshot-read) 1 guard
   (#t)
   unrelated a
   "snapshot parse"
   (e (#t (quote bad))))
  ("log.sc" (snapshot-read) 2 guard
   (#t)
   unrelated a
   "snapshot parse"
   (e (#t (quote bad))))
  ("log.sc" (quarantine-of) 1 guard
   (#t)
   unrelated a
   "quarantine-of: guards the parse of bytes already read; the read (read-entry) is outside and raises to discovery (R2)"
   (e (#t #f)))
  ("log.sc" (retired-of) 1 guard
   (#t)
   unrelated a
   "retired-of: guards the parse of bytes already read and answers malformed; the read is outside and raises to discovery (R2)"
   (e (#t (quote malformed))))
  ("log.sc" (discover-prefix) 1 guard
   ((unreadable-entry? e))
   fact a
   "discovery: origin unreadable and one metadata-unreadable note naming the path, the reason and the errno (R2)"
   (e ((unreadable-entry? e) (unreadable-discovery writer (unreadable-entry-path e) (unreadable-entry-reason e) (unreadable-entry-errno e)))))
  ("log.sc" (read-manifest-safely) 1 guard
   ((unreadable-entry? e) #t)
   propagate a
   "read-manifest-safely: unreadable-entry propagates to discovery, which states it (R2); a parse failure stays malformed"
   (e ((unreadable-entry? e) (raise e)) (#t (quote malformed))))
  ("log.sc" (manifest-version) 1 guard
   ((unreadable-entry? e))
   fact a
   "manifest-version: the value (unreadable path reason errno) (R2c)"
   (e ((unreadable-entry? e) (list (quote unreadable) p (unreadable-entry-reason e) (unreadable-entry-errno e)))))
  ("log.sc" (read-segment) 1 guard
   ((unreadable-entry? e))
   fact a
   "read-segment: a segment read through read-entry that fails is the marker (unreadable path reason errno), which validation turns into a segment-unreadable note naming the segment (K11)"
   (e ((unreadable-entry? e) (list (quote unreadable) path (unreadable-entry-reason e) (unreadable-entry-errno e)))))
  ("log.sc" (physical-of) 1 guard
   ((unreadable-entry? e))
   fact a
   "physical-of: a current segment that is there and will not open leaves the writer no-append-target, the answer a mirror gets; the segment-unreadable note names it and the session gate refuses the writer (K12)"
   (e ((unreadable-entry? e) (quote no-append-target))))
  ("log.sc" (open-load) 1 guard
   (#t)
   propagate c
   "open-load's ONE exit handler (found in design review): tells the listener a refusal, releases the lock open-load owns quietly, re-raises the original condition"
   (e (#t (open-load-refused! store e owned) (raise e))))
  ("log.sc" (open-load-refused!) 1 guard
   (#t)
   unrelated a
   "cleanup: a load refused after it was made lets go of its memory quietly (its trace line), so the let-go can replace neither the escaping condition nor the notification"
   (x (#t (if #f #f))))
  ("log.sc" (open-load-refused!) 2 guard
   (#t)
   unrelated a
   "cleanup: the owned lock's release is quiet, so it can replace neither the escaping condition nor the notification (found in design review)"
   (x (#t (if #f #f))))
  ("log.sc" (open-load-body) 1 guard
   ((unreadable-entry? e) #t)
   propagate a
   "open-load parses the store meta.sexp: an unreadable meta.sexp is raised to the answering point's table (PRE-1/P5), through open-load's exit handler, which tells the listener; a parse failure is #f as before"
   (e ((unreadable-entry? e) (raise e)) (#t #f)))
  ("log.sc" (store-key) 1 guard
   (#t)
   unrelated a
   "store key"
   (e (#t store)))
  ("log.sc" (log-begin-with-memory) 1 guard
   (#t)
   propagate b
   "re-raises"
   (e (#t (raise e))))
  ("log.sc" (log-begin-with-memory) 2 guard
   (#t)
   unrelated a
   "cleanup"
   (e (#t (if #f #f))))
  ("log.sc" (path-file-version) 1 guard
   ((unreadable-entry? e))
   fact a
   "path-file-version (file-version's read, for any path): the value (unreadable path reason errno) (R2c)"
   (e ((unreadable-entry? e) (list (quote unreadable) p (unreadable-entry-reason e) (unreadable-entry-errno e)))))
  ("log.sc" (ownership-read) 1 guard
   ((unreadable-entry? e))
   fact a
   "the ownership table's read of one file: a read that fails is the value (unreadable path reason condition), which makes that entry's field unknown (an unknown owner is neither preferred nor passed over) or the table's instance unavailable; a retirement that could not be read keeps its condition, which the head's selection raises as retired-of does; delivery's own unguarded reads of the same files refuse as they did"
   (e ((unreadable-entry? e) (list (quote unreadable) (unreadable-entry-path e) (unreadable-entry-reason e) e))))
  ("log.sc" (ownership-datum) 1 guard
   (#t)
   unrelated a
   "the ownership table's parse of bytes already read: bytes that do not parse are #f, a legacy owner or a malformed instance; the read itself is ownership-read's"
   (e (#t #f)))
  ("log.sc" (ownership-table) 1 guard
   ((unreadable-entry? e))
   conservative a
   "the ownership table's listing of writers: a listing that fails is an empty table that keeps the condition, and a selector asking it for a head raises that condition, as the listing it replaces did; the load that built it lists the same directory unguarded and refuses as it did"
   (e ((unreadable-entry? e) e)))
  ("log.sc" (read-instance) 1 guard
   (#t)
   unrelated a
   "store instance.sexp"
   (e (#t (quote malformed))))
  ("log.sc" (owner-nonce-or-refusal) 1 guard
   ((unreadable-entry? e))
   refuse b
   "verify-instance's owner read: an owner.sexp that cannot be read is an owner-unreadable record, which verify-instance answers as (refused owner-unreadable (path p) (reason r)) (R2i, U8d)"
   (e ((unreadable-entry? e) (make-owner-unreadable (unreadable-entry-path e) (unreadable-entry-reason e)))))
  ("log.sc" (inventory-read-failure) 1 guard
   ((unreadable-entry? e) #t)
   propagate b
   "adopt's inventory asks each discovery only for read failures: unreadable-entry propagates to the refusal; any other condition from a readable file is left to adopt's own path, as on the base (found in review)"
   (e ((unreadable-entry? e) (raise e)) (#t #f)))
  ("log.sc" (adopt-preflight) 1 guard
   ((unreadable-entry? e))
   refuse b
   "adopt's whole-store inventory: a read that fails refuses by name (registry-unreadable or metadata-unreadable) before any write (R2h, K13; found in review)"
   (e ((unreadable-entry? e) (unreadable-refusal (if (equal? (unreadable-entry-path e) (registry-path)) (quote registry-unreadable) (quote metadata-unreadable)) e))))
  ("log.sc" (unreadable-metadata) 1 guard
   ((unreadable-entry? e))
   refuse b
   "the append gate lists the writer's directory first, and names it when it cannot be listed (R4, U2b)"
   (e ((unreadable-entry? e) (list (unreadable-entry-path e) (unreadable-entry-reason e)))))
  ("log.sc" (metadata-flush!) 1 guard
   ((unreadable-entry? e))
   fact b
   "the metadata barrier skips a writer whose directory cannot be listed, traced as barrier-skipped-unreadable, as the delivery barrier does (K9; U2c mode 100)"
   (e ((unreadable-entry? e) #f)))
  ("rpc.sc" (verb-table) 1 guard
   ((unreadable-entry? e))
   refuse b
   "publish's candidate: absent is no-candidate, any other failure is candidate-unreadable with the path and reason (U9)"
   (e ((unreadable-entry? e) (list (quote unreadable) (unreadable-entry-path e) (unreadable-entry-reason e)))))
  ("log.sc" (machine-id) 1 guard
   (#t)
   unrelated a
   "machine home"
   (e (#t "unknown")))
  ("log.sc" (machine-id) 2 guard
   (#t)
   unrelated a
   "machine home"
   (e (#t "unknown")))
  ("log.sc" (store-id-of) 1 guard
   (#t)
   unrelated a
   "store id"
   (e (#t #f)))
  ("log.sc" (registry-as-read) 1 guard
   (#t)
   unrelated b
   "registry-as-read parses the machine registry (machine home); read-registry upgrades what it reads"
   (e (#t (quote malformed))))
  ("log.sc" (with-machine-lock) 1 guard
   (#t)
   unrelated a
   "machine lock"
   (e (#t (if #f #f))))
  ("log.sc" (store-lock-collision?) 1 guard
   (#t)
   unrelated a
   "lock probe"
   (e (#t #f)))
  ("log.sc" (store-lock-collision?) 2 guard
   (#t)
   unrelated a
   "lock probe"
   (e (#t #f)))
  ("log.sc" (dir-identity) 1 guard
   (#t)
   unrelated a
   "dir identity"
   (e (#t #f)))
  ("log.sc" (stage-candidate!) 1 guard
   (#t)
   propagate b
   "stage-candidate! re-raises after cleanup (two handlers on this line)"
   (e (#t (guard (e2 (#t (void))) (fd-close fd)) (guard (e2 (#t (void))) (unlink! tmp)) (raise e))))
  ("log.sc" (stage-candidate!) 2 guard
   (#t)
   unrelated b
   "stage-candidate!: the inner cleanup guard, (void), on the same line as the outer handler"
   (e2 (#t (void))))
  ("log.sc" (stage-candidate!) 3 guard
   (#t)
   unrelated a
   "cleanup"
   (e2 (#t (void))))
  ("log.sc" (stage-candidate!) 4 guard
   (#t)
   unrelated a
   "cleanup"
   (e (#t (void))))
  ("log.sc" (overwrite-segment!) 1 guard
   (#t)
   unrelated a
   "cleanup"
   (e (#t (void))))
  ("log.sc" (quarantine!) 1 guard
   (#t)
   refuse b
   "quarantine!: an existing marker that will not read refuses before any write (an assertion today; becomes the typed refusal)"
   (e (#t (quote unreadable))))
  ("log.sc" (kept-content-ok?) 1 guard
   ((unreadable-entry? e))
   refuse b
   "kept-content-ok?: a retained candidate that cannot be read is answered as (unreadable path reason), and keep-incoming! refuses kept-unreadable with no rename over it (U9)"
   (e ((unreadable-entry? e) (list (quote unreadable) (unreadable-entry-path e) (unreadable-entry-reason e)))))
  ("log.sc" (keep-incoming!) 1 guard
   ((unreadable-entry? e))
   refuse b
   "keep-incoming! asks the .ok marker's presence (entry-type) before any staging -- existence, as the base; only a stat that fails refuses kept-unreadable, with nothing written (found in review)"
   (e ((unreadable-entry? e) (list (quote unreadable) (unreadable-entry-path e) (unreadable-entry-reason e)))))
  ("log.sc" (keep-incoming!) 2 guard
   (#t)
   unrelated a
   "cleanup"
   (e (#t (void))))
  ("log.sc" (uncertain-derived/provided) 1 guard
   (#t)
   fact a
   "uncertain-derived: (w 0 #f) for unreadable (R2b)"
   (e (#t #f)))
  ("log.sc" (uncertain-cache-reading) 1 guard
   ((unreadable-entry? e))
   fact a
   "uncertain-cache-reading (uncertain-cached's one reading): the symbol unreadable with the condition beside it; the path and the reason go to the trace as uncertain-cache-unreadable (R2b); uncertain-cached answers the symbol, uncertain-cache-failure the condition, which request-verdict answers by the table"
   (e ((unreadable-entry? e) (trace-event! (quote uncertain-cache-unreadable) (cons (unreadable-entry-path e) (unreadable-entry-reason e)) #f) (cons (quote unreadable) e))))
  ("log.sc" (uncertain-cache-reading) 2 guard
   (#t)
   unrelated a
   "uncertain-cache-reading: guards the parse of bytes already read, and answers unreadable, not absence; no condition, since nothing names an entry"
   (e (#t (quote unreadable))))
  ("log.sc" (log-publish!) 1 guard
   (#t)
   propagate b
   "log-publish! re-raises after unlock"
   (e (#t ((current-lock-release) lock) (release-store! store) (raise e))))
  ("log.sc" (manifest-unreadable) 1 guard
   ((unreadable-entry? e) (log-error? e) #t)
   refuse b
   "manifest-unreadable (publish): the unreadable-entry clause names the path and the reason (added when unreadable entries got their own answer)"
   (e ((unreadable-entry? e) (list (list (quote path) (unreadable-entry-path e)) (list (quote reason) (unreadable-entry-reason e)))) ((log-error? e) (let ((detail (log-error-detail e))) (list (list (quote path) (cdr (assq (quote path) detail))) (list (quote reason) (let ((r (assq (quote reason) detail))) (if r (cdr r) "unreadable")))))) (#t (list (list (quote path) (manifest-path store writer)) (list (quote reason) "unreadable")))))
  ("log.sc" (active-current-segment?) 1 guard
   (#t)
   refuse b
   "active-current-segment? (R2d)"
   (e (#t #f)))
  ("log.sc" (retired-put-clause!) 1 guard
   (#t)
   propagate b
   "retired-put-clause!: an unreadable record propagates instead of becoming the no-record assertion"
   (e (#t #f)))
  ("log.sc" (retired-uncertain-strict) 1 guard
   ((unreadable-entry? e))
   fact a
   "retired-uncertain-strict: unreadable, for a caller about to write the record (R2b)"
   (e ((unreadable-entry? e) (quote unreadable))))
  ("log.sc" (retired-uncertain-strict) 2 guard
   (#t)
   unrelated a
   "retired-uncertain-strict: guards the parse of bytes already read, and answers unreadable"
   (e (#t (quote unreadable))))
  ("log.sc" (retired-uncertain) 1 guard
   (#t)
   unrelated a
   "retired-uncertain: guards the parse of bytes already read; the read is outside, so unreadable-entry goes up (R2b)"
   (e (#t #f)))
  ("log.sc" (writer-owner-nonce) 1 guard
   (#t)
   refuse b
   "writer-owner-nonce owner-unreadable (R1a)"
   (e (#t #f)))
  ("log.sc" (writer-owner-tx) 1 guard
   (#t)
   refuse b
   "writer-owner-tx (R1a)"
   (e (#t #f)))
  ("log.sc" (retired-successor) 1 guard
   (#t)
   refuse b
   "retired-successor (R1a)"
   (e (#t #f)))
  ("log.sc" (registry-ahead-of-log) 1 guard
   (#t)
   propagate b
   "registry-ahead-of-log: discovery states unreadable and end-seq raises (R2d), so adopt refuses; the catch-all is narrowed"
   (e (#t #f)))
  ("log.sc" (writer-damaged?) 1 guard
   (#t)
   propagate b
   "writer-damaged?: as above; an unreadable discovery is not read as undamaged"
   (e (#t #f)))
  ("log.sc" (adopt!) 1 guard
   (#t)
   propagate b
   "adopt! re-raises after unlock"
   (e (#t ((current-lock-release) lock) (release-store! store) (raise e))))
  ("log.sc" (real-append!) 1 guard
   (#t)
   refuse b
   "session-append! metadata barrier (the real append's body, real-append!): refused-before-reserve metadata-not-durable"
   (e (#t (quote barrier-failed))))
  ("log.sc" (session-snapshot!) 1 guard
   (#t)
   propagate c
   "session-snapshot!: a failed commit is swallowed today; unreadable-entry must not be, and no snapshot is installed after it"
   (e (#t #f)))
  ("log.sc" (frame-and-write!) 1 guard
   (#t)
   unrelated a
   "encoding"
   (e (#t (quote unframable))))
  ("log.sc" (segment-first-ts) 1 guard
   (#t)
   unrelated b
   "segment-first-ts: guards the decode of bytes already read; the read is outside"
   (e (#t #f)))
  ("log.sc" (write-line!) 1 guard
   (#t)
   unrelated b
   "write-line!: a write failure, not a read"
   (e (#t (quote write-failed))))
  ("log.sc" (close-quietly) 1 guard
   (#t)
   unrelated a
   "close"
   (e (#t (if #f #f))))
  ("log.sc" (load-fingerprint) 1 guard
   (#t)
   fact a
   "K8: an unreadable writer contributes (writer unreadable path reason errno); the catch-all answers #f, which store.sc reads as no reuse"
   (e (#t #f)))
  ("log.sc" (load-deliver!) 1 guard
   (#t)
   propagate b
   "load-deliver! re-raises (delivery barrier); the condition is kept as the abort's cause, and an unreadable one is told to the listener"
   (e (#t (finish-abort! ls (quote deliver-barrier-failed) e) (raise e))))
  ("log.sc" (deliver-after-barrier!) 1 guard
   (#t)
   propagate b
   "the delivery's escaping condition is kept for finish-abort! in the unwind, then re-raised (found in design review)"
   (e (#t (vector-set! escaped 0 e) (raise e))))
  ("markers.sc" (safe-utf8) 1 guard
   (#t)
   unrelated a
   "utf8"
   (e (#t #f)))
  ("markers.sc" (src-text) 1 guard
   (#t)
   unrelated a
   "src-text: utf8 decode of bytes in hand (moved from working.sc's working-read, which now calls it); a failure is #f, not text"
   (failure (#t #f)))
  ("markers.sc" (header-read) 1 guard
   (#t)
   unrelated a
   "header"
   (e (#t (projection-failure (quote invalid-header)))))
  ("mcp/server.sc" (faithful-id-text) 1 guard
   (#t)
   unrelated a
   "mcp"
   (e (#t (quote no))))
  ("mcp/server.sc" (same-member-name?) 1 guard
   (#t)
   unrelated a
   "mcp"
   (e (#t #f)))
  ("mcp/server.sc" (unpack) 1 guard
   (#t)
   unrelated a
   "mcp"
   (e (#t (quote unreadable))))
  ("mcp/server.sc" (answer-one) 1 guard
   (#t)
   unrelated a
   "mcp"
   (inner (#t (quote bad))))
  ("mcp/server.sc" (answer-one) 2 guard
   (#t)
   unrelated a
   "mcp"
   (e (#t (quote bad))))
  ("mcp/server.sc" (answer-one) 3 guard
   (#t)
   unrelated a
   "mcp"
   (e (#t #f)))
  ("mcp/server.sc" (answer-one) 4 guard
   (#t)
   unrelated a
   "mcp: a raise inside a request; one the table classifies is answered by it in the request's shape, any other keeps -32603"
   (e (#t (or (classified-raise e parsed) (list (quote error) (quote null) -32603 "Core transport unavailable")))))
  ("mcp/server.sc" (run-child-in) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (remove-call-files! dir (list stdin-path answer-path diag-path)) (raise e))))
  ("mcp/server.sc" (run-child-in) 2 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (guard (x (#t #f)) (fd-close fd)) (raise e))))
  ("mcp/server.sc" (run-child-in) 3 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (x (#t #f)))
  ("mcp/server.sc" (await-child) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (void))))
  ("mcp/server.sc" (poll-child) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (list (quote wait-failed) (if (fs-error? e) (fs-error-errno e) (quote unknown))))))
  ("mcp/server.sc" (outcome-of) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (quote unreadable))))
  ("mcp/server.sc" (diag-tail) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t #f)))
  ("mcp/server.sc" (remove-call-files!) 1 guard
   (#t)
   unrelated a
   "mcp: eval's child route"
   (e (#t (let ((p (current-error-port))) (put-string p "(theourgia-mcp call-directory-left \"") (put-string p dir) (put-string p "\")\n") (flush-output-port p)))))
  ("request.sc" (membership) 1 guard
   (#t)
   unrelated a
   "membership"
   (ex (#t (quote invalid))))
  ("request.sc" (request-decision given/caught) 1 guard
   (#t)
   conservative a
   "the decision asked with some of the resolutions the store cannot count: a raise becomes an answer unlike every other, so the request is answered unknown with those resolutions named, the safe branch; the decision reads evidence already in memory and opens no file, so no failed read becomes a value; what the countable records alone raise is outside this guard"
   (e (#t #f)))
  ("rpc.sc" (guarded) 1 guard
   ((and (list? e) (pair? e) (eq? (car e) (quote error))) (unreadable-entry? e) (fs-error? e) (log-error? e) #t)
   refuse c
   "K1, a mixed handler: refuse/c names its non-filesystem branches (a thrown refusal, log-error, the internal fallback); its filesystem branches PROPAGATE -- an unreadable-entry or a durable-error is raised to rpc-dispatch-parsed's table (the unreadable-entry branch used to be answered here)"
   (e ((and (list? e) (pair? e) (eq? (car e) (quote error))) e) ((unreadable-entry? e) (raise e)) ((fs-error? e) (raise e)) ((log-error? e) (describe-log-error e)) (#t (list (quote error) (quote internal) (list (quote condition) (cond ((and (vector? e) (= 3 (vector-length e)) (eq? (vector-ref e 0) (quote sexpr-error))) (vector-ref e 1)) ((message-condition? e) (condition-message e)) (else "unexpected failure")))))))
  ("rpc.sc" (read-version) 1 guard
   (#t)
   unrelated c
   "read-version: an in-memory hash over a state already obtained; a value too deep to encode answers the version unavailable, as state-section does"
   (e (#t (list (quote unavailable) (list (quote reason) (failure-text e))))))
  ("rpc.sc" (view-of) 1 guard
   (#t)
   refuse c
   "view-of: a raise while a block's fields are derived for the view is handed to guarded, which answers it, and (id <id>) is appended; guarded's filesystem branches PROPAGATE through it, an unreadable-entry or a durable-error raised again to rpc-dispatch-parsed's table, as guarded's own entry says"
   (e (#t (raise (append (guarded (lambda () (raise e))) (list (list (quote id) id)))))))
  ("rpc.sc" (parse-batch) 1 guard
   (#t)
   unrelated a
   "batch parse"
   (e (#t (quote unreadable))))
  ("rpc.sc" (parse-relation selector) 1 guard
   (#t)
   unrelated a
   "relation selector parse"
   (e (#t (quote unreadable))))
  ("store.sc" (stored->payload) 1 guard
   (#t)
   unrelated a
   "payload decode"
   (e (#t x)))
  ("store.sc" (viewed-fields) 1 guard
   (#t)
   unrelated a
   "defs index"
   (e (#t (set! defs-index-skipped (+ defs-index-skipped 1)) (quote ()))))
  ("store.sc" (block-names) 1 guard
   (#t)
   unrelated a
   "defs index"
   (e (#t (set! defs-index-skipped (+ defs-index-skipped 1)) (quote ()))))
  ("store.sc" (printed-datum-body) 1 guard
   ((equal? x (quote (error unsupported-printer-version))))
   unrelated a
   "grep's printed datum body: the datum printer refuses a Chez it is not measured for with (error unsupported-printer-version), and the body is then read as its one-line spelling; that refusal alone is caught, and anything else the printer raises propagates; a projection's text, not a store entry"
   (x ((equal? x (quote (error unsupported-printer-version))) (datum-spelling (cdr e)))))
  ("store.sc" (state-section) 1 guard
   (#t)
   unrelated c
   "state-section: an in-memory report over a state already obtained"
   (e (#t (list (quote state) (quote unavailable) (list (quote reason) (failure-text e))))))
  ("store.sc" (request-verdict/provided) 1 guard
   (#t)
   fact c
   "request-verdict unknown (R2f)"
   (e (#t (list (quote unknown) (list (quote evidence-unavailable) (failure-text e))))))
  ("store.sc" (commit-then) 1 guard
   (#t)
   propagate b
   "commit-then: the thunk failure is kept and raised after the commit"
   (e (#t (vector (quote raised) e))))
  ("store.sc" (commit-then) 2 guard
   (#t)
   fact b
   "commit-then: a failed commit answers (error unknown (commit-barrier-failed) (failed ...)), the clause commit-failure's"
   (e (#t (vector (quote commit-failed) (commit-failure e)))))
  ("store.sc" (with-store-write) 1 guard
   (#t)
   fact b
   "with-store-write: after writing, answers (error unknown (execution-failed ...)), with the failed clause when its commit failed; before, re-raises"
   (e (#t (if (session-write-started? s) (let ((failed (guard (inner (#t (commit-failure inner))) (session-commit! s) #f))) (when failed (trace-event! (quote commit-failed) failed #f)) (list (append (list (quote error) (quote unknown) (list (quote execution-failed) (failure-text e)) (list (quote events) (session-written-events s))) (if failed (list (list (quote commit-barrier-failed)) failed) (quote ()))))) (raise e)))))
  ("store.sc" (with-store-write) 2 guard
   (#t)
   unrelated a
   "commit cleanup inside; its failure is the answer's failed clause"
   (inner (#t (commit-failure inner))))
  ("store.sc" (with-store-write) 3 guard
   (#t)
   fact b
   "replay barrier: (error unknown (replay-barrier-failed ...)), with the record through with-written (replay creates nothing before the barrier, so NO2 reads it unchanged)"
   (e (#t (with-written (list (quote error) (quote unknown) (list (quote replay-barrier-failed) (failure-text e))) (mutation-record)))))
  ("store.sc" (with-store-write) 4 guard
   (#t)
   unrelated b
   "log-end! cleanup"
   (e (#t #f)))
  ("store.sc" (write-batch!) 1 guard
   (#t)
   fact b
   "receipt barrier: (error unknown (receipt-barrier-failed))"
   (e (#t (quote barrier-failed))))
  ("store.sc" (run-items!) 1 guard
   (#t)
   fact b
   "run-items!: after writing, (error unknown (interrupted ...)); before, re-raises"
   (e (#t (if (session-write-started? s) (list (quote error) (quote unknown) (list (quote interrupted) (failure-text e))) (raise e)))))
  ("store.sc" (write-plan-then!) 1 guard
   (#t)
   fact b
   "plan barrier: (error unknown (plan-barrier-failed))"
   (failure (#t #f)))
  ("store.sc" (barrier-for) 1 guard
   (#t)
   propagate b
   "barrier-for: an unreadable writer propagates instead of becoming the cannot-locate assertion"
   (e (#t #f)))
  ("store.sc" (run-intents!) 1 guard
   (#t)
   fact b
   "run-intents!: as run-items!"
   (e (#t (if (session-write-started? s) (list (quote error) (quote unknown) (list (quote interrupted) (failure-text e))) (raise e)))))
  ("store.sc" (store-snapshot!) 1 guard
   (#t)
   propagate c
   "store-snapshot! re-raises"
   (e (#t (log-end! s) (raise e))))
  ("store.sc" (store-snapshot!) 2 guard
   (#t)
   unrelated c
   "index-checkpoint! after a written snapshot: the checkpoint is a cache; a failed write leaves the next load to rebuild it; nothing reads absence from it"
   (e (#t #f)))
  ("store.sc" (store-check) 1 guard
   (#t)
   unrelated a
   "store-check: load-commit! cleanup"
   (e (#t #f)))
  ("daemon.sc" (store-check) 1 guard
   ((and (unreadable-entry? e) (memq (unreadable-entry-errno e) (quote (ENOENT ENOTDIR)))) #t)
   conservative a
   "the daemon's once-a-second store presence check: ENOENT or ENOTDIR is an absence; any other failure is a failed check, counted as present (a permission or I/O fault never ends a daemon, the ruled safe branch)"
   (e ((and (unreadable-entry? e) (memq (unreadable-entry-errno e) (quote (ENOENT ENOTDIR)))) (quote absent)) (#t (quote failed))))
  ("store.sc" (store-position) 1 guard
   (#t)
   unrelated a
   "store-position: load-commit! cleanup, as store-check's"
   (e (#t #f)))
  ("template-read.sc" (parse-template-text) 1 guard
   (#t)
   unrelated a
   "template text parse: the datum reader over a string, no filesystem; any raise is an unreadable template"
   (e (#t (quote unreadable))))
  ("text-code.sc" (definition-name) 1 guard
   (#t)
   unrelated a
   "text code"
   (e (#t #f)))
  ("text-code.sc" (source-prefix-size) 1 guard
   (#t)
   unrelated a
   "text code"
   (e (#t #f)))
  ("theourgia.sc" (read-envelope) 1 guard
   (#t)
   unrelated a
   "client envelope"
   (e (#t #f)))
  ("theourgia.sc" (piped-input) 1 guard
   (#t)
   unrelated a
   "stdin"
   (e (#t #f)))
  ("theourgia.sc" (piped-input) 2 guard
   (#t)
   unrelated a
   "stdin"
   (e (#t #f)))
  ("trace.sc" (trace-event!) 1 guard
   (#t)
   unrelated a
   "trace"
   (e (#t (if #f #f))))
  ("wire.sc" (wire-safe-symbol?) 1 guard
   (#t)
   unrelated a
   "symbol check"
   (e (#t #f)))
  ("wire.sc" (decode-line) 1 guard
   (#t)
   unrelated a
   "line parse"
   (e (#t parse-failed)))
  ("working.sc" (problem) 1 guard
   ((and (pair? e) (eq? (quote working-error) (car e))) (unreadable-entry? e) #t)
   fact b
   "working-unavailable with the reason; an unreadable-entry with its path and the system's reason (U10); each answer carries the working record through with-written (NO1)"
   (e ((and (pair? e) (eq? (quote working-error) (car e))) (with-written (list (quote error) (quote working-unavailable) (list (quote reason) (cadr e))) (mutation-record))) ((unreadable-entry? e) (with-written (unreadable-answer e) (mutation-record))) (#t (with-written (list (quote error) (quote working-unavailable) (list (quote message) (if (message-condition? e) (condition-message e) "Working storage failed"))) (mutation-record)))))
  ("working.sc" (fold-at-cut) 1 guard
   (#t)
   propagate a
   "fold-at-cut: a raise from the fold at a named cut becomes the fold-failure record, its answer the failure's own class (classify-failure, else commit-failure's); working-write!'s historical, committed-parent, working-restore! and state-at-cut-text render it where they answer an unusable cut, so the catch-all is by design: no failure becomes #f"
   (e (#t (make-fold-failure (or (classify-failure e (quote ())) (cons (quote error) (cdr (commit-failure e))))))))
  ("working.sc" (draft-body) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "working view: a datum draft the reader refuses is refused by name"
   (e ((and (pair? e) (eq? (car e) (quote error))) (refused (or (assq (quote reason) (filter pair? e)) (quote (reason reader-rejected)))))))
  ("working.sc" (behind-clauses) 1 guard
   (#t)
   unrelated b
   "behind-clauses: arithmetic over cuts; a failure is the two clauses' absence"
   (e (#t (quote ()))))
  ("working.sc" (retire!) 1 guard
   (#t)
   fact b
   "retire!: the draft lock cannot be taken -- the commit keeps its answer and carries (cleanup-failed (path draft.lock) (reason r)) (U10)"
   (failure (#t (cleanup-failed (lock-path store writer) failure))))
  ("working.sc" (retire!) 2 guard
   (#t)
   fact b
   "retire!, a commit that landed: one draft could not be retired -- the first such failure is the commit's (cleanup-failed (path p) (reason r)) clause (U10; found in review)"
   (failure (#t (cleanup-failed (path-for store writer (list-ref (car es) 3)) failure))))
  ("working.sc" (retire!) 3 guard
   (#t)
   fact b
   "retire!, a commit that landed nothing: a draft that could not be retired is not reported, as on the base (found in review)"
   (failure (#t #f)))
  ("working.sc" (retire-structural!) 1 guard
   (#t)
   fact b
   "retire-structural!, a commit that landed: the draft lock cannot be taken, or a structural draft cannot be read or removed -- the commit keeps its answer and carries (cleanup-failed (path draft.lock) (reason r)) (U10), as retire!"
   (failure (#t (cleanup-failed (lock-path store writer) failure))))
  ("working.sc" (commit-premises) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "a commit's --premises the store cannot check (premise-not-understood, premise-inconsistent) is the commit's answer; the set is the request's argument, never a file"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("working.sc" (deferred-read) 1 guard
   ((unreadable-entry? e) #t)
   fact b
   "deferred-read: a commit's named structural draft that cannot be read is deferred as a block draft's is (working-commit!'s first handler), so a request carrying --req still reaches the store's replay"
   (e ((unreadable-entry? e) (list #f (unreadable-answer e) #t)) (#t (list #f (if (and (pair? e) (eq? (quote working-error) (car e))) (list (quote error) (quote working-unavailable) (list (quote reason) (cadr e))) (list (quote error) (quote working-unavailable) (list (quote message) (if (message-condition? e) (condition-message e) "A draft could not be read")))) #f))))
  ("working.sc" (working-commit!) 1 guard
   ((unreadable-entry? e) #t)
   fact b
   "DEFERRED FACT to preflight (R1a); an unreadable-entry is also marked, so a commit without --req answers working-unavailable before no-draft (U10)"
   (e ((unreadable-entry? e) (set! read-failure (unreadable-answer e)) (set! unreadable-failure #t) (quote ())) (#t (set! read-failure (if (and (pair? e) (eq? (quote working-error) (car e))) (list (quote error) (quote working-unavailable) (list (quote reason) (cadr e))) (list (quote error) (quote working-unavailable) (list (quote message) (if (message-condition? e) (condition-message e) "A draft could not be read"))))) (quote ()))))
  ("working.sc" (working-commit!) 2 guard
   (#t)
   fact b
   "deferred read failure (R1a)"
   (e (#t (unless read-failure (set! read-failure (list (quote error) (quote working-unavailable) (list (quote message) (if (message-condition? e) (condition-message e) "A draft could not be read"))))) (quote ()))))
  ("core.sc" (eval-and-exit!) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "found in code review: the answer also carries the notes this process heard; the boot: a filesystem failure inside the scheduler answers by the one table with the boot's record (the pre-scheduler record handed in as its initial entries, AG-b-1/AG-b-2); anything else propagates"
   (e ((classify-failure e (mutation-record)) => (lambda (a) (finish (with-heard-clause a (heard)) wire?)))))
  ("core.sc" (main) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "a filesystem failure before the scheduler answers by the one table with main's record (P3-a); anything else propagates"
   (e ((classify-failure e (mutation-record)) => (lambda (a) (finish a wire-flag)))))
  ("core.sc" (frame-and-exit!) 1 guard
   (#t)
   refuse a
   "the local route's frame: a raise outside the dispatch (answer-for guards the dispatch itself) -- reading standard input, writing the answer -- is answered as an envelope, (error internal (reason <text>)) from the transport, so the thin client reads an answer and never a bare condition"
   (e (#t (answer-frame-and-exit! (list (quote error) (quote internal) (list (quote reason) (condition-text e))) (quote wire) (quote transport)))))
  ("core.sc" (eval-foreign-and-exit!) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "eval --lang, as the Scheme evaluation's boot: a filesystem failure inside the scheduler answers by the one table with the boot's record, carrying the notes this process heard; anything else propagates"
   (e ((classify-failure e (mutation-record)) => done)))
  ("eval-runner.sc" (cleanup!) 1 guard
   (#t)
   unrelated a
   "the evaluation's scratch directory: a removal that fails is a trace line (eval-cleanup-failed) and does not change the answer"
   (e (#t (trace-event! (quote eval-cleanup-failed) dir #f))))
  ("eval-runner.sc" (reads-back?) 1 guard
   (#t)
   unrelated a
   "the launcher's library path: a text the parameter will not read back is not representable, so the answer is #f and the caller refuses it by name; no filesystem is involved"
   (e (#t #f)))
  ("eval-runner.sc" (one-datum) 1 guard
   (#t)
   unrelated a
   "a language's runner variable (THEOURGIA_RUNNER_CHEZ and its family): text that does not read as exactly one datum answers #f, and the caller refuses it by the variable's name as runner-config-invalid; no filesystem is involved"
   (e (#t #f)))
  ("eval-runner.sc" (project-and-run) 1 guard
   ((log-error? e))
   refuse a
   "eval --lang's projection: a store that cannot be loaded at all (meta.sexp missing, or not a store's) is raised as the export verb's own answer for it, describe-log-error's (error meta ...), which the exporter's wrapper carries out as projection-failed; anything else propagates"
   (e ((log-error? e) (raise (describe-log-error e)))))
  ("eval-runner-exec.sc" () 1 guard
   (#t)
   unrelated a
   "the runner's launcher: exec returned after the interpreter was checked, so it exits 127 with no output (the one answer the evaluated side could also give)"
   (e (#t (exit 127))))
  ("daemon.sc" (dispatch-frame) 1 guard
   ((classify-failure e (quote ())))
   refuse a
   "the store check's stat failing answers the table's kind with an empty record, as the transport's refusal (P2b); anything else propagates"
   (e ((classify-failure e (quote ())) => (lambda (a) a))))
  ("premises.sc" (premises-faces) 1 guard
   ((and entered (not called)))
   refuse a
   "a request with premises: a raise after its write was entered and before the check was asked is answered as the dispatcher answers a raise (the hook rpc.sc installs, passed in by store.sc) and given the premises' not-checked clause; any other raise goes on as it came"
   (e ((and entered (not called)) (finish (raise-answer e)))))
  ("rpc.sc" (premises-refusal) 1 guard
   ((and (pair? e) (eq? (car e) (quote error))))
   unrelated a
   "a request's --premises the store cannot check (premise-not-understood, premise-inconsistent) is the request's answer, read at the dispatcher's entry; the set is the request's argument, never a file"
   (e ((and (pair? e) (eq? (car e) (quote error))) e)))
  ("rpc.sc" (rpc-dispatch-parsed) 1 guard
   ((and refused (classify-failure refused (mutation-record))) (classify-failure e (mutation-record)) (and (list? e) (pair? e) (eq? (car e) (quote error))) (serious-condition? e))
   refuse a
   "a load this dispatch's listener heard refused names the answer by that refusal's own answer, whatever a catch-all made of the raise; the owning dispatch answers a filesystem failure by the one table with its record (P1-a, P1-b, P1-c); a raised (error ...) datum is answered as itself and a serious condition as (error internal (reason <message>)), so both carry the incomplete clause of what the dispatch heard; a nested dispatch opens no scope; a non-serious raise (a continuable warning) and any other raised value propagate"
   (e ((and refused (classify-failure refused (mutation-record))) => (lambda (a) a)) ((classify-failure e (mutation-record)) => (lambda (a) a)) ((and (list? e) (pair? e) (eq? (car e) (quote error))) e) ((serious-condition? e) (list (quote error) (quote internal) (list (quote reason) (condition-text e))))))
  ("theourgia.sc" (stream-terminal) 1 guard
   (#t)
   unrelated a
   "a stream line from the peer that does not read is not a terminal; it was printed as it came"
   (e (#t #f)))
  ("theourgia.sc" (main) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "the thin client answers a filesystem failure by the one table and exits 75 through refuse (P4); anything else propagates"
   (e ((classify-failure e (mutation-record)) => refuse)))
  ("daemon.sc" (report-and-exit!) 1 guard
   (#t)
   conservative a
   "found in review: a failure of the startup report's own write is not reported again -- the report channel is what failed -- and the exit is the same either way: 75, or the code given (1 for serve-name-derived)"
   (e (#t (exit code))))
  ("daemon.sc" (watch-loop) 2 guard
   (#t)
   conservative a
   "publish-refused: the start report for a publish the listener could not make cannot be written -- traced, not reported again; main then leaves 75, as for a startup failure"
   (e (#t (trace-event! (quote startup-report-failed) #f #f))))
  ("daemon.sc" (watch-loop) 3 guard
   (#t)
   propagate a
   "lock-take: only contention is busy (lock-try-acquire! answers #f); any raise of the open or the flock is handed back as (raised <condition>) and raised again by the asker, whose table answers it as the calling process would"
   (e (#t (list (quote raised) e))))
  ("theourgiad.sc" (serve-and-exit!) 2 guard
   (#t)
   conservative a
   "found in review: a failure of the report's own write is not reported again; exit 75"
   (e2 (#t (exit 75))))
  ("theourgiad.sc" (serve-and-exit!) 1 guard
   ((classify-failure e (mutation-record)))
   refuse a
   "this program's own filesystem failure (the socket's derivation, the refusal checks, the detach) answers by the one table, written once as a startup report with the attempt clause, exit 75 (P8), on fd 2 under --detach (a client-spawned daemon shares the client's stdout); anything else propagates"
   (e ((classify-failure e (mutation-record)) => (lambda (answer) (guard (e2 (#t (exit 75))) ((later (quote (theourgia daemon)) (quote write-report-line!)) (if (argument-option nodes "--detach") 2 1) (append answer (list (list (quote attempt) attempt))))) (exit 75)))))
  ("daemon.sc" (leave) 1 guard
   (#t)
   conservative a
   "found in review: a failed lock release at exit is traced and the exit goes ahead; the exit closes the descriptor (a tripwire: no row makes it fail)"
   (e (#t (trace-event! (quote leave-tidy-failed) #f #f))))
  ("daemon.sc" (report-quietly) 1 guard
   (#t)
   conservative a
   "found in review: a line main writes (exiting, serving, draining) cannot change an exit or end main; measured for the exiting line by P2-startup closed stdout (mutant MC-1), no row for serving and draining"
   (e (#t (trace-event! (quote report-failed) #f #f))))
  ("theourgiad.sc" (detach-step) 2 guard
   (#t)
   conservative a
   "found in review: a stderr that cannot be written does not change detach-failed's exit 71 (NO4 closed stderr)"
   (e2 (#t (trace-event! (quote detach-report-failed) #f #f))))
  ("daemon.sc" (watch-loop) 4 guard
   (#t)
   conservative a
   "found in review (the startup-exit design R3): a lock-drop whose release raises does not end main -- in STARTING the boot's own store lock comes back here; traced; a tripwire: no row makes an unlock or close fail"
   (e (#t (trace-event! (quote lock-drop-failed) #f #f))))
  ("client.sc" (exited-answer) 1 guard
   ((unreadable-entry? e))
   refuse a
   "TK5: the log, read after the daemon's exit under stage client, cannot be read -- the condition is kept and answered as (kind unreadable) naming the log, with the status"
   (e ((unreadable-entry? e) e)))
  ("eval-admission.sc" (eval-admit!) 1 guard
   (#t)
   unrelated a
   "eval-admission: the evaluation admission's slot, released before the mark's failure goes on"
   (e (#t (guard (x (#t #f)) (lock-release! held)) (raise e))))
  ("platform-numbers.sc" (linux-libc) 1 guard
   (#t)
   unrelated a
   "platform-numbers: /proc/self/maps that cannot be read (a sandbox hiding /proc) reads as an unknown C library, which is unlisted and refused by name; not a store entry"
   (e (#t #f)))
  ("eval-admission.sc" (eval-admit!) 2 guard
   (#t)
   unrelated a
   "eval-admission: the evaluation admission's slot, released before the mark's failure goes on"
   (x (#t #f)))
  ("rpc.sc" (parse-rule goal) 1 guard
   (#t)
   unrelated a
   "a rule's goal text, read as one datum from memory: text that does not read is refused goal-unreadable"
   (e (#t unreadable)))
  ("query.sc" (rule-value-check goal-refusal) 1 guard
   ((refusal? e))
   unrelated a
   "a rule's goal checked as a query's goals are: the query's own refusal is the rule's answer, and only that refusal is caught"
   (e ((refusal? e) (refusal-answer e))))
  ("query.sc" (form-result-kind) 1 guard
   ((and (refusal? e) (static-emptiness? (refusal-answer e))))
   unrelated a
   "a goal inside a form kind-checked: a kind no cut satisfies makes that goal empty, its columns read again leniently; every other refusal goes on"
   (e ((and (refusal? e) (static-emptiness? (refusal-answer e)))
       (lenient-kinds goal-kinds-of (car cs) env))))
  ("query.sc" (form-empty?) 1 guard
   ((refusal? e))
   unrelated a
   "a form's goal read goal by goal with the group's values as kinds: a kind refusal no form owns is its emptiness, any other refusal passes that goal over, and no file is read"
   (e ((refusal? e) (if (static? (refusal-answer e)) 'empty env))))
  ("query.sc" (forms-lenient) 1 guard
   ((and (refusal? e) (form-own-refusal? (refusal-answer e))))
   unrelated a
   "a form's own refusal met with the group's values' kinds while emptiness is read: the kinds the form still gives instead, and no file is read"
   (e ((and (refusal? e) (form-own-refusal? (refusal-answer e))) (form-kinds-left g env recur))))
  ("query.sc" (form-kinds-left) 1 guard
   ((refusal? e))
   unrelated a
   "a min's or max's goal read for its column's kind while emptiness is read: a refusal leaves the kinds as they were, and no file is read"
   (e ((refusal? e) env)))
  ("query.sc" (lenient-kinds) 1 guard
   ((refusal? e))
   unrelated a
   "a goal no cut satisfies read again with its constants as `_`: a refusal there leaves the kinds as they were, and no file is read"
   (e ((refusal? e) env)))
  ("rpc.sc" (parse-derive value-of) 1 guard
   (#t)
   unrelated a
   "a stored relation's value text, read as one datum from memory: text that does not read is refused value-unreadable"
   (e (#t unreadable)))
  ("query.sc" (spelled-kind?) 1 guard
   (#t)
   unrelated a
   "a stored relation's head kind, asked whether the kind vocabulary spells it: one it does not is no kind, and nothing is read"
   (e (#t #f)))
  ("query.sc" (stored-clauses-refusal) 1 guard
   ((refusal? e))
   unrelated a
   "a stored relation's clauses checked as a library clause is: the query's own refusal is the relation's unavailability, and only that refusal is caught"
   (e ((refusal? e) (refusal-answer e))))
  ("query.sc" (goals-kind-refusal) 1 guard
   ((refusal? e))
   unrelated a
   "the column kinds' static check: its refusal (wrong-kind, join-across-kinds) becomes the answer; only that refusal is caught, and no file is read"
   (e ((refusal? e) (refusal-answer e))))
  ("query.sc" (query-kind-refusal) 1 guard
   ((refusal? e))
   unrelated a
   "a client query's kind check: a goal that query-goals refuses is left to the session, which answers that refusal as before"
   (e ((refusal? e) #f)))
  ("query.sc" (rule-kind-mismatch) 1 guard
   (#t)
   unrelated a
   "a stored rule's kind mismatch, for describe's listing only: a value that is not a goal rule or does not read has none; information, never a verdict"
   (e (#t #f)))
  ("query.sc" (library-kinds) 1 guard
   ((refusal? e))
   unrelated a
   "the library rules' kinds at load: a clause that does not check is a build error, raised as an assertion as an arity is"
   (e ((refusal? e) (assertion-violation (quote query) "a rule of the library does not check against the kinds" (refusal-answer e)))))
  ("channel.sc" (envelope-answer) 1 guard
   (#t)
   unrelated a
   "a daemon's answer envelope, read as data from bytes in memory: an unreadable one is answered transport-unknown (unreadable-answer)"
   (e (#t #f)))
  ("channel.sc" (scope-read at-state) 1 guard
   ((incomplete-reduction? e))
   conservative a
   "scope's one state at a literal cut is loaded outside the read verb's declaration (scope is no dispatcher verb), so a writer it cannot read raises incomplete-reduction there; #f sends every root to the routed read, declared incomplete-accepted, which answers the store as before: the readable cut with its incomplete clause, or the refusal with it (test/scope-once.sc SO-10)"
   (e ((incomplete-reduction? e) #f)))
  ("client.sc" (plain-datum) 1 guard
   (#t)
   unrelated a
   "one datum read from a daemon's rendered text in memory (the channel's answers, the --results text, the MCP shell's catalogue and transport refusals, the thin client's stream terminal, the start-up reports): text outside the shape write prints for plain data, or that does not read as one datum, is no datum, and each caller answers as before; not a filesystem read"
   (e (#t (eof-object))))
  ("log.sc" (dry-append!) 1 guard
   (#t)
   unrelated a
   "a dry session's append encodes the record as the real append does, writing nothing: a record the codec cannot encode is refused unframable, as the real append refuses it; not a filesystem read"
   (e (#t #f)))
  ("rules.sc" (write-judgement ask) 1 guard
   ((refusal? e))
   unrelated a
   "one query of a write's judgement: a refusal charges what the query spent to the write's budget and is raised on, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (set! remaining (max 0 (- remaining (session-spent S))))
       (raise e))))
  ("rules.sc" (write-judgement) 1 guard
   ((refusal? e))
   unrelated a
   "the typed endpoints of a write: a query's refusal while judging them refuses the write relation-endpoint-unevaluable, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (list 'error 'refused 'relation-endpoint-unevaluable (list 'reason (refusal-answer e))))))
  ("rules.sc" (state-audit ask) 1 guard
   ((refusal? e))
   unrelated a
   "one query of check's audit: a refusal charges what the query spent to the audit's budget and is raised on, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (set! remaining (max 0 (- remaining (session-spent S))))
       (raise e))))
  ("rules.sc" (rule-refusal judge-kind) 1 guard
   ((refusal? e))
   unrelated a
   "a target's kind after the write, read once for every rule: a query's refusal makes the write's refusal rule-unevaluable, naming the rule being evaluated and the block, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (return (list 'error 'refused 'rule-unevaluable (list 'rule (car p))
                     (list 'block id) (list 'reason (refusal-answer e)))))))
  ("rules.sc" (rule-refusal judge) 1 guard
   ((refusal? e))
   unrelated a
   "a rule asked of one block of a write: the query's own refusal makes the write's refusal rule-unevaluable, naming the rule and the block, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (return (list 'error 'refused 'rule-unevaluable (list 'rule (car p)) (list 'block id)
                     (list 'reason (refusal-answer e)))))))
  ("rules.sc" (rule-refusal) 1 guard
   ((refusal? e))
   unrelated a
   "the per-write facts read for a write's write rules: a query's refusal while reading them makes the write's refusal rule-unevaluable, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (return (list 'error 'refused 'rule-unevaluable
                     (list 'rule (car (cdr (car write-pairs)))) (list 'block (car (car write-pairs)))
                     (list 'reason (refusal-answer e)))))))
  ("rules.sc" (state-audit) 1 guard
   ((refusal? e))
   unrelated a
   "check's audit lists the store's blocks by kind: a query's refusal there leaves every state rule unevaluable, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e) #f)))
  ("rules.sc" (state-audit) 2 guard
   ((refusal? e))
   unrelated a
   "check's audit asks a state rule of one block: a query's refusal lists the rule as unevaluable at that block, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e)
       (list 'unevaluable
             (list 'rule-unevaluable (list 'rule (car p)) (list 'block (car ids))
                   (list 'reason (refusal-answer e)))))))
  ("rules.sc" (state-audit) 3 guard
   ((refusal? e))
   unrelated a
   "check's audit of typed edges: a query's refusal lists the audit as unevaluable, and only that refusal is caught; not a filesystem read"
   (e ((refusal? e) (list (list 'relation-endpoint-unevaluable (list 'reason (refusal-answer e)))))))
  )

(raw-accessors
  (file "log.sc")
  (record discovery)
  (fields
    origin
    (immutable end-segment raw-end-segment)
    (immutable end-offset raw-end-offset)
    (immutable end-seq raw-end-seq)
    (immutable segment-ranges raw-segment-ranges)
    (immutable physical-current raw-physical-current)
    (immutable current-buffer raw-current-buffer)
    (immutable torn raw-torn)
    integrity
    quarantine
    retired
    versions
    (immutable retired-tail raw-retired-tail)
    cut
    )
  (wrappers
    (raw-end-segment discovery-end-segment)
    (raw-end-offset discovery-end-offset)
    (raw-end-seq discovery-end-seq)
    (raw-segment-ranges discovery-segment-ranges)
    (raw-physical-current discovery-physical-current)
    (raw-current-buffer discovery-current-buffer)
    (raw-torn discovery-torn)
    (raw-retired-tail discovery-retired-tail)
    ))

;; close: (enclosing-definitions callee ordinal category reason)
;;   every reference in ffi.sc to c-close, c-closedir, close-quietly,
;;   current-lock-release, close-port, close-input-port, close-output-port,
;;   fd-close and the forms that close what they open (call-with-input-file,
;;   call-with-output-file, with-input-from-file, with-output-to-file,
;;   call-with-port), and every unlock (c-flock ... LOCK_UN), by the close
;;   census of unreadable-census.sc (rulings H1, I and J). category is one of four: checked, escape,
;;   contention or out-of-scope; the line is the reader's, not pinned.
(close
  ((above-stdio) c-close 1 escape "the dup failed: the held descriptors are released and the durable-error is raised")
  ((above-stdio) c-close 2 escape "the dup failed: the original descriptor is released before the raise")
  ((above-stdio) c-close 3 out-of-scope "a dup landed above 2: the held low descriptors are released; process descriptors, D1's scope exclusion")
  ((above-stdio) c-close 4 out-of-scope "a dup landed above 2: the original descriptor is released; process descriptor, D1's scope exclusion")
  ((redirect-stdio!) close-quietly 1 out-of-scope "after the dup2s: the /dev/null descriptor is released; stdio, D1's scope exclusion")
  ((redirect-stdio!) close-quietly 2 out-of-scope "after the dup2s: the log descriptor is released; stdio, D1's scope exclusion")
  ((redirect-stdio!) fd-close 1 out-of-scope "inside the failure guard, before the re-raise: fd-close raises on its own failure, which would replace the condition leaving; stdio, D1's scope exclusion, the queue candidate")
  ((redirect-stdio!) fd-close 2 out-of-scope "inside the failure guard, before the re-raise: fd-close raises on its own failure, which would replace the condition leaving; stdio, D1's scope exclusion, the queue candidate")
  ((read-process-environment) close-port 1 out-of-scope "the env child's input, closed in the unwind, never written: a process pipe, D1's scope exclusion")
  ((read-process-environment) close-port 2 out-of-scope "the env child's output, closed in the unwind once read or on a raise: a process pipe, D1's scope exclusion")
  ((read-process-environment) close-port 3 out-of-scope "the env child's error output (sent to /dev/null), closed in the unwind: a process pipe, D1's scope exclusion")
  ((rss-linux) call-with-input-file 1 out-of-scope "the implicit close of /proc's statm, not a store entry; rss-linux is outside the door")
  ((spawn-on-pipes! close-all!) c-close 1 out-of-scope "a pipe or the spawn failed: every pipe end made here is released before the answer or the raise; process pipes, D1's scope exclusion")
  ((spawn-on-pipes!) c-close 1 out-of-scope "the child started: the parent's copy of the child's input read end is released, so the child alone holds it; a process pipe, D1's scope exclusion")
  ((spawn-on-pipes!) c-close 2 out-of-scope "the child started: the parent's copy of the child's output write end is released, so the child's exit is the end of file read; a process pipe, D1's scope exclusion")
  ((unix-socket-connect) c-close 1 escape "setsockopt raised: the socket is released and the condition re-raised")
  ((unix-socket-connect) c-close 2 escape "connect failed: the socket is released before the raise")
  ((close-unwritten-port!) close-port 1 checked "the close of a port Chez opened to create and never wrote: its failure raises unreadable-entry")
  ((file-append-unrecorded!) close-port 1 escape "the write raised: the port is closed quietly and the write's condition raised again")
  ((file-append-unrecorded!) close-port 2 checked "the close of the unrecorded append's port, after its one write: its failure raises to the caller (the degeneracy witness, whose guard drops the copy and says so)")
  ((overwrite-entry!) close-quietly 1 escape "the unwind after-thunk, only when the normal path did not reach its fd-close")
  ((overwrite-entry!) fd-close 1 checked "the normal path's close of the written descriptor: durable-error on failure")
  ((read-entry/errno) c-close 1 checked "through read-closing: checked on the normal path, quiet on an escape")
  ((read-entry-range) c-close 1 checked "through read-closing: checked on the normal path, quiet on an escape")
  ((list-entries/errno) c-closedir 1 checked "through read-closing: checked on the normal path, quiet on an escape")
  ((fd-close) c-close 1 checked "the descriptor's own close: durable-error when written, unreadable-entry when not")
  ((close-quietly) c-close 1 escape "the quiet close itself; its category belongs to each caller, pinned by its own use (escape in the unwinds and guards, out-of-scope in redirect-stdio!)")
  ((fsync-dir!) c-close 1 checked "through read-closing: checked on the normal path, quiet on an escape")
  ((file-size) c-close 1 checked "through read-closing: checked on the normal path, quiet on an escape")
  ((lock-acquire!) close-quietly 1 escape "inside the guard that re-raises a failed flock")
  ((lock-try-acquire!) close-quietly 1 escape "inside the guard that re-raises a raising flock call")
  ((lock-try-acquire!) c-close 1 checked "the contention answer: checked, then #f (found in review; ruling H1)")
  ((lock-try-acquire!) close-quietly 2 escape "a flock failure other than contention: released, then unreadable-entry raised")
  ((lock-release!) unlock 1 checked "the unlock's failure raises unreadable-entry after the close is attempted")
  ((lock-release!) c-close 1 checked "the close's failure raises unreadable-entry; close-fail reaches it")
  ((call-with-lock) current-lock-release 1 checked "the normal exit's release: its failure raises")
  ((call-with-lock) current-lock-release 2 escape "the unwind's release on an escape: quiet, so the condition leaving is the one reported")
  ((barrier!) close-port 1 out-of-scope "the injection FIFO's close, not a store entry; barrier! is the fault injection's, outside the door")
  )

;; unrecorded: (file enclosing-definitions name count kind reason)
;;   every occurrence of the five names through which ffi.sc writes without
;;   recording the write for the barrier; kind is binding (an import, an
;;   export or a definition's head) or use. A use's reason says why nothing
;;   of a store is written unrecorded there: what is written is no store's,
;;   or the flag passed records it, or the use is a body's own wrapper.
(unrecorded
  ("degeneracy.sc" () file-append-unrecorded! 1 binding "import, for the witness line")
  ("degeneracy.sc" (degeneracy-witness!) file-append-unrecorded! 1 use "the witness line of a degeneracy violation, in the directory a test run names: no store's file")
  ("eval-admission.sc" () mkdir-p-unrecorded! 1 binding "import, for the slot directory")
  ("eval-admission.sc" () file-ensure-unrecorded! 1 binding "import, for the slot files")
  ("eval-admission.sc" (eval-admit!) mkdir-p-unrecorded! 1 use "the directory of a run root's evaluation slots: no store's directory")
  ("eval-admission.sc" (eval-admit!) file-ensure-unrecorded! 1 use "an evaluation slot's lock file, under the run root: empty, no store's file")
  ("ffi.sc" () mkdir-p-unrecorded! 1 binding "export")
  ("ffi.sc" () file-ensure-unrecorded! 1 binding "export")
  ("ffi.sc" () file-append-unrecorded! 1 binding "export")
  ("ffi.sc" (mkdir-p!) mkdir-p-body! 1 use "the recorded form: it passes the flag that records")
  ("ffi.sc" (mkdir-p-unrecorded!) mkdir-p-unrecorded! 1 binding "the definition's head")
  ("ffi.sc" (mkdir-p-unrecorded!) mkdir-p-body! 1 use "the unrecorded form itself; its callers are pinned by their own use")
  ("ffi.sc" (mkdir-p-body!) mkdir-p-body! 1 binding "the definition's head")
  ("ffi.sc" (hold-point!) file-ensure-unrecorded! 1 use "the .held marker beside a hold point's release file, in an injection build only: no store's file")
  ("ffi.sc" (file-ensure!) file-ensure-body! 1 use "the recorded form: it passes the flag that records")
  ("ffi.sc" (file-ensure-unrecorded!) file-ensure-unrecorded! 1 binding "the definition's head")
  ("ffi.sc" (file-ensure-unrecorded!) file-ensure-body! 1 use "the unrecorded form itself; its callers are pinned by their own use")
  ("ffi.sc" (file-append-unrecorded!) file-append-unrecorded! 2 binding "the definition's head, and its own quoted name in the refusal of a bad argument: not a call")
  ("ffi.sc" (file-ensure-body!) file-ensure-body! 1 binding "the definition's head")
  )
