# Theourgia

A block-graph store where agents and people write together.
Licensed under the Apache License, Version 2.0. See LICENSE.

## Installing

**Requirements: Chez Scheme, libuv, and igropyr.** Chez Scheme 10.1.0, 10.3.0, 10.4.0 or 10.4.1 (the datum
printer is measured identical on these; on any other version the verbs that print a datum refuse with
`(error unsupported-printer-version)`). On Homebrew the Chez binary is `chez`, not `scheme`; use that
name wherever `scheme` appears below, and set `THEOURGIA_SCHEME=chez`: the programs start each other (the daemon, `core.sc`, `eval`'s worker) with `THEOURGIA_SCHEME`, else `scheme`.

**Platforms: the ones with a measured row.** The numbers the code hands
to the kernel or reads back from it that differ between platforms --
open flags, errno values, signal numbers, struct sizes and field offsets
-- are taken from a table of MEASURED rows, `platform-numbers.sc`, one per
platform. What POSIX fixes stays in the code (permission bits, the wait
status encoding, the file-type mask operation), a C scalar the rows do
not measure (`size_t`) takes Chez's width for its machine type, and the
signal names an evaluation reports are those whose numbers every row
shares. The rows: macOS on arm64 and on x86_64, Linux on x86_64
and on aarch64 with glibc, and FreeBSD 15 on amd64. The macOS x86_64 row
was read under Rosetta and equals the arm64 row number for number.
FreeBSD 15 on amd64 has a measured row, and the daemon starts there. A
child the programs start (the daemon, an MCP child verb) receives this
process's environment as `/usr/bin/env -0`, run by `/bin/sh`, lists its
names, each with this process's own value: the C library's `environ` is
not reachable from Chez on FreeBSD. A name the platform's `/bin/sh`
removes before running a command does not reach the child; measured with
a known environment, that was none on FreeBSD 15 and `OLDPWD` on macOS.
When the environment cannot be read -- `env` missing, printing nothing
this process has a value for, or exiting other than 0 while its status can
still be read -- the spawn fails rather than start a child with an empty one. The row is chosen when
the programs start, from Chez's machine type and, on Linux, from the C
library the process has mapped. On any other platform -- another
architecture, a Linux with musl, a static executable, a sandbox that
hides `/proc` -- every program
(`theourgia.sc`, `core.sc`, `theourgiad.sc`, the MCP shell `mcp/server.sc`,
and `eval --lang`'s launcher) writes

    (error platform-unmeasured (system "<s>") (machine "<m>") (remedy "run test/probe/layout.c and add its row"))

on the standard error, with `(libc "<l>")` for a Linux, and exits 75
before it does anything else; it is never run on a neighbouring
platform's numbers. The remedy is literal: compile
`test/probe/layout.c` there, run it, and add its output as a row. NOTE:
The first Linux runs found seven numbers the code then held as literals
wrong there, one of which (`O_APPEND`) wrote every log record over the
start of its segment.

**Build.** `build.ss` compiles every library -- this tree and igropyr -- into a directory of objects,
copies the programs beside them and compiles each program into a program object beside its source
(`<name>.so`, at optimize-level 2, bound to the library objects just built), and copies the operator
tools (`tools/*.sc`) into `<output-root>/theourgia/tools/`. A program that does not compile fails the
build, named:

    scheme --script build.ss <library-root> <output-root>

Both arguments are the directory that *contains* `theourgia/` and `igropyr/`, not the source directory
itself.

**Run.** Point Chez's two variables at the output and run the client from it:

    export CHEZSCHEMELIBDIRS=<output-root>
    export CHEZSCHEMELIBEXTS=".so"
    scheme --program <output-root>/theourgia/theourgia.so init --store /path/to/store

A short wrapper on the PATH that sets those two variables and execs the program object is all an
install needs: `theourgia` for `theourgia/theourgia.so`, `theourgia-mcp` for
`theourgia/mcp/server.so`, and `theourgiad` for `theourgia/theourgiad.so`. A tool runs from the same
directory as a script: `scheme --script <output-root>/theourgia/tools/<name>.sc ...`.

**The programs.** `theourgia.sc` is the command you run. It answers through a daemon when one is
listening, and otherwise starts `core.sc --frame` beside itself as a child that answers the request
and exits; it never starts a daemon. `init`, `eval` and any request under `THEOURGIA_LOCAL=1` it
hands to `core.sc` by exec. `core.sc` starts `eval-worker.sc` for `eval` and
`eval-runner-exec.sc` for `eval --lang`. `mcp/server.sc` is the MCP shell and starts `theourgiad.sc`
one level up, and runs `core.sc`, also one level up, as its own child for `eval`. `theourgiad.sc` takes only `serve`. The programs find each other by path, not through
the library path, so keep the output directory as `build.ss` lays it out. A program starts a sibling
as its program object (`scheme --program <name>.so`) when one is beside the sibling's source, and as
a script (`scheme --script <name>.sc`) otherwise, so an output directory runs objects and a source
tree, which has none, runs sources; a script is expanded and compiled again at every start.

NOTE: **The shipped form is this directory of objects, not one file.** `eval`, forwarding and the
daemon load libraries by name at run time, and a whole-program package would drop them for being
statically unreferenced. Objects start about twelve times faster than source, because they do not
re-expand the libraries on every call.

**From source, for development.** Name a directory holding both `theourgia/` and `igropyr/`, and run
the programs directly:

    export CHEZSCHEMELIBDIRS=/path/to/that/directory
    export CHEZSCHEMELIBEXTS=".sc:.ss:.sls:.scm"
    scheme --script theourgia.sc <verb> [...]

NEVER: **The products do not belong in the source tree.** A stale `.so` beside a `.sc` is resolved in
preference to it, so a tree holding both can be running code nobody has edited for a week.

## Quick start

    theourgia init --template project

One store is one project. The `project` template gives it four roots and seven relations, and records
them in the store as its template block (`template export` prints it):

- `design` — the document `design.md`; record each decision as a block of kind `decision` under it.
- `tasks` — the document `tasks.md`; record each task as a block of kind `task` under it, with a
  `status` of todo, doing, done or dropped.
- `docs/` — documents for readers are top-level docs whose path starts with `docs/`.
- `code/` — code is imported so that the paths of its files start with `code/`.

The relations are `implements` (a task or code → the decision it carries out), `depends-on` (a
task or code → one it needs first), `supersedes` (a decision → the one it replaces), `refutes` (a
decision or doc → one it shows is wrong), `verifies` (a test → the code or decision it checks),
`conflicts-with` (two decisions that cannot both hold) and `documents` (a doc → the code or
decision it explains). Each is a name `link` accepts; the reserved names (`ref`, `uses`, `calls`,
`guards`) are not among them. Any other relation name still links; these are the ones the template
names. The first six have an effect of their own; the template declares `documents` as a listed
edge with no effect (see [`relation`](#relation)), and the rule `cover`, citation coverage (see
[`rule`](#rule)): a write in a project store that carries `--premises` and links a block, by a
relation of kind `depends-on`, to one its premises do not hold is refused. `describe`, answered by the daemon, lists the store's roots and relations, the store's declared relations as `(declared-relations (<name> <kind> [(from <selector>)] [(to <selector>)]) ...)` when it has any, and the
MCP tools that write carry the roots' sentences after the writing protocol.

`theourgia init` without a template is the advanced form: the store has no shape until you give it one.

## Two ways to run

**Standalone.** Every verb opens the store, answers, and exits. Nothing
is left running, and two commands that overlap are two processes taking
the store's lock in turn.

**With a daemon.** `theourgia serve <store>`, which runs the daemon program
`theourgiad.sc serve <store>`, holds the store open and
answers over a unix socket. A client finds that socket by the same rule
the daemon used to create it, so nothing needs to be told where it is; the
socket path is a link to the daemon's private socket file, and a client
connects through it (see "The socket is a link" under `serve`).
`theourgia.sc` sends an ordinary verb to the daemon when one is there;
when none is, it starts `core.sc --frame` as a child, writes it the request
frame the daemon would have been sent, and reads the child's answer as it
reads a daemon's (the same 32 MiB ceiling; no answer deadline, so the request
waits for the store's lock as `core.sc` does). `core.sc` sends a verb to the
daemon when one is there and answers it in its own process when none is.
Both a daemon's connection and `core.sc --frame` read the frame, judge its
1 MiB limit and its shapes, and dispatch it through `frame.sc`
(`(theourgia frame)`), one reader for both routes.

NEVER: **A plain command starts no daemon.** Nothing is left running after it;
a daemon is started by `serve`, or by the MCP shell for the session it serves.
Answered in a child, a request meets the in-process route's documented
differences: `describe` adds no template clause, the store's lock is waited
for rather than refused `store-busy` after five seconds, the store is read as
it is rather than as last published, `--rev` is refused `no-published-state`
and `subscribe` `needs-daemon`.

NEVER: **The daemon's answer is the CLI's answer, byte for byte.** Both call
the same dispatcher; no verb, answer or error shape exists in one and not
the other. Set `THEOURGIA_LOCAL=1` to skip the socket and answer in
process even when a daemon is running.

**Waiting for an answer.** A client waiting on a daemon gives up on SILENCE, not
on a clock: when nothing has arrived for 30 s since the last byte that moved
(any byte read; while sending, any byte written), it answers
`(error transport-unknown (reason silent) (window 30000) (elapsed <ms>))`, where
`elapsed` runs from the request's first byte sent. The request may have been
carried out; it is never sent again. A send that expires with nothing written is
`not-sent`. There is no total bound: while a request's work reports progress, the
daemon writes one space every 5 s on the connection, and the client strips spaces
before the answer's first byte. The clients that read these keepalives say so by
sending envelope version 2 (`(request 2 ...)`); version 1 gets today's bytes and
no keepalive. The command line, `channel`, the MCP shell and the stream client
send version 2.
- A daemon that predates version 2 refuses it with `(error bad-request (reason
  malformed-envelope))` before dispatch and closes; on exactly that refusal the
  client sends the same request once more at version 1, on a new connection. This
  daemon refuses a version-2 frame it cannot use with `(error bad-request (reason
  malformed-envelope) (version 2))`, which is never retried; a frame of any other
  version gets the refusal without the clause.
- Work that reports progress (each a keepalive's reason): `export-code`, per file
  gathered, per output projected and per file written; `import-code`, per file
  read and per file captured; a commit, per intent applied (a `batch` is not
  counted); a fold, per segment validated and per segment delivered.
- Stated limits: a verb or a step with no progress point goes silent after 30 s
  of work, as before; so does one unit of work longer than 30 s, rendering after
  the last unit, and a request queued behind another (it borrows no progress); a
  loop that keeps reporting progress looks alive. A read the connection answers
  itself sends no keepalive. A subscription never gets one: its silence before
  acceptance ends at 30 s, and an accepted stream may idle for ever.
- The MCP shell answers a tool call whose daemon went silent with the JSON-RPC error
  `-32603` "Core answer unavailable; execution may be unknown" and the data object
  `{"reason":"silent","window":<ms>,"elapsed":<ms>}`; any other lost answer is the same
  error without data.
- A local child (no daemon) has no silence clock, as before.

## Global options

NOTE: **These are accepted by EVERY verb**, and they are here rather than in
each verb's line because repeating them thirty-eight times would say they
were somehow special to each one.

| option | what it does |
|---|---|
| `--store <dir>` | which store. Falls back to `THEOURGIA_STORE`, then `.` |
| `--actor <name>` | who the request is from. Falls back to `THEOURGIA_ACTOR`, then `USER`, then `cli` |
| `--socket <path>` | reach a daemon at this path instead of the default |
| `--wire` | print the answer as one S-expression per line rather than for a person to read |
| `--req <id>` | the request's identity, so a retry is recognised as the same request rather than a second one |
| `--cursor <w:n>` | the position this request is composed against |
| `--help` | answer the verb's usage, `(ok (usage <form>))`, with status 0; no store is opened, created or served and no daemon is started |
| `-h` | the same as `--help` |
`THEOURGIA_WRITER` is the writer a request is for when it names no writer of its own; unset or empty, there is none, and it never falls back to the actor. `THEOURGIA_WIRE=1` does what `--wire` does, for `eval` only.

`THEOURGIA_LOCAL=1` answers in this process even when a daemon's socket
is there. NOTE: It is a debugging path: it skips the daemon rather than
doing something the daemon cannot.

`--store`, `--actor`, `--wire` and `--socket` say where a request goes and are consumed before it is sent, and `--help` and `-h` are answered by the command line itself; a server refuses any of these six in the arguments of a request that reaches it (a raw socket request, or an MCP tool call) with `(error bad-request transport-option-in-rpc (option "<option>") (belongs-to shell))`, naming the first one written. Refusals judged before the arguments' meaning answer first: arguments that do not parse, an unknown verb, a request for another store. As the value of another option either is read as that value; as a positional -- a search's query, say -- put it after `--`. Every MCP tool's description says the tool is bound to one store and actor.

## Writing for agents

A block is the unit of writing: one block should answer one question on its own.
Keep a block under about 800 tokens (roughly 3000 bytes); split a longer one.
Give every block a one-sentence title.
Give every block 3 to 8 keywords, comma separated, with --keywords.
Place a block under the parent its source or subject puts it under, with --under.
Do not rewrite the source bytes: splitting a document must not edit its prose.
Change a block with write and then commit, through a draft, rather than replacing it.
Hold a writer id from one agent at a time: a later session may bind the same id and carry on with its drafts, but two agents writing one draft at once overwrite each other silently.
Record a decision as a block of kind decision, and link each block that implements it with link <block> implements <decision>.
Open a session with commitments --open, which lists the decisions not yet implemented, done or dropped.
Set class with set <id> class inference for what you concluded and did not verify, and with set <id> class external for material from outside; neither is ever treated as a ruling.
To replace a ruling, write the new one and link <new> supersedes <old>; to record that something is wrong, link <evidence> refutes <claim>.
Say what your work rests on with link <work> depends-on <premise>: when the premise changes, the work is marked for review.
After checking that an implementation still carries out its decision, link <impl> implements <decision> again: linking again is how you say you checked.

## Reading a store

Every verb prints one S-expression per item on stdout; the exit code is the verdict.
**Empty output with a zero code is an answer** — no references, no hits, no
differences — and is never an error.

### `read`

    (read <id> ("--md") ("--recursive") ("--ast") ("--writer" <name>)
          ("--working") ("--working-info") ("--signature") ("--cut" <cut>) ("--rev"))

It answers:

    (ok <block> (version "<hash>") (cut <cut>) (versions ((<id> . "<hash>"))))
    (ok (items <block> ...) (versions ((<id> . "<hash>") ...)) (cut <cut>))
    (ok (text "<markdown>") (cut <cut>) (versions ((<id> . "<hash>") ...)))
    (ok (block <id> <entries> (hash "<hash>") (ast <node> ...)) (cut <cut>) (versions ((<id> . "<hash>"))))

What a block says. Without options it is one block as data; `--md` gives its own
bytes — its front matter, its heading line, then its body. A section's heading
line is the one it was written with while that line still spells the section's
level and title, and otherwise the line those fields make, `#` times the level
(a level that is not 1 to 6 reads as 1), a space and the title: so a section
made by `insert` has its heading, and a retitled one shows the title it has --
the line `export-md` and `--recursive --md` write. A datum block has no
markdown: `--md` on one answers `(error not-markdown (id <id>) (mode datum))`.

**The version is the token `--if-unchanged` compares**: the block's hash in the
state that was read, so a caller that read a block can write it back only if
its block hash still matches the one it read. It comes after the block, so a reader of the block
reads what it read before. `--recursive` gives one pair per block in item order,
after the items. A deleted block has no version, read alone or in a subtree.
`--working` answers as it did.

A code block's derived fields -- a text block's `name` and `doc`, read
through the language table, and a datum block's `names` and `name` -- are
read when it is shown. When that reading raises, `read` (one block or a
subtree) and `outline`, which shows its title, are refused as any raise is,
with the block named after the condition:
`(error internal (condition "...") (id <id>))`.

A text-mode code block stores its `src`, and its `doc` is read from it, as
bytes. In a printed answer -- `read`'s, `context`'s `(block ...)` entries, a
daemon's, the MCP shell's -- each is a string when the bytes are exactly
UTF-8 text, a leading byte-order mark kept as the string's first character
(U+FEFF), so the string encodes back to the same bytes; otherwise it stays
bytes, `#vu8(...)`. Only the printing changes: the store, an answer used
inside the process, `export-code` and the definitions index keep the bytes
as stored; `scope`, which reads its copies through a daemon when one
serves the store, stores a text-mode copy's `src` as the string's bytes
again; and `query`'s `field` relation answers the stored value.

**The receipt: which state was read, and which version of each block.** A read of
the committed store ends with `(cut <cut>)`, the applied cut of the state it read
(for `--cut`, the state at that cut), and `(versions ((<id> . "<hash>") ...))`,
one pair for every block whose content the answer shows or whose id it lists as a
result, in order of first appearance and each once; a block that cannot be hashed
is `(<id> unavailable (reason ...))` and a deleted one is left out. Both come after
the answer's own clauses, so a reader of what came before reads what it read
before. `read` (plain, `--md`, `--recursive`), `refs`, `commitments`, `tasks`,
`names` and `uses` carry both; `search`, `grep` and `whereis`, which already said
their cut, add the versions; `outline` and `reach` answer structure and carry the
cut only. The receipt names the state the rows were read from: a request handed
a state (the daemon hands each request its published one) is answered from it,
except `search` and `grep`, which read the store themselves and answer what a
fresh read of it gives -- rows and receipt alike. A clause added after the verb
has answered, `(incomplete ...)` today, follows the receipt.
A working read, a draft listing, `log`, `diff`, `conflicts`, `check`,
`diagnostics`, `describe` and the exports carry none. The human output of every
verb is unchanged except for the two printed whole, plain `read` and `reach`,
whose human output shows their clauses. A block whose value is nested too
deeply to hash is still read; its version is `(version unavailable (reason ...))`,
as a write's state section says when it cannot describe a block.

`--signature` answers the signature an editor supplied for the block (see
"Derived data from an editor"):

    (ok (signature "<text>") (stale <n>) (via (<tool> "<version>" "<languageId>")))
    (ok (signature absent) (stale <n>) (via))

from the committed store's facts, or with `--working` from the writer's own
facts judged against its working view; with no table at all it is
`(ok (signature absent))`. A fact that no longer matches what it was computed
from is not used, and `(stale <n>)` counts those about this block. `--signature`
with `--md`, `--recursive` or `--working-info` is refused with
`(error bad-request incompatible-signature-options)`.

A file-level block holds almost nothing of its own: its body is the front matter
and whatever sits above the first heading, which in most documents is nothing at all.
`--recursive` asks for the subtree instead — the block and every block under it,
in document order. `grep --under` searches exactly the same blocks: both ask one
walk of the outline, which stops at nothing. With `--md` as well, that is the
document: for a **top-level** document, the same text `export-md` writes to the
file, from the same renderer, so a read and a round trip cannot disagree.

A document is a top-level block of kind `doc`. A block of kind `doc` under another
block is a shape the write path refuses to create — `insert`, `move` and `set`
answer `(error doc-must-be-top-level (parent <id>))` — but one can arrive from
history written before that rule or from another store. When one does, nothing
treats it specially: `read --recursive`, `grep --under` and `export-md` see a
block like any other under its parent. `export-md` writes its title and body
into the file of the top-level document above it when that document is
written; when there is none, or it is not written, the block goes with it and
is counted in `skipped` like any other. Two places tell a reader it is there:
`conflicts` reports it as `nested-document`, and if its body was written and it
holds front matter, which has nowhere to go in the middle of another document's
file, the export answer names it under `fields-not-written` (see `export-md`).
Asked for on its own, `read <it> --md` still gives its front matter.

A section asked for on its own does not carry the document's front matter, which
belongs to the document. Its body carries the blank line that separated it from
whatever followed in the file, so a subtree lifted out of the middle of a document
ends with one — put it back where it came from and the file is reproduced exactly.

Neither `--md` nor `--recursive` takes a value and both are stripped before the id
is read, so the two orders are the same request.

**`--ast` gives a block's body as a parsed tree**, for a program that renders or
edits store content without parsing markdown itself. The answer is `(ok (block
<id> <entries> (hash <h>) (ast <node> ...)) <validity> <receipt>)`: `<entries>`
are the plain read's record after its id, as it prints them (`(deleted . <bool>)`,
`(fields ...)`, `(position <parent> . <ord>)` or `(position conflict <n>)`,
`(edges ...)`), so a field or a position in conflict prints its conflict form;
`<h>` is the block's version, `(unavailable (reason ...))` when it cannot be
hashed, or `#f` for a deleted block; the validity clause is the plain read's;
and the receipt is every read's. With `--recursive` it is `(ok (items (block ...)
...) (versions ...) <listed validity> (cut <cut>))`, the items in the order
`read --recursive` gives, a deleted block absent from the versions. `--cut`
reads the tree as it was at the cut, references included. `--ast` with `--md`,
`--working`, `--working-info` or `--signature` is refused with `(error
bad-request incompatible-ast-options)`; the refusals of `--cut` and `--rev` come
first, and with `--rev` an answer gains its `(rev ...)` as any read does.

The tree is the body of a block of a kind the markdown projection writes
(`doc`, `section`, `decision`, `task`): its `src`, without the front matter or
the heading line, which are fields. A `src` stored as bytes
is read as `--md` reads it. A deleted block, and a block of any other kind,
answers `(ast #f)`; a block of those kinds whose `src` is not text (bytes that are not
UTF-8, or a value in conflict) answers `(ast #f (note src-not-text))`. The block
nodes are `(para (span s e) <inline> ...)`, `(list <ordered?> <start> (span s e)
(item (span s e) <block> ...) ...)`, `(code <fence> <lang> "<text>" (span s e))`,
`(quote (span s e) <block> ...)`, `(hr (span s e))` and `(raw-md "<text>" (span s
e) (refs <ref> ...))`, which keeps whole what the parser does not take apart (a
table, an HTML block, a footnote, a four-space indented code block). The inline
nodes are strings, `(em <inline> ...)`, `(strong <inline> ...)`, `(code
"<text>")`, `(link "<href>" <inline> ...)`, `(br)` and a reference, `(ref
"<lexeme>" "<key>" <target> (span s e))`: the lexeme as written (`[[X|shown]]`),
the key with a `|display` part dropped and a trailing `.md` removed, and the
target the id of the LIVE block it names, or `#f`. A target is resolved in the
state the answer was read from by two spellings, each with a leading `ent:`
removed: the bracket text with its `.md` kept, then the key; so `[[X]]`,
`[[X.md]]`, `[[X|shown]]` and `[[ent:X]]` all name a live `X`, and a block whose
id itself ends in `.md` is still reached. A deleted block is never a target. In
text, `&lt;`, `&gt;`, `&amp;` and `&#13;` read as `<`, `>`, `&` and a CR. A link
is `[text](...)` with what is inside the parentheses read by CommonMark's
grammar: a destination (`<...>`, or a run with no space or control character
whose parentheses balance, at most 32 deep), then, after a space, an optional
title in `"..."`, `'...'` or `(...)`. Its href is the raw text between the
parentheses, title and escapes included. Where the grammar fails there is no
link: a bracket followed by a parenthesised phrase with spaces, `[x](a
phrase)`, is text. A code span opens at a run of backticks, the whole run, and
closes at the next run of exactly as many; its text is what lies between, kept
as it is, a backslash included. A run with no such closer is text, every
backtick of it, and the text after it is read on. A backslash before a
backtick makes that one backtick text, and the backticks after it may open a
span.

**Spans.** Every block node and every reference carries one `(span <start>
<end>)`: half-open byte offsets into the UTF-8 encoding of the block's `src`,
never into a part of it. It comes right after the node's scalar elements and
before its children, so a reader that knows a node's arity finds it at a fixed
place, and one that does not takes the first element headed `span`. A block's
span runs from the start of its first line to the end of its last line's
terminator, container prefixes (a quote's `> `, an item's marker and
indentation) and interior lines included, and a last line with no terminator
ends at the end of `src`. A blank line between two blocks is in neither; one
between two items of a list is in the list and in neither item. A child's span
lies within its parent's. A reference's span runs from the first byte of `[[`
to the byte after `]]`, counted on the `src` as written, before escapes and
entities are decoded, so a reference that crosses a line inside a quote covers
the `> ` between. Strings, `em`, `strong`, `code`, `link` and `br` carry none.

**`raw-md` is verbatim**: its text is exactly the bytes of its span, CRLF and
every container prefix kept, and a last line with no terminator keeps none. Its
`(refs ...)` are the references in it, found as in a paragraph and resolved the
same way; an indented code block's is empty. Nothing inside code -- a fence, a
fence in a quote, indented code, a code span, one that spans lines included --
and nothing after a backslash is a reference. The printer writes a `raw-md`
text as it is, so one built by hand inside a hand-built quote or item carries
its own `> ` or marker.

**Printed back**, a reference by its lexeme and the spans left out, a parsed
tree parses to the same tree, spans set aside and each `raw-md` text given a
final LF if it had none. The printer escapes what would read as something else:
a line that is blank, or indented four or more where text begins the line,
takes a backslash first (one a code span or a reference's lexeme begins is left
as it is, since the parser keeps it in the paragraph), a marker
at a line's first character after spaces and tabs (a bullet, an ordered
marker's `.` or `)`, `>`, `~~~`, an hr, `|`) is escaped, the last space of two
or more before a line end inside a paragraph is escaped, and a CR an LF follows
is written `&#13;`. Two lists of the same kind in a row are printed with two
blank lines between them, at the top level and in a quote, so they read back as
two. There are two known exceptions. An item whose line carries a marker of the
other kind before its own (`- a` then `  1. - b`) parses to an item holding a
nested list that no print spells back, and reads back as two items. And an `em`
or `strong` holding a literal `*` or `_`, or nested in another, may not print
back: the parser's own defect, since find-delim takes a delimiter after a
backslash and closes at the first eligible run.

**The grammar grows**, and a reader of `--ast` pins the shape it read:
resolution by a document's name as well as by id is to come.

**`--working` reads the writer's own view**: the committed store with that
writer's drafts laid over the blocks they cover. `--writer` names whose;
without it the writer is the one this caller was given. A block with no
draft still reads as committed in the same answer -- the overlay replaces
the blocks it covers, not the view. `--working-info` adds what the view
is made of rather than changing what is read. `--working` or `--working-info` with `--md` or `--recursive` is refused with `(error bad-request incompatible-working-options)`.
The view holds the writer's new files and hides its deleted ones (see
`commit`): a new file's holder, named by its provisional id, reads as a
committed file holder reads, `""`, its bytes being its pieces', and a piece,
`<provisional>/<K>`, as its bytes; `--working-info` on either answers the
projection with the version the view names it by, the draft's cut and
`based-on` `#f`, a new block having no baseline. A block of a file the writer
deletes is `(error unknown-id <id> (reason deleted-in-working) (holder
<holder>))`.

**`--rev` names the publication the answer was built from**, for a program that
follows the store with `subscribe`: an `ok` answer gains `(rev <n> (daemon
"<token>"))` after its other clauses, where `<n>` is the daemon's publication
number and `<token>` the daemon's incarnation, the same pair a change frame
carries. Only a daemon has publications: on the local route, or for a state no
daemon published, it answers `(error bad-request (reason no-published-state))`.
It is refused with `--cut` (`incompatible-cut-options`) and with `--working-info`
or `--signature` (`incompatible-rev-options`); with `--working` it names the
publication under the writer's draft. An answer that carries a rev is printed
whole, as `--wire` prints it, in either mode.

**`--cut` reads the block as it was at a causal cut**: a tag name or a cut written
out as `(("writer" . 12) ...)`, as `diff` takes them -- typically an entry's `cut`
from `log`, which is the store right after that event. The answer is the one a
read gives without `--cut`, over the state at that cut, `--md` and `--recursive`
included; a block that did not exist yet answers `unknown-id`, and at the empty cut
`()` every block does. An event's `cut` from `log` holds the event and its premises
and nothing else (its `past` holds the premises alone), so a writer the event did
not depend on is absent from it whatever its clock said; a cut written out by
hand holds whatever it names, provided every event in it has its premises with it.
The cut is judged as `diff` judges it: a name no tag has answers `unknown-tag`, an
unsettled tag `tag-unsettled`, and a cut naming an event not yet received, a writer
twice, or an event without its premises `(error cut-unavailable (cut cut) (reason
not-received|duplicate-writer|not-closed))`. Each such read replays the log from
its beginning to the cut. When the replay does not reach the cut that was judged
-- a record in it was set aside as a writer's fork between the judgement and the
replay -- the read is refused `(error cut-moved (asked <cut>) (served <cut>))`,
naming the cut asked and the one the replay reached, and never answers ok for a
cut it did not serve. Through the daemon, a cut naming an event another
process wrote after the daemon last read the store is answered: the daemon
reads the store again first. An event written after that check may not be
seen by this request (`not-received`); it is answered once the daemon has read
the store again. If that reading fails, the daemon keeps answering from what it
had read before. `--working`, `--working-info`, `--writer` and
`--signature` ask about a writer's draft or an editor's present facts and are
refused with it: `(error bad-request incompatible-cut-options)`. The version is the
block's version AT the cut; given to `--if-unchanged` it is refused unless the
block has not changed since. When a writer cannot be read, the answer's
`incomplete` clause names it as every read's does, even when that writer is not in
the cut.

### `refs`

    (refs <id>)

It answers:

    (ref (from <id>) (rel <rel>) (via link|md))

A text reference's rel is always `ref`. Rows are ordered by the referring id, then by rel. An id the store does not know is refused with `(error unknown-id <id> (nearest ...))`.

What points **at** this block, from the two places a reference can live. A `link`
record is an edge someone wrote and `unlink` removes it; a reference in the text is a
sentence, and nothing removes it but editing the sentence. Each line says which it
came from, and they are never merged: you can unlink an edge, you cannot unlink a
sentence. Text references are derived at read time rather than stored as edges,
because materialising them would give one fact two suppliers that can then disagree.
A text reference is a reference node of the block's parsed `src`, as `read --ast`
answers it, a `raw-md`'s included: one inside code, a code span that spans lines
included, or after a backslash, is none.

A block's own out-edges are not references to it; those are part of what `read`
returns about the block.

A third place is an editor's: the calls it supplied (see "Derived data from
an editor"). Those rows come after the store's own, and their via is the
provenance that supplied them:

    (ref (from <id>) (rel calls) (via (<tool> "<version>" "<languageId>")))

Once a calls table was read the answer carries `(stale <n>)`, the supplied
calls into this block that were dropped because what they were computed from
has changed, and `(via ...)` for the rows it shows.

### `reach`

    (reach <id> ("--rel" <rel>) ("--depth" <n>))

It answers:

    (ok (reached ((<id> <depth>) ...)) (stale <n>) (via ...))

The blocks this block reaches over the edges an editor supplied under
`<rel>` (`calls` when not given), following them outward, up to `<n>` hops
(1 when not given). The block itself is at depth 0; every block is listed
once, at the fewest hops that reach it, so a cycle ends. An edge written with
`link` is not followed: those are `refs`' to show. A relation no supply
produces edges of -- today every name but `calls` -- is refused with
`(error unknown-relation (rel <rel>))`. Once a calls table was read,
`(stale <n>)` counts the supplied edges out of the blocks the walk went on
from that were dropped because what they were computed from has changed,
and `(via ...)` names the provenances of the edges that reached a block;
with no table the answer is `(ok (reached ((<id> 0))))`.

### `search`

    (search <query> ("--all") ("--all-validity"))

It answers:

    (hit <id> <score> "<snippet>" (fields (<field> ...)))
    --all           every hit, not just the best ten
    --all-validity  superseded and refuted blocks too (see "Class and validity")

The fifth part names the fields THIS block matched in. It is not the
`fields` of the `scanned` clause, which names the fields the search read and
is the same for every answer; this one differs from block to block and is
always a subset of it.

Ten hits come back unless `--all` is given, and when there are more the
answer carries

    (truncated (hits <n>))

with `<n>` the number not shown. The count is named for the same reason
grep's is: a bare number after a clause name means whatever the verb decided
it meant.

Whitespace splits the query into tokens and **every** token must hit. A hit is a
case-insensitive substring, so `cat` finds `concatenate`.

Text is compared after normalising: NFKC, and a space written at every boundary
between CJK and Latin characters, so a CJK word typed against a Latin one is the
same query as the two with a space between them. A CJK token of two characters or
more is matched by its bigrams, which finds more than a plain substring would.

Each field scores in two tiers: a hit that begins a word — at the start, after a
non-word character, or at a camelCase seam — outranks one buried inside a longer
word. Keywords score 4 or 3, title 3 or 2, src 2 or 1. A name a block defines is
not prose and scores above all of them TOGETHER: 12 for the whole name, 10 for a
name that begins with the query. A match in `doc` or in the printed body of a datum
scores 1, so the most a block with no name match can reach is
keywords 4 + title 3 + src 2 + doc 1 + body 1 = 11. An exact definition is above
that; a prefix match ties with it and the tie is broken by id, which is the
intended answer -- a name that merely BEGINS with the query is not obviously a
better result than a page about the query.
Fields are counted once each however many times they match.
Order is score descending then id ascending — total, so two runs over one store agree.
The query is only ever text: nothing in it reaches a numeric parser.

Keywords an editor supplied (see "Derived data from an editor") are
searched only for a block with no keywords of its own author's, and score as
src does, 2 or 1, below any author's keywords; a hit found there names
`derived-keywords` among its fields. When a table of such keywords was read,
the `scanned` clause names `derived-keywords` too, and the answer ends with
`(stale <n>)`, the keyword facts it could not use, and `(via ...)` for the
keywords behind the hits it shows.

Only a `code` or `library` block has names at all -- a name is something defined
or carried, not a field anyone may set -- so `search` and `whereis` ask the same
question of the same blocks. A deleted block is not searched: the set of blocks
that exist is the outline.

#### What a `--wire` answer says about the scan

`search` and `grep` carry, after their items, the cut they read as `(cut ((<writer> . <seq>) ...))` and then:

    (scanned (blocks <n>) (fields (<field> ...)) (unreadable-blocks <m>))

`<n>` is how many live blocks THIS answer looked at, which is not always how
many the store holds: a query with no tokens looks at nothing and says `0`
over a store full of blocks, and `grep --under` counts only the subtree it
was given. `<m>` is how many of those `<n>` held text that could not be
decoded, counted once per block however many of its fields were affected.
`<m>` is a fact about THIS answer; it does not accumulate. The clause names
its unit because a bare `unreadable` could as easily have counted lines,
fields or bytes. A leading UTF-8 byte-order mark is text, so a block
`import-code` stored with its mark is read and is not counted. `check`
names the blocks under `undecodable-text`.

A successful `whereis` carries `scanned` without `unreadable-blocks`: it
consults the definitions index rather than reading block text, and a count
that could only ever be zero would point a caller at something playing no
part in the answer. A `whereis` that does not know the name answers an error
with the nearest names it does know, and carries no `scanned` at all.

When `search` finds nothing it also carries

    (coverage (defs (names <n>)) (names-from (datum lexical)))

`<n>` is how many names the definitions index holds. Zero beside a non-zero
`blocks` is the ordinary case for prose, and it has **two** sources this
answer cannot tell apart: a store with nothing nameable in it, and a store
whose nameable blocks could not be read -- the index guards each block and
contributes no names for one it could not parse. Naming the second is
scheduled work; until it lands, `(names 0)` does not say which of the two it
is. Whether a block is nameable is decided by what is IN it, not by the flag
it was imported with. `grep` gets no `coverage` clause -- it consults no
index, and
`scanned` already says what it looked at.

None of these clauses appear without `--wire`. The human rendering of an
answer with items writes the items and nothing else, but for the `(excluded ...)`
line when validity left out every hit (see "Class and validity" below) and an
`(incomplete ...)` line.

### `grep`

    (grep <pattern> ("--under" <id>) ("--all") ("--all-validity"))

It answers:

    (match <id> <line-no> "<text>")
    --under <id>    only the block given and what is under it; an id that names no block matches nothing
    --all           no limit on how many lines come back
    --all-validity  lines of superseded and refuted blocks too

`search` finds blocks; `grep` finds lines. It prints every line of a live
block's text that contains the pattern, in outline order, with the number of
the line within that block.

The pattern is **literal**. A `.` matches a dot and nothing else; there is no
regular expression syntax here.

Matching ignores case. The text searched is a block's `src` together with the
`doc` and the printed body derived from it, in that order, and the line number
counts through that sequence. A block whose body is a datum (one imported with
`--datum`) is read as `export-code --datum` prints it: its body first, line by
line as the printer breaks it, numbered from 1 in the printed body, then its
`doc`. Characters past ASCII are read as themselves: grep finds the text as
written, where the exported datum file spells it with escapes (`\x...;`), and
so a body holding them may break a line elsewhere than the exported file does;
an ASCII body reads the export's lines.

Two limits keep one block from crowding out the rest: at most 20 lines from any
one block, and at most 200 lines in all. When either applies the answer carries

    (truncated (lines <n>) (blocks <m>))

where `<n>` is how many matching lines were not shown and `<m>` how many blocks
matched without a single line of theirs appearing. `--all` removes both limits.
The counts are named because a bare number after a clause means whatever the
verb decides it means, and a reader takes clauses by name.

Both `grep` and `search` are answered against the same blocks: a deleted block
has no lines.




### `whereis`

    (whereis <name> ("--all-validity"))

It answers:

    (def <id> (library <lib>) (name <sym>) (kind code))
    (export <lib-id> (library <lib>) (name <sym>))
    --all-validity  records in superseded and refuted blocks too

Says where a name is. A `def` record is a block that defines it; an `export` record
is a library that carries it in its export list, which means this library re-exports
the name and the definition is somewhere else — possibly in another package
entirely. Definitions come first.

The name must match whole and EXACTLY: these are Scheme identifiers, where two
spellings that differ by case are two different names, so
the lookup does not fold case. A name given in the wrong case is refused like any
other name that is not there -- and the right spelling comes back under `nearest`,
first: a name equal to the query but for case leads the list, and the prefix and
containment matches below ignore case, so `CRC32-HEX` offers `crc32-hex` even
though six letters differ.

A name that is nowhere is refused with `(error unknown-name <name> (nearest ...))`,
naming up to five of the closest names it does know: those sharing a prefix first,
then those containing the query, then those within a couple of typing errors.

### `log`

    (log (<id>))

It answers:

    (entry (event <writer> <seq>) (ts <ms>) (actor "<name>") (verb <verb>)
           (cut ((<writer> . <seq>) ...)) (past ((<writer> . <seq>) ...)))

`verb` is the RECORD's verb -- `put`, `set`, `move`, `del`, `link`, `unlink`,
`plan` and the others the log holds -- not the command that wrote it: `insert`
and `import-md` show as `put`, and a `commit` as its `plan` followed by the
records it planned (a `set` for a draft of a block's text).

What this store has applied, in the order it was delivered. `cut` is the causal cut
right after the event and `past` the one right before it: the event's premises,
each with its own premises, and nothing a writer did without depending on it.
`read <id> --cut <cut>` gives a block as the event left it, and `diff <past> <cut>`
what the event changed. Given an id, only the
records that **named** that block: a record whose premises mention it has not touched
it, and neither has one whose text mentions it.

This verb replays the whole log rather than reading from the snapshot, and is
therefore the slow one. Two facts force it: the timestamp and actor exist only as a
record is delivered, and a snapshot-seeded read never delivers what the snapshot
already covers — which would produce a log that silently began in the middle.

### `tag`

    (tag (<name>) ("--premises" <datum>))

With a name, binds it to the cut this store has **applied** — not the frontier it has
discovered, which would name records no reader of this store could produce. The cut is
taken before the record exists, so a tag is never inside the cut it binds, and an edit
written afterwards does not move it. It is a write, and answers as one, with the cut it
bound, taken from the record it wrote:

    (ok (events ((<writer> . <seq>))) (state ()) (cursor (<writer> . <seq>)) (replay #f) (cut ((<writer> . <seq>) ...)))

A repeated request (`--req`) answers as any replay does, `(ok (replay #t) (event (<writer> . <seq>)))`,
without the cut: the listing below gives it while the record is still the name's.

Without a name, lists what is bound: an item a name, or an item each binding of a name
written concurrently:

    (tag (name "<name>") (cut ((<writer> . <seq>) ...)))
    (tag (name "<name>") (cut ((<writer> . <seq>) ...)) (event <writer> <seq>) (unsettled #t))

The listing is what is bound now. Every tag record stays in `log`, as an entry of verb
`tag` with its event; the cut an earlier record bound is the one its own answer carried.
Writing a name again supersedes the earlier tag
**causally**: a session that had seen the first wins, while two written concurrently
both stand and are reported as unsettled with their event ids rather than with a
winner chosen here. Both records remain in the log either way; a tag is not a
uniqueness constraint.

### `diff`

    (diff <cut> <cut>)

It answers:

    (added <id>) | (removed <id>) | (changed <id> <field>)

Each side is a tag name or a cut written out as `(("writer" . 12) ...)`. Two states
are built by reading to each cut — not the current state with something subtracted,
because the only way to know what the store said at a moment is to read it then.

The projection is title, src, level, parent, ord and the edge set: a tombstone is
`removed`, and an edge-set change is `(changed <id> links)`. Comparing only the scalar
fields would call two states identical when an edge had moved.

Both cuts are judged and then replayed, and each replay is asked again, as a read at a
cut is: a record set aside between the judgement and the replay stops the replay short
of the cut, and the diff is refused `(error cut-moved (cut from|to) (asked <cut>)
(served <cut>))` rather than compared against a state it did not reach.

A cut literal is parsed by shape and never handed to `read` — the reader implements
the whole numeric syntax, and `#e` with a large exponent asks it to build an integer
of any size from eleven characters of argument. A cut this store cannot reach is
refused as `(error cut-unavailable (cut from|to) (reason ...))` rather than truncated to the part it can reach. A name that is not a tag is refused as `(error unknown-tag <name> (cut from|to))`, and a name whose tags are unsettled as `(error tag-unsettled <name> (cut from|to))` rather than resolved to one of them.

### `position`

    (position)

It answers:

    (ok (position (<writer> . <n>)))

The local log writer's last sequence: the writer whose log this store appends to here,
and the sequence of its last record, 0 before its first. Where a live writer's
`owner.sexp` names this copy's instance, that one is the local writer: a writer copied
in from another checkout, whose owner names another instance, is passed over (see
`adopt`). It is read from the load's
own discovery, with no write. It is the way to get a `--cursor` for a tracked request
(*Requests and replay*): the cursor names the LOG writer that appends the request's
records, so the cursor for `commit --writer <D>` is this writer's position, not D's,
whatever draft writer D is. Nothing defaults a cursor from it; `--req` still needs
`--cursor`. A store with no local writer it may write as -- none, every one retired, or
the only one unreadable -- is refused `(error no-local-writer)`, with the load's
`(incomplete ...)` beside it when a writer could not be read.

### `locate`

    (locate <path> ["--writer" <name>] ["--cut" <cut>] ["--bytes" <s:e>] ["--lines" <a:b>] ["--hunk" <hunk>])

It answers:

    (ok (items (block <id> <start> <end>) ...) (cut <cut>))

The blocks of a text file that a range of its bytes touches, in document order, each
whole with its own span. The coordinates are the file's RAW bytes -- its children's srcs
run together, what `export-code --raw` writes -- so a range read off a raw export, or a
diff of one, means the same bytes here. Give exactly one view, as `export-code`: `--writer
<name>` (that writer's working view, which is the head when it has no drafts; the answer
adds `(working #t)`) or `--cut <cut>`, a tag or a cut literal. And at most one range;
with none, the answer is every block the file is made of, in file order, zero-length
blocks included, their spans tiling the file from 0 to its length (the file block itself
is not an item, as it never is):

- `--bytes s:e`, the half-open interval [s, e), 0 <= s <= e <= the file's length;
- `--lines a:b`, 1-based and inclusive, from the start of line a to the end of line b with
  its LF. A file ending in LF has no empty last line: `a\n` is one line, an empty file none;
- `--hunk <text>`, one unified-diff hunk (`--hunk -` reads it from standard input). Its
  first line must be the header `@@ -N[,M] +P[,Q] @@`, and its OLD side is used: `-N,M`
  is lines N to N+M-1, `-N` is `-N,1`, and `-N,0` is the empty range just after line N
  (before the first line for N = 0). It is meaningful at the cut the diff was taken
  against, so pass that cut. The old side includes the hunk's context lines, so a
  default diff names the blocks its three lines of context touch as well; a diff taken
  with `-U0` names only the changed lines, one hunk each. Text before the header refuses
  `(error not-a-hunk)`, a second header `(error one-hunk-only)`; the body is not read.

The bounds come first: a range outside the file is refused `(error range-outside (bytes
<length>) (lines <count>))` before any block is looked at, so a file with no children
answers no item for 0:0 and is refused for 1:1. A nonempty range answers every block it
intersects -- an edit crossing a boundary is the list of blocks it touches, each to be
rewritten whole -- and a zero-length block strictly inside it. An empty range answers
every block that STARTS at its offset (several zero-length blocks and the block after
them, all of them, so the caller chooses), the block it lies strictly inside, or, at the
file's end, every block that ends there: an insertion before a block belongs to that
block, an append to the last one. This is the opposite of a cursor's rule elsewhere,
which gives an offset to the block ending there.

A path no file block holds is refused `(error unknown-path <path>)`; one held by a file
that is not text mode `(error not-a-text-file <path>)`; a file the export would refuse,
with the export's own refusal. The answer reports no versions.

### `changed-files`

    (changed-files <cut> <cut>)

It answers:

    (ok (items (path <path> content|added|removed) ...) (from <cut>) (to <cut>))

The files whose exported bytes or presence differ between two cuts, sorted by path:
`content` when the file is at both and its bytes differ, `added` when it is only at the
second, `removed` when it is only at the first. What is compared is what `export-code
--raw` writes: each text file's children's srcs run together. So a title, a level, a
link or a language changes no file; two src edits that cancel across a block boundary
answer nothing; a rename is the old path removed and the new one added (a file's mode
cannot change once set, `set` refuses `mode-mismatch`, so a text file leaves the
projection only by a path or a deletion); and an empty file is present, not missing. The
projection is the TEXT one only: a datum library (`import-code --datum`) is not in it, so a
change to one -- a form's body, an added or removed form -- answers no item, and an empty
`(items)` over a datum store does not say nothing changed. To see such a change, write
`export-code --datum --cut <cut>` at each of the two cuts and compare the files. Each
side is a tag name or a cut written out, read as `read --cut` reads one, and `from` and
`to` name the cuts served.

A history the store could not read in full refuses it as it refuses `export-code`,
`(error incomplete-reduction (notes ...))`. A path the export cannot write is refused
with the export's own reason -- `(error projection-invalid (reason unsafe-path))` for a
contested or unsafe path, `duplicate-path` for two files at one path -- and a set of
paths that cannot form a tree, one path a directory of another (`x` and `x/y`; `ab`
and `abc` are fine), is refused `(error projection-invalid (reason path-collision)
(paths <p> <q>) (cut from|to))`.

Paths a volume would merge are not refused here, since a case-sensitive volume keeps
them apart; the answer marks them, each clause only when it has a group:
`(case-ambiguous ((<spelling> ...) ...))` for paths or directories equal under a
per-character simple case fold of their raw spelling (what a volume that folds case
alone merges: `A` and `a`, `A/x` and `a/y`), and `(normalisation-ambiguous (...))` for
those equal in NFC with different bytes (an NFD and an NFC spelling of one name). A
volume insensitive to both merges by the NFC of the case fold of the NFC, which no mark
carries: a consumer that knows its volume is both computes that key itself. Chez's
Unicode tables may differ from a volume's.

### `describe`

    (describe)

What the verbs are, what each is for, and the protocol for writing. Answers

    (ok (verbs (<verb> (usage <form>) (description <text>) (protocol <bool>) (route <route>)) ...)
        (protocol "<the writing protocol>"))

for something that has to ask rather than be told: the MCP shell builds its
tool list from this, so a tool description and the verb it describes cannot
drift apart.

It reads a table and runs nothing. NEVER: In process it does not open the store, take a lock
or write a byte. When the store has a template, the daemon adds `(template (roots ...)
(relations ...))` from the state it publishes; there describe is a read like any other, which may
check the store's files for a change made from outside and reload, and never writes. The in-process
route does not open a store to describe it.

NOTE: **The table needs no store; asking a daemon for it does.** Answered in
process — which is what `theourgia describe` does when it runs the server
locally — it works with no store at all. Asked over a socket, the request goes
to *that store's* daemon, and a daemon for a store that does not exist cannot
start: the answer is then `(error store-not-found (store <path>))`, relayed
from the daemon. The two are not in conflict; they are different questions,
and this paragraph exists because the first sentence on its own read as a
promise the second breaks.

Each entry also carries `route`, which says who carries that verb out:
`daemon` for a verb a client sends over the socket, `local` for one the client
runs in its own process, `child` for one run by `core.sc` as a child of the caller (the
command line execs it, the MCP shell runs it as its child). `init` is `local`, because it is what creates the
store there would otherwise be nothing to send to; `eval` is `child`.

The `protocol` flag on an entry says that verb's description carries the
writing protocol text. It is set on `insert` and `write`. NOTE: It does not mean
"this verb changes the store" — `set` does that and is not marked.

### Verbs added as data

`commitments`, `tasks` and `template` are not in the core's own table: each is an entry in
`(theourgia extensions)`, registered by `theourgia` and the daemon before a request is parsed, and
its library is loaded only when the verb is called. An entry is

    (verb usage description protocol? daemon value-options flag-options (library . name) [declaration])

and a registered verb's route is always `daemon`. The optional last field says what the verb does
with a load that could not read a writer: `accept` (the default: it answers and its answer carries
`(incomplete ...)`), `refuse` (it refuses such a load, as `export-md` and the other verbs that write
from what they read do), or `(refuse <action> ...)` (it refuses only when its first argument is one
of those actions: `template` declares `(refuse "apply")`). Any other value, for example `maybe`, is
refused when the entry is registered.

### `conflicts`

    (conflicts)

It answers:

    (conflict <id> cycle|unplaced) | (orphan <id>) | (pending (event <w> <seq>) (missing <w> <seq>))
      | (nested-document <id>) | (relation-contested <name> (candidates (<value> <w> <seq>) ...))
      | (rule-contested <name> (candidates (<value> <w> <seq>) ...))
      | (derive-contested <name> (candidates (<value> <w> <seq>) ...))
      | (duplicate-path <path> (ids (<id> ...)))
      | (unknown-verb (event <w> <seq>) (verb <v>)) | (malformed-record (event <w> <seq>) (reason ...))
      | (cut <writer> <path> <kind> <after>)

A record this build does not understand, or cannot apply, is listed with its event; a writer whose history was cut by damage is listed once as `cut`. A relation name whose declarations disagree is listed as `relation-contested` with every surviving declaration (see [`relation`](#relation)), and a rule as `rule-contested` (see [`rule`](#rule)), and a stored relation as `derive-contested` (see [`derive`](#derive)).

What the store holds and cannot show: blocks in a structural conflict, blocks whose
parent was deleted or never arrived, and records still waiting for premises. A record
waiting on several premises is listed once for **each** — stopping at the first would
send an operator to fetch one record and leave them where they started. A section with
nothing in it prints nothing. A path that two alive datum libraries, or two alive text
files, both hold is listed as `duplicate-path` with every id that holds it: an export
would write both to one file, and refuses.

The structural conflicts are read from the same place `outline` reads them, so the two
cannot disagree; `outline` prints the mark as a fourth column on that row.

### `commitments`

    (commitments ["--open"] ["--all"] ["--drifted"] ["--since" <cut>] ["--under" <id>])

A decision is a block of kind `decision`, and it is owed until it is discharged in
one of two ways: a block implements it, said with

    theourgia link <impl> implements <decision>

(the implementation is the source, the decision the target), or its `status` field
reads `done` or `dropped`. `status` is read leniently, as the symbol or the string
(`set` writes strings, `batch` may write symbols); any other value, a conflict or
no `status` at all leaves the decision open, and the answer says which. An edge of
another relation does not discharge it, and neither does an `implements` edge whose
source block was deleted: the answer names that source under `implementer-deleted`.

Time is a cut, never a sequence number. A decision's **origin** is the cut just after
the write that created the block. An implementation has **drifted** when its content
changed since the edge, as "Class and validity" below defines it: no single `implements`
link of it, and no single content write of the decision, was made by a writer who had
seen all of the implementation's current content. Its content is every field except the
bookkeeping ones -- `status`, `batch`, `keywords`, `class` and `slug` -- which say where a
block stands, not what it says: a task set to done after it was linked has not drifted,
and moving a block or linking to it is not a change either. Two writers who each saw a
part of the change do not make one who saw all of it. Editing the decision having seen
the change, or linking again, attests anew. A draft that is not committed is not a
change. Which decisions are discharged, who implements them and who has drifted are
read from the one provider that also answers validity.

By default it lists the open decisions; `--all` lists every decision. `--drifted`
keeps those with at least one drifted implementation, `--since <cut>` those whose
origin the cut does not cover, and `--under <id>` those in that block's subtree, the
block included (an unknown id answers `unknown-id`). In a store with a template, the
decisions listed by default are those under the root the template names for commitments
(`design` in the project template), and the answer ends with `(scope <root-id> (outside <n>))`,
n being how many rows the same request would list with `--under root` that this answer does not;
`--under root` lists the whole store. In a store without
a template nothing is narrowed and no scope item is added. Oldest origin first: decisions
whose origins are not ordered against each other are listed in a fixed order and say
so under `concurrent-with`. It answers:

    (decision <id> (title "<t>") (status <s>) (origin <cut>)
      (implemented-by (<impl> <cut>) ...) [(drifted (<impl> <cut>) ...)]
      [(implementer-deleted <impl> ...)] [(concurrent-with <id> ...)])
    (skipped <id> <reason>)

The cut beside an implementation under `implemented-by` is when it was linked; under
`drifted`, when it last changed. A block that looks like a decision but cannot be
read as one is not left out silently: it is listed as `skipped`, with the reason, under
every option, for example a kind spelt as the string `"decision"`
(`kind-not-a-symbol`) or a block that a `set` or `move` named but nothing created (`no-origin`). The verb writes
nothing.

### `tasks`

    (tasks ["--status" <status>] ["--batch" <batch>] ["--under" <id>])

Lists the blocks of kind `task`: by default those under the root the store's template names for
tasks, with `--under <id>` that block's subtree, and with `--under root` or in a store without a
template, every task. When the template chose the scope, the last item is
`(scope <root-id> (outside <n>))`, n being how many rows the same request (filters included)
would list with `--under root` that this answer does not. It answers

    (task <id> (title "<t>") (status <s>) (batch <text>|absent) (implements (<id> live|tombstoned) ...)
      [(unlinked)])

`status` is read like a decision's: todo, doing, done or dropped as a symbol or a string; anything
else is printed as `(status unreadable "<text>")`. `(unlinked)` means the task implements no live
decision: an edge to a deleted block, or of another relation, does not link it. `--status` takes one
of the four words, and `--batch` matches the `batch` field's text exactly. An `implements` edge from
a task discharges its decision only once the task's status is done.

### `names`

    (names <id>)

Which names a code block uses, and which libraries a library block imports, as the
stored code shows them. It answers:

    (ok (items (name <sym>) ... (import <lib>) ... (import-unreadable <spec>) ...)
        (name-use syntactic [(reading forms) | (lexing whole-text) [(reason <r>)]] | none (reason <r>)))

The answer is **syntactic**: what the text shows, never what a compiler resolves.

A datum block's stored body is walked as data. A symbol is a use unless the form it
sits in binds it: `lambda`'s formals, the `let` family's names, `do`'s variables,
`guard`'s variable, `rec`'s name, and the definitions at the head of a body, which
bind in the whole body. `define`, `define-syntax`, `define-record-type` and
`define-values` are definitions only as the block's own form or at the head of a body;
`(define (f x) ...)` does not bind `f` in its own body, so a recursive call is a use.
The known forms are `quote`, `quasiquote` (its unquoted parts are walked), `lambda`,
`case-lambda`, `let`, `let*`, `letrec`, `letrec*`, `let-values`, `let*-values`, `do`,
`begin`, `if`, `and`, `or`, `when`, `unless`, `set!`, `cond`, `case`, `guard`,
`parameterize`, `rec` and `foreign-procedure`; their own keyword is not a use, nor
`else` at the head of a `cond`, `case` or `guard` clause, nor `=>` as the second
element of a `cond` or `guard` clause as written (`case` has no arrow: `=>` there is a
name), nor `case`'s data or `foreign-procedure`'s types and calling convention. A known
form whose shape does not fit its rule is walked as the fallback walks it: the shape is
the form's own (its arity, binders and clauses) as R6RS writes it, or as Chez Scheme
accepts it where Chez is wider (a `case` clause with one datum, an `else` clause anywhere
in a `case`), and a body is its definitions and then at least one expression, a `begin`
splicing only before the first expression. What stands in one of the form's expression
positions is judged where the walk reaches it, not by the enclosing rule. A block's top
form may be a `begin`, which splices. Every
other form, a macro of the code's own included, is walked whole: its keyword and every
name in it count as uses -- a pattern variable of `syntax-rules` too. That is the
**over-approximation**. A name that only a macro's expansion introduces is not seen:
the **under-approximation**.

A text block of a language whose catalogue entry names a `reader` (Scheme's does) is
read as a sequence of forms by the store's own bounded reader (`reader.sc`; the system
reader is never called and nothing is evaluated), and each form is walked as a datum
block's body is: comments and strings are not names, and the answer says `(reading
forms)`. The reader takes lists in the three bracket pairs, symbols, strings, characters,
booleans, the quote forms, line, block and datum comments, `#!` directives and a leading
byte-order mark; a number is an exact integer when it is at most 18 decimal digits with a
sign, and any other number is kept as its text, never converted. When any part of the
text does not read, the WHOLE block falls back to the tokens below, and the answer says
`(lexing whole-text) (reason <r>)`: `unbalanced` (a bracket left open or closed with
nothing open, as a piece cut inside a form is), `label` (a datum label), `unsupported`
(any other `#` syntax, `#(x)` say), `depth` (lists nested deeper than 1000), `nodes`
(more than 200000) or `token` (one longer than 65536 bytes). One exception: in a file
whose header is a library form, closing brackets with nothing open at the very end of a
piece, only whitespace and comments around them, are the library's own closer, so the
file's last piece reads. Binding holds within the forms a piece holds: a lambda body cut
from its head reads, and its parameters are free there; the first piece of a library
file, the header and its first definitions with the library form unclosed, always falls
back.

Any other text block's uses are every token of its text that matches its language's
`identifier` pattern (the language table holds one per language), **comments and
strings included** and keywords too: the answer says `(lexing whole-text)`. A token
starts where the pattern first matches, so in `9abc` the token is `abc`, and is
the longest match there whatever the pattern's alternation order prefers, read up to 4096 characters (a longer one is read as more
than one). A block whose language has no entry answers
`(name-use none (reason no-language))`. A block of a PROSE language (the
table's `(prose #t)`: markdown) is read the same way over its code only --
its code spans and its fenced code blocks, as the markdown parser that
`read --ast` answers from reads them -- so a word in its prose is not a use:
a README paragraph that says "refusal" does not use a `(define refusal
...)`, and one that writes `` `refusal` `` does.

A library block, a program's included, answers its imports, each spec reduced to the
library it names (`only`, `except`, `prefix`, `rename`, `for` and the `library`
wrapper removed, a version reference dropped); a spec that does not reduce is listed as
`import-unreadable`. Any other block answers `none` with the reason: `not-code`,
`deleted`, `no-language` or `unreadable-code` (a stored block that cannot be read
this way). An unknown id answers `unknown-id`. Nothing is evaluated or written.

### `uses`

    (uses <name> ["--under" <id>])

The live code blocks that use a name, compared whole and exactly (case matters,
`car` is not `cart`), one row per block, ordered by id:

    (ok (items (use <id> (library <lib-id>|none) (mode datum|text)) ...)
        (name-use syntactic) [(skipped (no-language <n>) (unreadable-code <n>))])

`library` is the nearest enclosing library block, else the file block of a text file
whose header names a library (its id), or `none`. `skipped` counts the
blocks in scope that could not be read, by reason, and is there only when there are
some; without `--wire` it is printed after the uses too, one line, as the wire
writes it. With `--under <id>` the blocks in that block's subtree, the block included (an
unknown id answers `unknown-id`).

**It is not find-references.** A use is listed whether or not anything defines the
name, and whichever library defines it; nothing is resolved. In a text block a
definition is also a use -- `function target() {}` is listed by `uses target` -- the
distinction between defining and using exists only for datum code. Each request reads
every block of the state it answers from; nothing is kept between requests. Through
the daemon, `names` and `uses` are answered by its store process from a fold of the
store taken for the request, so a commit made outside the daemon is in the next
answer.

### Class and validity

A block's `class` says what kind of statement it is: `observation`, `inference`,
`ruling`, `verification` or `external`. A block with no class is a `ruling` if it is a
decision and an `observation` otherwise. Observations, rulings and verifications are
**authoritative**; inferences, external material, a class in conflict and one that
cannot be read are not.

Six relations have an effect on whether a block is still in force; every other
relation is only an edge.

| relation | from -> to | effect |
|---|---|---|
| `supersedes` | newer -> older | the older block is superseded |
| `refutes` | evidence -> claim | the claim is refuted while it has not changed since; once it has, it needs review |
| `depends-on` | dependent -> premise | the dependent needs review when the premise is deleted, superseded, refuted, needs review, or changed since |
| `implements` | implementation -> decision | discharges the decision (see `commitments`); the implementation needs review when either end changed since, or the decision is deleted, superseded, refuted or needs review |
| `verifies` | check -> subject | positive evidence while the subject has not changed since |
| `conflicts-with` | block <-> block | none, unless proposed |

A store may give another name one of these effects by declaring it (see
[`relation`](#relation)): `relation cites --as depends-on` makes a `cites` edge
read as `depends-on`, so a review needs review when a cited paper is refuted
or changed since; `answers` declared as `implements` discharges a decision (a
task's done is still its stored status). The edge keeps its name -- edges,
queries and answers print it -- and the rules read its kind. A name declared
`nothing` is a listed edge with no effect. A name never declared, retired, or
contested is a plain edge.

**Changed since** is causal, not a matter of clocks: an end of an edge has changed since
the edge when no single link of the edge, and no single content write of the other end,
was made by a writer who had seen all of that end's current content. Linking again is
how you attest. `supersedes`, `refutes` and `conflicts-with` take effect only from an
authoritative block; from another they are proposals, and the target needs review with
the reason `proposed-supersedes`, `proposed-refutes` or `proposed-conflicts-with`. A
deleted block has no effect, and neither has an edge from a block to itself.

A block's **validity** is one of `superseded`, `refuted`, `needs-review` and `valid`, in
that order of precedence, with its reasons, each `(<why> <block>)`: `superseded-by`,
`refuted-by`, `refutation-moved`, the three `proposed-` reasons, `premise-gone`,
`premise-superseded`, `premise-refuted`, `premise-needs-review`, `premise-moved` and
`implementation-moved`. A reason caused through a declared name carries it, `(<why>
<block> (relation <name>))`, for example `(premise-moved <id> (relation cites))`, and so
does a `premise-needs-review` passed on through a declared name; one caused through one
of the six is as above. `context` builds a block's validity from the rows of its five
queries, whose `validity-reason` fact is the reason without the clause, so its sections
print the kind's reason without `(relation <name>)`. A decision's state is one of `closed`, `open`, `review`,
`verified` and `implemented`, the first that holds in that order.

A plain `read` of a block that is not valid adds `(validity <v> (<why> <block>) ...)`
after its own clauses, and `read --recursive` adds `(validity ((<id> <v> (<why> <block>)
...) ...))` for the blocks that are not valid; no clause means valid, and `read` never
hides a block. `search`, `grep` and `whereis` leave out superseded and refuted blocks and
say so with `(excluded (blocks (superseded <n>) (refuted <n>)))`, counted in blocks; a hit
on a block that needs review is returned and named in `(validity ((<id> needs-review
(<why> <block>) ...) ...))`; `--all-validity` leaves nothing out and names every hit that
is not valid. Their human output shows the hits in force and nothing else: to see the
superseded and refuted ones, ask with `--all-validity`. While a hit is left it gives no
count of what it left out, so every line is a hit. When everything was left out it
prints the `(excluded ...)` line -- then an `(incomplete ...)` line, if the store missed
a writer -- and exits 0: so for a `whereis` of a name whose every record is in a
superseded or refuted block (a name the store does not know is `unknown-name` instead),
and for a `search` or a `grep` whose every hit was left out, where one that matched
nothing prints nothing. The `validity` clause, and `excluded` beside a hit, are in the
`--wire` answer only. The human output is for a person: a program reads these verbs,
and every other, with `--wire`. These clauses come before the receipt. A store that links none of the six relations, and no name declared as one of them, answers every read and
search exactly as before.

### `query`

    (query (<goal>) ("--relations"))

Manteia, a language of queries and rules over the committed state at one
cut, and nothing else: it reads no log, runs no code, writes nothing, and takes no
rule over the wire. A TERM is a constant (a string, a symbol, an exact
integer, or a list of those as the second argument of `member`), a
variable (a symbol starting with `?`), or `_`, a variable never reported
and never joined. A GOAL is a fact relation, a rule of the library, a test,
or `(and <goal> ...)`; an `and` inside an `and` is its goals in place. A rule body is a conjunction read left to right;
several rules with one head are a disjunction, and a rule may call itself.
A library rule has no negation and builds no value: the library's answer is
the least model of its rules, the same whatever order the facts were
written in. Negation and aggregates are the forms below (`not`, `count`,
`sum`, `min`, `max`), which stand only outside the library.

It answers every binding of the goal's named variables, in the order they
first appear, one row each:

    (row <value> ...)
    (vars (?v ...)) (digest "<hex>") (cut <cut>) [(name-use syntactic)]

Each row is rendered as a block hash renders a block; rows are
deduplicated and sorted by those bytes, and the digest is the sha256 of
the rows joined by newlines, so the same bindings at a later cut have the
same digest. A goal with no variable answers one empty row when it holds.
`(name-use syntactic)` says a `uses-name` fact was consulted. The human
output prints one row a line, its values separated by a space. Refusals
name what is wrong: `not-a-goal`, `unknown-relation` (with the known
names), `wrong-arity`, `not-a-term` (a term its position does not take),
`test-variable-unbound` (a test's variable, `_` included, that no earlier
goal binds), `unbound-argument` (the text of `score`), `query-budget` (more
than a million tuples of new work in one query, never a partial answer),
`unrenderable` (a value past the codec's nesting), and the two refusals
of the column kinds below, `wrong-kind` and `join-across-kinds`.

**Column kinds.** Every column of a fact relation has a KIND, listed with
the relation below: `ID` (a block identifier, a string, which may name a
block that is gone), `STR` (a string), `SYM` (a symbol), `(SYM <symbol>
...)` (one of those symbols), `INT` (an exact integer), `ANY` (any value),
`PARENT` (an `ID` or the string "root") and `NAME-OR-NONE` (a string or
the symbol `none`). `ID` is a `STR`, `(SYM ...)` a `SYM`, and everything an
`ANY`. A constant has its own kind: a string `STR`, an exact integer
`INT`, a symbol `s` the set `(SYM s)`. Each kind is as wide as what its
provider emits, so `kind` and `class` are any symbol and `lang` is `ANY`.

A query is read left to right before it is evaluated, after the checks
above, each variable's kind being the meet of the columns it has stood in
so far; and it is refused only when two kinds that must share a value have
none in common, so that the goal could answer no row at any cut of any
store:

- a constant in a column whose kind it cannot be: `(error bad-request
  wrong-kind (relation <r>) (position <n>) (column <kind>) (got
  <constant>))` -- `(kind ?b "code")`, `(under ?b root)`, `(version ?b
  12)`;
- a variable in two columns with no value in common: `(error bad-request
  join-across-kinds (variable <v>) (positions ((<r> <n>) ...)) (kinds
  (<kind> ...)))` -- `(and (kind ?b ?k) (title ?x ?k))`;
- a test whose operand cannot be what it needs: `wrong-kind` naming the
  test and the operand. `=` refuses two operands with no value in common
  and narrows both to their meet; `string<` refuses an operand that cannot
  be a string; `member` refuses when no element of its list could be the
  operand; `/=` constrains nothing (`(and (title ?b ?t) (/= ?t code))`
  keeps every title).

A wide column followed by a narrow one is a filter, not an error:
`(and (field ?b "slot" ?v) (string< ?v "z"))` reads `?v` as `ANY`, then
`STR`. The kinds are never consulted while a query runs, so a query that
passes answers exactly as before.

The library's rules carry kinds too: the recursive relations (`depends*`,
`supersedes*` as `(ID, ID)`; `under*`, `within` as `(ID, PARENT)`) and
`hard` (its role column the seven role symbols) are declared, and every
clause of each must fit its declaration; the others are inferred from
their clauses (`unit` is `(PARENT, ID)`, `def-for` `(ID, STR, ID)`). A rule
value is read the same way when the `rule` verb or a batch declares it,
`?w` being an `ID`. A rule stored before the kinds is not refused on a
write for one: it keeps the behaviour it had, and `describe` lists it with
`(kind-mismatch <the refusal it would meet if declared now>)` so its owner
can retire it.

A library whose name two writers contest has no name: no `library`,
`in-library`, `def` or `imports` fact speaks one for it, so no rule that
goes through a name reaches the code under it, and a query says nothing
about it rather than something false.

A TEXT FILE'S LIBRARY IS READ FROM ITS HEADER. A Scheme file imported in
text mode is a file block with code children and no `library` block. Its
header is read by the store's reader from the children's text joined in
order, at most 65536 bytes: a first form `(library <name> ... (import ...)`
gives the file that name and those imports (the library form need not
close, so a file cut into pieces inside it still has them), and a first form
that is a top-level `(import ...)`, a script, gives imports and no name. A
code block with no `library` ancestor whose file block has a header name is
`in-library` that name, the file's imports are its library's `imports`, and
`file-imports` holds every header's imports by file block; the third
`scope-name` clause gives a code block in no library its file's imports, so a
script reaches the libraries it imports and no others. A `library` ancestor
wins wherever it is. `in-library`, `imports` and `file-imports` read the
language catalogue, which can be replaced while a process runs, so they are
external, as `def` is: a rule naming one is refused, and a kept session is
dropped when the catalogue changes.

A DEFINITION IN NO LIBRARY IS SCOPED BY ITS FILE: `def-for`'s second clause
joins a user and a definition only when they have one `holder`, the nearest
`file` ancestor of each, a code block with none being its own. So a script's
or a fixture's own definitions serve its own pieces and nothing else.

What a query costs, measured on two stores with nothing else running: on a
memory store of 3037 blocks, `unsettled-for` from its root (8030 tuples)
takes about 165 ms; on this repository's own libraries imported as a datum
store (2522 blocks, 17855 name uses), `def-for` for its most name-using
block (28570 tuples) takes 394 ms, against 376 ms before every read asked
the reducer whether a field is contested. `depends*` was measured empty on
both: neither store holds a link.

The forms `(not <goal>)`, `(count ?n <goal>)`, `(sum ?s ?x <goal>)`, `(min
?m ?x <goal>)` and `(max ?m ?x <goal>)` take any goal, an `and` or another
form included, in a query, a rule value or a stored relation's clause, never
in the library's. A form's goal is a scope of its own: a variable bound
before it is the group, one first bound inside it is local, and nothing
local is visible after it (`not` binds nothing, an aggregate only its
result); a later goal naming a local is refused `local-variable-reused`.
`not` holds when its goal has no row; `count` is the number of distinct rows
over the goal's local variables, so `(count ?n (kind _ doc))` is 0 or 1 and
`(count ?n (kind ?b doc))` counts the docs; `sum` adds the column's exact
integers (0 over none); `min` and `max` take the least or greatest of
integers or of strings (by bytes) and answer no row over none. The result
must be unbound before the form and absent from its goal
(`aggregate-result-bound`, `aggregate-result-in-goal`); the column must be
unbound before it and bound by its goal (`aggregate-column-bound`,
`aggregate-column-unbound`). `count`'s and `sum`'s results are `INT`; `sum`
over a column whose kind is disjoint from `INT`, or `min` and `max` over one
disjoint from both `INT` and `STR`, is `wrong-kind`; inside a form, a
constant or a join no cut can satisfy makes its goal empty rather than
refused; a value the kind admitted but the form cannot take (a string in a
sum, integers mixed with strings in a min) refuses the query when it is
met, `aggregate-value`. A form's goal is evaluated to completion before it
is read. A stored relation may not depend on itself through a negation or
an aggregate: one whose clauses reach back to it, through other stored
relations, under a `not` or inside an aggregate is `(unavailable (state
(unstratified (cycle <r1> ... <rk>))))`, the cycle from it in callee order,
and `derive` refuses a declaration that would make one, `unstratified`.

A query session is bound to one state. `(session-advance S state2)` (the
library's, no verb) answers a NEW session at a later state of the same
store, with S's options, holding what S held that can be carried, each table
what a fresh session at `state2` would hold for it; S itself is not changed.
`state2` must be a different reduction whose applied cut covers S's and moves
past it, with S's history a suffix of its own, else `(error not-forward)`.
The tables are carried stratum by stratum from the facts upward: a stratum
that reaches `def`, `uses-name` or `score`, whose stored declaration or
availability changed between the states, or that reads a stratum not carried,
is dropped; one that reads a lower stratum under a `not` or an aggregate is
carried as it is when nothing it reads changed, and dropped otherwise; a
positive one is maintained by delete-and-rederive, the facts' change found by
enumerating each stored fact relation at both states. A dropped table is
simply absent, and the next query evaluates it afresh. The work counts
against S's budget like a query's, and any refusal (the budget, a key's own
refusal) is the answer, with no new session.

`query --relations` lists the two tables below as items, then the
store's declared relations, one `(declared <name> <kind> (from <selector>)
(to <selector>))` each, or `(declared <name> (contested))`, and then the
store's stored relations (see [`derive`](#derive)), one `(derived <name>
(arity <n>) (kinds (<kind> ...)) <availability>)` each for one in force,
`(derived <name> (retired) <availability>)`, or `(derived <name> (contested)
(candidates (<head> <w> <seq>) ...) <availability>)`; the availability is
`available` or `(unavailable (state ...) [(through ...)])`, and a record whose
name the language reserves (only one that reached the store without the verb
carries one) is `(derived <name> (unavailable (shadowed <owner>)))`. This section is
generated from the two tables, and docs-check compares the two.

A rule about an effect asks the edge's KIND: `edge-kind` and `moved-kind`
answer an edge under a declared name as its kind, so `depends`, `supersedes*`,
`contradicts`, `replaces`, `evidence-for` and `hard` read a `cites` declared as
`depends-on` as they read `depends-on`. `edge` and `moved` are the literal
facts: a query by the declared name still finds its edges. `edge-kind` and
`moved-kind` are views of the `edge` and `moved` builds and cost what those
cost.

Fact relations:

- `kind/2` (ID, SYM) -- every live block, and its settled kind, else none, conflict or unreadable
- `class/2` (ID, SYM) -- every live block, and its effective class
- `validity/2` (ID, (SYM valid needs-review refuted superseded)) -- every live block, and its validity: valid, needs-review, refuted or superseded
- `version/2` (ID, STR) -- every live block that can be hashed, and its version
- `title/2` (ID, STR) -- a block whose title is a settled string, and that title
- `field/3` (ID, STR, ANY) -- every settled field of a live block: its name, and its value as stored
- `edge/3` (ID, SYM, ID) -- every surviving edge between two live blocks: from, relation, to
- `edge-kind/3` (ID, SYM, ID) -- an edge whose relation has a kind, built-in or declared, `nothing` included: from, that kind, to
- `relation/2` (SYM, SYM) -- every relation with an effect kind: the six by their own names, and each name declared in force with its kind, nothing included
- `under/2` (ID, PARENT) -- a live block and its settled parent, "root" at the top
- `ref/2` (ID, ID) -- a text reference [[id]] in a live block's text to a live block
- `library/2` (ID, STR) -- a library block and its name
- `in-library/2` (ID, NAME-OR-NONE) -- every code block, and the name of the library containing it (a library block, or the text file whose header names one), or none; nothing under a library whose name is contested
- `imports/2` (STR, STR) -- a library, by name, and a library name it imports (a library block's imports, or a text library file's header imports)
- `file-imports/2` (ID, STR) -- a text file holder, and a library name its header imports (a library file's or a script's)
- `holder/2` (ID, ID) -- every code block, and its file holder: the nearest ancestor of kind file, else the block itself
- `def/3` (ID, NAME-OR-NONE, STR) -- a definition record: the block, its library's name or none, the name; nothing in a library whose name is contested
- `uses-name/2` (ID, STR) -- a code block and a name it uses (name use, syntactic)
- `lang/2` (ID, ANY) -- a code block's language
- `validity-reason/3` (ID, SYM, ID) -- each reason of a block that is not valid, and the block that causes it
- `decision-state/2` (ID, (SYM closed open review verified implemented)) -- a live decision, and its state: closed, open, review, verified or implemented
- `moved/4` (ID, SYM, ID, (SYM source target)) -- an edge of an effect-bearing relation one of whose ends moved, and that end
- `moved-kind/4` (ID, SYM, ID, (SYM source target)) -- a moved edge with its relation's kind in place of its name, and the end that moved
- `verified-by/2` (ID, ID) -- a live block, and a live block with a current verifies edge to it
- `verified-moved/2` (ID, ID) -- a live block, and a live block with a verifies edge to it that it has moved past
- `score/3` (ID, STR, INT) -- exactly the hits search <text> returns with no cap, each with its score; text required

Tests, on bound values only: `=/2`, `/=/2`, `string</2`, `member/2`.

Forms, each over a goal of the language: `not/1`, `count/2`, `sum/3`, `min/3`, `max/3`.

Rules of the library:

- `depends/2` -- a depends-on or implements edge from a to b
- `depends*/2` -- depends, transitively
- `under*/2` -- b is an ancestor of a (walks up from a bound a)
- `within/2` -- d is inside m (walks down from a bound m)
- `supersedes*/2` -- a supersedes b, through a chain too
- `affects/2` -- b depends on a, transitively
- `in-force/1` -- x is valid or needs review
- `authoritative/1` -- x's effective class is observation, ruling or verification
- `unit/2` -- u is t or inside t
- `scope-of/2` -- m is in t's unit, or what the unit depends on, transitively
- `unsettled/1` -- a decision whose state is open or review
- `unsettled-for/2` -- an unsettled, in-force, authoritative decision in t's scope or inside it
- `scope-name/2` -- a library name visible to b: its own library and those it imports, or a script's header imports
- `def-for/3` -- a definition d of a name b uses, in b's scope, in force and authoritative; one in no library only in b's own file
- `name-user/2` -- b is t when t is code, else a code block inside t
- `def-for-name/3` -- a definition d of a given name in t's scope (t's own, or that of each code block inside t), t itself included
- `ambiguous/2` -- b uses a name two such definitions answer
- `contradicts/2` -- a and b conflict, both in force and authoritative, either way round
- `replaces/2` -- c supersedes or refutes o
- `evidence-for/2` -- v verifies c currently, or implements it
- `hard/4` -- what context must show for t: the block h, its role, and the block it is about

### `context`

    (context "--for" <id> "--budget" <tokens> ("--names" <name>) ... ("--all-validity") ("--working"))

`context --for <id> --budget <tokens>` answers the material to read before
working on a block, within a budget, with the receipt a commit gives back.
`--for` takes any live block T; its UNIT is T and everything under it, its
SCOPE the unit and what the unit depends on, transitively. It writes no
record and runs no user code, and without `--working` it reads no log and
writes nothing (under `--working` it reads the writer's drafts under its
draft lock, and for a writer with no draft area it creates nothing).
Under the daemon it runs in the query session `query` uses, kept across
requests (see "The query session" under `serve`): what an earlier request
derived may be reused, and the answer is the one a fresh session would
give, with the budget exception described there. An unknown or deleted
id is answered as `read` answers it.

`--working` answers over the request writer's working view instead, the
one `read --working` reads: the committed state at the drafts' cut with
that writer's drafts laid over it, in a fresh query session, never the
kept one. The answer carries `(working "<writer>")` after `for`, counted in
the budget; a refusal of the view (`writer-required`,
`invalid-working-writer`, `working-unavailable`,
`working-draft-unreadable`) is the answer, and an id the view does not
hold is answered as `read` answers it over that view. The view holds the
writer's new files and hides its deleted ones, as `read --working` reads
them: a piece of a new file can be the target, and a committed block that
uses a name the piece defines finds it among that name's definitions. A working view
changes block text and the names it uses, not validity: drafts are not
changes, so the five queries answer the committed rows. Its premises for
drafted blocks are the overlay's versions and are not handed to a
commit; a committed answer's are.

What MUST be shown is the answer of five queries of Manteia,
run in one session with T's id written into each:

    (and (hard T ?h ?role ?about) (validity ?h ?v))
    (and (hard T ?h _ _) (validity-reason ?h ?why ?by))
    (and (unsettled-for T ?d) (decision-state ?d ?s))
    (and (unsettled-for T ?d) (decision-state ?d review) (moved-kind ?i implements ?d ?end))
    (and (scope-of T ?a) (contradicts ?a ?b))

The hard sections and the notes are built from their rows and from the
records of the blocks the first one names, and from nothing else. Each
hard block is in exactly one place, read from the top:

| the block is | it is entered in |
|---|---|
| T itself | `for`, whatever its class or validity |
| not in force (superseded or refuted) | `to-verify` |
| in force, authoritative | `constraints` |
| in force, not authoritative | `evidence` |

Every entry carries each why it has -- `(why unit)`, `(why member)`, `(why
unsettled <state>)`, `(why supersedes <m>)`, `(why cause <m>)`, `(why
implementer <d> <end>)`, `(why stale-verification <m>)` -- and, when it is not
valid, `(validity <v> (<why> <by>) ...)`. `notes` hold `(nogood <a> <b>
conflicts-with)` once for each pair that contradicts in the scope, and
`(stale-verification <m> verifies <c>)` for each block `m` in the scope whose
`verifies` edge's target `c` has moved past it (`verified-moved`, the
lifecycle's word: past every name of the edge): `c` is a hard block, about `m`,
so the receipt holds it and a verification going stale refuses an older one.

THE USERS OF THE UNIT'S NAMES are a soft clause of their own, always after
`background`: `(users (listed <k>) (of <n>) [(skipped (no-language <a>)
(unreadable-code <b>))] (user <id> (name "<n>") (library <lib-id>|none)
(mode datum|text)) ...)`. For each name a block of T's unit defines -- the
`def` rows of `(and (hard T ?u unit _) (def ?u ?lib ?name))`, T's own
definitions included, since T is in its own unit -- it lists the live code
blocks outside the unit (`(hard T ?u unit _)`) that use the name, by the
same name-use table `uses` reads: syntactic, and the view's own, the
committed one without `--working` and the working view with it. They are
ordered by name; under a name the code blocks come first and the blocks of
a prose language (markdown) after, each part by id, and `of` counts both;
a block that uses two of the names is listed
under each; `library` and `mode` are as `uses` gives them. `of` is how many
there are, `listed` how many the budget admitted, so `(listed 0) (of 0)`
says there are none and `(listed 0) (of <n>)` that the budget cut them;
`skipped` counts the blocks of the view the table could not read, as
`uses` counts them, when there are some. Neither goal is in the receipt,
and a user is listed whatever else the answer shows of it, without a
version: the clause names blocks it does not show.

What else fits follows, never in a hard section and never in the receipt,
each candidate once, an earlier step winning: first, with `--names <name>`
(repeated, one name each), the definitions of each given name in T's scope,
`(why names "<name>")`, every one of them; then in `background`, the
definitions of the names a hard code block in force uses, one step, each
of several candidates for one name marked `(ambiguous)`; in `background`,
the blocks that verify or implement a constraint; in `counterexamples`, the
blocks a constraint superseded or refuted that are not in force; in
`background`, the blocks that rest on a hard block; in `users`, the users
of the unit's names; in `background`, the blocks relevant to T's title and
text by score, and the ancestors of hard blocks, nearest first. Without `--all-validity` only candidates in force are taken;
with it the others are taken too, marked with their validity.

AMBIGUITY IS FOLDED. When one using block's name has more than two
definitions left after the hard blocks, those already entered and the
validity filter, the first two by id are entered and the rest are left for
a later step to enter for its own reason; the fold is said in `(folded
(<name> <block> (candidates <n>) (shown <m>)) ...)` after `excluded`,
`candidates` the definitions that were left and `shown` how many of the two
the budget admitted. The clause is charged against the preferred room; when
it does not fit, the folded groups' definitions are counted excluded
instead. A name given with `--names` is never folded.

THE NAMES ASKED FOR. T's scope for `--names` is T's own when T is code, and
when T is any other block (a file block, say) that of every code block
under it: what their files import and define. `(asked (names <n> ...)
(in-hard <n> <block>) ... (via <n> <table> <definition>) ...
[(no-definition <n> ...)])` follows `folded`: a name defined in a hard
block -- T itself, or a block of T's unit -- is `in-hard`, since a hard
block is never entered as preferred material. A name with no definition in
scope is looked for one hop through the registered HELPER TABLES, the
definitions that hand names out by name (rpc.sc's `dispatch-helper`, which
gives a verb library `reduction-for` and `working-state` without an
import): a table that uses the name and has a definition of it in its own
scope answers `(via <n> <table block> <definition block>)`; nothing more is
admitted for it. Only a name no table reaches is `no-definition`. A library
registers a table with context.sc's `register-helper-table!` (its library
and name as the def rows write them). The clause is reserved with the
envelope at its largest, every name in every hard block, through every
table that reaches it, and without a definition, and what it does not use
is given back to the preferred material. Names are not hard blocks:
nothing enters the receipt.

An entry is shown at a level: `identity`, `(<id> (kind <k>) (title "<t>")
(version <h>) (level identity) <why> ... [(validity ...)] [(names <n>
...)])`; `summary`, which adds `(summary "<text>")`, the first 240 bytes of
the block's text cut back to the end of a line; `full`, which adds `(block
<record>)`, the record a plain `read` answers.

THE BUDGET is tokens of four bytes over the answer as the wire renders it,
every clause but `(cut ...)` counted, and each entry is charged as it is
printed: a text-mode code block's `src` and `doc` as the text they are, not
as their bytes. Nine tenths of it are usable, and an
`ok` answer without its cut is never larger. The envelope is reserved at
its largest first, from the request and the hard set alone: the whole
receipt, the notes, the budget clause at the budget's own digits,
`insufficient` at its largest (its `missing` list at twenty of the longest
hard entries, its `reduced` list at up to twenty items of the longest hard
id at identity, its figures at the counters' digits), the seven excluded
counters at six digits, the `users` clause and its skipped counts reserved
at the counters' digits, with `--names` the `asked` clause at its largest,
and the `(incomplete ...)` clause the
dispatcher appends when a writer could not be read, which a caller
receives too. A budget that cannot hold that and T is refused with
`(error budget-too-small (minimum <tokens>))`, the smallest budget that
can. `--budget min+<t>` asks for that minimum plus t tokens, and the
budget clause shows the number it resolved to, so the answer is
reproducible by number. A hard block that cannot be hashed has no premise to give, and the
answer is refused with `(error unhashable-hard-block (id <id> ...))`. Then, greedily and in
one pass: the hard blocks at identity in HARD ORDER -- T; the rest of the
unit in document order; the other members by distance from the unit over
depends edges, ties by id; then the others by role (unsettled, supersedes,
cause, implementer, stale), by id -- one that does not fit named in
`insufficient`'s `(missing ((<id> <bytes>) ...)) [(more <n> (bytes <b>))]`,
at most twenty named, every later one still tried; then one pass of
upgrades in hard order, to full when it fits, else to summary, and every
hard block left below full, T included, named in `insufficient`'s
`(reduced ((<id> <level> (full <bytes>)) ...) [(more <n>)] [(capped)])`,
T first, then in hard order, with the length its entry would have at full
(a figure above 999999 shown at it, and the list then says `(capped)`), at
most twenty named. So `insufficient` is absent exactly when every hard
block is shown in full, and a T shown at summary always says so; then the
preferred material in what room is left, in the order above -- the users
between the dependents and the relevant blocks, so a large relevant step
cannot crowd them out -- one that does not fit at identity counted in
`(excluded (definitions <n>) (evidence <n>) (counterexamples <n>)
(dependents <n>) (users <n>) (relevant <n>) (ancestors <n>))`; a user is
entered whole or counted there. Which hard blocks
are shown, and at which level, depends on nothing but the rows of the five
queries, the hard blocks' records and the request: the users clause and its
skipped counts are reserved at the counters' digits, so a use or an
unreadable block elsewhere does not move it. A count above 999999 is shown
as 999999 and its clause ends with `(capped)`: the excluded counters, and
the users clause's `listed`, `of` and skipped counts; `reduced`'s figures
say it at the end of their own list.

    (ok (for <entry>)
        (constraints (<entry> ...)) (evidence (<entry> ...))
        (to-verify (<entry> ...)) (counterexamples (<entry> ...))
        (background (<entry> ...)) (users (listed <k>) (of <n>) ...)
        (notes (<note> ...))
        [(insufficient ...)] (excluded ...) [(folded ...)] [(asked ...)]
        (budget (tokens <t>) (used <u>) (reserve <r>))
        (receipt <premise> ...) (cut <cut>) (versions (...))
        [(name-use syntactic)])

`used` is the answer's own size in tokens and `reserve` the tenth held
back, so used plus reserve is at most tokens. THE RECEIPT, `(receipt
(premise <id> <h>) ... (premise (query <goal>) <digest>) ...)`, holds a
block premise for EVERY hard block, shown or named as missing, and the
five goals with their digests; `commit --premises` takes it verbatim, and
refuses it once anything that decides the hard material has changed. The
preferred entries are not in it; their versions are in `(versions ...)`,
as on every read. `(name-use syntactic)` says the definitions step
consulted name use.

The human output prints each section's name and one line per entry, `users`
with its counts and then one line per user (its id, name, library and
mode), the notes one per line, the `insufficient`, `excluded`, `folded`, `asked` and
`budget` clauses as `--wire` writes them, and then the receipt on one line, the clause exactly as
`--wire` writes it, ready for `commit --premises`; `(incomplete ...)`, when a
writer could not be read, follows it. The cut and the versions are `--wire`'s
only.

## The query and rule language (Manteia), construct by construct

This chapter states what each construct of Manteia, the query and rule
language, means, with one
small example each. The language itself is introduced under `query` and
`rule`, and its relations are the two lists under `query`, which are
generated from `query.sc`'s own tables and compared with them by a test:
they are not copied here, so there is one list to keep right. The counts,
read from `query.sc`'s tables: 26 fact relations (`query.sc`,
`fact-relations`), 4 tests (`query.sc`, `tests`), and 21 rule relations
defined by the library's 43 rules (`query.sc`, `rule-library`, one line each
in `rule-lines`); a rule of the store may also name the 7 facts only a rule
check has (`query.sc`, `rule-only-facts`). A citation names the definition,
not a line, so it stays true as the file changes.

The examples read one store:

    insert --title Spec                      -> <s>
    insert --under <s> --title A             -> <a>
    insert --under <s> --title B             -> <b>
    set <a> slot x
    link <a> depends-on <b>

and each answer is shown by its rows and its `vars`, the `digest` and `cut`
clauses left out. `<s>`, `<a>` and `<b>` stand for the ids the store gave;
an answer's rows are sorted by their bytes, so two rows below may come in
the other order with other ids.

### Terms

A term is a CONSTANT -- a string, a symbol, or an exact integer, and, as the
second argument of `member` only, a list of those -- a VARIABLE, a symbol
whose first character is `?`, or `_`, which matches anything and is never
reported or joined (`query.sc`, `variable?`, `wildcard?`, `simple-constant?`
and `list-constant?`). A position that does not take
the term written in it is refused `not-a-term`.

    (title ?b "Spec")        ->  (row "<s>")  (vars (?b))
    (edge ?a _ ?b)           ->  (row "<a>" "<b>")  (vars (?a ?b))

### Goals

A goal is a fact relation, a rule of the library, a stored relation
(`derive`), a test, one of the forms `not`, `count`, `sum`, `min` and `max`
(outside the library; see `query`), or `(and <goal> ...)`, a conjunction: it stands as the whole query (or as a rule's `--where`
and goal), and an `and` inside an `and` is its goals in place, at any
depth. It is not allowed in a library rule's body, and an empty `(and)` is
no goal, nested or not. The goals of a conjunction are solved left to right,
each with what the earlier ones bound.

    (and (title ?b ?t) (and (under ?b "<s>")))   ->  (row "<a>" "A") (row "<b>" "B")  (vars (?b ?t))
    (and (and (title ?b ?t)) (and))              ->  (error bad-request not-a-goal (goal (and)))

A FACT RELATION answers what the store's providers already know, as tuples
(`query.sc`, `fact-relations`): `(field "<a>" "slot" ?v)` answers `(row "x")  (vars
(?v))`, the value as stored.

A RULE OF THE LIBRARY is a relation the library's rules define from facts
and other rules. Several rules with one head are a disjunction, and a rule
may call itself:

    (depends* "<a>" ?b)      ->  (row "<b>")  (vars (?b))
    (affects "<b>" ?x)       ->  (row "<a>")  (vars (?x))

A TEST asks about values already bound: `(= a b)`, `(/= a b)`, `(string< a
b)` (both strings) and `(member x <list>)` (`query.sc`, `test-holds?`). A test
whose variable no earlier goal binds -- `_` included, which no goal binds --
is refused `test-variable-unbound`:

    (and (title ?b ?t) (string< ?t "B"))         ->  (row "<a>" "A")  (vars (?b ?t))
    (and (title ?b ?t) (member ?t ("A" "B")))    ->  (row "<a>" "A") (row "<b>" "B")  (vars (?b ?t))
    (= ?x "A")   ->  (error bad-request test-variable-unbound (variable ?x))

A goal with no variable answers one empty row when it holds and no row when
it does not:

    (edge "<a>" depends-on "<b>")   ->  (row)  (vars ())
    (edge "<b>" depends-on "<a>")   ->  no row  (vars ())

A library rule has no negation and builds no value, so the library's answer
is the least model of its rules over the facts, whatever order the facts
were written in, and the evaluation ends. The forms that negate or aggregate
stand only in a query, a rule value or a stored relation's clause, and a
cycle of stored relations through one is refused `unstratified`.

### One variable, one value

A variable named twice must take one value in both places; values are
compared by `equal?` (`query.sc`, `unify`, and `filter-by` for a constant
against a fact). Two siblings:

    (and (under ?x ?p) (under ?y ?p) (/= ?x ?y))
      ->  (row "<a>" "<s>" "<b>") (row "<b>" "<s>" "<a>")  (vars (?x ?p ?y))

so the string `"x"` and the symbol `x` are two values, and a field set to
the text `"1"` does not match the integer `1`:

    (field "<a>" "slot" x)   ->  no row  (vars ())   (the field holds the string "x")

### Settled fields only

A fact speaks only of what the store has SETTLED. A field two writers wrote
without seeing each other is contested, and no `field` row is answered for
it until a writer who has seen both writes it again (`query.sc`, `settled?`,
read by the field arm of `build`); `title` likewise answers only a settled
string. A block whose placement is contested has no `under` row (`query.sc`,
`build`), and `kind` answers `conflict` rather than either kind. A query
therefore says nothing about a contested value rather than something false;
`conflicts` lists it. Two relations read text as search reads it, each
candidate of a contested field included (`field-strings`): `ref`, a
reference in either candidate of a contested `src` (`query.sc`, `build`),
and `score`, a hit on a contested title, `src` or keywords (`query.sc`,
`fact-tuples`, through search).

### The state a query reads

A query reads the committed state at one cut -- never a draft, never the
log -- and its answer names that cut, `(cut <cut>)`, the applied cut of the
state it read (`query.sc`, `query-verb`): a later commit gives a later cut. The
rows are sorted and deduplicated by their bytes and the digest covers the
rows, not the cut, so the same bindings at another cut have the same
digest.

### What `rule` checks when it is declared

Apart from its `--retire` and `--builtin <name>` forms, the `rule` verb
answers its usage when `--on` is missing or when not exactly one of `--must`
and `--must-not` is given. The value is then checked before
anything is written (`query.sc`, `rule-value-check`), and so is a rule value in a
`batch`: it must be plain data, one clause of each kind, a plan's marker held
nowhere; at least one kind (`rule-needs-kinds`), each one of the store's
kinds (`kind-not-known`); exactly one polarity
(`rule-needs-one-of-must-must-not`); and every goal given -- the selector
and the goal -- is checked as a query's goals are, with `?w` bound first and
the 7 rule-only facts known, so an unknown relation, a wrong arity, a
misplaced term or an unbound test variable is refused as it is for a query.
A relation that reads outside the store's records -- `score`, `uses-name`,
`def`, `in-library`, `imports`, `file-imports`, and the rules over them,
`scope-name`, `def-for`, `ambiguous`, `def-for-name` -- is refused
`rule-relation-not-allowed`. The rule's class is computed then: WRITE when a
goal names a rule-only fact, STATE otherwise.

    rule r --on doc --must '(score ?w "x" ?s)'
      ->  (error bad-request rule-relation-not-allowed (relation score))

### When a rule judges a write

A rule judges every committed write made after it is declared, on every
route that writes. The rules that judge a write are the ones in force
BEFORE it (`rules.sc`, `rule-refusal` reads the rules of the state before
the write): a write that declares or changes a rule is judged by those already
there. The store runs the write's own code once against a copy of its state,
writing nothing (`store.sc`, `rehearsal-refusal`): the copy then holds what the write
would produce -- every intent of a batch, or the prefix a failing one leaves
-- and the write's targets are taken from it (`store.sc`, `rehearsal-refusal`). A
STATE rule is asked of that copy; a WRITE rule's plain facts read the state
before the write and its `+` facts the copy (`rules.sc`, `rule-refusal` and
`write-facts`).
Only a write that passes runs for real. A write a rule fails writes nothing
and is refused `rule-violation`, every failing target and rule named, or
`rule-unevaluable` when a rule cannot be evaluated (see `rule`); a write
that passes then runs as it would with no rule, its own refusals included.

## Following a store

### `subscribe`

    (subscribe <stream> <rev> (<token>))

`<stream>` is `changes`, the one stream there is. A daemon verb that keeps its
connection: `theourgia subscribe changes 0` prints
the acceptance and then one line for each publication the daemon makes, as it
makes it, until the stream ends. It has no local route (`(error bad-request
(reason needs-daemon))`), and the MCP shell, which is request and response, does
not offer it.

The acceptance is `(ok (subscribed <rev>) (daemon "<token>") (current <n>))`,
with `(incomplete ...)` when the publication is missing a writer. `<token>` is
the daemon's incarnation, `<pid>-<start-ms>`, new at each start; `<n>` is its
current publication. Revision 0 subscribes from now and replays nothing: read
what you need after subscribing. A resume, `subscribe changes <rev> <token>`,
replays every publication after `<rev>` that the daemon still holds (it keeps
the last 256 while anyone is subscribed).

Every line after the acceptance is a bare datum. A publication is

    (changes (rev <n>) (daemon "<token>") (from-cut <cut>) (cut <cut>)
             (items <item> ...) [(incomplete ...)])

and its items say what changed from the publication before it: `(added <id>)`
and `(removed <id>)` (such a block carries no field or position items in that
frame -- read it whole); `(changed <id> <field>)`, `(changed <id> position)`,
`(changed <id> parent)`, `(changed <id> ord)`; `(conflict <id> <what>)` and
`(resolved <id> <what>)` for a field, a position, or the structure (`cycle`,
`orphan`, `unplaced`, `nested`); `(edge-added <from> <rel> <to> (event <writer>
. <seq>))` and `(edge-removed <from> <rel> <to>)`. The order of the items inside
one publication is not specified, and a consumer must not rely on it. A reload
that fails is reported as `(error store-unreadable (reason ...))`, with no
revision, and the stream goes on; so does a further request on the connection,
answered `(error bad-request (reason subscribed))`.

A commit made outside the daemon -- another process writing to the store
directly -- arrives too: while anyone is subscribed, the daemon compares the
store with what it published once a second, so such a commit reaches a
subscriber within about a second. With nobody subscribed it does not look.

**Apply frames by revision, not by cut.** Subscribe first, then `read --rev`
each object you follow, and keep the revision it answered. A frame whose rev is
at most an object's revision is already in it; the next one is applied; one
further ahead is a gap: read the object again. A read whose daemon token is not
the subscription's means the daemon restarted: subscribe afresh with 0 and read
again. The cuts in a frame are informational (a retraction can move the applied
cut backwards).

The refusals: `(error bad-request invalid-revision)` (not decimal digits, or
past the current publication), `(error bad-request missing-token)` (a resume
without a token), `(error changes-unavailable (reason daemon-restarted)
(current <n>) (daemon "<token>"))` (another incarnation's token), `(error
changes-unavailable (reason window) (oldest <r>) (current <n>) (daemon
"<token>"))` (a revision of the resume no longer held). The stream ends with
one terminal line: `(error draining)` when the daemon stops (exit 0 once the
connection closes after it); `(error changes-unavailable (reason lagging)
(current <n>) (daemon "<token>"))` when the reader fell 64 publications behind;
`(error transport-unknown (reason store-actor-down))` or `(reason
write-failed)`. Those two and lagging exit 1 when they arrive. A connection
that closes with no terminal, or in the middle of a line, or a line that stops
arriving for 5 s, prints `(error transport-error lost-stream)` and exits 1; a
line past the answer limit prints `(error transport-error answer-too-large)`.
A stream with nothing to say waits as long as it has to.

## Mail and review between sessions

Sessions on one machine -- of any vendor, through the command line or the
MCP shell -- talk to each other through a store. There is no message verb
and no message record: a message is a block, and reading one's mail is a
query.

### The mailbox

A message is a block of kind `doc` with two fields: `to`, the reader's
actor name as a string, and `status`, `"unread"` when it is sent and
`"read"` once the reader has read it. An `about` edge may name the block it
concerns. The sender writes `status` once, in the record that creates the
block; after that only the reader sets it, so the reader's `"read"`
supersedes the sender's `"unread"` in causal order. Reading one's mail is
the goal

    (and (field ?m "to" "codex") (field ?m "status" "unread"))

given to `query`, with the reader's own name in place of `codex`. A status
two of the reader's sessions set concurrently is contested: the message
leaves this query (a contested field is no fact) and is listed by
`conflicts` until the reader sets it again. It is not lost; its notice is
late.

### `scope`

    (scope <dir> "--roots" <id> "--for" <actor> ["--cut" <cut>] ["--freeze" <dir>]
           ["--packet" <packet-file>] ["--home" <dir>])

Makes a new store at `<dir>` for one reader, holding exactly what it is
asked to review and nothing else. `--cut` is a causal cut, a literal or a
tag name; `--roots` names a block, and is given once per root (`--roots
all` names every top-level block, read from the store as it is now, so
it is refused `(error bad-request (reason roots-all-at-another-cut) (cut
..) (now ..))` when the scope's cut is not the store's current one);
`--for` is the reader's actor name.
`--roots` and `--for` are required, and so is `--cut` unless `--freeze` is
given.

The new store holds the LETTER COPY -- a `doc` with `to` (the reader),
`status` `"unread"`, `cut` (the cut's literal, as text), `roots` (the root
ids, a list of strings) and `scope` (the absolute path of `<dir>`) -- and
then one block for each block under the roots as it was at the cut: the
roots in the order `--roots` gives them, each at the top level after the
letter copy, and under each root its blocks in outline order, each under its
parent's copy. Each copy carries the block's settled fields
and two more, `origin` (the block's id in this store) and `origin-cut`.
A field contested at the cut is not copied, and is listed as `(contested
<id> <field>)` -- read from the value's shape, so a field whose one value
has exactly a contested field's shape is taken for one; the derived fields a code block's view adds (`name` and
`doc` in text mode, `name` and `names` in datum mode) are not copied, and
the new store derives them again. An edge between two copied blocks is
copied between their copies; an edge from a copied block to one outside the
roots is dropped and listed as `(dropped-edge <from> <rel> <to>)`. An edge
into the roots from a block outside them is not read, and so is neither
copied nor listed. Tags are not copied. Roots that overlap are refused
(`roots-overlap`), and so is a root retired at the cut (`root-deleted`). A
block whose position at the cut is part of a cycle is copied at the top
level.

The letter copy then gets `baseline`, the new store's applied cut once the
copies are in, as text: `read --cut <baseline>` in the new store serves the
copies as they were written, whatever the reader edits later. Last, ONE
record is written in this store -- the LETTER, a top-level `doc` with the
same `to`, `status`, `cut`, `roots` and `scope` -- and its id is set on the
letter copy as `letter`. The answer is

    (ok (scope <dir>) (cut <cut>) (letter <id>) (letter-copy <id>)
        (baseline <cut>) (blocks <n>) (edges <n>) (dropped-edges <n>)
        (contested-fields <n>) <dropped-edge> ... <contested> ...)

An existing `<dir>` is refused with `(error scope-exists (dir <dir>))`
before anything is read or written. The cut is read through this store's
own route, so a cut it cannot serve is its refusal (`cut-moved`,
`cut-unavailable`, `unknown-id`) and nothing is written anywhere. Every
block and edge the scope would write is first put to the write's own
validator, at the place it would be written (a `doc` only at the top
level); one it would refuse refuses the whole scope as `(error
scope-unwritable (items ...))`, and nothing is written. A failure after the
new store exists leaves it as it is and answers `(error scope-failed (dir
<dir>) (step import|baseline|letter) ...)`.

A REVIEW OF A FROZEN CANDIDATE. `--freeze <dir>` names a landing freeze
(tools/landing-freeze.sc): the cut is its pinned cut (a `--cut` given
with it must name the same writers at the same sequences, in any order,
and any other, a tag name included, is refused, `freeze-cut-mismatch`; a
directory that is not a freeze, or whose `DRAFTS.sexp` cannot be read, is
`(error bad-request (reason freeze-unreadable) (dir ..))`), and the copies
are the change
as it would land. A copied block the freeze has a draft of holds the
draft's bytes as its `src`, and when they differ from the committed src a
section titled `before`, with `before-of` (the block's id) and the
committed `src`, is written under the copy. A root that is a file the
freeze adds is not read here: its copy is the file as the landing will
make it (landing-files' construction): a holder whose `origin` is the
provisional id (`new-` and 56 hex digits), and its pieces in order, piece
K's `origin` `<provisional id>/<K>`. Every file the freeze adds is a
root whatever `--roots` names: a provisional id not named is added after
the named roots, in the freeze's order, so its text is in the scope with
the changed blocks, and the answer lists them, `(new-files (<path> <copy
id>) ...)` after `contested-fields`, absent when the freeze adds none. A root the freeze deletes is copied with `deleted` set to
`"proposed"`. The letter copy gets `freeze`, and NO record is written in
this store: its cut stays the freeze's pinned cut, so the landing is not
refused, and `collect-into --letter new` writes the letter after it. The
answer has `(letter new)`, and `(before <n>)` and `(packet <n>)` after the
block count. `--packet <file>` holds one datum, `(packet <section> ...)`,
each `(section (title <t>) [(text <x>) ...] [(children <section> ...)])`,
written as sections under the letter copy before the baseline is taken. A
section may carry any number of texts, each a string; its block's text is
them all in packet order, one empty line between two. A `(text)` or
`(text #f)` entry carries no text and is passed over; `(text "")` is a
text. A packet section has no `origin`, so it is not a copy. A file that is not one
such datum is `(error bad-request (reason packet-malformed) (file ..))`.

A SCOPED STORE UNDER ITS OWN HOME. `--home <h>` makes the new store under
the machine home `<h>` (THEOURGIA_HOME) instead of the caller's: every
write registers in its home's registry, and a store answers only the home
it was made under, so a reader confined to a review directory holding both
the store and `<h>`, side by side, can write in it. Each request scope
sends to `<dir>` runs under `<h>`, and the main store's under the caller's
home; `<h>` may be neither `<dir>` nor inside it (`home-inside-scope`), nor
inside any store. The letter copy records `home`. A reader is launched with
THEOURGIA_HOME set to `<h>`; `collect <dir> --home <h>` reads it.

`scope` is a program over ordinary requests, and like `eval` its route is
`child`: it runs in the command line's own program, or as the MCP shell's
child, and never in a daemon. It sends each store its own requests, through
that store's daemon when one serves it and in process otherwise. It is not
a verb a daemon has, so one asked for it answers `unknown-verb`. The MCP
shell offers it as a tool; name `<dir>` by an absolute path there.

### `review-results`

    (review-results)

In a store `scope` made: the reader's answer, as one datum. The letter copy
is the first block the store made -- first causally: after an adoption the
store has a second writer, and the letter copy is the one first put every
other writer's first put has in its past. The RESULTS are every live block that
has no `origin`, is not the letter copy, and was created by the letter's
`to` -- the actor of the record that created it, not the writer, which
adoption changes. So a block the author added to the scoped store is not a
result, and neither is an edited copy.

    (ok (results (letter <main-letter-id>) (to <actor>)
                 (blocks (block <id> (parent <id>|letter)
                                (fields ((<field> <value> <actor>) ...))
                                (about ((origin <id>)|(scoped <id>) ...))) ...))
        (no-about <id>) ... (missing <id> <field>) ...)

Each result's fields are its settled ones, each with the actor of the
record that set it; its `parent` is another result's id or `letter`; an
`about` edge is given as `(origin <id>)` when its target is a copy, else
`(scoped <id>)`. A VERDICT is a result directly under the letter copy and
a FINDING a result under a verdict: a finding with no `about` edge is
listed as `(no-about <id>)`, and a verdict without one of `model`,
`approval`, `sandbox` and `effort` as `(missing <id> <field>)`. Nothing is
refused for either. A store that `scope` did not make is refused
(`not-a-scoped-store`), and so is one whose letter copy has no `letter`
yet (`letter-not-set`).

A CANDIDATE'S RESULTS (the letter copy has `freeze`) are answered strictly.
With no verdict under the letter copy the answer is `(pending (letter-copy
<id>) (status <s>))`. A verdict must hold `verdict` (`no-objection`,
`findings` or `could-not-review`), `sources` (at least one id, each a copy
in this store: a list of ids, or one string of ids separated by spaces),
and the four condition fields; each finding under it must hold `claim`,
`evidence` and `confidence` and have an `about` edge. The scope's own
blocks (a `before`, a packet section, the letter copy) may be listed among
the sources and do not count; at least one source must be a copy. The first piece
missing, verdicts in order and each verdict's findings after it, is
`(error results-incomplete (block <id>) (field <field>))`. Complete
results are

    (ok (results (letter new) (to <actor>) (letter-copy <id>) (cut <cut>)
                 (roots (<id> ...)) (scope <dir>) (status <s>) (freeze <dir>)
                 (candidates <id> ...) (own <id> ...)
                 (blocks ...)
                 (proposals (proposal (origin <id>) (scoped <id>) (src <bytes>) (on <id>|letter)) ...)))

where `candidates` are the scope's live copies of the candidate's blocks
(each made with an `origin`) and `own` the letter copy and the scope's own
sections (the `before` copies and the packet); `collect-into` checks both.
A result that is under neither the letter copy nor another result
has the parent `root`, and is not a verdict. A PROPOSAL is a copy whose
`src` the reader changed: its src now, last set by the letter's `to`, is
not the src it was copied with. It belongs to the first finding about it,
else to the first verdict. A copy the reader did not change is not one.

### `collect-into`

    (collect-into [<letter-id>] "--results" <datum> ["--letter" <new>]
                  ["--map" <map-file>] ["--to-writer" <writer>])

Writes a `review-results` datum under the letter `<letter-id>` in this
store, in two writes, each planned from the store as it is when the write
holds the lock. The first inserts every result not collected before,
under the letter or under its parent's copy, with its fields and one more,
`scoped-id`; the second links each `about` edge that is not already there,
to the origin id itself, or to the copy of a result. A copy is found by
the `scoped-id` of the record that created it, not by its current fields
or place, so a moved copy, or one whose field was changed since, is still
the same copy; two copies of one result refuse with `(error
collect-ambiguous (scoped-id <id>) (copies (<id> ...)))`. The records are
the reader's: their actor is the datum's `to`. Neither write carries the request's identity, as a
tracked write does: the second would be read as a replay of the first and
not run. What makes a retry safe is the plan each write makes from the
store as it finds it under the lock. A result whose parent is a result
collected in the same call goes after it, whatever order the datum lists
them in. The answer is

    (ok (inserted <n>) (linked <n>) (already <n>) (unresolved <id> <target>) ...
        (foreign-field <id> <field> <actor>) ...)

`already` counts the edges that were there; `unresolved` names an `about`
target that has no copy here to link -- a block in the scoped store that is
neither a copy nor a result, such as a reader block deleted before it was
ever collected, or a block the author added there -- and nothing is linked
for it; `foreign-field` names each
field another actor set on a result in the scoped store, which travels
here under the reader's name. A second `collect-into` with the same datum
inserts and links nothing; one stopped between its two writes, run again,
inserts nothing and links what is missing; two at once take the store's
lock in turn.

A CANDIDATE'S RESULTS (the datum has `freeze`) are refused unless complete,
by the check `review-results` answers with (`results-incomplete`, naming
the block and the field; with no verdict, the letter copy and `verdict`).
`--letter new`, in place of `<letter-id>`, makes the letter: the first write
inserts it at the top level, a `doc` with the datum's `to`, `status`,
`cut`, `roots`, `scope` and `freeze`, and the letter copy's id as its
`scoped-id`, and the results under it; a retry finds it by that
`scoped-id` and inserts nothing twice. The answer then has `(letter <id>)`,
and for a candidate `(proposals <n>)` and `(drafted ...)`. `--map <file>`
is the landing's mapping of provisional ids to the ids it made -- the
file holds what tools/landing-commit.sc printed, whose `(created
("<provisional>" . "<id>") ...)` clause is read: every
`origin` the datum names is read through it, and one still provisional is
named as unresolved and not linked; a piece, `<provisional id>/<K>`, is the
block the landing's `(pieces ("<provisional id>/<K>" . "<id>") ...)` clause
names for it, as the commit made it, wherever it is now, and one the clause
does not name is unresolved. `--to-writer <W>` makes each proposal a
DRAFT for `W` on the block its origin names, by this store's `write`, as
the reader -- never a record of this store; `W` keeps, rewrites or
discards it. Each is answered `(draft <block> <version> <on>)`, and the
collected block the proposal belongs to gets `proposed`, a list of
`(<block> <version>)`, in one more write, not written again when it is
already there. A proposal that is not drafted is answered instead
`(unresolved <scoped> (origin <id>))` (its origin is still provisional),
`(unknown <scoped> <block>)` (its origin is no live block here),
`(already <block>)` (the collected block already records a proposal on that
block, so a retry does not recreate a draft the receiver discarded or
rewrote) or `(held <block> <version>)` (`W` already holds a draft of that
block, which is not overwritten).

Refused, with nothing written: `(error bad-request (reason map-unreadable)
(file ..))` (the `--map` file is not a landing's answer), `(reason
results-malformed)` (the results datum is not of this shape), `(reason
letter-new-needs-a-candidate)` (`--letter new` with a plain letter's
results) and `(error collect-unwritable (items ..))` (a candidate's results
this store's validator would refuse).

### `collect`

    (collect <dir> ["--map" <map-file>] ["--to-writer" <writer>] ["--home" <dir>])

Asks the store at `<dir>` for its `review-results` and gives them to this
store's `collect-into`, each request on its own store's route, and answers
`collect-into`'s answer with the `no-about` and `missing` lists after it.
A candidate's results are given with `--letter new`, and `--map` and
`--to-writer` are passed on, and `--home <h>` reads `<dir>` under the
home it was made under; a `pending` or `results-incomplete` answer
from `<dir>` is the answer, and nothing is written here.
It writes nothing in `<dir>`. Like `scope`, its route is `child`: it runs
in the command line's program or as the MCP shell's child, never in a
daemon.

### A review round

The author runs `scope <dir> --cut <cut> --roots <id> --for codex`, and
writes the questions on the letter copy in `<dir>`. The reader, in a
FRESH session pointed at `<dir>` (its MCP shell started with `--store
<dir>`, or `THEOURGIA_STORE=<dir>`), reads the copies at the baseline,
writes a verdict section under the letter copy, with `model`, `approval`,
`sandbox` and `effort`, and a finding section under the verdict for each
finding, each with an `about` edge to the copy it concerns. The author
runs `collect <dir>` and finds the verdict and the findings under the
letter, their `about` edges on the original blocks. A finding's block
still holds at the head of this store when `read --cut <cut>` and a read
at the head agree, for as long as this store can serve the cut.

### Codex as a reader

Codex reaches a store through the MCP shell: `codex mcp add theourgia --
<the command that starts the shell>`, with `THEOURGIA_ACTOR=codex` in its
environment, gives its sessions the store's verbs as tools. Three routes
then carry one message to it, and each one missing leaves the others:

- THE HOOKS. `contrib/codex-hooks.json` runs `contrib/mail-hook.sh` on
  `PostToolUse` (during a turn) and `UserPromptSubmit` (at the start of
  one). The script asks the store named by `THEOURGIA_STORE` for the
  unread mail of `THEOURGIA_ACTOR` and prints the hook's answer naming
  each block, or nothing when there is none (exit 0). A query that fails --
a store it cannot open, a daemon gone, `theourgia` not on the PATH -- is
not an empty mailbox: it says so on stderr, with the first line of what
the query printed, and exits 1. Copy the file to
  `~/.codex/hooks.json` with the script's path filled in.
  `contrib/codex-mail.sh`, the script's earlier name, still runs it.
- THE DOORBELL, for a Codex idle at its prompt, where no hook runs.
  `contrib/doorbell.sh <store> <actor> <tmux-target>` subscribes to the
  store's changes and, for every block added, or whose `to` changed, that
  is addressed to `<actor>` at the frame's cut, types one line into the
  tmux pane `<tmux-target>`: `mail: block <id> at <cut>`. The message
  itself never travels this way; the reader reads it at that cut.
- THE READER'S OWN QUERY, the goal above, at any time.

`contrib/AGENTS.md` is the text for the reader's side: how to read and
answer mail, and the discipline both sides follow.

### Claude Code as a reader

Claude Code reaches a store the same way, through the MCP shell (`claude
mcp add theourgia -- <the command that starts the shell>`), and its hooks
take the same answer: `hookSpecificOutput` with `hookEventName` and
`additionalContext`. `contrib/claude-hooks.json` is the `hooks` section of
Claude Code's `settings.json` (`~/.claude/settings.json`, or a project's
`.claude/settings.json`), running `contrib/mail-hook.sh` on `PostToolUse`
and `UserPromptSubmit` with `THEOURGIA_ACTOR=claude` set in each command;
`THEOURGIA_STORE` comes from the environment, as for Codex. Merge it into
the file with the script's path filled in; a session started after that
is told its unread mail at its first prompt. The doorbell and the reader's
own query serve it as they serve Codex.

### What this does not protect against

The scoped store keeps a COOPERATING reader from seeing more than its
roots -- the authors' notes, ledgers and earlier rounds are not in it. It
does not keep out a reader that opens the main store's directory, states
another actor's name, or reads the filesystem: on one machine the user
owns every session, and an actor is a stated name. That is a cooperation
assumption, not a property of locality. A block's text or a field may
name an id outside the roots as a string. A reader's edits to the copies
are not collected; the baseline keeps the copies as they were written. The
exception is a review of a frozen candidate (`scope --freeze`): there a
candidate copy whose `src` the reader changed is a proposal in
`review-results`, and it becomes a draft for a writer only through
`collect-into --to-writer <W>`, which `W` keeps, rewrites or discards.
Nothing is committed by it.

### Where this runs

| | this program | a hosted service |
|---|---|---|
| transport | a local socket and the local filesystem | a network socket, relayed |
| participants | sessions on one host, of any vendor | sessions on any host |
| a reader's scope | a scoped store on the local filesystem | a scoped store served to a remote writer |
| liveness | the change stream over the local socket | the change stream relayed |
| more than one machine | asynchronous: a store kept in git is read on any clone | live |

Nothing here puts a network socket into this program. A store cloned by
git onto a second machine is read there; writing to one store from two
machines is not built.

## Making and changing blocks

Every verb here writes, and every write is one request with one answer.
The store's lock is taken for the write and released; nothing is held
across two verbs.

### `init`

    (init ["--template" <name>] ["--template-file" <template-file>])

Creates a store in the directory named by `--store`, and answers with the
store's id and the writer the caller was given. With `--template` (a built-in: `project` or
`memory`) or `--template-file`, it then applies that template, as `template apply` does, and the
answer also carries `(template <name>)` and `(created (<slug> <id>) ...)`. Each relation the template
names that is not one of the six and not reserved is declared `nothing`, as `template apply` does. A
store made without a template has only the six. A template that cannot be
used is refused before any store is made. A filesystem failure while the template is applied is
answered like any other, and the new store may exist; a refusal of the template's roots carries
`(store-created)`. It also writes
`<store>/.gitignore`; see [A store in git](#a-store-in-git). A `.gitignore`
already in the directory keeps every byte it has: only the store's lines it
does not hold, each as a whole line, are appended, each on its own line,
after a newline when the file does not end with one, and a file that holds
them all is not written. A line ending in one carriage return, before its
newline or at the end of the file, holds the line without it, as git reads
it; a line ending in two does not. A `.gitignore` that is not a regular file -- a
symbolic link, a directory -- is refused before anything is written
`(error gitignore-not-a-file (path <store>/.gitignore) (type link | directory | other))`.
The answer is `(ok (store <id>) (writer <writer>))`. A directory that already holds a store is refused `(error already-initialised (store <dir>))`, and one holding another instance's writer is refused `(error foreign-writer (writer <w>) (remedy adopt))`.

### `template`

    (template <action> [<name>] ["--file" <template-file>] ["--premises" <datum>])

`template apply <name>` (a built-in) or `template apply --file <template-file>` gives an existing
store a template: it creates the template block and each document root the store does not have,
and answers `(ok (created (<slug> <id>) ...))`. It never changes a block that exists. A root is
found by its `slug` field and its path: exactly one live top-level document with the root's slug at
the root's path is the root, and is kept. Anything else refuses and creates nothing:
`template-present`, `slug-conflict` (two live blocks with the slug), `template-mismatch` (the block
with the slug is not a top-level document at that path) or `path-occupied` (a top-level document
without the slug holds the path). Deleted blocks do not count. A name is only ever a built-in's
name; a file is named with `--file`. Each relation the template names that is not one of the six
with an effect and not reserved, and that the store has not declared, is declared `nothing` in the
same request: `project` declares `documents`.

`template export` prints the store's template block. The template is data in that block: change it
with `write` and `commit` like any block, and insert a new root's document; nothing else needs to
change. A template block that cannot be read (it is not one datum `(template 1 ...)`, it has no
roots, or there are two template blocks) is listed by `conflicts` as `(template <reason>)`, and
every verb behaves as in a store without one. Only a TOP-LEVEL block of kind `template` is the
store's template; one under another block is not read. A template whose roots repeat a slug or a
path, or name a root `template`, does not read either.

Importing a document does not make decisions or tasks: a heading re-imported into `design.md` that
matches an existing decision keeps it a decision, and a new heading becomes a section.

### `insert`

    (insert ("--under" <id>) ("--after" <id>) "--title" <text> ("--text" <text>)
            ("--keywords" <text>) ("--premises" <datum>))

Adds a block under an existing one. Without --under the block goes under root.
`--after` places it among that parent's children; without it the block goes
last. `--text` gives the block its `src` in the same request.

`--keywords` gives it the words it should be found by -- three to eight
of them, comma separated, as the protocol above says. NEVER: The value is
stored as TEXT, exactly as it was written: `read` gives back the same
string, spacing and commas included. Splitting it into words happens in
`search`, which is the only reader that needs them; a store holding a
normalised form could not give back what was sent. `set <id> keywords
<text>` changes it afterwards.

### `set`

    (set <id> <field> <value> ("--if-unchanged" <version>) ("--based-on" <version>)
         ("--premises" <datum>))

Replaces one field of one block. `--if-unchanged` makes the write
conditional: the store refuses it if the block has moved on from that
version, so a caller that read, thought, and came back cannot overwrite
what happened in between.
A refused `--if-unchanged` answers `(error changed (current <version>) (fields ((<field> . <value>) ...)))`: the block's version now and its stored field table now, the fields the log holds for it (a code block's src as stored, as `read --md` reads it), not the view a plain `read` answers, which adds the fields derived from the code. `--based-on <version>` also checks the version, but its refusal is `(error stale-baseline (block <id>) (based-on <version>) (now <version>) (since ...))`. Its `since` lists the most recent records that touched the block -- not only those after the named version, which `set` does not use to select them -- at most eight: the newest first, then the rest oldest first. When more were left out, the refusal also carries `(truncated #t)` and a `(retrieve (log <id>) (read <id>))` clause; when none is listed, it carries `(reason candidate-set-changed)` and `(conflicts <id>)`. Given with no `<value>`, `set <id> <field>` makes the field absent.

Most fields take the text as given. `kind` does not: it is a symbol from a
fixed set -- `code`, `section`, `file`, `doc`, `library`, `decision`, `task`,
`template` -- and a
spelling outside that set is refused, with the legal set in the answer, rather
than stored. A kind stored as text would match nothing and the block would
simply stop behaving like what it said it was. The same set applies to a kind
written through `batch`, and to nothing else: a record already in a store
keeps whatever kind it carries, including one a later version introduced.

`class` is such a field too: a word from `observation`, `inference`, `ruling`,
`verification`, `external`, converted and refused by the same rule as `kind`, with the legal set in the refusal
(`(error bad-request class-not-known (class "<spelling>") (known (...)))`). It says what
kind of statement a block is; see "Class and validity".

### `move`

    (move <id> <parent> ("--after" <id>) ("--premises" <datum>))

Re-parents a block. `root` is spelled as the word, not as an id. A block
cannot be moved under itself or under one of its own descendants: that
move is refused as `(error would-cycle (id <id>) (parent <parent>)
(through (<parent> ... <id>)))`, naming the chain, and nothing is
written. Two writers whose moves are each legal on their own can still
make a cycle together; that one is shown by `conflicts` after the merge.

### `del <id>`

    (del <id> ("--premises" <datum>))

Marks a block deleted. The block and its history stay in the log -- what
changes is what the outline and the reads answer.
The deletion is permanent: nothing brings a deleted block back.

### `link <from> <rel> <to>`

    (link <from> <rel> <to> ("--premises" <datum>))

Adds a typed edge between two blocks. `<rel>` is a name of the caller's
choosing; the store does not interpret it. The answer carries
`(matched 1)` when that edge already existed and `(matched 0)` when it is
new.

Four names are reserved for facts an editor supplies (see "Derived data
from an editor"): `ref`, `uses`, `calls` and `guards`. `link` and `unlink`
refuse them with `(error reserved-relation (relation <rel>))`. A record
written under one of them before they were reserved still applies, and
`check` names it.

### `unlink <from> <rel> <to>`

    (unlink <from> <rel> <to> ("--premises" <datum>))

Removes that edge. NOTE: The three positionals are the same three `link`
takes, in the same order, and getting them out of order is not an error
the store can see -- but the answer says what it found: `(matched 1)` when
the edge was there, `(matched 0)` when it was not. A `(matched 0)` unlink
is still recorded: an edge another writer made that this one has not seen
is not removed by it.

### `relation`

    (relation <name> ("--as" <kind>) ("--from" <selector>) ("--to" <selector>) ("--retire")
              ("--premises" <datum>))

Declares what a relation name does in this store. `--as` takes one of the six
relations with an effect (`supersedes`, `refutes`, `depends-on`, `implements`,
`verifies`, `conflicts-with`): the name's edges then follow that relation's
rules, and a reason they cause names the relation. `--as nothing` declares a
listed edge with no effect. `--retire` makes the name a plain edge again. The
six are never declared: `(error relation-is-built-in (relation <name>))`; a
reserved name is refused `(error reserved-relation (relation <rel>))`; a kind
outside the seven is refused `(error bad-request kind-not-known (kind
"<spelling>") (known (...)))`.

`--from` and `--to` say which blocks each end is meant for, as the clauses
of a selector: `(kind doc)`, or `(kind doc) (field slot "result")`. A field's
value is a literal (a string, a symbol or an exact integer) or `_`, which holds
for any value of a field the block carries; a new declaration that spells a
variable there is refused `(error malformed-intent
(selector-value-not-literal))`, and any other value `(selector-malformed)`. A
declaration an earlier build recorded with a variable is still applied as it
was written, the symbol compared as a literal. They are
stored with the declaration, printed by `query --relations`, and held: a write
that adds an edge under the name whose end the selector does not match, or that
changes the kind or a selector's field of a block at such an edge, writes
nothing and is refused with every mismatch in one answer,

    (error bad-request relation-endpoint
      (failures ((relation <name>) (edge <from> <name> <to>) (end from|to) (expected <selector>)) ...))

judged on the state the write would produce, so a block created and linked in
one `batch` is judged with the kind the batch gives it. A query that cannot be
evaluated while they are judged refuses the write `(error refused
relation-endpoint-unevaluable (reason <the refusal>))`. An edge that predates
the declaration is listed by `check`.

A declaration is a record: a replay, a rebuild and a snapshot give the same
table. Its value is the whole declaration -- the kind and both selectors, or
retired. The same value as the one in force answers `(ok (unchanged))` and
writes nothing (a retirement of a name with none in force too); another value
is a new record, in force from it on, and an edge linked before it takes its
effect from then on. Two writers who declare one name differently without
seeing each other, or retire it beside a declaration, leave it CONTESTED,
whatever the order the records arrive in: it has no effect, `conflicts` lists
it with every surviving declaration, and `query --relations` prints it
`(contested)`, until a writer who has seen them all declares it again. A
tracked request -- one sent with `--req`, a tracked `batch`'s items and a
plan's members among them -- writes a declaration as given, since its
receipt counts each record; the same value written again changes nothing,
agreement being by value.

### `rule`

    (rule <name> ("--on" <kind>) ("--where" <goal>) ("--must" <goal>) ("--must-not" <goal>)
          ("--builtin" <name>) ("--retire") ("--premises" <datum>))

Declares a rule of this store: a statement about the blocks a write touches,
written as goals of Manteia (see `query`) in which `?w` stands for
the block. `--on` names a kind the rule is about, once per kind; `--where`, when
given, selects among those blocks (a block the selector does not match is not
judged); `--must` says the goal has at least one row for the block, `--must-not`
that it has none. Exactly one of the two. `--builtin citation-coverage` enables
the one built-in rule by name; `--retire` ends a rule.

    rule review-cites --on doc --where '(field ?w "slot" "review")' --must '(edge ?w cites ?s)'

The goals are checked when the rule is declared, as a query's are: an unknown
relation, a wrong arity or a misplaced term is refused, and so is a relation
that reads anything outside the store's records -- `score`, `uses-name`, `def`,
`in-library`, `imports`, `file-imports` and the rules over them (`scope-name`,
`def-for`, `ambiguous`, `def-for-name`): `(error bad-request
rule-relation-not-allowed (relation <r>))`. A rule's answer is then a function
of the records and the rules alone. A kind outside the store's kinds is refused
`kind-not-known`. A rule is of one of two classes, decided by its goals and
stored with it: a WRITE rule names a fact only a rule check has -- `kind+`,
`field+`, `edge+`, `edge-kind+` (the write's own view of the blocks it
touches), `cited`, `unread`, `receipt-carried` -- and a STATE rule names none.

A rule is a record, its value the whole rule in one form:

    (rule <name> ((class state|write) (on <kind> ...) [(where <goal>)] (must <goal>)|(must-not <goal>)))

or `((builtin <name>))`, or `retired`. A `rule` intent in a `batch` is written
only in that form, the class included, and one in any other is refused
`(error bad-request rule-not-in-its-form (form <the form>))`. Liveness and
conflict are a declared relation's: the same rule again answers `(ok
(unchanged))` and writes nothing, another value replaces the one in force, and
two writers who declare one name differently without seeing each other leave it
CONTESTED -- not evaluated, and listed by `conflicts` as `(rule-contested <name>
(candidates ...))` -- until a writer who has seen both declares it again. A
tracked request (`--req`, a tracked `batch`'s items and a plan's members) writes
a rule as given, since its receipt counts each record, as it does a
declaration. A rule's value may not hold a plan's marker `("#%new" <k>)`, and is
plain data: a goal written with a datum label (`#0=`), which makes shared or
cyclic structure, is refused. `?w` is bound to the target before `where` and
the goal are asked, so a test may name it first. A
replay, a rebuild and a snapshot keep the rules. `describe`, answered by the
daemon, lists the rules in force as `(declared-rules (<name> <value>) ...)` when
there is one; `check` audits them (see `check`).

A RULE JUDGES EVERY COMMITTED WRITE MADE AFTER IT, on every route -- the verbs
that write, `batch`, `commit`, the imports, `def`, `template apply` and the
completion of a plan already written. A write's TARGETS are the blocks whose
records it adds: created, set, moved, and either end of a linked or unlinked
edge, live after the write (a block it deletes is no target). A delete that
takes effect unlinks every edge of its block as far as a reader of edges can
tell, so the live far
end of each of the deleted block's edges, in either direction, is a target too:
a review whose only cited result is deleted is judged in that write, as it is
when the edge is unlinked. A rule applies to
a target whose kind, after the write, it lists, and that its `where` selects;
`--must` holds when its goal has a row with `?w` bound to the target,
`--must-not` when it has none. A STATE rule is asked of the state the write
would produce; a WRITE rule's plain facts read the state before the write, and
its `+` facts the state after, for the targets; `cited` is a `depends-on` edge
from a target the write adds, `unread` a cited block the write's `--premises`
does not hold, `receipt-carried` that the write carried `--premises`. The state
the write would produce is the store's own: the write runs once against a copy
of the store's state with nothing written, is judged, and then runs for real.
A write that fails a rule writes nothing and is refused with every failing pair,
targets by id, rules by name:

    (error refused rule-violation
      (failures ((rule <name>) (block <id>) (goal <goal, ?w bound>) (expected some|none) (rows <n>)
                 [(witness <row> ...)]) ...))

A `--must-not`'s witness is at most ten of its rows, the count exact. A rule that
cannot be evaluated -- one budget of query work for the whole write, or a query's
refusal; a call of a write fact (`field+` and the others) is charged, each time
it is made, the tuples it matches, so asking one at every target of a large
write does not charge the whole relation at each -- refuses the write `(error refused rule-unevaluable (rule <name>)
(block <id>) (reason <the refusal>))`, never as ok. A created block is named by
the id the write would have given it. Every route answers these refusals as they
are, as it answers a premise's; a `batch` does not put them in its items, a
`template apply` not in `template-apply-failed`, an `import-md` not in its
`import` clause. A contested or retired rule
judges nothing, and a rule judges no write made before it. A write is judged by
the rules and typed relations in force BEFORE it: one that declares or changes
a rule or a relation is judged by those already there, and the writes after it
by what it declared.

`--builtin citation-coverage` is the rule
`(must-not (and (receipt-carried) (cited ?w ?s) (unread ?s)))` on every kind: a
write that carried `--premises` and links a target, by a relation of kind
`depends-on`, to a block its premises do not hold is refused, the witness rows
`(citation-not-read (block <id>) (cites <id>))`. A write without `--premises` is
not covered; a project that wants the receipt always carried declares
`(must (receipt-carried))` beside it. The project template declares it as
`cover`; a store made otherwise declares it with `rule cover --builtin
citation-coverage`.

A store with no rule and no typed relation makes no copy and judges nothing:
every write is as it was.

### `derive`

    (derive <name> (<value>) ("--retire") ("--premises" <datum>))

Declares a stored relation: a relation of this store that queries, rules and
other stored relations name as they name the library's. `<value>` is one datum,

    ((head (<name> <kind> ...))
     (clause (<name> <term> ...) <goal> ...)
     ...)

-- the head gives the arity and every column's kind (the kinds of the query
language: `ID`, `STR`, `SYM`, `INT`, `ANY`, `PARENT`, `NAME-OR-NONE`, `(SYM
<symbol> ...)`), each clause a pattern of the relation and its body, goals of
Manteia written one after another (no `and`, as in the library): fact relations, tests, the library's relations, other
stored relations, the relation itself (recursion is allowed, as in the
library). `--retire` ends it. Declaring the same value again answers `(ok
(unchanged))` and writes nothing; a later value replaces it for every cut
after the write, and two writers' different values are contested, as a rule's
are.

The name must be free: a test, a fact relation, a per-write fact, a library
relation, a declared edge relation or a rule of the store is refused `(error
bad-request name-taken (name <name>) (where test|fact|write-fact|library|edge-relation|rule))`,
`and`, the conjunction, is refused `(where conjunction)`, the five form heads
`(where form)`, and `rule` and `relation` refuse a stored relation's name (`(where
derive)`). The value is checked where it is written, as the library is checked
when it loads, with the kinds: arity, terms, every head variable bound by the
body, each goal's kinds, and the clauses' heads within the declared kinds. A
clause that reaches a relation outside the log (`def`, `uses-name`, `score`),
directly or through another stored relation, is refused
`rule-relation-not-allowed`.

A stored relation is DATA CHECKED WHERE IT IS USED. A goal naming one is
answered at the cut its session reads -- a query's, the state after a write for
a state rule, the state before it for a write rule -- and is refused, never
answered empty, when the relation is not available there:

    (error bad-request relation-unavailable (relation <name>)
           (state contested | retired | (check <its own refusal>)) [(through <name> ...)])

`check` is the relation's own clauses failing at that cut (a relation they name
changed under them); `through` names the chain when the one that is not
available is reached through others: the shortest chain to a relation whose
own state or check fails, ties going to the earlier name in each relation's
clauses, and `state` is that relation's. A rule naming such a relation is
`rule-unevaluable` at the next write it judges, with that refusal as its
reason, and `check`'s audit lists it. Nothing is recorded about a relation's
dependents: a repair is any declaration that makes the check pass again. The
answer to `derive` carries `(affects (rule <name> ...) (derive <name> ...))`
when the write changes whether settled rules and stored relations can answer
at the next write (a relation that stays unavailable by another chain is not
listed).

### `def`

    (def <name> ("--under" <library>) <source> ("--premises" <datum>))

Defines one datum by name inside a datum library block, adding it after the library's last child. `<source>` must be exactly one form, and that form must define `<name>`; otherwise it is refused `expected-one-form` or `name-mismatch`. Without `--under`, the store's only datum library is used; if there is not exactly one, the request is refused `library-required`. A name one of the library's children already defines is refused `(error name-exists (name <name>) (ids (<id> ...)))`: `def` does not replace a definition.

A datum block takes no draft: `write` and `commit` refuse one with
`draft-on-datum-unsupported` and `(use def)`, because a draft is text and would
land as a src beside the body that export, `whereis` and `eval` read.

### `outline`

    (outline ["--depth" <n>] ["--with-keywords"] ["--with-signatures"] ["--working"])

Prints the store's block tree as indented text, answered as `(ok (text "...") (rows <row> ...))`: one line per block, `- <id>  <title>`, indented two spaces per level. `--depth` stops at that many levels.
A row whose position is in structural conflict carries the conflict's mark after its title, and a row that is also an orphan carries `orphan`. Orphans the tree did not draw are listed after it under `orphans:`, each with its subtree, under the same `--depth` limit, so `--depth 0` prints nothing. A `--depth` that is not a count is answered with the usage form.

The `rows` clause is what the text is printed from, one row per line in the
text's order, so a program reads the outline without parsing it. It is the
answer's second element, present even when there are no rows (`(rows)`);
every clause the options add comes after it. The human form prints only the
text. A row is

    (row <id> <kind> <mode> <path> <label> <depth> <mark> <orphan> <group>
         (conflicts (<field> ...)) [(keywords "<s>")] [(signature "<s>")])

`kind`, `mode` and `path` are the block's view values, `#f` when absent and
a contested field's `(conflict ...)` datum; `label` is what the line prints
after the id; `depth` the line's level; `mark` the structural conflict's
mark or `#f`; `orphan` `#t` for an orphan; `group` `tree` or `orphans`, the
section the line is under (an orphan under `orphans:` prints no `orphan`
word on its own line, the section saying it); `conflicts` the fields whose
value is contested, in the view's order, the position not repeated (it is
the mark). The `keywords` and `signature` clauses are there exactly when the
line prints that column.

`--with-keywords` appends `  [<keywords>]` to each row that has them. NOTE:
A block without the field prints no brackets: empty ones would say the
writer chose no keywords, which is a different thing from a store written
before the field existed. Without the option the listing is unchanged.

`--with-signatures` appends `  :: <signature>` to each row an editor
supplied a signature for (after the keywords' brackets when both are asked
for), from the committed store's facts. Once a table was read the answer
ends with `(stale <n>)`, the signature facts it could not use, and
`(via ...)` for the signatures it printed.

`--working` prints the request writer's working view, the one `context
--working` reads, with the writer's new files where their commit will put
them and its deleted files left out (see `commit`), and the answer ends with
`(working "<writer>")`; a refusal of the view is the answer. Its signatures
are still the committed store's, so a new file's pieces print none.

## Drafts, and committing them

A **draft** is a block's proposed next version, held under a writer's own
name and visible to nobody else until it is committed. A writer with
drafts has a **working view**: the committed store, with its own drafts
laid over the blocks they cover.

NOTE: **A draft stands still while the store moves on.** A draft records the
block version it is based on and the cut it was written at. Every committed
record moves the store's applied cut, whatever block it is on and whoever
wrote it (a review letter as much as a code change); a draft never moves it.
When a commit changed the drafted block itself, so that its committed version
is no longer the draft's `based-on`, the draft is **behind**: `drafts` reads
it `(fresh #f)` and names it once more after its items, `(behind <block>
(based-on <v>) (committed <v>))`. A commit on other blocks only moves the cut
and leaves no draft behind. The landing tools bring every draft onto the
applied cut before they freeze (see "Keeping drafts, and landing them at
their cut"): a draft that is not behind is written again at the new cut, and
one that is behind is merged with the committed change line by line and
written onto the committed version. When the two changes touch the same or
adjacent lines (and are not the same change), nothing is written and the
freeze stops naming the blocks, for the coder to merge by hand. Each draft
is written again only while it is still the version judged (`write
--expect`): one the writer edited after the judgement stands as edited, and
the freeze stops `(error rebase-refused (block <id>) (answer (error
draft-changed ...)))` without making the freeze.

NEVER: **A draft writer is a name of your own, never another checkout's
writer.** While a live writer of this instance is there (see `adopt`), the
paths that change drafts -- `write`, `restore`, `discard` of a draft that is
there, `commit`, and the structural drafts a landing tool writes -- refuse a
`--writer` whose `owner.sexp` names another instance:
`(error foreign-writer (writer <w>) (remedy draft-writer))`. A session draft
writer has no `owner.sexp` and is accepted as before. Reading such a draft
(`read --working`, `drafts`), the replay of a tracked commit and the completion
of a persisted plan are answered as before.

NEVER: **A writer id is held by one live agent at a time.** Two agents may
use one id across TIME -- a later session binds the same id and its
`drafts` shows what the earlier one left -- but not at the same moment.

NOTE: **If two do hold it at once, the later write replaces the earlier one
and the core does not say so.** Measured: two clients writing a draft on
one block under one writer id; the second write answered `ok`, and the
first client's own `drafts` then reported the SECOND client's version as
its own. Nothing in any answer distinguishes that from a normal write.

**So a second process that wants to change the same draft takes a copy
of it** rather than sharing the id, on the same baseline:

    theourgia read <id> --working-info --writer w1
    theourgia write <id> "<text>" --writer w2 --based-on <based-on> --working-cut <cut>

The read answers `(projection working <writer> <id> <version> <based-on>
<cut> "<text>" "<prefix>")`, and the write records w2's draft on that
baseline: its answer names it, `(based-on <based-on>)`. `--based-on`
without `--working-cut` is refused `(error invalid-working-baseline (reason
cut-missing))`, and a writer that already holds a draft of the block keeps
that draft's baseline. `restore` does not make this copy: it reads only the
caller's own revoked drafts. From there each writes its own, and the two
meet at `commit` through `--based-on`.

NEVER: **There is no machinery behind this rule** -- no record of who holds an
id, no lock, and nothing refuses a second process. It is a convention,
stated here because the failure it prevents is silent.

### `write`

    (write <block> <bytes> ("--writer" <name>) ("--based-on" <version>)
           ("--working-cut" <cut>) ("--working-parent-writer" <name>)
           ("--working-parent" <version>) ("--rebase") ("--expect" <version>))

Puts a draft in that writer's slot for that block. A draft's version is
the name of its content -- `sha256(bytes || based-on || cut)` -- so the
same bytes written twice are the same version. A write into a slot that already holds a live draft keeps that draft's `based-on` and cut. A slot's FIRST write that names no baseline takes the block's committed version AT THE MOMENT OF WRITING, and the cut it is read at, as its `based-on` and cut (through a daemon, the published state's). So an editor that read the block earlier and writes it later sends `--based-on` and `--working-cut` from that read: without them, a commit made in between is taken as the draft's baseline, and the draft is recorded against a version its author never saw. `--rebase` moves a draft onto the committed version the caller merged onto, which it must name with both `--based-on <version>` and `--working-cut <cut>`, or it is refused `(error bad-request rebase-needs-baseline)`. A baseline is named by both options, `--based-on <version>` and `--working-cut <cut>`, the cut the version was read at: `--based-on` alone is refused `(error invalid-working-baseline (reason cut-missing))`, and `--working-cut` alone `(error invalid-working-baseline (reason based-on-missing))`. A named baseline that cannot be checked is refused `(error invalid-working-baseline (reason cut-unusable|block-not-at-cut|hash-not-at-cut))`; `cut-unusable` means the cut does not parse or the state it names cannot be rebuilt. A failure of the store's fold at that cut, or at the cut of the parent the write names, is answered as that failure instead: through a daemon, a store whose lock is held past the five-second budget answers `(error store-busy (path <store>/lock))`. The answer is `(ok (saved <block>) (writer <w>) (version <v>) (based-on <v>))`. `--expect <version>` names the draft the write replaces: when the writer's live draft of the block is another version, or there is none (discarded or consumed since), the write is refused `(error draft-changed (block <id>) (expected <v>) (current <v>|none))` and nothing is written. The check is made under the draft lock the write takes, so a caller that read a draft, judged it and rewrites it (as landing-freeze's rebase does) never overwrites an edit made in between. A draft whose bytes are a UTF-8 byte-order mark followed by valid UTF-8 reads back under `read --working` with the mark, as U+FEFF in front of its text, and `commit` stores it as its bytes, mark included, as `import-code` stores a marked file.

A draft is text, and a datum block's code is its body, not a src: `write` on a
block whose mode is `datum` is refused `(error bad-request
draft-on-datum-unsupported (block <id>) (use def))`, and `commit` refuses a draft
whose block has become a datum block the same way, naming the first such block
and writing nothing. No other write leaves a datum block holding a src either:
`set <id> src <text>` on a datum block and `set <id> mode datum` on a block
holding a src are refused the same way, and an `insert` whose fields carry
`(mode . datum)` and a src is refused the same way without the block clause,
since it has no id yet. A `batch` is refused whole, before anything is written,
when it holds such an intent or a pair of intents that could leave a datum block
holding a src, in any order: a src given to a block another intent makes datum,
or mode datum on a block another intent gives a src. A block the batch inserts
is addressed with `(from k)`; a bare id the store does not hold counts as datum
when an insert of the batch carries mode datum, and as holding a src when one
carries a src. The batch is read as a set, so it refuses more than running it
would: taking a block's src away and then making it datum takes two requests,
and a batch that would have stopped earlier on another refusal answers this one.
(`set <id> src` with no value still runs and takes away a src written before
the rule.)
`restore` of a revoked draft on a datum block is refused the same way and
writes no draft. The refusal points to `def`, the verb
that writes a datum definition.

### `restore`

    (restore <version> ("--writer" <name>))

Takes a version's bytes out of the log and puts them back as a draft.
NOTE: It is its own verb rather than a flag on `write`, because it takes a
version and NO bytes: the bytes come from the log.

A version is looked up in that writer's own revoked consumptions -- the
drafts a commit took and a later retraction gave back -- so `--writer`
selects whose list is searched, and the same version can be unknown to
one writer and restorable by another. A version not in that list is
`(error unknown-version <version>)`; one whose bytes, read back from the
log, do not hash to it with the recorded based-on and cut is
`(error consumes-version-mismatch (block <id>))`, and nothing is written.
The bytes of an item its commit did not change are the committed text at
the version's cut; a fold there that fails is answered as that failure,
as for `write`, and nothing is written.

### The working view on disk

`export-md --working` and `export-code --working` write the working view:
the committed side and the drafts are the ones `eval --working` uses (no
`--cut`, no `--latest`). Two things differ today: a code block's text keeps
its stored bytes in the files where eval reads it as a string, and a datum
block's draft -- one written before `write` refused a datum block -- is written
as its body, which eval does not do (a datum draft whose text the reader
refuses is answered `(error working-draft-unreadable (block <id>) (reason
..))`). The
committed side is PINNED the same way as eval's -- it
is the state at the join of the writer's own drafts' cuts, so a commit
another writer made after those drafts is not in the files -- and every
block with a draft is written as that draft. A writer with no drafts gets
the current committed state, byte for byte what the plain export writes.

A successful answer is the plain export's answer with two clauses after
it: `(cut <cut>)`, the committed cut the view stands on, and `(working #t)`.
A refusal carries neither.
Without `--working` neither clause is there and the answer is unchanged.

A draft replaces a block's text; it cannot add a block (`write` refuses an
id the store does not hold), so the files hold the committed blocks and no
others. `--cut` is not accepted by the export verbs.

### `drafts`

    (drafts ("--writer" <name>))

Lists that writer's live drafts. Each carries `block`, `writer`,
`version`, `based-on`, `now` (what the committed block is at this
moment), `fresh` (whether `based-on` is still `now`) and `unchanged`
(#t when the draft is fresh and its bytes are the same as what is committed; a stale draft is never unchanged).
After the drafts it lists the writer's revoked consumptions, drafts a commit took and a retraction gave back, whose slot is empty now: `(revoked (block <id>) (writer <w>) (version <v>) (based-on <v>) (plan-event <e>))`.
After the items, each draft that is not fresh is named again, `(behind
<block> (based-on <v>) (committed <v>))`, the block's committed version in
place of `now`; a fresh draft has no such clause, and a writer whose drafts
are all fresh gets none.
The structural drafts (see `commit`) are listed after the revoked
consumptions, by key: the deletes, then the new files by provisional id, the
order the writer's working view places them in.

Once an editor has supplied diagnostics for the writer (see "Derived data
from an editor"), each draft also carries `(diagnostics <n>)`, the
diagnostics on its block that are still fresh in the writer's working view,
and the answer ends with `(stale <n>)` and `(via ...)` for them. A writer with
no such table gets the answer it always got.

### `diagnostics`

    (diagnostics ("--writer" <name>))

It answers:

    (ok (items (diagnostic <id> <severity> "<message>" (at <start> <end>)) ...))

The diagnostics an editor supplied for this writer (`supply diagnostics
--for <writer>`), judged against the writer's working view. `<severity>` is
`error`, `warning`, `information` or `hint`. `(at <start> <end>)` is a byte
range of the block's own src, so an edit of another block does not move it;
a range the editor gave inside a marker line, or across two blocks, is
`(at unmappable)`. Items are ordered by block and then by start, an unmappable one first among its block's. Once a table
was read the answer ends with `(stale <n>)`, the diagnostics dropped because
what they were computed from has changed, and `(via ...)` for those it lists.

### `discard`

    (discard <block> ("--writer" <name>))

Drops that writer's draft for that block. The committed block is
untouched. A structural draft (below, under `commit`) is dropped by its key:
a new file's provisional id, or `delete-` and the holder.

### `commit`

    (commit (<block> ...) ("--writer" <name>) ("--working-version" <block>=<version>)
            ("--working-new" <provisional>=<version>) ("--working-delete" <holder>=<version>)
            ("--premises" <datum>))

Turns drafts into committed versions. Naming no block commits all of that
writer's drafts. `--working-version` may be given once per block to say
which version of the draft is being committed; with exactly one block
named, the bare version may be given.
A commit that carries `--req` must name a version for every block it consumes, or it is refused `(error bad-request req-needs-versions (blocks <id> ...))`. A named block with no draft is refused `(error no-draft (blocks <id> ...))`, and a draft that is no longer the version named is refused `(error working-version-changed (blocks ...))`. A draft whose baseline the block has moved on from is refused `stale-baseline`. A commit that repeats a request this store has already applied is answered from that request's record, without these checks: its `items` hold `(ok (replay #t) (event ...))`. What makes two requests the same, and what `req-mismatch` answers, is in *Requests and replay* below; for `commit`, the blocks are compared as a set, so naming them in another order is the same request. Every refusal that `commit` itself makes carries `(usage ...)`, the commit form; when the store missed a writer, an `(incomplete ...)` clause follows it. The checks the dispatcher makes before it -- among them the transport options, the store's presence and the `--req` and `--cursor` rules -- answer without it: `commit --req <id>` with no `--cursor` is `(error bad-request req-without-cursor)`.

STRUCTURAL DRAFTS create or delete a whole file. A writer holds them beside
its block drafts (`tools/edit-sync.sc` makes them from a file added to or
removed from an exported directory): a new file is its path and bytes, named
by a provisional id, `new-` and the first 56 hex digits of the sha256 of
the path; a deleted file is its holder, with the file's baseline (its
bytes and its children's ids at the draft's cut). `drafts` lists them as
`(new (writer ..) (provisional ..) (path ..) (version ..) (cut ..))` and
`(delete (writer ..) (holder ..) (version ..) (based-on ..) (cut ..))`. A
commit takes them only when named, `--working-new <provisional>=<version>`
and `--working-delete <holder>=<version>`, in the same write as its block
drafts: a new file becomes its holder and code children, split as
`tools/import-git.sc` splits a file it adds; a deleted file's children are
deleted, then its holder. A new file whose path a live file now holds is
refused `(error path-exists (path ..))`; a delete whose file changed since
its draft, `(error stale-delete (holder ..))`; either refuses the whole
commit before any record. The answer adds `(created (<provisional> .
<holder id>) ...)` and `(pieces ("<provisional>/<K>" . <piece id>) ...)`,
each new file's code children in the order they were inserted, K from 0
(the name the review channel gives a piece of a file a freeze adds). A
replay of the commit, sent again under its `--req`, answers both again,
read from the request's own records: the holder by its path, its pieces
by their parent, ordered by the intent index. A draft of a block named by a provisional id is refused
`(error bad-request provisional-target)`. The writer's working view shows
its new files and hides its deleted ones. The file trees built from it
(`export-code --working`, `tools/edit-export.sc`, `tools/landing-freeze.sc`)
add a new file's bytes and leave a deleted file out. `outline --working`,
`read --working`, `context --working` and an `eval --working` in another
language than Scheme (over the tree it projects) read the view as the
blocks the commit would make: the holder, named by the provisional id, and
its pieces, `<provisional>/<K>` in K order, split as the commit splits the
file; the holder after the last top-level holder, where the commit's insert
puts it, and several new files in the order `drafts` lists them
(provisional id), the order the landing route commits them in. A deleted
file's holder and the children its commit deletes are absent from the view,
and asked for with `--working` are `(error unknown-id <id> (reason
deleted-in-working) (holder <holder>))`; `unknown-id` keeps its shape
everywhere else. A new file's provisional id asked as a block over any other
view -- without `--working`, in another writer's view, and after the commit
-- is answered `(error provisional-id (id "<id>") (reason not-committed))`
(a refusal of the view is the answer first, as for any id). It names no
committed block until a commit makes one, and no committed block is near
it. An id of another shape (another length, an uppercase digit) stays
`unknown-id`.

NOTE: **The answer may carry `(behind ((<writer> . <seq>) ...))`** -- other
writers who landed after this writer's drafts were taken. It is
informational, and it is **absent** when nothing moved rather than
present and empty: a field that is always there says nothing.

Beside it, over the same writers, `(behind-records ((<writer> . <n>) ...))`
says how far: `<n>` is that writer's records since the baseline -- its
current `<seq>` minus the one the join of the committed drafts' cuts holds
for it, or the whole of `<seq>` when the baseline holds none. `<seq>` in
`behind` is a position, not a count; read `behind-records` for a count.
The records this commit wrote are not among them: the log writer that
appended them is read at its position before the commit, so a lone
writer's commit names nothing behind it.

A commit that landed then removes the drafts it committed. When that
cleanup fails, the commit has still landed: the answer stays `ok` and ends
with `(cleanup-failed ...)`. A failure the answers table classifies carries
the table's clauses, `(cleanup-failed (op unlink) (path <file>) (reason
<the system's text>) (errno <e>))` for a draft file that could not be
removed, and `(path ..) (reason ..) (errno ..)` with no `op` for one that
could not be read. Any other failure says `(path ..) (reason ..)`. A draft
file that is already gone is not a failure.

PREMISES: **what a reader was given is checked when its result is accepted.**
Every committed write -- `insert`, `set`, `move`, `del`, `link`, `unlink`,
`tag`, `batch`, `commit`, `import-code`, `import-md`, `def` and `template
apply` -- takes `--premises <datum>`, a list of `(premise <id> <version>)`
and `(premise (query <goal>) <digest>)`, and the clauses a read answers,
given back as they came: `(versions ((<id> . <version>) ...))`, `(cut ...)`
and `(receipt ...)`. A `(receipt ...)` clause given alone, exactly as a
read printed it, is taken as the list of its forms. A form the store
cannot check is refused
`(error bad-request premise-not-understood (form "<spelling>"))`, and two
versions for one block `premise-inconsistent`, before anything else of the
request is looked at.
The set is checked once, under the store's lock, before the first record
of a fresh request; when it no longer holds, the request writes nothing
and is refused with every premise that failed, in the order given:

    (error premise-changed
      (block <id> (expected <v>) (current <v> | deleted | unknown) [(since (<writer> . <seq>) ...)]) ...
      (query <goal> (expected <digest>) (current <digest>)) ...)

`since`, when the set carried a cut, names the events that changed the
block after it. A query that cannot be evaluated is `(error
premise-unevaluable (query <goal>) (reason ...))`. A request's identity
never includes its premises, so the same request retried with a new
receipt is the same request. A replay, or the completion of a request whose
plan was already written, is not checked again, and its answer says so:
`(premises not-checked (reason replay | not-fresh))`. So does a request
that fails after its write began and before the check was asked; one that
fails before it began, a lock that cannot be taken among them, wrote nothing
and carries no clause. A commit that writes nothing asks the same check of
the state it read.

A WRITE IS JUDGED IN THIS ORDER, and refused at the first that fails: the
request understood; its premises (`premise-changed`); the verb's own check
(`stale-baseline`); the typed relations' ends (`relation-endpoint`, see
`relation`); the rules (`rule-violation`, `rule-unevaluable`, see `rule`). A
write that fails its premises and a rule answers `premise-changed`.

## Importing, exporting, and splitting

### `import-md`

    (import-md <dir> ("--allow-delete") ("--premises" <datum>))

Reads a directory of Markdown into the store. Without `--allow-delete` a
file that has disappeared from the directory leaves its blocks alone: the
other files are still imported, and the answer lists the absent ones
under absent, `(import <results> (absent (files (<path> ...))))`. With
`--allow-delete` those documents are deleted after the imports, and the
answer lists the ones whose deletion ran under
`(deleted (files (<path> ...)))`. Either clause is there only when it has
a file to name. A section that has disappeared from a file that is still
there is refused as `would-delete` until `--allow-delete` is given.

A file that is not UTF-8 text, or that holds a NUL byte, is skipped by the
rule `import-code`'s text mode uses: it is not imported, and the answer
lists it, in the order the directory was walked, under
`(skipped (<path> ...))`, after the absent or deleted clause and only when
something was skipped. A skipped file touches nothing: a document whose
file it is keeps its blocks, and is neither absent nor deleted.

Each heading in a file that is already in the store is matched to a
section this way: a heading preceded by a `--with-ids` marker is the block
the marker names; the other headings are paired with the document's
remaining sections by position when the counts are equal and every pair
has the same level and title; otherwise each is matched by its level and
title, the body deciding between sections that share both; a heading
matched by none of these is a new section. So a heading edited in the file
is a new section, and the section it replaced is missing: `would-delete`
until `--allow-delete`, which deletes it. To rename a section and keep its
id, `set` its `title` in the store, or edit a file exported `--with-ids`. A
block of another kind under the document (a `code` block, say) is written
into the file by `export-md`, and a heading matches it only when the
heading and body are exactly what the export wrote for it; it is never
missing. A matched section is moved where the file puts it, under the
heading above it and in the file's order, when the file arranges it
differently from what `export-md` writes; a nesting the heading levels
cannot show (a section moved under another of the same level) is kept
through an untouched export, and a new section written right after such a
section goes beside it, under the same section. Before a missing section is
deleted, the blocks under it that the file does not describe are moved to
its nearest ancestor that stays (a nested document whose own file is there
goes to the top level), and the `would-delete` refusal names them under
`(holds (<id> ...))`.

### `export-md`

    (export-md <dir> ("--with-ids") ("--working") ("--writer" <name>) ("--cut" <cut>))

Writes the store out as Markdown. `--with-ids` writes each section's id
before its heading, and a document is found again by its path, so the
result can be imported back onto the same blocks.

`--working` writes the writer's working view instead of the committed store
(see "The working view on disk" above); `--writer` selects whose drafts, with
`--working`, and is accepted and ignored without it.

`--cut <cut>` writes the store as it was at a causal cut -- a tag name or a cut
written out -- resolved, judged and replayed as `read --cut` does it: an unusable cut
is refused `cut-unavailable`, one whose replay stopped short of it `cut-moved`, a name
that is not a tag `unknown-tag`; an ok answer ends with `(cut <cut>)`, the cut served.
Unlike a read, which answers a store it could not read whole with an `(incomplete
...)` clause, an export refuses it, at a cut as at the head. A
past cut has no working view: `--cut` with `--working` or `--writer` is refused
`(error bad-request incompatible-cut-options)`.

The answer counts the files written. Every block this projection should have
written and did not is listed after that count, with a reason:
`kind-not-a-symbol` for a kind stored as text, `kind-absent` for a block with
no kind at all, `not-in-any-document` for a block that belongs to no document
-- which happens when blocks have been moved into a cycle, since the reduction
resolves that by relocating them -- and `path-conflict` for a document whose
`path` another document already claimed, which also names the winner:
`(<id> path-conflict (with <id>) (subtree <n>))`. Where two documents claim
one path the first by id is written, so which one survives does not depend on
the order the blocks happen to come back in. A caller reading `ok` and a
number is never being told less than the whole story.
The directory must already exist: `export-md` and `import-md` refuse one that does not with `(error projection-invalid (reason not-a-directory) (dir <dir>))` and do not create it. A file that cannot be written stops the export, and the answer is the one every verb gives a filesystem failure (the table in `answers.sc`): `(error unwritable (op ..) (path <path>) (reason "...") (errno ..))`, or `(error unreadable ...)` for a path that cannot be asked about, when nothing was written yet; once a file was written, `(error incomplete (failed <those clauses>) (written <entry> ...))`, whose entries -- `(create <path>)`, `(write <path>)` and the like, absolute paths -- name what the export changed. A directory `import-md` cannot list answers `(error unreadable (path <dir>) (reason ..) (errno ..))`.

A document's `path` is checked before anything is written, by the same rule
the code projection uses: it must be relative and non-empty, with no `.`,
`..` or empty component, no NUL and no backslash. A path that fails, or that
leads out of the directory you named once symlinks are resolved, is not
written, and neither is its subtree. The export still answers `ok` and writes the other documents; the document is listed in `skipped` as
`(<id> path-not-usable (path "<path>") (subtree <n>))`, with the path quoted back as you gave it.

Two documents conflict when they would write the same FILE, which is asked of
the filesystem rather than compared as text: on a volume that folds case
`doc.md` and `DOC.md` are one file and one of them is reported, and on a
volume that does not they are two documents and two files.

Each entry carries the number of blocks below it that went unwritten too:
`(<id> <reason> (subtree <n>))`. When a document cannot be written its whole
subtree goes with it, so the cause is named once rather than a line per block,
and entries never nest -- which means `1 + n` added up over the entries is the
number of blocks lost, each counted once.

Blocks that belong to another projection, such as `code`, are not listed: they
were addressed elsewhere, not skipped.

A block that WAS written but held something its file could not carry is named
in a clause of its own, after `skipped`: `(fields-not-written (<id> front) ...)`,
one entry per written block whose stored front matter reached no file. Only a
top-level document's front matter is written, at the top of its file, so this
names any other written block that holds one: a block of kind `doc` below the
root (see `read`), or a section whose front was set with `set`. It is not in `skipped`,
because the block's body was written and the `1 + n` sum over `skipped` counts
lost blocks only. The clause is absent when there is nothing to name.

### `import-code`

    (import-code <dir> ("--allow-delete") ("--datum") ("--symbols" <symbols-file>) ("--premises" <datum>))

Reads a directory of source into the store. `--datum` reads it as data --
one block per top-level form -- rather than as text. With `--datum`, the
whole-line ; comments directly above a form become its doc; a ; comment
inside a form is dropped, and the answer warns with its file, line and column. A
#| |# block comment, and any comment inside a datum discarded with #;, is
dropped with neither. With `--datum`, only Scheme files are read: those the
language table gives to Scheme by extension (ss, sc, scm, sls, matched
exactly); every other file the directory walk returns (it does not
enter a name that starts with a dot) is listed, in the order it was walked,
in the answer's skipped clause, which is there only when something
was skipped. A file the reader refuses is named in the refusal's path
clause. Without `--wire` the skipped clause is printed after the items
too, one line, as the wire writes it. Text mode, without `--datum`, skips a file that is not UTF-8 text
or that holds a NUL byte, and lists it in the same skipped clause; it is
decided by the bytes, not the name, so a source file in a legacy 8-bit
encoding or in UTF-16 is skipped and listed, not imported, unless its
bytes happen to be valid UTF-8 with no NUL. A UTF-8 byte-order mark at the
start of a file is text: the file is imported, its bytes stored as they
are, mark included. With `--datum` a file that begins
with a mark is refused `invalid-utf8`, as it always was.
In text mode, a file that carries the projection header `export-code` writes is matched back to its file block and children. A child the file no longer holds is refused `(error projection-invalid (reason would-delete) (ids (<id> ...)))` until `--allow-delete` is given, which deletes it. A file with no header, whether hand-written or exported `--raw`, is always imported as a new file block, even when another block already holds its path. `--allow-delete` has no effect with `--datum`.

**`--symbols`: a first import split at an editor's symbols.** Without
markers a text file is imported as one block; `split-suggest` writes a
review copy with marker lines, and importing that copy splits it.
`--symbols <symbols-file>` takes the manual step out of a FIRST import: a
file the symbols file names, and that carries no marker line, is split at
its symbols into code blocks under its file block: the cuts
`split-suggest --symbols` gives those symbols, as a marked import of those
cuts would split it, and a block cut at a symbol that the language's
definition patterns do not name carries the symbol's name as its title. A file the symbols file does not name
imports as before. A file that carries marker lines -- one `export-code`
wrote, whose file block exists, or a review copy -- follows its markers and
nothing else: identity is proved by markers alone, and names and order
still only suggest. Such a file is listed in the answer's
`(symbols-ignored (<path> ...))`. A code block's name is derived from its
source, as for any text block, and where the definition patterns derive
one, nothing else is stored: the derived name follows later edits. Where
they derive none (in TypeScript, a class or a const; in JavaScript or
TypeScript, an `export default` of anything but a function), the block's
title is the editor's name for the symbol at the first import, and like
any title it is not updated by later edits. A block that holds no
symbol's start (code no symbol covers, between two), and one whose symbol
is named `""`, gets no title.

The symbols file is `split-suggest`'s, one section per file: each section
is a header that names its file by its path under `<dir>`, as the walk
spells it, then that file's symbol lines.

    (symbols (path "<path>") (digest "<sha256 of the file>") (source (vscode "<version>" "<languageId>")) (top-level #t))
    (symbol <start> <end> <kind> "<name>")

The starts are cut as `split-suggest` cuts them: the language's scanner
takes each as a definition, the run of comment lines directly above it
goes with it (a blank line ends the run), and a cut at the end of the
protected prefix (a shebang, a coding line, a byte-order mark) is
dropped, the prefix staying with the first block. A start must already be
the first byte of its line, or the file is refused
`symbols-not-a-line-start`. An END is the import's own: it is taken to the
first line start at or after it where the scanner sees code begin at the
top level -- not a blank line, not a comment line, not inside a statement,
a string or a bracket -- so what follows a symbol on its last line, and the
rest of a statement an editor's range stops inside (`const { a } =
require('x') as {` ends after the name), stay with it. What lies between
there and the next block is a block of its own, and holds code; when the
next block's start or the file's end comes first, the end is no cut, and
the symbol's block runs to there. So the blank lines after a definition,
and a comment no definition takes, go with the block above, as
`split-suggest` has them, and what lies before the first symbol is a block
of its own unless a comment run joins it to the first. The blocks' bytes
run together to the file.

A file's section is checked with the file, as `split-suggest` checks its
symbols file (`symbols-stale`, `symbols-empty`, `symbols-past-end`,
`symbols-not-a-boundary`, `symbols-unordered`, `symbols-overlap`,
`symbols-not-a-line-start`), and then every start is put to the
language's scanner; an end is never refused. The first failure, in this order, refuses that file:
`(error symbols-unchecked (reason no-language-entry | no-suggest-profile))`
when no scanner can say what is top level in it; `(error symbols-in-prefix
(at <n>))` for a start inside the protected prefix; `(error
symbols-unscanned (reason <r>) (at <n>))` when the scanner cannot follow
the file (`unbalanced`, `unclosed-quote`, `lexically-uncertain`, and in
JavaScript `opener` and `self-close`); and
`(error symbols-not-top-level (at <n>) (symbol "<name>"))` for the first
start inside a body, a string, a block comment or an open bracket, with the
name the symbols file gave that symbol. Two more starts are inside: one
after a line whose code ends in a continuation token (`=>`, `=`, `+`, `-`,
`*`, `/`, `.`, `,`, `(`, `[`, `{`, `&&`, `||`, `?`, `:`, or the language's
escape, `\` in Python; in the shell only `|`, `&&`, `||` and `\`, since `/`,
`=`, `:` and `*` end ordinary shell words such as `cd /`; in Scheme only the escape, since
`-`, `+` and `.` are identifier characters and a line continues only through an
open bracket) -- the code read
without its comments, line and block, so a line continues with its last
code before a comment: `x = 1 + /* note */` continues, `x = 1 /* done. */`
does not, and a line that ends in a string does not continue; a comment's
text is never code, so `// The end.` before a definition is no
continuation. A line with no code -- blank, a comment only, or wholly inside
a block comment -- leaves the statement as the line before it did. A token counts only as a whole operator: the
`+` of `x++`, the `.` of `1.` or of Python's `...` (Rust's `0..` does continue), and a line whose last
character the escape makes literal (`echo a\|`, but not `echo \\|`, whose pipe
is real) do not continue. And, in an indented language such as Python, a blank line -- empty,
or spaces and tabs only -- whose next non-blank line is indented, since a
blank line inside a body has no indentation of its own. A blank line between
two top-level definitions is the top level.
The continuation test is not made in Markdown, which is prose. A
refused file is not
imported at all -- no block is written for it -- and the import of the
other files goes on; the answer lists it with its refusal in
`(symbols-refused ((<path> <refusal>) ...))`, with, after the walk's
files, a section that names no text file the walk found, as `(<path>
(error symbols-no-file))`.

Two refusals are not about a cut but about the file: `symbols-unchecked`,
where no scanner can say what is top level (the file's language has no
entry or no suggest profile), and `symbols-unscanned`, where the scanner
cannot follow the file (unbalanced, an unclosed quote, a token it cannot
judge, JSX in a `.js` file, or in a `.tsx` or `.jsx` file a shape its JSX
scan refuses; the refusal carries the scan's reason). Such a
file is imported as a plain import would import it -- whole, as one block,
since it carries no marker -- and the answer lists it with its refusal in
`(symbols-imported-whole ((<path> <refusal>) ...))`, not in
`symbols-refused`. Its symbols were not used because they could not be
checked; every other refusal found a cut wrong, and still leaves the file
out. So `symbols-refused` lists exactly the files that were not imported.
The VS Code extension (1.1.1) does not read the new clause yet: it reports
such a file as imported, one block, without saying why its symbols were
not used.

The three clauses are there only when they list something, and only on an
answer that succeeded, as `skipped` is; like it, each is printed after the
items without `--wire` too, so a run that refused every file says so.

The symbols file itself is read before the directory, and a file that
cannot be read as sections refuses the request: `(error symbols-malformed
(line <n>))` for a line that does not read or is neither a header nor a
symbol line, a symbol line before any header, a path that is not a plain
relative path, or a second section for a path; `(error symbols-empty)` for
a file with no section. `--symbols` with `--datum` is refused `(error
bad-request incompatible-import-options)`.

With `--datum`, a file WITHOUT a projection header, whose path an alive
datum library in the store already holds, updates that library rather
than creating a second one: its forms are matched to the library's children as an
exported file's would be, and nothing is deleted. A child the file does
not hold is kept, and the answer names it in `(kept (ids (<id> ...)))`. A
file WITH a header is the whole library, as before, and a child it omits
is deleted. A path two libraries already hold is refused, and nothing is
written; see "A path several blocks hold" below. The libraries that held each path
when the directory was read are checked again when the import writes; if
they changed, the import is refused `(error stale-baseline (path <path>)
(reason changed-claimants))`.

### `export-code`

    (export-code <dir> ("--raw") ("--datum") ("--map") ("--working") ("--writer" <name>) ("--cut" <cut>))

Writes the store out as source. Without `--datum` it writes the text-mode
files -- the blocks `import-code` made without `--datum`; a store with no
text-mode files answers `(ok (files 0))`. `--raw` writes each file as its blocks' bytes run together, with no header or marker lines. Such a file cannot be imported back onto the same blocks: `import-code` treats it as a new file.

With `--map`, a text-mode export also answers where each block lies in each
file: `(ok (files <n>) (map ((<path> ((<id> <start> <end>) ...)) ...)))`, the
files in the order written, each block's range in half-open byte offsets, in file
order, covering the file from 0 to its end. Marked, a block's `@block` line, and
the pad before it, are in its range (the first block's also holds the `@file`
line); with `--raw`, each range is the block's own bytes. The map lists the files
whose block ranges the export knows: a file a writer's structural draft adds
(`--working`) is written and counted in `files` but is not in the map. Without
`--map` the answer is `(ok (files <n>))` alone; `--datum` answers no map.
NEVER: `--datum` and `--raw` together are
refused with `(error bad-request incompatible-projection-options)`: they
are two different projections and there is no answer to "both".

`--working` writes the writer's working view instead of the committed store,
in any of the three projections (see "The working view on disk" above);
`--writer` selects whose drafts, with `--working`, and is accepted and
ignored without it.

`--cut <cut>` writes the store, in any of the three projections, as it was at a causal cut -- a tag name or a cut
written out -- resolved, judged and replayed as `read --cut` does it: an unusable cut
is refused `cut-unavailable`, one whose replay stopped short of it `cut-moved`, a name
that is not a tag `unknown-tag`; an ok answer ends with `(cut <cut>)`, the cut served.
Unlike a read, which answers a store it could not read whole with an `(incomplete
...)` clause, an export refuses it, at a cut as at the head. A
past cut has no working view: `--cut` with `--working` or `--writer` is refused
`(error bad-request incompatible-cut-options)`.

#### A path several blocks hold

An export that meets a path two or more blocks hold -- two alive datum
libraries, or two alive text files -- and a raw `import-code --datum` of
such a path, refuse once, naming every such path in the store:

    (error projection-invalid (reason duplicate-path) (path <path>) (ids (<id> ...))
           (paths ((<path> (ids (<id> ...))) ...)) (remedy del-all-but-one-per-path))

`path` and `ids` are the first one met; `paths` is all of them, as `check`
lists them. The remedy is one `del <id>` for every holder but one, per path.
It does not say which to keep: there is no oldest holder across writers,
and the newer copy may be the corrected one. Tell the copies apart with
`read <id> --recursive` (a plain `read` shows a library's own fields, not
its children's bodies, and an export refuses while the duplicates are
there) before any `del`, which is permanent.

### `split-suggest`

    (split-suggest <file> ("--output" <review-file>) ("--symbols" <symbols-file>))

Proposes where a file could be split into blocks. It writes no record,
and nothing beside the file: what it produces is the review text, the file
with a block marker before each proposed block, carried in the answer. The
answer is `(ok (text "<review text>") (boundaries (<n> ...)) (warnings (...))
(cuts-from <supplier>))`, and with `--output <review-file>` the text is also
written there and the answer begins `(ok (working-path <review-file>) ...`:
the byte offsets where the
blocks start, and which supplier chose them -- `regex` when the language's
definition patterns did, or the symbols file's source. A file that begins
with a UTF-8 byte-order mark is cut as it would be without one, and every
boundary, and the offset of an uncertain token, counts the mark. With
`--symbols`, the file's first line starts at byte 0, not after the mark,
so a symbol starting at byte 3 is refused `symbols-not-a-line-start`.
Without `--output` nothing is written anywhere, so a file in a directory that
cannot be written is answered as any other. An existing file is never overwritten: an `--output` that exists is refused `(error projection-invalid (reason output-exists))`; the temporary the write goes through is made beside the output, not beside the file. A file that changed while it was being scanned is refused `input-changed`.

The definition patterns are looked for at the top level, outside strings,
comments and brackets, as the language's profile reads them. A token the
scanner cannot follow makes the whole file one block, with the warning
`(code lexically-uncertain byte-offset <n>)`; an unbalanced file does the
same with `unbalanced`. In plain JavaScript (`.js`, `.mjs`, `.cjs`) JSX is
not followed, and does the same: `opener` at a `<` where an operand is
expected, and `self-close` at a `/` read as a division whose next token is
`>`. In TypeScript (`.ts`, `.mts`, `.cts`) neither rule applies: a `<` where
an operand is expected starts a type assertion or type parameters there. In
`.tsx` (`typescriptreact`) and `.jsx` (`javascriptreact`) the scanner
FOLLOWS JSX: an element where an operand is expected is read through its
tags, its attribute strings (no escape character, and a string may span
lines), its children and its `{...}` containers, nested elements and
fragments included, with JavaScript comments allowed between any two tokens
of a tag, and no line inside it is a cut. The arrangement of a tag's tokens
is not checked, which is the type checker's business: closing tags are
matched by depth, not by name, and `<A / b>` or `<A x=value/>` is followed
as valid JSX is. `self-close` applies there too. What the JSX scan does not
follow refuses the file `lexically-uncertain`, at the first offset any
reading meets it: in `.tsx`, type parameters where an operand is expected,
as TypeScript itself reads them in a `.tsx` file (`<T,>(x: T) => x`,
`<T extends U>(x: T) => x`, `<T = string>() => x`, `<const T,>(x: T) =>
x`), at the `<`, and a function type there (`type F = <T>(x: T) => T`), at
the arrow's `>`; in both, type arguments on a tag name (`<Foo<string> />`)
and an element as an attribute's value (`b=<C/>`), at the inner `<`; a
character no tag token starts with (`<A 1/>`), at it; a `<` followed by
neither a name nor `>` (`<!--`, `<=`, a closing tag where no element is
open), at the `<`; and `>` or `}` as text, which JSX does not allow, at that
character. In every profile, JSX whose outermost opener sits where an
operator is expected (a statement start after `)` or `}`, after `debugger`,
an operand of `yield` or `await`) is read as a comparison: it can pass, and
the file may then be cut inside it. A regex beginning with `>` there,
`if (ok) />/.test(s)`, is refused `self-close` in `.js`, `.jsx` and `.tsx`,
and a file is refused when any live reading, even one that later dies, meets
one of these refusals (`a / "x/ + <Q>}" / b`). In Scheme a character literal -- `#\(`, `#\"`,
`#\;`, `#\space`, `#\x41` -- is read as code, and a datum comment, `#;`,
is still a token the scanner cannot follow. A Scheme file in which the
first bracket opened at the top level, of any kind, begins `(library ...)`
is cut at the definitions of the library's body: those at its first level
are cut as
top-level ones are, at the start of their line, and the library's name,
`export` and `import` stay in the first block. That is the definition
patterns' rule only: with `--symbols`, a start inside the library is still
`symbol-not-top-level`.

A shell file (`.sh`, `.bash`) or a Perl file (`.pl`, `.pm`, `.t`) is read
line by line instead: a definition is a line that begins, at column 0, with
one of the language's definition heads (`f() {`, `function f`; `sub f`,
`package F`), the comment lines directly above it go with it, and in Perl a
line that is exactly `__END__` or `__DATA__` ends the reading, that line and
the rest staying in the last block. No bracket, quote or heredoc is
followed, so a head written inside a heredoc, a multi-line string or POD is
taken as written and is a cut. This reading is a suggestion only: `--symbols`
and `import-code --symbols` never use it, so a shell file's symbols are
checked by the shell's lexical profile as before, and a Perl file's are
`symbols-unchecked (reason no-suggest-profile)`. A shell or Perl file that
`import-git` adds or changes, or that a commit of a draft creates, is cut
into blocks the same way.

With `--symbols`, the cuts come from a list of the file's top-level
symbols that an editor collected, in place of the definition patterns.
Only the question "does a definition start on this line" changes hands:
the comment lines above a definition still go with it, and a shebang, BOM
or coding line still stays with the first block, by the same rules as
without it, so where the two suppliers agree they cut in the same place.
A symbol whose start the scanner sees inside a string, a block comment or
an open bracket is not a cut, and the warnings say so, `(symbol-not-top-level
(at <n>))`; nor is a start inside the protected prefix, `(symbol-in-prefix
(at <n>))`. For a file the language table does not know, or whose language
has no suggestion profile, the starts are the cuts as given, with the
warning `(no-language-entry)` or `(no-suggest-profile)`. The symbols' kinds
are reported in the warnings as `(symbol-kinds <kind> ...)`; they do not
choose cuts.

The symbols file holds one datum per line, read as data (nothing in it
runs): a header, then one line per symbol, in the file's order:

    (symbols (digest "<sha256 of the file>") (source (vscode "<version>" "<languageId>")) (top-level #t))
    (symbol <start> <end> <kind> "<name>")

`<kind>` is one of VS Code's SymbolKind names, lower-cased and written as
one word -- `file module namespace package class method property field
constructor enum interface function variable constant string number
boolean array object key null enummember struct event operator
typeparameter` -- and anything else is a malformed line; a producer emits
exactly these. `<start>` and `<end>` are byte offsets into the file exactly as it is on
disk (a byte-order mark and every carriage return counted); `<start>` is
the first byte of its line. The digest is of those same bytes, so a list
made from an unsaved editor buffer, or from a file that changed since,
is refused rather than trusted. A list that cannot be trusted is refused
by name, never folded into one block; the first failure in this order is
the one named:

- `(error symbols-malformed (line <n>))`: a missing header, a line that
  does not read or has the wrong shape, a kind outside the list above, an
  offset that is not an exact non-negative integer, or a start not below
  its end;
- `(error symbols-stale (digest-expected <d>) (digest-found <d>))`;
- `(error symbols-empty)`: a header and no symbols;
- `(error symbols-past-end (at <n>))`: a start at or past the end of the
  file, or an end past it;
- `(error symbols-not-a-boundary (at <n>))`: an offset inside a UTF-8
  character;
- `(error symbols-unordered)`: starts not strictly ascending;
- `(error symbols-overlap (at <n>))`: a range that starts before the
  previous one ends;
- `(error symbols-not-a-line-start (at <n>))`.

## Derived data from an editor

An editor that has the store's source open computes facts the store does
not: a declaration's signature, which function calls which, a compiler's
diagnostics. `supply` keeps such facts in the store's directory, under
`<store>/derived/`, outside the event log: no record is written, the reducer and
`check` never read them, and the store's `.gitignore` keeps them out of
git. They are as fresh as their last supply.

### `supply`

    (supply <kind> <file> ("--for" <writer>) ("--clear"))

`<kind>` is `signatures`, `calls` or `diagnostics`. `<file>` is a supply
file an editor wrote from an `export-code` projection of the committed
store, or, with `--for <writer>`, of that writer's working view
(`export-code --working --writer <writer>`). The answer is
`(ok (supplied (facts <n>) (files <n>)))`: the facts kept, and the files
named in `replaces`, a file whose facts were emptied included.

NEVER: **`supply` is for text-mode code only.** Its facts are about the text
projection `export-code` writes without `--datum`; a datum library is not
projected as text, and the names in it are the store's own to resolve (`eval
--under`, `whereis`). A listed path that only a datum library holds is refused
`(error supply-not-text-mode (file <path>) (block <id>))`, naming the library.

The file is one S-expression per line; an empty line is skipped, and a
line is numbered as the file is. Line 1 is the header:

    (supply <kind> (writer "<writer>") (language "<languageId>")
            (source (<tool> "<version>"))
            (files ((<path> "<sha256>") ...)) (replaces (<path> ...)))

`source` names the tool that computed the facts -- any symbol, `vscode` for
the editor plugin -- and its version, a string; every fact the supply writes
carries it, with the language, as its `via`: `(source (other-tool "1"))`
answers `(via (other-tool "1" "<languageId>"))`.
`writer` is `-` for the committed store and must be the `--for` given;
`files` is every file the projection wrote, with the sha256 of its bytes;
`replaces` names the files whose facts this supply replaces. Every other
line is one fact, by kind: `signature` and `keywords` lines in a `signatures` supply, `calls` lines in a `calls` supply, and `diagnostic` lines in a `diagnostics` supply, where `<severity>` is `error`, `warning`, `information` or `hint`:

    (signature <id> "<text>" (kind <k>) (depends (<id> ...)))
    (keywords <id> ("<word>" ...) (depends (<id> ...)))
    (calls <from-id> <to-id> (depends (<id> ...)))
    (diagnostic <id> <severity> "<message>" (range <start> <end>) (depends (<id> ...)))

`depends` lists the blocks the fact was computed from, the fact's own
block first. A diagnostic's range is a half-open byte range in the
projected file; the store maps it to the block's own src bytes, undoing
the projection's markers and escapes, or to `(at unmappable)` when it
falls in a marker or spans more than one block.

The store projects the view again as `export-code` would and checks every
listed file against it before it keeps anything. What it refuses:

| answer | when |
|---|---|
| `(error supply-stale (file <path>))` | a listed file's sha256 is not the store's projection of it: a draft written or a commit made since, or a buffer that was not the file |
| `(error supply-not-text-mode (file <path>) (block <id>))` | the listed path is not in the text projection and a datum library holds it; checked with the digests, file by file |
| `supply-malformed (line 1) (reason header)` | line 1 is not a header |
| `supply-malformed (line 1) (reason kind-mismatch)` | the header's kind is not the command's |
| `supply-malformed (line 1) (reason writer-mismatch)` | the header's writer is not `--for` (or `-` without it) |
| `supply-malformed (line 1) (reason replaces-not-listed)` | a path in `replaces` is not in `files` |
| `supply-malformed (line <n>) (reason unreadable)` | the line is not one S-expression |
| `supply-malformed (line <n>) (reason fact-shape)` | the line is not a fact of this kind |
| `supply-malformed (line <n>) (reason depends-not-led-by-subject)` | `depends` does not begin with the fact's own block |
| `supply-malformed (line <n>) (reason unknown-id)` | a block the fact names is in no projected file |
| `supply-malformed (line <n>) (reason dependency-file-not-listed)` | a block it depends on is in a file `files` does not list |
| `supply-malformed (line <n>) (reason own-file-not-replaced)` | the fact's own block is in a file `replaces` does not name |
| `supply-malformed (line <n>) (reason range-outside-file)` | a diagnostic's range ends past its file |
| `supply-malformed (line <n>) (reason id-range-mismatch)` | a diagnostic's range maps to a block other than its `<id>` |

`supply-malformed` answers are `(error supply-malformed (line <n>) (reason
<r>))`. A view the exporter refuses (a path two blocks hold, an unsafe
path) is refused with the exporter's own answer. Nothing is written until
the whole file passes. The first refusal met is the answer, checked in this order: the header, then every line's shape, then the exporter's own answer, then `supply-stale`, then `replaces-not-listed`, then each fact against the view in line order.

Facts are kept per kind, writer and language, in
`derived/<kind>-<writer>-<languageId>.sexp`, with every byte of the writer
and the language outside `[A-Za-z0-9_.]` written `%XX` (so the committed
store's `-` is `%2D`). A supply keeps the facts about the files it does
not replace. `--clear` removes the table the header names and answers
`(ok (cleared (kind <k>) (writer <w>) (language <l>)))`. It reads and
writes no `.gitignore` and makes no `derived/`: with none there is no table
to remove, and the answer is the same with nothing written; a `derived`
that is not a directory refuses it before anything is written, `(error
derived-not-a-directory (path <p>) (type <kind>))`. A table that does
not read, or whose checksum or identity is wrong, is absent as a whole.

A fact is used only while what it was computed from is unchanged: the src
bytes of every block in `depends`, and, for every file those blocks are
in, the language's comment wrapping and the ordered list of the file's
blocks. A fact whose inputs changed is not used, and the answers that
read facts count it. A change in a file a fact does not list is not seen
until the next supply.

Every answer that consulted a table of facts ends, after its own clauses,
with `(stale <n>)` and then `(via <provenance> ...)`, and only then: an
answer that read no table is the answer it was before tables existed.
`stale` counts the stale facts among those that answer consulted -- the
facts about one block for `read --signature`, the calls into one block for
`refs`, the whole table for `outline` and `search` -- so each verb's count
is its own; it may be 0. `via` names the distinct provenances of the facts
the answer used, and may be empty; a stale fact's provenance is never named.
A signature fact's `(kind <k>)` is kept in the table and not shown.
Without `--wire`, a listing (`outline`) prints the two clauses after its
text; an answer that is a list of items (`search`, `refs`, `diagnostics`,
`drafts`) prints only its items, so a reader that takes every line as an
item is not handed one that is not, and the clauses are in `--wire`.

The writer named `-` is the committed store's name in these tables, so the
readers of a writer's own facts -- `read --signature --working` and
`diagnostics` -- refuse it, `(error reserved-writer (writer "-"))`, and
`drafts` for it carries no diagnostics count.

## Checking, snapshotting, adopting

### `check`

    (check)

Reads the store and reports what does not hold together, as `(check (store <id>) (local-writer <w>) (writers ...) (snapshots ...) (registry inside-store|outside-store) (notes ...) ... (verdict <v>))`. Each writer carries its `end`, `torn` and `integrity` notes (`unreadable` where a writer could not be read), and `(empty-segment <n>)` when its highest segment file is empty and comes after the segment of its last record -- the state rotation leaves when it made the next segment and stopped before a record reached it, which is legal and not damage. The store's identity is reported as `(instance (machine <m>) (device <d>) (inode <i>) (nonce <n>) [(remounts ...)])`, the fields `instance.sexp` records, with the history of remounts (below, under `adopt`) when there is one; it does not change the verdict, and it is absent when there is no `instance.sexp` to read. Each snapshot is `usable` with its cut, or `unusable` with why, which does not change the verdict. `local-writer` is present only when the store has a writer this copy may write as. A path two alive
datum libraries, or two alive text files, both hold is reported under
`(paths ((duplicate-path <path> (ids (<id> ...))) ...))`, a clause that is
there only when there is such a path. It is not damage -- the log is whole;
what the store holds is two identities for one path -- but an export
refuses it, so the verdict says it. An applied `link` or `unlink` record
under a reserved relation name (`ref`, `uses`, `calls`, `guards`), written
before the names were reserved, is listed under
`(reserved-relations ((<from> <rel> <to> (event <writer> <seq>)) ...))`,
again only when there is one; it does not change the verdict. A live block
whose mode is `datum` and which carries a `src` -- a draft committed onto it
before `commit` refused one -- is listed under `(datum-with-src (<id> ...))`,
only when there is one; nothing that runs or exports it reads that src, and the
verdict is unchanged. A live block whose stored `title`, `keywords` or `src` is
bytes that are not UTF-8 (a leading byte-order mark aside) -- the blocks a
`search` counts under `unreadable-blocks`; `grep` decodes only `src` and
counts those listed with it -- is listed under
`(undecodable-text ((<id> <field> ...) ...))` in the outline's order, only when
there is one, a contested field named when one of its candidates does not
decode; the verdict is unchanged. The rules in force are audited under `(rules ...)`, only
when there is one: each state rule over every live block of a kind it lists,
`(rule-violation (rule <name>) (block <id>) (goal ...) (expected ...) (rows <n>)
[(witness ...)])` for each block it fails, `(rule-unevaluable (rule <name>)
(block <id>) (reason ...))` when it cannot be evaluated; a write rule, the
built-in among them, listed once as `(rule-skipped (rule <name>) (reason
write-rule))`, since no write is in hand. An edge under a typed relation whose
end does not match its selector is listed under `(relation-endpoints
(relation-endpoint (relation <name>) (edge ...) (end from|to) (expected
<selector>)) ...)`. Neither changes the verdict. Whose writers these are is
reported in four lines, none of which changes the verdict either:
`(writer-owner-foreign <w>)` for a writer whose `owner.sexp` names another
instance than this copy's `instance.sexp` (a writer directory copied in from
another checkout), `(writer-owner-unverified <w>)` for one whose owner carries
no instance field or does not parse, `(instance-absent (remedy adopt))` for a
store with owners and no `instance.sexp`, and `(instance-unavailable (path <p>)
(reason <r>))` when `instance.sexp` could not be read for the comparison. A
writer known to be retired is not listed: after an adopt, the predecessor's
owner names the instance the copy had before. When this copy's own live writer
is known by its owner but its log could not be read (its quarantine record, a
segment directory), `local-writer` is absent and that writer is listed
`unreadable`; a foreign writer is never named in its place. A writer whose
owner.sexp itself cannot be read is not known to be this copy's, so nothing
is preferred over it or for it (see `adopt`). The verdict
is `damaged` when a writer's log fails its integrity check, the reduction
could not apply a record, or the registry is inside the store; otherwise
`duplicates` when there is a paths clause; otherwise `ok`. Any verdict but `ok` exits 1. The
way out of `duplicates` is under "A path several blocks hold".

### `snapshot`

    (snapshot)

Writes a snapshot of the current reduction and answers
`(ok (snapshot "<path>") (cut <cut>))`, `<path>` being the new file under `<store>/snap/`, numbered above every snapshot already there. Later opens start from it instead of
replaying the whole log.
A store with no local writer to write as is refused `(error no-local-writer)`; a cut that reaches past what is durable is refused `(error cut-ahead ...)`. It also writes the evidence checkpoint, `request-index.sexp`.

### `adopt`

    (adopt)

Takes over a store that belongs to another machine's registry entry --
after a move or a restore, where the store is here but its recorded owner
is not. When the reason is the store's identity, the answer says which
part of it: `(reason identity) (identity <field>)`, where `<field>` is
`machine`, `device`, `inode`, `nonce`, or `instance-absent` for a checkout
that has no `instance.sexp` yet.
The answer is `(ok (from <old-writer>) (to <new-writer>) (prefix <segment> <offset> <seq>) (reason <r>))`. `<r>` is `identity`, or one of the recovery reasons: `retired` (an adopt left unfinished), `missing-generation`, `registry-ahead` (the log is behind what the registry saw written) or `damage` (the writer's log fails its integrity check). A store that needs none of these is refused `(error not-needed (checked (identity retired missing-generation registry-ahead damage)))`. The prefix is where the old writer's last record ends: the segment that record is in and its end offset there, `(prefix 1 0 0)` for a writer with no record.

**A remount is not a move.** The device number is the kernel's for the
volume, given when it is mounted, and a reboot can change it while the
machine, the directory's inode and the owners stay what they were. So the
device is compared last, and when it is the only field that differs, a write
takes it for a remount: under the store lock it already holds, it rewrites
`instance.sexp` with the live device and every other field as it was,
appends `((from <old>) (to <new>) (at <ms>))` to the file's `remounts`
history (the last eight are kept), and is written. No writer is derived or
retired. A daemon's log records it as `(trace instance (remounted (from <old>)
(to <new>)) #f)` when tracing is on. `adopt` on such a store does the same and
answers `(ok (reason remount) (device <old> <new>))`. A copy on another volume
has another inode and is answered for it, `(instance inode)`, as a copy on the
same volume is.

The limit: a copy that keeps the original's inode number on another volume
-- a block-level clone of the whole volume, a restore that preserves inode
numbers -- differs only in its device, so it is taken for a remount and goes
on as the same instance, and `adopt` remounts it rather than adopting it.
Two such copies written at once are two instances nothing in the store tells
apart. To keep the clone as a store of its own, copy it with a tool that makes
new files (`cp -R`), whose inode then differs, and adopt that copy.

A writer directory copied in from another instance is read, never extended,
while a live writer of this instance is there. A writer is this instance's when
its `owner.sexp` names the `(machine nonce)` this copy's `instance.sexp`
records; every choice of the writer to extend -- a write's, `position`'s, a
commit's cursor, `adopt`'s own -- prefers such a writer and passes over a live
one whose owner names another instance or carries no instance field. A writer
whose owner cannot be read is not passed over: it stays where it is and its
write is refused `owner-unreadable`. So a store holding both its own writer and
another checkout's writes as its own, whichever sorts first, and `adopt`
answers `not-needed`. When no live writer names this instance -- no
`instance.sexp`, a changed nonce, a copy that pulled another's successor -- the
choice is the first local writer in name order, as before, and the refusals
above are unchanged. A request whose writer comes to be passed over while it
runs (this instance's writer copied in, or `instance.sexp` rewritten, during it)
is refused `(writer-superseded (writer <w>) (by <o>) (remedy reopen))`; the next
request writes as `<o>`. A store file it cannot read is refused by kind (`owner-unreadable`, `segment-unreadable`, `metadata-unreadable`, `registry-unreadable`) with `(path <p>) (reason <r>)`, and nothing is written.

## A store in git

A store can live in a git repository for backup, restore and moving it
between machines, with one writer. `init` writes `<store>/.gitignore`, and
it keeps out what belongs to this copy of the store rather than to its
history:

    /instance.sexp
    /request-index.sexp
    /snap/
    /derived/
    /writers/*/working/
    /writers/*/draft.lock
    *.tmp-*
    !/writers/*/incoming/*

`instance.sexp` is this copy's identity. `request-index.sexp` is a
checkpoint of the evidence index; it records this instance's files and is
rebuilt from the log, and written again at the next `snapshot`. Snapshots
are rebuilt the same way. `derived/` holds the facts an editor supplied;
the next `supply` gives them back. `supply` adds the line to a store's
`.gitignore` that lacks it, and creates the file when there is none, by
init's rule (see [`init`](#init)): every byte already there is kept, one
carriage return at a line's end counts as no difference, and a
`.gitignore` that is not a regular file refuses the supply before anything
is written, `(error gitignore-not-a-file (path <p>) (type <kind>))`. The
file is read before anything is written too, so one that cannot be read
refuses with no `derived/` made. As with init this is not a locked install:
an edit made to `.gitignore` between that read and the write is lost. The working areas and draft locks are one
machine's drafts. The `*.tmp-*` files are the temporaries an atomic write
keeps after a failure, for a reader -- except under a writer's `incoming/`,
which the last line brings back: a candidate staged there and kept after a
failure is evidence a replay is answered from, so it travels with the log.

Everything else travels: `meta.sexp`, `lock`, and every writer's
segments and records (`owner.sexp`, `published.sexp`, `retired.sexp`,
`quarantine.sexp`, `uncertain.sexp`), with `damaged/`, `incoming/` and
`blobs/`. Git carries no empty directory, so those three travel when they
hold something; a missing one reads as empty.

Add the store as a whole, never named files:

    git add <store>

A segment rolls over after 1 MiB or an hour, so a list of named files
misses the segment that rolled since. A store made before this `.gitignore`
existed takes the file by hand.

Restoring or moving is: clone, read, adopt, write. A clone has no
`instance.sexp`, so reads work and the first write is refused:

    (error refused no-instance (remedy adopt))

`adopt` gives the checkout an identity of its own, retires the old
generation of the writer and installs its successor, and writes from then
on land in the new generation. A checkout is adopted this way -- for a
missing `instance.sexp` -- only when that name is absent from the store's
directory, not merely unreadable or a link that points nowhere. The name is asked with an lstat, which needs search permission on the directory, not a listing. If that fails for any reason but absence, `adopt` refuses, `(error metadata-unreadable (path <p>) (reason <r>))`, and writes nothing. (A copy whose `instance.sexp` does not
match, such as the stale copy below, is adopted for that mismatch.)

A request answered before the restore is replayed on the checkout once it
is adopted: a retry of it answers as the original store would, that it has
already run, `(ok (replay #t) (event (<writer> . <n>)))` -- the record is
still in the log, so it is flushed and counted for this instance, even when
its writer is retired or a mirror. Before `adopt` the checkout has no
identity of its own yet, and the retry answers `(error unknown
(replay-barrier-failed ...))`: `unknown` is the store declining to guess,
not a failure of the request; adopt the checkout, or check the store's
contents before sending it again.

A copy that still exists under its old identity keeps writing to the old
generation. Once it pulls the restored copy's commit, it holds the
successor's owner and the predecessor's retirement, and its next write is
refused by name:

    (error refused (instance nonce))

It has to adopt, or stop. Git will also show its own segment as diverged:
two copies writing the same store is not what this supports. Writing from
two machines is a separate design.

The `lock` file is part of the store and is never recreated except by
`init`. If a checkout lacks it, a read in the calling process answers
`absent` on the lock's path, and so does a plain command, which starts no
daemon and answers in process. A daemon answers by the same table: a
daemon already running when the file goes answers a request that takes the
lock `(error absent (path <store>/lock) ...)`, and a start fails with
`serve` answering `(error incomplete (failed (path <store>/lock) (reason
...) (errno ENOENT)) (written ...))` -- incomplete because the start had
already made its socket's files, which `written` lists -- relayed by the
MCP shell's start as `(error serve-start-failed (kind incomplete) ...)`.
Only a lock somebody holds is `store-busy`; a lock file that cannot be
opened or locked for another reason is answered by the same table
(`unreadable` with its errno). Either way, `touch <store>/lock` restores
it.

## Publishing a landing

A change made in the store -- written, committed, frozen under a tag -- is
published to a git repository by a script, not a verb:

    scheme --script tools/publish-landing.sc <store> <start-tag> <freeze-tag> <worktree>

`<start-tag>` names the store's state the worktree's HEAD holds, and
`<freeze-tag>` the state to publish. What it publishes is the TEXT projection,
what `export-code --raw` writes; a datum library is never published, and a
landing whose cuts differ in one is refused rather than published without it
(`datum-not-published`, below). The commit's message and the git id of
the start tree are in a block, the LANDING, written and committed before the
freeze tag is made (so the tag's cut holds it), and found by its fields: kind
`decision`, status `done`, and the fields `slot` "landing", `freeze` "<the
freeze tag's name>" and `base` "<the 40-hex git id of HEAD>"; its text is the
message. For example:

    theourgia insert --title "landing" --text "<the commit message>"
    theourgia set <id> kind decision
    theourgia set <id> slot landing
    theourgia set <id> freeze <freeze-tag>
    theourgia set <id> base <git id>
    theourgia set <id> status done
    theourgia tag <freeze-tag>

Everything is checked before the worktree changes, each as a refusal:

- each tag names one cut (`unknown-tag`, `tag-unsettled`);
- exactly one landing block at the freeze cut (`missing-landing`,
  `ambiguous-landing`; a contested field reads as missing), a decision whose
  status is `(closed done)` -- a dropped one refuses -- with a 40-hex base
  and a non-empty text (`invalid-landing` with the reason);
- no `.theourgia-landing-*` entry at the worktree root, and no
  `theourgia-landing-*` entry in the git directory (`leftover-scratch`,
  naming them: a run that died left it, and the operator removes it); the
  path given the worktree's root (`not-a-worktree-root`); the worktree clean,
  untracked files included (`dirty`); its HEAD the base (`wrong-head`);
- the base equals the start cut's raw export path by path, compared with
  the LITERAL blobs (`git ls-tree` and `git cat-file`, not `git archive`,
  whose attributes can rewrite a file), over the importer's own domain (one
  judgement, `base-entry-judgement` in `landing-files.sc`, which `import-git`
  asks too): plain text files are compared; dot-named paths, symbolic links
  and submodules -- and what the import read through them -- are skipped; a
  file that is not text is not compared and not exempt, since the store never
  holds one (a store file at its path still differs); the skipped and the
  not-text paths are listed in the answer as `(skipped (<path> <why>) ...)`
  (`base-mismatch` with the paths that differ);
- no datum library differs between the cuts: the two cuts' states are
  compared, each datum library and every block under it, by its exact store
  path and its version, as landing-freeze judges a freeze current
  (`datum-not-published` with the paths: a library added, removed, renamed,
  or changed in its forms). The states are read, not files written on a
  volume, so two libraries whose spellings a volume would merge are still
  two. A library whose path field was removed is compared too, and named by
  its id in a separate `(no-path <id> ...)` clause, never in `paths`, so no
  stored path can be read as it; `paths` is always there, empty when only
  such libraries changed. One whose path is removed between the cuts is named
  in both clauses: its old path in `paths` and its id in `no-path`. A
  library's title or link changes its version too, and refuses the
  landing with the rest: the safe side, since none of it is published. It
  comes after the base check and
  before the next one, so a change to datum libraries only is refused by this
  name, and a mixed one is not published as its text part alone. The base
  check refuses first a compared base entry that the raw export lacks or holds
  differently -- a datum library's file with no text file at that path, say:
  `base-mismatch`;
- `changed-files` between the cuts is not empty (`nothing-to-publish`: no
  empty commit is made);
- a content path is a 0644 file at the base and a removed path a 0644 or
  0755 one; no touched path is a link or a submodule (`unsupported-entry`:
  the store records no mode, so an executable cannot be edited, and an added
  file lands 0644);
- every destination: no `.git` component and not under the git directory
  (`git-path`); every existing directory above it real, not a link or a
  submodule (`unsafe-destination`); and an added path's place empty -- an
  ignored file there counts -- unless the removals clear it, as when a
  directory becomes a file or a file a directory, or `A` is removed and `a`
  added (`destination-exists`);
- no two spellings the landing writes, or one it writes and one that stays,
  would be merged by the worktree's volume (`case-collision`,
  `normalisation-collision`); an ambiguous pair the landing does not touch
  never blocks it. Which kinds the volume merges is probed once, by a
  directory made in the scratch directory and removed (`probe-failed`).

Then it removes every removed path (`git rm`), and any directory that leaves
empty in the way, copies every added or content path from the freeze cut's
export, and stages them. The staged set is read back: exactly the intended
paths with A, M or D, each staged blob equal to the projection's bytes (a
`text`, `eol` or filter attribute would convert them: `staging-converted`)
and no removed path left in the index (`staged-set-mismatch`); a refusal
here leaves the worktree staged and says `(state staged)`. It commits with
the block's text verbatim (`--no-verify`, and every git command it runs
has `core.hooksPath=/dev/null`, so no hook runs, `prepare-commit-msg`
included; author and committer from the repository's configuration),
reads the committed message back and refuses `commit-message-changed`
unless it is the block's text byte for byte, and a refusal after the
commit says `(state committed <id>)`. A git command that fails is
`(error git-failed (command ..) (status ..))`, and an entry of an export
it reads that is neither a file nor a directory, `unexpected-entry`. It
never pushes, and answers

    (ok (commit <id>) (landing <block>) (base <id>) (added ...) (content ...) (removed ...) (skipped ...))

The probe and the two exports need a scratch directory on the worktree's
volume: the git directory when it is on the same device, else a hidden
`.theourgia-landing-<pid>/` at the worktree root, removed before anything is
staged.

## Editing a working view as files

An agent that edits files rather than blocks works on an export of its
writer's working view and turns the edits back into drafts with two scripts:

    scheme --script tools/edit-export.sc <store> <dir> --writer <W> --git <repo> --base <rev>
    scheme --script tools/edit-sync.sc <store> <dir> --writer <W>

`edit-export` writes the files `export-code <dir> --working --raw --writer
<W>` writes, and a sidecar BESIDE the directory, `<dir>.edit/`: a pristine
copy of every file and `SIDECAR.sexp`, which records the store's id, the
writer, the export's working cut, and per file its mode in the git tree
`<rev>` of `<repo>` (the one the store was published from; the export writes
every file 0644) and per block its byte span in the file, its committed hash
at the cut and, where the writer already has a draft on it, that draft's
version, based-on and cut. The files, the spans and the drafts come from one
working state. `<dir>` and `<dir>.edit` must not exist (`export-exists`):
the export removes nothing, so a file left from an earlier export would be
synced as if the store held it. The sidecar is written last, so an export
that dies leaves none. `<dir>` is first folded to one name, in `edit-export`,
`edit-sync` and `landing-freeze --tree` alike: made absolute, with `.` and
`..` components folded lexically and links not resolved. So `.`, `./`,
`dir/.` and `dir/x/..` all name the same directory and find `<dir>.edit`
beside it; a directory reached through a link keeps the link's name, its
sidecar beside the link, and `link/..` is the link's parent as a shell's
logical `cd ..` reads it.

The writer's structural drafts are in the export too: a new file is
written from its draft, and recorded in the sidecar as `(new "<path>"
(version <v>) (sha256 <hex>) (pristine <n>.bytes) (cut <cut>))` instead of
block spans; a deleted holder's file is not written and has no entry; and
each file's entry names its holder, `(holder <id>)`. It answers `(ok (files
<n>) (blocks <n>) (drafts <n>) (new-files <n>) (deleted-files <n>) (cut
<cut>) (sidecar <path>))`. Besides `export-exists`, it refuses a store
directory that is not a store (`not-a-store`), a git command that fails
(`git-failed`, with its command, status and stderr; this is also the answer
to a `--base` that does not resolve to a commit, since `git rev-parse
--verify <rev>^{commit}` fails first), a `--base` whose resolved id is not
40 hexadecimal characters (`bad-base`, which a SHA-256 repository's
64-character ids meet), a draft that changed between the two reads of the
working state (`drafts-moved`), a block with no committed hash at the cut
(`no-committed-block`), and a cut the store cannot rebuild
(`cut-unavailable`).

`edit-sync` diffs each file against its pristine copy by lines and maps each
hunk's old side to the blocks by `locate`'s rule: a range answers every block
it intersects, an insertion the block that starts where it is (the last
block at the file's end). Each hunk must answer exactly one block, and each
touched block's new text is its old text with its hunks applied. Every check
runs before any write, and a refusal writes nothing, so after a refusal the
writer's drafts are as they were and a freeze would freeze those, not the
directory (`landing-freeze ... --tree <dir>` refuses that):

- the sidecar: `missing-sidecar`, `bad-sidecar`, `foreign-store` (another
  store's, even with the same writer name), `foreign-writer`,
  `pristine-damaged`. `bad-sidecar` names its reason: one datum and nothing
  after it (`trailing-data`), every entry's shape, each cut a nonempty list
  of `(<writer> . <count>)`, the spans tiling each pristine copy exactly
  (`spans`), every path and block named once (`duplicate-file`,
  `duplicate-block`), and, read from the store, an undrafted touched block's recorded
  hash at the recorded cut (`committed-not-at-cut`) and a drafted one's
  recorded version from its exported bytes, based-on and cut
  (`draft-inconsistent`);
- the directory: `unexpected-entry` (not a file or a directory);
  `outside-domain` (an added file, or a new file the export wrote, outside
  the store route's domain: dot-named, executable, not text, a path the
  export would not write, or one a volume folding case or normalisation
  would merge with another file of the tree the sync leaves, so a
  case-only rename passes; or a removed file whose recorded mode is not
  100644); `removed-file` (a removed file whose sidecar
  entry names no holder) and `removed-drafted-file` (a removed file holding
  a draft of one of its blocks). Otherwise an added file (a new
  subdirectory's too) becomes a structural `new` draft, a removed one (a
  directory gone is its files) a `delete` draft of its holder, a rename
  both, and a new file the export wrote and that is gone again is
  discarded. Every structural draft the writer holds must be one this
  export accounts for -- the version its sidecar recorded, or the one this
  sync writes -- or the sync is refused `draft-changed`, naming the file,
  the key and the remedy: another export's newer draft is resolved by
  exporting again, and a delete undone in the export after its sync by
  `discard delete-<holder>`. An add undone in the same export after its
  sync is not refused: the sync recorded the add, so the next one discards
  its draft. Once a writer holds
  structural drafts, one export of it is live at a time;
- a changed file: `file-mode` (its git mode is not 100644; and any
  recorded file that became executable on disk, its bytes changed or not:
  publication writes 100644 only), `invalid-utf8`,
  `no-block`, `crossing`, `not-reconstructed`;
- a touched block: `stale` (its committed hash moved since the export, or
  the draft it carried stands on another version), `draft-changed` (the
  writer's slot holds a version that is neither the recorded one nor the one
  this sync would write: another write under the same writer from elsewhere),
  `non-text-block`.

Once every check has passed, a write the store still refuses stops the sync
with the store's answer: `write-refused` (a block draft or a structural one;
for a delete, `(error not-a-file (holder ..))` when no live text file
holder is there), `discard-refused` (a new file's draft), and
`structural-refused` (the writer's structural listing); a write that
answers another version than the one predicted is `version-unexpected`.
The writes before it stay, and a second run skips them.

An undrafted block is written on its committed hash at the export's cut, a
drafted one with its draft's own based-on and cut. A block whose slot
already holds exactly the version the sync would write is its own earlier
write and is skipped, so a second run over the same files succeeds and
writes nothing:

    (ok (files-changed <n>) (writes <n>) (written (block <id> (version <v>)) ...) (skipped <id> ...))

A sync that completes its plan records it, whether or not it wrote anything:
it rewrites the sidecar as a fresh export of the same cut would record the
synced directory (a pristine copy of each changed file's synced bytes, the
blocks' spans over them, a draft clause on each block it wrote or found held,
an entry for each added file), each pristine copy renamed into place whole and
the sidecar last. Until that rename the old sidecar and its pristine copies are
as they were, so a sync that died part way is retried from them: what it wrote
is skipped, and the retry records. So the same directory can be edited and
synced again; export again only after a write under the writer from elsewhere.

A stale block is not fixed by exporting again: a fresh export still projects
a draft at the cut it was written on. Move the writer's drafts onto the new
committed version first (`write <id> <merged text> --writer <W> --rebase
--based-on <version> --working-cut <cut>`), then export again and re-apply
the edit.

## Keeping drafts, and landing them at their cut

Drafts do not travel with a store's git (the working areas are ignored
there), so two scripts keep them, a third freezes them for a landing's gate,
and a fourth commits them.

    scheme --script tools/drafts-dump.sc <store> --writer <W> <dir>
    scheme --script tools/drafts-restore.sc <store> <dir> --writer <W>
    scheme --script tools/landing-freeze.sc <store> --writer <W> <dir>
    scheme --script tools/landing-freeze.sc <store> --writer <W> --check <dir>
    scheme --script tools/landing-commit.sc <store> <dir> [--start <tag>]

`drafts-dump` makes `<dir>`, which must not exist, and writes one file of
exact bytes per draft of W and `DRAFTS.sexp`, one datum:

    (drafts (store "<store id>") (writer "<W>") (pinned-cut <cut>)
            (draft (block "<id>") (version "<v>") (based-on "<v>") (cut <cut>)
                   (bytes "<n>.bytes") (sha256 "<hex>"))
            ...
            (new (provisional "<id>") (path "<p>") (version "<v>") (cut <cut>)
                 (bytes "<n>.bytes") (sha256 "<hex>"))
            (delete (holder "<id>") (version "<v>") (based-on "<v>") (cut <cut>))
            ...)

`new` and `delete` are the writer's structural drafts (a file created, with
its bytes; a file deleted, with its baseline), after the block drafts; a
new file's bytes share the numbering of the block drafts' files, and a
delete has none. The pinned cut is the join of all the entries' cuts. Each draft is read with
`read --working-info`, checked to be the version `drafts` listed, and its
bytes, based-on and cut to hash to that version; a draft that is not text,
or that changed between the two reads, is refused by name
(`draft-unreadable`, `draft-changed`, `draft-unreproducible`, the last
also for a structural entry whose version its own fields do not give), as
is an existing directory (`dir-exists`); a draft the listing named that the
read no longer finds is `draft-gone`, and a listing the store refuses is
`drafts-refused` (`structural-refused` for the structural listing),
carrying the store's answer.

`drafts-restore` writes each dumped draft back with its own based-on and
cut, so it comes back as the dumped version. It works on the same store or
a git clone of it (`other-store` otherwise; `other-writer` for another W),
and checks every draft before writing any: the bytes against their sha256
(`bytes-changed`); the block's committed hash against the dumped based-on
(`baseline-moved`: the block moved since the dump, and the draft is to be
rebased); the recorded cut, replayed here, against itself and the based-on
(`cut-unusable`, `cut-not-reproduced`, `baseline-not-at-cut`); and the
writer's slot, which must be empty or hold this very version, left as it is
(`slot-occupied` otherwise); the bytes must be text that re-encodes exactly
(`not-text`), and a version a commit has consumed is refused
(`version-consumed`). A structural entry (a new file or a delete) is also
checked before any write, but by its own list: its version recomputed from
its own fields (`draft-unreproducible`), a new file's bytes against their
sha256 (`bytes-changed`) and as text (`not-text`), its version not consumed
(`version-consumed`), its recorded cut replayed (`cut-unusable`,
`cut-not-reproduced`), and its slot empty or holding this very version
(`slot-occupied`); it is then written back as a structural draft. No
baseline is compared for it (`baseline-moved` and `baseline-not-at-cut`
are block checks), so a restored delete is not checked against the file's
current state: whether it is still current is the commit's to judge, as it
is for a delete drafted now, and the commit refuses one whose file has
changed (`stale-delete`). A restore that succeeds does not say that a
restored delete is current. A manifest that is not one `drafts` datum is
`manifest-unreadable`; a block the store does not hold, `unknown-block`; a
listing the store refuses, `drafts-refused` or `structural-refused`; a
write the store refuses,
`write-refused`, and one that answers another version than the dumped one,
`version-not-reproduced`, each naming the draft and carrying the store's
answer. It answers `(ok (restored <n>) (already <n>))`.

`landing-freeze` first brings every draft of W onto the store's applied cut,
since `landing-commit` commits only at the pinned cut. A draft whose block's
committed version is still its `based-on` is written again with the same
bytes at the applied cut; one that is behind is rebased: its change and the
committed one are merged line by line against the block's text at the
draft's cut, and the result is written onto the committed version. Both go
through `write --rebase --based-on <v> --working-cut <cut>` under W's name.
A structural draft at another cut is moved too when it still applies there
unchanged: a new file whose path no live file holds at the applied cut, or a
delete whose file's baseline there is still the draft's `based-on`. Its
entry is rewritten in place at the applied cut, with the same bytes, path and
language and a version recomputed for the new cut, under one hold of W's
draft lock and only while it is still the version the freeze judged: a draft
written again since is refused `structural-changed`, not overwritten. Nothing
is removed first: a refusal, or a failure before the write's rename, leaves
the entry where it was, and a failure of the directory flush after the rename
leaves the whole new entry at the applied cut. The freeze is refused either
way, `(error structural-move-refused (key <k>) (answer ...))`, and a second
freeze reads the entry as it stands.
A draft whose change and the committed one touch the same or adjacent lines
cannot be rebased unless the two are the same change, nor can one whose
lines repeat so that which of them changed is in doubt (each side is
aligned from both ends, and the merges must agree), nor a new file whose
path a live file holds at the applied cut, nor a delete whose file is gone
or has changed there: then nothing
is written and the freeze is refused `(error drafts-behind-conflict (blocks
(<block> ...)) (structural (<key> ...)))`, the second clause only when a
structural draft is named. Each draft written is recorded in
`<dir>/REBASED.sexp`, `(rebases (rebased <block> (from <v>) (to <v>)) ...
(moved <block or key> (from-cut <cut>) (to-cut <cut>)) ...)`, and the answer ends
`(rebased <r>) (moved <m>)`; a freeze that wrote no draft answers without
them. Drafts written stay written if the freeze is then refused, and an
`edit-export` taken of the old drafts is to be exported again. Then it
makes `<dir>`, which must not exist (an existing one is refused before any
draft is written): `drafts-dump`'s list;
then the working view, read once and as strictly as `export-code` reads (a
store missing a writer or cut by damage is refused), whose own drafts must
be the dumped ones, written raw into `<dir>/tree` by `export-code`'s own
procedure and each file read back (`export-mismatch`), after any two paths a
volume could fold into one, files or directories, have been refused
(`paths-ambiguous`); `MANIFEST.sha256` (each file's sha256 and path); and
`CHANGED.sexp`, `changed-files` between the store at the pinned cut and that
view, with `(path <p> added)` for each new file and `(path <p> removed)` for
each deleted one (the tree holds the structural drafts too: a new file
written, a deleted file left out). The draft list is then read again. A draft written during the freeze
refuses it (`drafts-changed`), and the directory is left for the coder to
remove. A writer with no draft of either kind is `nothing-to-freeze`; a
pinned cut the store cannot rebuild, `pinned-cut-unusable`; and a step the
store refuses is named with the store's answer: `drafts-refused` (the
listing), `dump-refused`, `working-view-refused`, `export-refused` and
`changed-files-refused`. A commit to the store during the freeze leaves the
pinned cut behind the applied one and refuses it, `(error cut-moved (pinned
<cut>) (now <cut>))`, the directory left as for `drafts-changed`. It answers `(ok (frozen
<n>) (changed <k>) (dir <dir>))`.

`--tree <edit-dir>`, after either form, ties a freeze to the edit directory
that was tested. Nothing else does: a refused `edit-sync` writes nothing, so
the writer's drafts stay as they were, and an edit made after the last sync,
a sync from another export or a sync that failed part-way leaves the drafts
other than the directory too. Before anything is written the directory's
sidecar (`<edit-dir>.edit/SIDECAR.sexp`) must name this store and this
writer, `(error tree-foreign (sidecar <path>) (store <s>) (writer <w>))`
otherwise. Then the frozen tree is compared with the directory byte for
byte, path by path, dot-named names skipped on both sides: any difference is
`(error tree-differs (tree <edit-dir>) (differs (<path> ...))
(only-in-freeze (<path> ...)) (only-in-tree (<path> ...)))`, and a freeze's
directory is left for the coder to remove, as for `drafts-changed`. With
`--check` the comparison comes before anything is judged and writes nothing.
Every non-dot file of the edit directory counts, so a scratch file or a
build product left in it refuses the freeze as only-in-tree: keep readings
and outputs elsewhere. The directory may be given with a trailing slash; its
sidecar is `<edit-dir>.edit` beside it either way. A `--tree` without its
directory is a usage error, before anything runs. The directory is folded
as `edit-export` and `edit-sync` fold theirs (above), so `--tree .` from
inside it names it.

`landing-freeze --check <dir>` judges a freeze already made against the
store as it is now and writes nothing, for a landing to run before it
commits. Each frozen item is first checked against its own record: its bytes
against their sha256, its version against its fields, a draft's bytes as
text, `(error frozen-damaged (block <id>))` or `(structural <key>)`
otherwise. A frozen draft whose block was committed since is then merged as
above, only to judge it: when any conflicts, or a structural item is at
another cut than the applied one, `(error drafts-behind-conflict (blocks
...))` as above; otherwise, when any draft is behind, or the applied cut has
moved past the pinned one by a change to what the files are made of -- a
file's holder or any block under it, text or datum, compared by version --
`(error refreeze (behind (<block> ...)) (moved (<block> ...))
(changed-since-pin (<path> ...)) (pinned <cut>) (now <cut>))`, since what
was gated is not what would land and a new freeze rebases it; else `(ok
(current (pinned <cut>)))`, with `(now <cut>)` after it when the applied cut
is not the pinned one. A cut moved only by records on other blocks -- a
review letter, a landing's decision block, a tag -- is not a move: the tree
that was gated is the tree at the applied cut. The judgement reads the
store at both cuts (7 to 9 s run from source on this tree's own store of some 17,000 blocks, against about 23 s for `changed-files`, which a datum library would also slip past). A structural item at the applied cut
is current: nothing was committed since it was frozen. A freeze of another writer
is `other-writer`, and a `DRAFTS.sexp` that is not one `drafts` datum
`manifest-unreadable`.

`landing-commit` reads a freeze's `DRAFTS.sexp` (a freeze's directory, or a
dump's) and commits its drafts only
if nothing the files are made of has changed since the pinned cut, judged as
`--check` judges it: a commit on another file since the freeze leaves every
draft's baseline as it was, so the store would accept the drafts, and what
landed would not be what was gated. Then nothing is committed and the answer
is `(error cut-moved (pinned <cut>) (now <cut>) (changed-since-pin (<path>
...)))`; the drafts are frozen again, which rebases them. A cut moved only by
records on other blocks does not stop it. At the pinned cut, or the applied cut so judged, it commits the
drafts by name, each with its frozen version (`--working-version
<block>=<version>`), its structural drafts with them in the same commit
(`--working-new` and `--working-delete`), and prints the commit's answer,
whose `(created ...)` maps each new file's provisional id to its holder.
A freeze directory whose `DRAFTS.sexp` is not one `drafts` datum is
`manifest-unreadable`; one frozen from another store, `(error other-store
(frozen <id>) (here <id>))`; one holding no draft of either kind,
`nothing-frozen`; and a start tag the store refuses to bind,
`(error start-tag-refused (tag <name>) (answer ..))`.
A commit refused after the start tag was written leaves the tag. The tag
is a record that changes no file, so a retry with a new start name is judged
at the cut it moved to and commits there when nothing else changed; after a
change to the files the drafts are rebased (a structural draft is discarded
and written again) and frozen again.

With `--start <tag>` it also names the landing's start, the tag
`publish-landing` publishes from (its export must be the git base). A name
already bound is refused before anything is written (`(error
start-tag-exists (tag <name>))`): binding it again would move an earlier
landing's start. After the cut check the store is tagged; a tag binds the
cut the store has applied when its record is written, and its answer
carries that cut, so a commit made between the check and the tag shows
there: nothing is committed and the answer is `(error start-tag-cut (tag
<name>) (pinned <cut>) (bound <cut>))`. The cut the tag must bind is the one
the check judged: the pinned cut, or the applied cut it accepted. The tag stays, since it is a tag and
not a commit, and a retry takes another name. A landing that commits adds
`(start-tag <name> (cut <cut>))` to the commit's answer.

## Importing a git range

Commits made in git, outside the store, are absorbed into it by a script:

    scheme --script tools/import-git.sc <store> <repo> <from-rev> <to-rev> --tag <name> [--dry-run]

The files that differ between the two commits are written as committed
blocks and the result is tagged `<name>`, the next landing's start. The
domain is the seed importer's: regular files of mode 100644 or 100755 whose
bytes are text, not dot-named; a dot-named path is skipped. As in publishing,
a file the store holds at or under a path git holds as a link or a submodule
is not a difference: the importer follows links. The range is
`git diff --name-status -M`'s: a content change must keep its mode
(`file-mode`), an added file must be 100644 (`file-mode`), a rename is the
removal of the old path and the addition of the new (ids do not follow it),
any other letter is `paths-unsupported`, an added path the store cannot hold
(a backslash in it) is `unsafe-path`, a path git lists that is not its own
UTF-8 is `path-not-utf8`, and a range with nothing left is
`nothing-to-import`, naming in `(not-text <path> ...)` the paths it skipped
for their bytes. The range follows the domain: a changed file whose bytes
are text at both ends is modified, one that stops being text (a NUL, bytes
that are not UTF-8) is removed, one that becomes text is added, and one
that is text at no end it exists at -- a binary changed, added or removed
-- is skipped and named in the answer's `files` clause. A repository git
cannot read -- a revision that does not resolve, a git command that fails,
an object it cannot give -- is `repo-unreadable`, naming the repository and
what failed.

Before writing, the store's export at its applied cut is compared with the
git trees by literal bytes, and one of three states is accepted: no import
block for the range and the export equal to `<from-rev>` (a fresh run); an
import block for the range with status pending and every path outside the
range equal to `<from-rev>` (a run after an interrupted one); a done import
block for the range whose tag is not bound and the export equal to
`<to-rev>` (only the tag is written, premised like any run). A pending import block of another
range is `pending-import`; anything else is `base-mismatch` naming the
paths that differ. A bound `<name>` is `tag-exists`.

Every range path is read from the store: a path `<to-rev>` lacks has its
blocks deleted, a path no file block holds is added, and a held file's
current blocks are matched to the pieces `split-suggest` would cut
`<to-rev>`'s bytes into. Equal pieces keep their ids -- in order first, then
moved -- and the rest are paired by position between them: a pair is a
`set` of its src, and what is left over is inserted or deleted. The blocks
are then placed in the target's order, moving a kept block when its
predecessor is not the one before it there.

It writes two requests: on a fresh run an import block (kind `decision`,
slot `import`, fields `from`, `to`, `tag`, status `pending`, its text the
range's commit subjects); then one batch of the changes, `set status done`
on the import block and the tag, carrying premises for every live block of
every range path and for the import block, so a concurrent change to any of
them refuses it whole (`premise-changed`). A batch is not atomic: an item
the store refuses stops the rest with the earlier items on disk, answered
`(error partial (item <n>) (kind <kind>) (path <p>) ... (store-answer ...) (applied <n>))`,
naming the refused item and where it was to go (a `too-deep` names no gap of
its own); a failed commit barrier, after which the batch may or may not be on
disk, is `(error outcome-unknown (store-answer ...))`. Either way, and after a
run that dies midway, running the same command again finishes the work. Afterwards the export at
the tag is compared with `<to-rev>` and a difference is `(error
import-diverged (differing <path> ...) ...)`, with the tag made. It answers

    (ok (tag <name> (cut <cut>)) (rerun <#t|#f>)
        (files (modified <n>) (added <n>) (removed <n>) [(not-text <path> ...)])
        (blocks (kept <n>) (set (<id> ...)) (inserted (<id> ...))
                (deleted (<id> ...)) (moved (<id> ...))))

the `not-text` paths sorted, and that clause there only when a path was
skipped for its bytes; `--dry-run` reads, checks and plans the same way,
prints the counts and writes nothing. Coders' drafts on blocks the import set, deleted or moved
meet it as any commit's change: stale at their next sync, refused at their
landing.

## Requests and replay

The block-editing verbs — `insert`, `set`, `move`, `del`, `link`, `unlink` —
accept a request identity. A client that did not hear the answer can send the
same request again and be told what happened, rather than having to choose
between doing the work twice and not doing it at all.

`batch` carries one too, and is covered below, and so do `commit`, `import-code` and `def`. So does `tag <name>`, which
writes a record — but not `tag` with no argument, which only lists what is
there. Trackability is a property of the **request**, not of the verb's name.

**Every other request refuses the options** — `(error bad-request
req-not-tracked <verb>)`. The store-level verbs and the read-only ones have no
replay to offer, and taking an identity only to drop it would leave a caller
believing it was protected. Refusing says so.
Of these checks, `--req` without `--cursor` comes first: it is `req-without-cursor` on any verb the dispatcher answers, so `req-not-tracked` answers only a request that carries both. `--cursor` alone is `cursor-without-req` on any such verb. Checks the dispatcher makes earlier answer before any of these -- among them an unknown verb, a transport option (`transport-option-in-rpc`), a source it expected on standard input, and a store that is not there (for every verb but `init` and `describe`). `eval` is not one of the dispatcher's verbs: `core.sc` runs it itself, from the command line or as the MCP shell's child, and never sends it to the dispatcher, so it accepts `--req` and `--cursor` as options and checks neither.

    theourgia insert --title "One" --req <id> --cursor <writer>:<seq>

**Both options or neither.** `--req` alone is `(error bad-request
req-without-cursor)` and `--cursor` alone is `(error bad-request
cursor-without-req)`. Neither is accepted quietly, because a caller who supplied
one believes it is protected and is not: the id names the request and the cursor
says where the store stood when the client decided to send it, and the store
needs both to say anything about a request it cannot find.

A write with neither option behaves exactly as it did before and is not tracked.

**The cursor takes part in what makes two requests the same.** A request's
identity is its id and the writer its cursor names; its fingerprint, compared
under that identity, is the actor, the verb, its arguments and the whole
cursor. So the same `--req` with a cursor on ANOTHER WRITER is another request,
and runs as one; on the SAME WRITER with another sequence it is the same
identity with another fingerprint, and is answered `req-mismatch`. A client
retrying a request sends the cursor it sent the first time.

**The cursor is `--cursor <writer>:<sequence>`** and is parsed by shape.
Anything else — no colon, an empty or non-numeric sequence — is `(error
bad-request malformed-cursor)` (so is a writer that is not a writer id -- eight
characters, each `0`-`9` or `a`-`z` -- or a sequence of more than 18 digits). It is spelled `--cursor` and not `--after`
because `--after` already names the sibling a new block is placed behind, on
`insert` and `move`; one spelling cannot carry both, because the dispatcher
must consume the retry cursor before any verb sees its arguments. A request id is 1 to 64 characters of `[A-Za-z0-9._-]`; any other id is `(error bad-request
malformed-req-id)`.

**The store's write entry checks two things more, for a program that calls it
rather than the command line.** An item of a tracked batch has an identity of its
own, which the store derives from the batch's id; no caller may write under one.
So a request whose id is not a string of that form is answered `((error bad-request
(reason request-id-not-a-string)))`, and a caller's actor in the form the store gives
the records of a request `((error bad-request (reason actor-is-a-request)))`: a list
of one answer, as the entry answers every write with a list. Both are answered
before anything of the store is read, and nothing is written.

### What a request is answered with

These are the answer **categories**; each carries further evidence, shown here
abbreviated as `...`. An RPC `batch` answer is wrapped once more, as
`(batch (<answer> ...))`.

| Answer | Meaning |
|---|---|
| `(ok ...)` | the request had not run; it ran now. |
| `(ok ... (replay #t) (event (<writer> . <seq>)))` | this exact request has already run. No new record was appended. The event names the record the store is standing behind. |
| `(error req-mismatch ...)` | that id already names a **different** request. No record was appended. |
| `(error cursor-unreachable (after (<writer> . <seq>)) (writing ...))` | the cursor names a position the record could not have been written at, so the store cannot reason about where the request would have landed. |
| `(error resolved-executed ...)` | an operator has recorded a determination for this request, and it says the work was done. |
| `(error unknown <why> ...)` | the store cannot tell whether the request ran. It never guesses. A further clause can stand beside the reason. |
| `(error partial (applied <k>) (next <k>) (present (<i> ...)))` | a tracked batch, sent again: its first `k` items are on disk and the rest is not in the store's history; see [`batch`](#batch). No record was appended. |
| `(error planned (applied 0) (next 0) (present ()))` | the same with no item on disk: only the batch's receipt. |
| `(error not-written reserved-not-written (sequence <n>))` | the append was reserved and nothing reached the log. Sending the request again runs it. |
| `(error incomplete-request ...)` | some of the request's sub-operations are on disk and its plan record cannot be found to finish it from. |
| `(error internal (reason "<message>") ...)` | a verb raised a condition no handler of its own answered; the dispatch answers it with the condition's message instead of failing. A verb that raises an `(error ...)` datum is answered with that datum. |

`unknown` says why, and the reason is something an operator can act on. The reasons
fall into five families, and this is not the whole list — the store adds a reason
wherever it finds a new way to be unsure:

- **history in doubt** — `(range-overlaps (<writer> <from> <to>))`: a stretch the
  request could have occupied cannot be read, so the store cannot say whether the
  request is in it.
- **metadata unreadable** — `(uncertain-cache unreadable)`,
  `(retirement-unreadable <writer>)`: something the answer
  depends on could not be read. `(uncertain-cache unreadable)` is answered for a
  writer's uncertain cache that reads and does not parse. When the cache, or
  the writer's own directory or files, cannot be read at all, nothing has been
  written and the store can say so: the request -- a `commit` as much as a
  tracked write -- is refused by the table every verb answers such an entry
  with, `(error unreadable (path <p>) (reason <r>) (errno <e>))` (or `absent`,
  or `incomplete` once something was written).
- **evidence that does not add up**, for a batch — `(receipt-absent)`,
  `(receipt-coverage <i>)`, `(receipt-unlinked <event>)`,
  `(item-index-missing <event>)`, `(plan-order <indices>)`,
  `(evidence-names-missing <i>)`, `(item-misplaced <event>)`: records were found
  that no correct execution produces, so the store will not guess which story it is
  looking at. `item-misplaced` names a record under an item's identity that does not
  stand where the batch's receipt declared that item.
- **a batch left open** — `(batch-open (present (<i> ...)) (next <k>) (at (<writer>
  . <seq>)))`: item `k` is not on disk, and the position the batch's receipt
  declared for it is past the history the store can validate, so nothing there says
  whether the item was once written (see [`batch`](#batch)).
- **a determination the store cannot count** — `(resolution-not-counted
  (<placement> <event>) ...)`: an operator's determination about this request was
  found where the store cannot count it, and counting it, or some of them, would
  change the answer. Each is named with its place: `incoming`, `damaged`,
  `unlisted`, `quarantined`, `index-evidence-missing`, or `undelivered` for one in
  the history the store holds and has not applied. When the request would be
  unknown without them as well, this clause stands beside that reason. More than
  six of them are not weighed, and the answer is unknown.

A store that answered `ok` to any of these would be guessing, and the whole point
of holding a request id is to not have to.

A filesystem failure is answered by one table (`answers.sc`) whichever
verb meets it: `(error absent (path <p>) (reason <r>) (errno <e>))` or
`(error unreadable ...)` with the same clauses for a step that reads,
`(error unwritable (op <o>) (path <p>) (reason <r>) (errno <e>))` for one
that writes, and `(error incomplete (failed <those clauses>) (written
<entry> ...))` once something was written. `<e>`, here and in every other
answer with an errno clause (`connect-failed`, `socket-dir-unreadable`,
`detach-failed`, a commit's `cleanup-failed`), is the errno's name on this
platform (`EACCES`, `EROFS`), the number only for an errno the platform's
table does not name; a failure with no errno (a short write) has no errno
clause. A create is made by Chez, which raises most refusals with the OS's
text and no number: the errno is then read back from that text through this
process's own `strerror` over the platform's errnos (a create under a
regular file is `ENOTDIR`, at a read-only root `EROFS`). A text that matches
no errno still answers with no errno clause, its `reason` saying "no errno".

An answer built from history the store could not wholly read carries an
`incomplete` clause, one entry per writer it is missing:

    (incomplete (unreadable (writer <w>) (path <p>) (reason <r>)) ...
                (cut (writer <w>) (path <p>) (reason <r>) (kind <kind>) (after <n>)) ...)

`unreadable` names a writer that could not be read.
`cut` names a writer whose history was cut by damage the store could read --
a segment whose hash or declared range the manifest does not vouch for, a
listed segment that is missing, a record whose check fails or that does not
parse or follow its predecessor, a sealed segment that ends mid-record, a
malformed manifest or retirement -- with the kind of damage (its name is
also the reason) and `after`, the last sequence kept. The records up to
`after` are delivered; nothing after the cut is. A verb that must not act
on a partial history -- `export-code`,
`export-md`, `import-md`, `import-code`, `def`, `snapshot`, `supply`, `changed-files` -- refuses instead,
`(error incomplete-reduction (notes ...))` with the same entries, before
it writes a record or a snapshot. A cut refuses nothing else: every other
operation reads a cut store as it always has (a write whose own writer's
history is damaged is refused `integrity`), and every answer given after a
load carries the clause, a refusal included.
A `cut` of kind `segment-unreadable` is the exception: the writer was stopped
by a segment the store could not read (its path and the system's reason are
named), so the records up to `after` are delivered but what lies past it is
unknown, not known to be damaged -- so it refuses wherever `unreadable` does,
not only where a cut does.
`conflicts` lists each cut, a `segment-unreadable` one included, as
`(cut <writer> <path> <kind> <after>)`. The
torn end of a writer's current segment after a crash is recovery, not
damage, and is not reported.

The question is asked of the **successor chain**, not of one writer. A cursor on
a writer that has since been retired is measured against the generations that
succeeded it too, because a request written against a retired cursor could have
landed on any of them.

### An answer is durable when it is given

A request answered `ok` has already been made durable. The cost is **per
request, not per record**: a request of nine sub-operations is flushed the same
number of times as a request of five. A single-intent request runs one barrier;
a tracked batch runs two, because its receipt is made durable before its items
are written.

A replay performs the barrier again before repeating the word, because saying
"that already happened" is the same promise as saying it happened the first
time.

So a crash cannot leave a client holding an `ok` for a record that is not on
disk. It can leave a client holding **no** answer, which is what `--req` is for.

A request of several sub-operations -- a commit, an import, a `def` -- writes a
plan record first and then its members. A crash between them leaves the plan on
disk with members missing, and a retry with the same `--req` finishes it from the
plan's frozen entries, putting what the plan inserts under the blocks its earlier
members made. Before it writes anything, the retry checks that nobody else has
written a block a missing member would write since the request was admitted, and,
for a commit, that the block's hash is still the one the draft started from. If
either fails it writes none of them and answers `stale-baseline`, bare, as a fresh
commit does; and, first, a commit's member that would set the src of a block that
is now a datum block -- a plan written before `commit` refused such a draft -- is
refused as a fresh commit refuses it, `(error bad-request
draft-on-datum-unsupported (block <id>) (use def))`, and nothing is written. Each
refusal comes with a `(completion (plan <event>) (present <index> ...) (of <n>))` clause
naming the members that are applied. The refusal is about the store as it is now:
each retry is judged again, and completes once the other record has been taken
back. A client that will not wait rebases the drafts the answer names and sends
them under a new request id. If a member the retry writes makes another record
applied, the members still missing are checked again before the next one; and if
the plan, or the member just written, is not applied, the retry stops with
`(error unknown (not-applied <event>) (completion ...))`.

Which envelope carries the refusal or the `unknown` depends on whether the retry
has written a member yet. Before the first one, it is the whole answer, bare.
Once the retry has written a member, the answer is a `batch`,
`(batch (<answer> ...) (done <n>))`: the answers of the members this retry wrote,
then, last, the refusal or the `unknown`, with `<n>` counting the `ok`s. That
holds for a `stale-baseline` the retry reaches when it checks the missing
members again after a write as much as for the `unknown`. Either way the command
exits 1.

### `batch`

    (batch <intents> ("--premises" <datum>))

Intents are read from standard input, one wrapping list or several top-level
forms:

    echo '((insert root #f ((kind . section) (title . "One")))
           (insert (from 0) #f ((kind . section) (title . "Two"))))' \
      | theourgia batch
Text that does not read as data is `(error bad-request unreadable-intents)`. Intents given both as an argument and on standard input are answered with the usage line, not with one of the two chosen.

A field is a **pair**: `(title . "One")`. Written `(title "One")` the value is
the list `("One")`, which is a different thing and is stored as one.
`(from <n>)` names the block made by intent `<n>` of the same batch, counted from 0. It is accepted as an `insert`'s or a `move`'s parent or predecessor, and as either end of a `link` or an `unlink`, so one batch can create a block and link it. A reference that is not `(from <index>)` is `malformed-intent` (`back-reference-not-a-form`, `back-reference-not-an-index`), and one naming no intent that made a block is `(error no-such-intent <n>)`.

An intent is the shape the library takes, not a shorthand, and each verb has
its own:

    (insert <parent> <predecessor> <fields>)
    (set    <id> <field> [<value>])          field is a symbol
    (move   <id> <parent> <predecessor>)
    (link   <from> <rel> <to>)               rel is a symbol
    (unlink <from> <rel> <to>)
    (del    <id>)
    (tag    <name>)

Any intent with a subject — `set`, `move`, `del`, `link`, `unlink` — may be
wrapped as `(expect <hash> <intent>)`, which refuses the work if that block's
hash is no longer the one given. `insert` and `tag` have no subject and answer
`(error no-subject)` if wrapped. The hash must be a string: a wrapper holding
anything else is `malformed-intent`, not a wrapper that quietly does nothing.
A hash that no longer matches is answered `(error changed (current <hash>) (fields ((<field> . <value>) ...)))`, the block's current version and field table, as `read` gives them, and a subject that does not exist or is deleted is answered `unknown-id` or `deleted`.

An item the store will not accept is answered `(error malformed-intent
(<reason> <clause> ...))` for that item — never raised. The clauses say what the reason is about, such as `(spelling "<the datum>")`, `(argument <position>)`, or `(verb <v>) (given <n>) (needs <m>)`; the item is not sent back. The reason names the
rule, because more than one can apply to the same item and they do not send you
to the same place:

| Reason | |
|---|---|
| `intent-not-a-form`, `verb-not-a-symbol` | it is not a form headed by a verb |
| `too-few-arguments` | shorter than that verb reads |
| `not-an-id` | a value that could not be an id where one belongs |
| `name-not-a-symbol` | a field or relation name that is not a symbol |
| `fields-not-a-list`, `field-entry-not-a-pair`, `field-name-not-a-symbol` | the field collection's shape |
| `field-name-reserved` | `parent` or `ord`, which the store computes |
| `field-name-repeated` | the same field name twice |
| `intent-not-a-proper-list` | the item, or its `expect` wrapper, is not a proper list |
| `expect-too-short`, `expectation-not-a-hash` | the `expect` wrapper |
| `title-has-line-terminator`, `title-has-control-character` | a title must be one line |
| `level-not-a-heading-level` | a `level` that is not 1–6 |

A record the store was going to write but cannot apply is refused the same way,
with the reason from the reducer's own vocabulary — `id-not-a-string`,
`tag-name-not-a-string`, `relation-not-a-symbol`, `parent-not-an-id`,
`ord-not-a-number`, `field-value-not-text`, `kind-not-known`, `symbol-not-wire-safe` — and only the reason is shown, with its own clauses when it has any. Neither the payload nor the item is shown.

A form headed by a symbol this build does not know is a different answer,
`(error unknown-verb (spelling "<verb>"))`: it may be a record shape a newer build writes,
and calling it malformed would send an operator to repair something that only
needs a newer binary.

Note that the empty text is a batch of **no** intents, which writes nothing and
is not an error, while the text `()` is a batch of **one** empty intent, which
is malformed. They are different requests and are answered differently.

A **tracked** batch of more than one item — one carrying `--req` and `--cursor` —
writes a **receipt** first and then its items, and each item is its own request
under an identity derived from the batch's, so a retry can be told not merely
how far the batch got but exactly which items are on disk. Sending a completed
one again appends no record and answers `(ok ... (replay #t) (event (<writer>
. <seq>)))` naming its **last** item: that is the furthest point the promise has
to reach.

The receipt records, for each item, the cursor that item was written against.

A tracked request of a **single** intent has no receipt — it takes the
single-record path — but it is still tracked, and repeating it is still a
replay. A tracked request that produces **no** intent writes one record, an empty plan, which is its identity's durable evidence; sending it again replays that plan and appends nothing.

An **untracked** batch has neither a receipt nor replay protection; repeating
its text does the work again.

What the store can **conclude** about a batch it has partial evidence of. These
are the classifier's verdicts about what is on disk; nothing resumes a `planned`
or `partial` batch by itself — that is for the client holding the request:

| State | Meaning |
|---|---|
| not committed | the batch provably did not begin. It is safe to execute. |
| planned | the receipt is there and no item is, and the position declared for the first item is held by another record. The batch is not in the store's history beyond its receipt, and the store will not add it. |
| partial | a prefix of the items is on disk, and the position declared for the next item is held by another record. The rest of the batch is not in the store's history, and the store will not add it. |
| committed | every item is on disk. |
| unknown | one of the above cannot be established. |

A tracked batch sent again under its request while it is `planned` or `partial` is
answered with that word and three fields: how many items are applied, the first
one that is not, and the indices on disk.

    (error partial (applied 1) (next 1) (present (0)))
    (error planned (applied 0) (next 0) (present ()))

Nothing more is written in either case. Before it answers either word the store
flushes the record that holds the next item's position and counts it in the machine
registry, as it does for a replay.

`partial` is the strongest of these and the store will not claim it lightly. Each
item is written at the one position its receipt declares for it or not at all, so
the claim rests on that position: it must be inside the history the store validates
for that writer, where another record holds it. Every missing item must also be clear
of every stretch of history in doubt, and nothing anywhere — including records set
aside as superseded — may mention an item said to be missing. Failing any of those
the answer is `unknown` with the reason, never `partial`.

A batch stopped by a refused item is often in none of those states yet. Until some
other record takes the next item's position, that position is one past the end of
the log, and the answer is `(error unknown (batch-open (present (0)) (next 1) (at
(<writer> . <seq>))))`. The same is answered when a segment holding that position is
damaged or missing.

The claim is about the store's history and not about what a process once did. Outside
it lie a record that reached the log another way than the store's own write path, a
second version of a writer's history for a position this store already holds, and
whatever was removed without leaving a trace.

### What the machine registry records

Two frontiers per `(store-id, instance, writer)`, and they are not the same
fact: how far this store has been given leave to write, and how far its records
have actually reached the disk. The second is what refuses a store whose history
has gone backwards — restored from a backup, say — while the first lets a request
reserve the room it might need before it knows how much of it it will use.

The second can lag behind records that really are durable: a crash between a
record's flush and the registry's update leaves it low. A replay of such a record
raises it, which is why answering a replay is a write even though it appends
nothing; so does answering `partial` or `planned`, up to the next item's position.

### Two limits worth knowing

**A retirement record written before this version says less than one written
after it.** From this version a retirement carries the stretches the adopt could
not vouch for, and carries them even when there are none — so an absent clause
means "written by an older build" rather than "nothing was lost". Nothing on disk
can now say which of those an older record meant, so the older ones are read the
only safe way: everything above the retired prefix is in doubt, without an upper
bound.

The cost is real and it is one-directional. A request whose cursor falls in such
a stretch is answered `unknown` every time it is sent, and an operator's
`not-executed` resolution cannot release it, because a resolution may only exempt
a stretch with a top and this one has none. (A resolution counts once it is
delivered, and only for the request it targets; one the store cannot count can
only hold an answer at `unknown`.) It does not block a replay when
matching evidence exists, and it does not affect a request on the writer that
succeeded the retired one. Stores created from this version forward never produce
the older form.

**A caller that captures a continuation inside its own procedure and re-enters it
after the write has finished will end the session twice.** The second end raises
and is suppressed, so no answer is lost, but the store's lock accounting is not
written to survive that shape. Do not resume a captured continuation out of a
`with-store-write` procedure.

## Sync: the `publish` verb

### `publish <writer> <segment> <file> [<sha256>]`

    (publish <writer> <segment> <file> [<sha256>])

A store receives another store's history one segment at a time. `publish` hands the
bytes of one segment to the log layer and prints what it decided, as a single
S-expression on stdout; the exit code is zero only for the four outcomes that leave
the segment published. Those four are printed inside `(ok ...)`, as
`(ok (published 1))`; every refusal is printed inside `(error ...)`, as
`(error (incomplete 1))`, except the ones already headed `error`, which are printed
as they stand: `(error invalid-candidate sha-mismatch)`. The tables below show the
inner answer.

The hash is the **sender's declaration**. Given one, it is checked against the bytes
before anything about the bytes is decided, so a segment that was damaged in transit is refused
rather than installed and discovered later by a reader. Given none, the bytes on
disk are taken as their own: computing the hash here from the same bytes would
compare a number with itself. The hash is compared after, among other things, these,
in this order: the usage form's checks; the candidate file must be there and readable
(`no-candidate`, `candidate-unreadable`); the store is taken for the publish (another
operation in progress refuses it); the writer name must be valid; the writer's
directory is made if it is missing; this store's own copy of that segment and every
other segment it holds for that writer must be readable; the manifest must be
readable; and the active-writer rule.

`publish` **waits** for the store lock rather than failing. Another process
publishing, or a reader holding the shared lock, blocks this call until the store is
free. A client told "busy" would have to re-send to learn whether its bytes were
refused or merely queued, and those are different facts about its bytes.

### What it answers

The decision is the log layer's, not the command's. Four outcomes leave the segment
published and exit zero:

| answer | meaning |
|---|---|
| `(published <n>)` | the candidate is installed and listed in the manifest. |
| `(idempotent <n>)` | these exact bytes are already installed **and** already listed with this hash; there is nothing left to do. |
| `(repaired <n> (evidence <path>))` | the local copy failed validation, the candidate covers every valid record it still held, and it has been replaced. |
| `(extended <n> (evidence <path>))` | the segment holds a retired prefix and the candidate continues it; the retirement coordinates were re-checked against the candidate first. |

Both replacements name the file the displaced bytes were copied to, under
`writers/<writer>/damaged/`. The sender is the
one party that may want them, and deriving that name on its side would be a second
supplier of it — the two would part company the first time the naming rule changed.

The rest refuse, and exit non-zero:

| answer | meaning |
|---|---|
| `(incomplete <n>)` | the candidate is a prefix of what is already here; accepting it would discard records. |
| `(newer-history-unmergeable (kept <path>) (writer <w>) (segment <n>))` | the candidate is longer than a sealed segment, which is not a segment this store may replace. |

NOTE: the two refusals whose candidate is kept under `incoming/` -- this one and
`segment-layout-conflict` -- also carry `(kept <path>) (writer <w>) (segment <n>)`:
`((segment-layout-conflict <reason>) (kept <path>) (writer <w>) (segment <n>))`.
| `(divergence (fork <seq>))` | a record disagrees with one this writer's history already holds; the fork is recorded at the lowest such sequence and never moves up. |
| `(refused insufficient-coverage (seq <n>))` | the local copy is damaged, but the candidate does not cover record `<n>`, which is still valid here. Absence is not evidence of disagreement. |
| `(refused active-writer-segment)` | the writer is this store's own active writer, and the segment is its current one -- or the store finds no segment it could append to for that writer, in which case every segment of that writer is refused. A writer with no segment yet is not refused here. This is checked above every rule about the candidate's content; the checks listed with the hash above, from the usage form to the manifest, come before it. |
| `(refused retirement-coordinates <detail>)` | the candidate would move the byte offset at which the retired prefix's last sequence ends, so the declaration would silently stop being true. `<detail>` is `(offset-moved (declared <n>) (candidate <n>))`, or `(sequence-absent <seq>)` when the candidate does not hold that sequence at all. |
| `(error invalid-candidate sha-mismatch)` | the bytes do not hash to the declared value. |
| `(error invalid-candidate not-contiguous)` | the candidate's own sequences jump, repeat or go backwards. |
| `(segment-layout-conflict <reason>)` | the candidate cannot sit at this segment number. The reasons are below. |
| `(refused invalid-writer (writer <w>))` | the writer name is not eight characters of `[0-9a-z]`; nothing is written. |
| `(refused manifest-unreadable (path <p>) (reason <r>))` | this writer's `published.sexp` cannot be read or parsed; nothing is written, not even to `incoming/`. |
| `(error invalid-candidate <reason> (offset <n>))` | a record's envelope is refused (`seq-not-a-number`, `ts-not-a-number`, `actor-malformed`, `deps-malformed`, `payload-not-a-form`); `<n>` is that record's byte offset in the candidate. |
| `(refused kept-unreadable (path <p>) (reason <r>))` | a copy already kept under `incoming/` cannot be read, so it is not replaced. |
| `(error no-candidate (path <p>))` | the file does not exist. |
| `(error candidate-unreadable (path <p>) (reason <r>))` | the file exists and cannot be read. |

A wrong number of arguments, or a segment that is not a positive integer, answers
the usage form.

### Where a candidate may sit

A writer's segments are read in ascending number and their records concatenated; a
reader stops at the first sequence that does not continue the last. So a candidate
that is perfectly formed, and that agrees with everything this store holds, can
still be unpublishable because of **where** it would sit. Each reason names the two
numbers that disagree, because each asks for a different repair:

| reason | meaning |
|---|---|
| `(gap-before-candidate (history-ends <a>) (candidate-starts <b>))` | the candidate begins past the end of the declared history below it, leaving the sequences between them owned by nobody. Something in between has not arrived yet. |
| `(overlaps-preceding (history-ends <a>) (candidate-starts <b>))` | the candidate begins at or before that end, repeating sequences a reader has already passed. The sender and this store disagree about where this segment starts. |
| `would-not-read-through` | the segment above this one does not begin where the candidate ends, so installing it would hide everything beyond. This candidate is wrong for this segment number. |
| `target-occupied` | the segment number already holds records that share no sequence with the candidate. |
| `not-start-aligned` | the candidate overlaps what is here but starts elsewhere, so the two cannot be compared as prefixes at all. |
| `empty-candidate` | the candidate holds no valid record. |

**Segment numbers need not be dense; sequences must be.** A reader walks segments in
number order and records in sequence order, so a gap between segment *numbers* costs
nothing — there is no record in it to miss — while a gap between *sequences* is
history nobody holds. A candidate that continues the sequence may therefore take any
free segment number, which is what lets a publisher choose one without knowing which
numbers its peer has already used.
A segment is stored as a six-digit file name (`000001.sexp`), so segment numbers run
from 1 to 999999. A larger number of up to eighteen digits is not refused by the usage
check but fails as an internal error; one of nineteen digits or more is answered with
the usage form, as any argument that is not a count is.

**Layout coordinates come from what the store declares, never from whichever files
happen to be in the directory.** Two declarations exist: the manifest, which lists
the segments this writer has published and the range each holds, and the retirement
record, which names the sequence a retained prefix ends at. A file that neither of
them names is an orphan — bytes that arrived from somewhere and are not this
writer's history — and contributes nothing, so a writer with nothing declared below
a segment ends at 0 and a candidate for its first segment must begin at 1. A killed
install, whose segment was written but never listed, is exactly such an orphan.

Where history ends is the end of the **traversable** declared prefix, not the highest
declared sequence. The two differ only when the declarations already hold a hole, and
there the difference decides whether the hole can ever be repaired: segment numbers
only increase, so refusing the one candidate that could fill a gap refuses it
permanently.

#### `published.sexp`

The manifest lists what a writer has published:

    ((<segment number> "<hex sha256>" <first seq> <last seq>) ...)

ascending by segment number, written whole. The entry carries the range because
layout decisions are made from declarations: a listed segment whose bytes are damaged
is history of a known extent awaiting repair, and reading its extent from the bytes
instead would make it unknowable exactly when it is needed — an incoming segment's
fate would then depend on damage elsewhere, and on the order in which things arrived.

There is one shape. An entry of two elements is not an older manifest to be read
leniently; it is a manifest this build does not understand, and it is reported as an
integrity error rather than accepted.

A missing manifest is not an empty one: absent means this writer has no manifest at
all, which is the ordinary state of a local writer, while `()` means a manifest
exists and lists nothing.

On opening, a listed segment whose bytes do not hash to the declared value is
excluded from the writer's history, and so is one whose declared range disagrees with
the range its bytes hold — with the hash matching, a disagreeing range is the manifest
contradicting itself, and in both cases the store cannot say what the segment is.

#### `incoming/`

A candidate refused as `segment-layout-conflict` or `newer-history-unmergeable` is
**kept, not installed**; no other refusal keeps anything. Its bytes are written under
`writers/<writer>/incoming/` as `<segment file>.<sha256>.seg`, named by their own hash, with an empty marker file
beside them recording that the bytes passed the checks that are properties of the
bytes alone — per-record CRC and internal sequence continuity. Nothing is written at
the segment's own name and nothing is added to the manifest.

The name is content-addressed so that the same candidate arriving again is recognised
without being re-read. The decision itself is **not** cached: the splice, the
divergence check and the publish decision are redone on every call, against the
history as it is at that moment. A gap refused today becomes publishable once the
missing middle arrives, and the kept bytes are then accepted unchanged.

### The recovery barrier

Four answers leave the segment published, and a sender deletes its own copy on the
strength of any of them. So all four have to promise the same thing, and they promise
it by going through one table:
(The same table is also run for `commit`, whose answer asserts only the segment
file and its directory, so a local writer with no manifest is not refused.)

| row | the file |
|---|---|
| `log-file` | the segment itself |
| `writer-directory` | the entry naming it |
| `manifest` | `published.sexp`, which admits the segment to the writer's history |
| `owner` | each generation's `owner.sexp` |
| `retired` | each generation's `retired.sexp` |
| `instance` | the store's `instance.sexp` |
| `uncertain` | the writer's `uncertain.sexp` |
| `registry` | `instances.sexp`, outside the store |

The order is documentation, not a protocol. An fsync establishes that an operation has
completed; it does not hold other writes back, so these names reach the disk in
whatever order the filesystem chooses, and two of the rows share a directory in any
case. Recovery ordering is established where the mutations happen — the candidate is
durable before it is linked, and its directory entry before the manifest names it. The
barrier is the completion point that reasserts those obligations before the answer is
given, not a second attempt to sequence them.

Read outwards from the record, each row is a premise of the one before it: a record
whose file is durable but whose directory entry is not is a record no reader will
find, and a segment whose manifest entry is lost is a file this store will treat as an
orphan. Every file row is flushed and then has the directory entry naming it made
durable; the directory row is fsynced as a directory.

`idempotent` is the **replay** of a publish, and it is the reason the table is one
table. A replay writes nothing — the bytes and the manifest entry are already exactly
right — so if it made its promise from a second list, the two would agree until one of
them changed, and the disagreement would surface only as a replay that promised more
than the original execution had. The barrier runs in one place, on any of the four
answers, so a branch added later is covered because it returns one of the four and not
because whoever wrote it remembered.

A refusal does not pass the barrier. Nothing it describes is claimed to survive a
crash, and flushing the store's whole recovery closure on the way out of every
rejected candidate would charge refusals for a promise they do not make.

The table holds what is there: a store with no retirement record has nothing to
promise about one, and listing the path anyway would put a row in it that no test can
arm a fault at. Three rows are not optional in that way — the segment file, the
directory naming it, and the manifest listing it — because every one of the four
answers asserts all three. Their absence stops the barrier rather than passing through
it silently, since absence and success are the same silence: a flush asked to make a
file durable that is not there does nothing, and says nothing about it. For the same
reason those three are opened rather than asked about, so that a file removed between
the moment the table was built and the moment it is flushed fails the open instead of
being skipped quietly.

`writers/<writer>` is created once, and the call that creates it is the only one that
makes its name durable — a retry finds the directory already there and skips the flush.
So the directory row makes its own entry durable as well as flushing the directory:
a mkdir that succeeded and a flush that did not would otherwise leave a name nothing
ever repairs. The remaining ancestors need no row, because every file row flushes the
directory naming that file, which covers `writers/<writer>` from the segment, the store
from `instance.sexp`, and the registry's own directory from `instances.sexp`.

The owner and retirement rows are taken for **every** generation, not only the one
being published to, so the cost of a durable answer grows with the number of writers a
store holds and is paid under the exclusive lock. That is a measured cost and not a
defect: narrowing it to the generations on the path to this writer is sound only once
the metadata a recovery actually reads has been written down, and it has not been.

### Durability stages

Every call that makes something durable names the stage it belongs to, from the
list `known-stages` in `ffi.sc` — `deliver-barrier`, `commit`, `registry`,
`publish`, `snapshot`, `repair`, `report`, `working`, `index`, `eval-cleanup`,
`presence`, `presence-decision`, `mcp-wait`, `mcp-signal`, `admission`, `derived`,
and `conn` and `client`, which are fault points rather than flushes — and the
stage is a required argument, not a decoration:

    (fsync! fd subject stage)
    (fsync-dir! path stage)
    (atomic-write! path bytes stage)
    (directory-entry-durable! path stage)
    (stage-candidate! store writer bytes stage)

Fault injection matches on the stage, and a staged fault never matches a call that
declares none. That makes the list of stages **the list of steps a test can reach**:
an unlabelled flush is not merely untested, it is untestable, and in every log that
is indistinguishable from a step that passed. Two such calls sat in the publish path
until a case was written that tried to arm them. Making the stage a required argument
is what turns the rule from something to remember into something that cannot be
written wrongly; `test/stage-gate.sc` reads the sources and checks that every one of
these calls names a stage from the list.

Run the suites from inside `test/`, with `THEOURGIA_LIBDIR` naming a directory that
holds both `theourgia/` and `igropyr/` (see `test/RUN.md`):

    cd test && . ./env.sh && sh run-fixtures.sh <output-directory>

At its end the runner prints every refusal that applies, one `REFUSING:` line
each, in its order -- fixtures not green (2), something left behind (3), not
all launched (6), unguarded fixtures (4), a row baseline that does not describe
the tree (1) -- and exits with the first one's code. A refusal ranked below
another is printed, not hidden behind it. A run with none exits 0, unless the
roots it made could not be removed: it then says `NOT REMOVED` and exits 5.

The run's preflight, `test/expansion-branches.sc`, imports the libraries the
programs import statically, in a child under each value of `THEOURGIA_INJECT`,
and stops the run when one does not build. It loads no library entered on
demand -- one a program or the dispatcher reaches through `environment` when a
verb asks for it -- so an unbound identifier in such a library passes the
preflight. `test/f0-ondemand.sc` loads each of them in a child, in both
branches: every library a source hands, quoted, to `environment` or to the
programs' `later`, and every extension verb's handler library, read from the
sources rather than listed.

## Evaluating against a store

### `eval`

    (eval ("--lang" <language>) ("--cut" <cut>) ("--under" <library-id>)
          ("--working") ("--latest") ("--writer" <name>) ("--timeout-ms" <n>)
          ("--memory-bytes" <n>) ("--output-bytes" <n>) <source>)

Evaluates one expression against what the store holds, in a child process
that is given nothing else: no filesystem, no network, no way to reach
the committed store except by reading it.
With no `<source>` argument the source is read from standard input; when
that is empty too, the answer is the usage form, `(usage (eval ...))` -- except
that with every slot of the pool held it is `eval-busy`, since the slot is taken
before standard input is read. A source
longer than 1048576 characters is refused `(error bad-source (reason input-limit))`.
`--under` takes the id of a datum library block, not the library's name.

**The answer is one complete line**, always, and one of:

    (ok (values (<v> ...)) (working-view <writer> <cut> <drafts>)
        (stdout "...") (stderr "..."))
    (error eval-limit (resource time|memory|output) (limit <n>) (stdout "...") [(truncated #t)])
    (error eval-exception (kind raised) (message "..."))
    (error eval-exception (kind raised) (value <v>))
    (error eval-exception (kind raised) (reason unwritable-value) (type <t>))
    (error bad-request (reason ...) (usage (eval ...)))
    (error bad-request (reason eval-arguments) (option "<name>" (reason <r>)) (usage (eval ...)))
    (error eval-busy (slots <K>) (waited-ms <n>))
    (error eval-value (kind <t>) (index <i>))
    (error bad-source (reason input-limit|expected-one-form|expected-one-cut))
    (error eval-context (reason unavailable-cut|library-required))
    (error eval-context (reason draft-on-datum-unsupported) (block <id>))
    (error eval-denied (operation library-import))
    (error eval-worker-exit (status <n>|unknown))
    (error eval-worker-unavailable (reason ...))
    (error spawn-refused (reason ...))

`eval-value` is a value the source RETURNED that cannot be written back; `<t>` is
`procedure`, `port`, `cycle`, `size` or `unsupported` -- the kinds of
`unwritable-value` below, except that a value too large is `size` here and
`too-large` there. `<i>` is its position among the values.

`draft-on-datum-unsupported` is a `--working` view in which the library named
by `--under`, or one of its definitions, holds a draft: a datum block's text
is its body, and a draft is not read as one. `<id>` is the block holding it.
A writer whose view holds no such draft evaluates as before. `write` refuses
to make such a draft; a store written before that can still hold one.

NEVER: **What the evaluation prints is DATA, carried in a field.** Text that
reads exactly like an answer still arrives inside `(stdout ...)`; it can
never be mistaken for the answer itself.

NEVER: **So is what the source raises.** An answer is `(ok ...)` or an
`(error <name> ...)` of the worker's or the supervisor's, and nothing the
source does changes that shape. A raised condition is answered as above,
with a fixed message. Any other raised value arrives inside `(value <v>)`, an
`(error ...)`-shaped list included, when it can be written and read back;
otherwise the answer says `(reason unwritable-value)` and a `<t>` of
`procedure`, `port`, `cycle`, `too-large` or `unsupported`, and the value
itself is not sent.

A limit the option cannot take names the option, inside the `option` clause:
`<r>` is `not-a-number` (it is not a whole number), `not-positive`, or
`out-of-range` followed by `(range <low> <high>)`.

**The limits, and their bounds**: `--timeout-ms` 1..60000 (default 3000),
`--memory-bytes` 1 MiB..2 GiB (default 256 MiB), `--output-bytes`
128..1 MiB (default 65536). For a Scheme evaluation the output quota counts
the DECODED characters the user printed, across both streams -- what the
user printed, not what the framing made of it. A `--lang` runner's quota
counts bytes (below). When the output quota stops an evaluation, its
`(stdout ...)` carries at most the limit in the quota's own unit -- characters
for Scheme, bytes for a runner, cut on a character boundary -- and the answer
ends with `(truncated #t)` when anything was cut. NOTE: The memory budget is read by sampling the child's resident size
every 50ms, so it applies to an evaluation that lasts at least that long;
one that finishes sooner has already ended.

**`(working-view <writer> <cut> <drafts>)` is always present.** Its
`<cut>` is always the cut the evaluation actually used -- it is the
coordinate the run can be repeated from, and "at some cut" is not one.
Without `--working` the writer position is `#f` and the draft table is
empty; the cut is still the committed state that was read. With it,
`<drafts>` is `((<id> . <version>) ...)`, one pair per draft, in Scheme
and in every other language alike: the drafts' bytes are what the
evaluation read, not part of its answer.

NEVER: **`--working` is PINNED by default.** The view stands on the state the
writer's OWN drafts record -- the join of their cuts -- so a commit
another writer made after those drafts does not walk into it, and the
same unchanged draft answers the same way twice. `--latest` releases the
pin and evaluates against the current committed state. An explicit
`--cut` wins over both, and `--cut` together with `--latest` is refused
with `(error bad-request (reason cut-and-latest) ...)` rather than
resolved by a precedence rule -- a rule would make one of the two
spellings silently do nothing.

**How many run at once.** Every evaluation first takes one of K slots of
its run root's pool -- K is `THEOURGIA_EVAL_SLOTS`, else the number of online
processors -- and holds it until its process ends; a slot is an exclusive
lock on a file under `<run root>/admission/`, released by the system when
the holder ends, a killed one included. The descriptor is never inherited by
the worker or the runner. With no slot free the evaluation waits, trying
at once and then every 100 ms, measured on the monotonic clock: after the
first attempt, each attempt needs a fresh reading below its own
`--timeout-ms`, though an attempt begun just before it can finish just
after. Each sleep is cut to what is left of the budget, and the refusal
comes once a reading reaches it, which scheduling can put somewhat after:
`(error eval-busy (slots K) (waited-ms n))`. That wait is not part of the
evaluation's own deadline. A K that is not a positive integer is
`(error bad-request (reason eval-slots))`. The refusals that need no store --
`cut-and-latest`, `eval-arguments`, and for `--lang` `lang-and-cut`,
`lang-and-under`, `no-runner` and `runners-disabled` -- come before the slot,
so a refused request does not queue. The pool bounds cooperating clients of
ONE run root, the command line and MCP shells alike; it is not a machine-wide
bound: two run roots are two pools, two processes given different K on one
root are not reconciled, and a descendant an evaluation orphaned is not
counted once its core.sc has ended.

**Whose working view.** `--writer <name>` names the writer; without it,
`THEOURGIA_WRITER` when it is set and not empty; never the actor -- the
rule every other draft verb follows, and the same in the cut, the view and a
`--lang` runner's projection. With neither, `--working` is refused
`writer-required`, `(during cut)`, or `(during view)` under `--latest`.
NOTE: A change: `eval` used to read `--writer` alone, so `eval --working`
with `THEOURGIA_WRITER` set and no `--writer` was refused `writer-required`;
it now reads that writer's drafts.

**Through the MCP shell** `eval` is the tool `theourgia_eval`: the shell runs
`core.sc eval` with the caller's argv as its own child and returns the answer
byte for byte, so this section holds there too, with two differences: the
transport options, `--wire` among them, are refused
(`transport-option-in-rpc`), since the shell sets the store and the mode;
and without `--writer` the writer is the shell's session writer
(`mcp/README.md`, "Eval").

**The answer's mode.** `--wire` on the command line, else
`THEOURGIA_WIRE=1` in the environment, and for `eval` only. The variable is
for a caller that runs `core.sc` as its child and passes the caller's
argv through untouched -- the MCP shell does -- so the mode travels without
adding a word to that argv.

#### `--lang`: another language

`eval --lang <language> <source>` runs the source with the RUNNER the
language table names for that language -- `node` for `javascript` and
`typescript`, `python3` for `python`, `go run` for `go`, the compiler and
then the program it built for `rust` and `c`, `java` for `java`, `sh` for
`shell`, `scheme --script` for `chez` -- over a projection of the store.
`--lang scheme` is the evaluation above, unchanged, with all its options;
`--lang chez` runs Scheme outside that sandbox (below).

**Runners are off** unless the operator sets `THEOURGIA_RUNNERS=on` in the
environment of the process that runs `eval`; otherwise the answer is
`(error runners-disabled)`. A runner reaches the projection and whatever
its interpreter can reach on this machine: the Scheme sandbox above does
not apply to it. The interpreter is started with an environment made of
`PATH`, `HOME` and `LANG` alone: nothing of the calling process's
environment is inherited. The launcher that starts it is a Scheme program;
it finds its libraries where the calling process found its own -- its
`CHEZSCHEMELIBDIRS` and `CHEZSCHEMELIBEXTS` are written from that process's
library directories (made absolute) and extensions, never from its
environment -- so nothing the projection holds is ever loaded as a library
by the launcher; a runner configured to search it, as `chez` is, loads from
it after exec, and that is the runner's reach.

The store is projected by `export-code` with raw bytes (no markers) -- the
committed state, or with `--working` the writer's working view, its new
files in it and its deleted ones not -- into
`tree/` of a fresh `eval-<token>/` under the run root, and the source is
written into its sibling `source/`. Fresh means this evaluation created
the directory itself: a name already taken, by a file or a directory, is
left alone and the next token is tried, and after eight taken names the
answer is `(error spawn-refused (reason scratch-unavailable))`. The run
root is made if missing and then resolved once, when the directory is
claimed (its real path; one that cannot be resolved answers
`scratch-unavailable` too -- unless making it already failed, as on a loop
of symbolic links, which answers the filesystem refusal that names the
entry and its path), and the directory is removed through that resolved
path, so a runner that rewrites a symbolic link on the way to the run root
does not redirect the removal.
Replacing a real directory above the run root with a link needs write
access to that directory's parent and is within the runner's reach
described above. The runner's working directory is `tree/`, so the source
reads projected files by relative paths; `{file}`, the source's path, is
absolute. A relative module import from the source (`import './a.mjs'`, a
Python sibling module) resolves against `source/`, not `tree/`: build
absolute paths from the working directory for those. The directory is
removed after the answer; a symbolic link the runner left in it is removed
as a link and never followed. A removal that fails leaves the directory in
place and the answer unchanged, and says so by the trace line
`eval-cleanup-failed` when tracing is on. It is scratch: when a refusal
carries a `written` clause, that clause names what this process changed in
the store -- the draft lock a `--working` view may create -- never the
directory made and removed around the run. What the runner itself writes,
by any path it can reach, is not recorded there: it is part of the reach
described above.

    (ok (exit <n> | (signal <name>)) (stdout "...") (stderr "...")
        (lang <language>) (projection (files <k>))
        (working-view <writer> <cut> <drafts>))

There is no `values` clause: another language returns no datum, so print
what you want back. A non-zero exit is data, not an error. The output
quota counts BYTES here, both streams together, and stops the runner the
moment they pass it. However the runner ends, its whole process group is
sent SIGKILL before the answer. When it exits on its own, the group is
also waited for, up to 2 seconds, until no member is left, so a child it
left running in the background is gone when the answer arrives; a group
still there after the wait is reported by the trace line
`eval-group-survived`, and the answer goes out anyway. On a limit the
group is signalled and not waited for. A descendant that left the group
itself, by `setsid`, is out of reach either way. A store missing a writer
projects what can be read, and the answer carries the `incomplete` clause
naming it.

The refusals: `(error bad-request (reason lang-and-cut))` for `--cut` or
`--latest`, `(reason lang-and-under)` for `--under`, `(reason no-runner)`
with `(lang <language>)` for a language the table does not know or one with no
runner (`markdown`, `typescriptreact` and `javascriptreact` have none);
`(error projection-failed <the export's
answer>)` when the store cannot be projected, and nothing runs -- a store whose `meta.sexp` is
missing, or is not a store's, answers the export verb's own `(error meta
(path ...))` inside it -- with `--working` the view meets it first and
answers `(error working-unavailable ...)` instead; an unreadable
`meta.sexp` answers as any unreadable entry does; `(error spawn-refused
(reason interpreter-missing))` when the interpreter is not an executable
on `PATH`, found before anything ran; `(error spawn-refused (reason
platform-unmeasured))` when the launcher exits 75 before it is ready, the
platform table's refusal (see Installing). Four more `spawn-refused` reasons
come before anything is made, when the launcher's `CHEZSCHEMELIBDIRS` or
`CHEZSCHEMELIBEXTS` cannot carry the calling process's library path as it
is: `library-directories-empty` and `library-extensions-empty` (an empty
value reads as an empty list, so the launcher would load nothing);
`library-directory-unrepresentable` with `(directory <d>)` and
`library-extension-unrepresentable` with `(extension <e>)` for a name
whose text Chez does not read back as itself -- one holding `:` (a working
directory whose name holds `:` is one, when the libraries are found by the
default `.`) -- or that holds a NUL character. If the interpreter
disappears between that check and its start, the answer is `(exit 127)` --
the one answer a runner could also produce itself.

A runner is an `argv`, a `source-name` and, optionally, an `env`: a list of
`(<name> <value>)` pairs added to the interpreter's environment after it is
cleared to `PATH`, `HOME` and `LANG` (those three cannot be named). In
`argv`, `{file}`, `{dir}` and `{libdirs}` -- the launcher's own library
path, as written for it -- are replaced only as whole arguments; in an
`env` value the same three are replaced wherever they occur, since a value
is a path list. No string of a runner may hold a NUL character, and the
interpreter's name may not be empty. `source-name` is one path component: not
empty, not `.` or `..`, and without `/`. An `env` name may not be empty or hold
`=`. An interpreter name holding `/` is taken as a path; any other is searched
for on `PATH`.

#### `--lang typescript`, `go`, `rust`, `c` and `java`

Each runs with what a standard install of its language provides, and no
project around the source:

- `typescript`: `node {file}`, the source written as `__eval.mts`. Node
  runs a TypeScript file by stripping its types from 22.18 and 23.6 on; an
  older `node` exits non-zero with its own message in `stderr`.
- `go`: `go run {file}`, as `eval.go`; the source is a `package main`
  with a `main`. Not `__eval.go`: the go tool leaves out a file whose name
  begins with `_` or `.`, even one named on its command line.
- `rust`: `rustc` builds `__eval.rs` into `__eval.rs.bin` beside it in
  `source/`, and the program runs in its place:
  `(argv ("sh" "-c" "rustc -o \"$1.bin\" \"$1\" && exec \"$1.bin\"" "rust" "{file}"))`.
  A source that does not compile answers the compiler's non-zero exit and
  its `stderr`; one that does answers the program's own. The interpreter
  is `sh`, so a missing `rustc` is the shell's `(exit 127)`, not
  `interpreter-missing`.
- `c`: the same with `cc`, as `__eval.c`.
- `java`: `java {file}`, Java's single-file source launch, as
  `__eval.java`; the file's first class holds `main`.

The binary is removed with `eval-<token>/`. What a compiler writes
elsewhere, Go's build cache under `HOME` among it, is the operator's.

The operator replaces any of the five with that language's variable:
`THEOURGIA_RUNNER_TYPESCRIPT`, `THEOURGIA_RUNNER_GO`,
`THEOURGIA_RUNNER_RUST`, `THEOURGIA_RUNNER_C` or `THEOURGIA_RUNNER_JAVA`,
read as `THEOURGIA_RUNNER_CHEZ` is, from the environment of the process
that runs `eval` and never from the store; an empty value is unset. Unlike
chez's, the value is a WHOLE runner: one datum holding `argv` and
`source-name`, and `env` if it needs one, which replaces the table's runner
entire. Nothing of the default survives it: a value naming `argv` alone is
refused with `(detail (field source-name))`, not completed from the table.
A value that is not exactly one datum, or that a runner's checks refuse,
answers `(error bad-request (reason runner-config-invalid) (variable
"THEOURGIA_RUNNER_GO") (detail ...))`, naming its own language's variable,
before the evaluation takes an admission slot, and nothing runs. TypeScript
through `tsx`:
`THEOURGIA_RUNNER_TYPESCRIPT='((argv ("tsx" "{file}")) (source-name "__eval.ts"))'`.
`javascript`, `python` and `shell` have no variable: their runner is the
table's.

#### `--lang chez`: Scheme outside the sandbox

`chez` runs Scheme source with the interpreter or compiler the operator
configures, over the projection, with the libraries the store holds on its
path: a library imported with `import-code` (`lib/a.sc` holding
`(library (lib a) ...)`) is reached by `(import (lib a))`. It claims no file
extension; files stay `scheme`'s, and `--lang scheme` stays the sandbox.
Its default runner is
`(runner ((argv ("scheme" "--script" "{file}")) (source-name "__eval.ss")
(env (("CHEZSCHEMELIBDIRS" "{dir}:{libdirs}")
("CHEZSCHEMELIBEXTS" ".sc:.ss:.sls:.scm")))))`,
so the projection is searched first and then the calling process's own
library directories, and `.sc` comes first among the extensions (single
colons: in Chez `a::b` pairs a source extension with an object one). It is
behind the same gate as every other runner, with the same answer, limits,
`--working`, refusals and cleanup, and it reaches whatever the operator's
Chez reaches on the machine.

The operator configures it with `THEOURGIA_RUNNER_CHEZ`, read from the
environment of the process that runs `eval` and never from the store:
one datum naming any of `argv`, `source-name` and `env`. The fields it
names replace the table's, field by field, and a named field replaces the
table's whole: `(env ())` leaves the interpreter `PATH`, `HOME` and `LANG`
alone. An empty value is unset. A value that is not exactly one datum, or
that a runner's checks refuse, answers `(error bad-request (reason
runner-config-invalid) (variable "THEOURGIA_RUNNER_CHEZ") (detail ...))`,
naming the field (`(detail (field argv))`) or `(detail not-one-datum)`, and
nothing runs: a default never runs in place of what the operator named. It
is answered before the evaluation takes an admission slot, so a full pool
does not hide it behind `eval-busy`. An interpreter:
`THEOURGIA_RUNNER_CHEZ='((argv ("petite" "--script" "{file}")))'`.

A compiler pipeline is an `argv` too. Since `{file}` is replaced only as a
whole argument, it goes to the shell as `$1`:

    THEOURGIA_RUNNER_CHEZ='((argv ("sh" "-c" "goeteia build \"$1\" && ./a.out" "compile" "{file}")))'

theourgia adds no build step and no cache, and removes only `eval-<token>/`:
what a pipeline writes elsewhere is the operator's. Pointing `chez` at
another implementation means replacing `argv`, `env` and `source-name`. A
store cannot choose the runner or what the launcher loads; but a projected
library the source imports runs with the runner's reach, which is what this
runner is for.

When the runner's `CHEZSCHEMELIBDIRS` names `{dir}` and the projection's
directory, as resolved at the claim, cannot be carried in that variable (a
run root whose path holds `:`), the answer is `(error spawn-refused (reason
projection-directory-unrepresentable) (directory <d>))`, before anything is
exported, and the claimed `eval-<token>/` is removed.

## Serving a store

### `serve`

    (serve (<store>) ("--socket" <path>) ("--detach" "--log" <path>) ("--attempt" <token>) ("--session-size" <entries>) ("--idle-exit" <seconds>) ("--idle-grace-ms" <milliseconds>) ("--memory-limit" <bytes>))

Holds the store open and answers requests over a unix socket until it is
told to stop. The store may be given as a positional or as `--store`.
The program is `theourgiad.sc`; it takes this verb and no other, and
answers any other with `(error bad-request (reason not-a-daemon-verb)
(usage ...))`, this usage inside the error, exit 1. It reads `--store`,
`--socket`, `--detach`, `--log`, `--attempt`, `--session-size`, `--idle-exit`, `--idle-grace-ms` and `--memory-limit`,
and refuses any other option,
`--wire` and the other verbs' shared options included, with `(error
bad-request (reason unknown-option) (option "<the option>") (usage ...))`,
exit 1, before anything is opened or bound. A shared option given without
its value, or given twice, is refused first by the argument parser, as
for every verb: `(error bad-request missing-option-value "<the option>")`
or `(error bad-request duplicate-option "<the option>")`, followed by the
usage on its own line, exit 1. A store whose name starts
with `--` is given as `--store <store>` or after `--`; the clients that
start a daemon (the MCP shell) pass a store that starts with `-` as
`--store <store>`, and any other store as the positional.

`--attempt <token>` is not for a person: it is the token a client passes
for this one start, and the daemon echoes it as the last clause of every
startup report it writes, so the client can tell its own start's report
from another's in the shared log. A start made by hand has none, and its
reports end with `(attempt #f)`.

**The store process's memory.** The daemon's store process runs the loads of every
request it serves (a write's session, `check`, `log`, a read the publication cannot
answer), and it hands them one memory, made when it starts: what a load computed from a
segment's bytes -- its scan, its digest, its edges -- is kept, so a later load decodes
only the bytes no earlier load remembered (a segment that grew, from where it was; a new
one, whole). An entry is used only for bytes equal to the ones it holds or beginning with
them; any other bytes replace it. The start-up load finds the memory empty. A writer
process of the daemon (`write --expect`, `--based-on`, `--working-cut`,
`--working-parent`, `restore`, `drafts` with its table, `read --working`) is not handed
the memory itself: every publication carries a COPY of it, made by the store process when
it publishes (a new table, a new record per entry, the bytes and transcripts shared), and
the writer process's loads READ that copy, the one that came with the state it was given:
what the copy holds is replayed, a segment grown since is extended from it, anything
else is decoded, and nothing is ever stored into the copy. Such a load writes `(trace
load-on-copy (<revision> <token>) (<revision> <token>))`, naming the publication its state
came from and then the one its copy was made for, which are the same. A command line, and a
tool's fold, load with a memory of their own. `--memory-limit <bytes>`
bounds the store process's memory, in remembered segment bytes (default 268435456, 256 MiB; a daemon an MCP
shell or a client starts uses the default). The bound is first come, first kept, with
no eviction: a segment is kept when it fits beside what is kept; one that does not fit
is not kept and is decoded at every load, twice (validation and delivery), as without a
memory; and a kept segment that outgrows the bound is dropped (its entry gives its bytes
back) and decoded twice per load from then on. THE HEAP A MEMORY HOLDS is its remembered
bytes and the transcripts' frames beside them, measured on a store of 90 segments and
58.5 MB after one full load: the memory alone holds 2.05 times its remembered bytes (120.0
MB); while the store process also holds the reduction replayed from those frames, the two
share most of it, and the memory adds 1.17 times (68.3 MB). A daemon whose reduction was
seeded from a snapshot shares nothing with the memory: 2.05 times again. So the 256 MiB
default can hold about 525 MiB of heap. A PUBLICATION'S COPY adds a table and one small
record per entry, sharing the bytes and transcripts; but it keeps the transcripts of
entries the store process has since replaced (a segment that grew, bytes replaced) for as
long as something holds it: the current publication, and every sealed state a request
in flight was handed. So the bound on that extra heap is the publications still
referenced, at most the current one and the ones requests in flight took, each no larger
than the memory it was copied from. A WRITER PROCESS'S LOAD keeps, beside the copy it
reads, an overlay of what it decoded itself (a segment the copy lacks, grown or replaced
since), bounded on its own at 256 MiB of segment bytes per load, whatever
`--memory-limit` says: a segment that does not fit beside what the overlay keeps is
decoded and not kept, as a load without a memory decodes it; the overlay is gone when the
load ends. So a writer-process load adds at most 256 MiB of bytes (about 525 MiB of heap)
beside the store process's `--memory-limit`, and loads in flight at once each add their
own. A value that is not a count is refused like
`--session-size`'s. With `THEOURGIA_TRACE=1` each
load writes one line, `(trace load-memory (replayed-or-extended <n> scanned <n>) #f)`,
counting the segment asks its memory answered each way. WHAT A LOAD DELIVERS IS SHARED:
a record's actor, dependencies and encoded payload, and the strings inside them, are the
memory's own objects, handed again by every later load of the store process for as long as
it runs, and by every writer-process load reading a copy of it. A consumer of a delivery (a reducer, a collector, anything reading a published
state) must not change them; under `THEOURGIA_DEGENERACY` a consumer that does is named
(`degeneracy: a consumer changed a value it was delivered`).

**The query session.** `query` and `context` are answered by the daemon's store
process from the publication, made current first when the disk has moved past
it (as a read at a cut is): a request replays nothing while the store has not
changed, and a query after a write made outside the daemon sees that write. The
daemon keeps ONE query session across their requests. A request over the
same publication reuses it: what earlier requests derived is not derived
again. When the publication has moved forward, the session is advanced to it
(the tables that can be carried are kept and maintained, the rest dropped);
when it cannot be advanced, or after a `supply` or `clear-derived` through the
daemon (they change `score`'s answers without moving the log), a fresh session
replaces it. Every answer is the one a fresh session would give, with one
exception: a query whose budget a fresh session would exhaust may be answered,
since the budget counts the new work of a query and the kept session has done
some of it already. `--session-size <entries>` bounds the kept session: past
that many entries (table tuples, memo, builds and marks) it is dropped and the
next request starts afresh; 0 keeps none, a fresh session per request; the
default is 1000000. A value that is not a count is refused with `(error
bad-request (reason not-a-count) (option "--session-size") (value "<v>")
(usage ...))`, exit 1. `--idle-exit <seconds>` and `--idle-grace-ms <milliseconds>` are
counts as well, refused the same way with their own option named, before the lock is taken;
`--idle-exit 0` and an absent `--idle-exit` mean never. A grace above 5000 is refused
`(error bad-request (reason too-large) (option "--idle-grace-ms") (value "<v>") (max 5000))`,
exit 1, before the lock: a request that arrives while the daemon is leaving waits for the rest
of the grace, and nothing reaches its client meanwhile, so the grace, the rebind and the start-up must fit both
a client's 30 s silence window and the 15 s a connection may wait before it reads. What the
two options do is under **Leaving when idle**, below. The session is also dropped when the language catalogue
changes in the daemon's process (an entry replaced, no store written), since
`def`, `in-library`, `imports`, `file-imports` and `uses-name` read it.

With `THEOURGIA_TRACE=1` the daemon writes each session decision as `(trace
session <word> ...)` (`reuse`, `fresh <why>`, `advance ...`, `dropped
derived-changed`, `dropped catalogue`, `dropped bound <size>`, `dropped
moved`), and after each `query` or `context` answer `(trace session served
(<verb> <expanded> <new> <size> (defs-index-builds <n>) (fact-builds (<relation>
<n>) ...) [(preferred-candidates ((<step> <produced> <tried>) ...))] (session
reused | advanced | fresh <why> [(dropped <why> ...)])))`: what that call paid
for -- the definitions index built during it, the fact relations built, and for
`context` the candidates each preferred step produced and how many were tried
against the budget -- and whether it had the kept session.

A `--socket` given by hand is not given a directory. An empty one answers
`(error bad-socket-path (reason empty))`. One whose directory does not
exist answers `(error socket-dir-missing (dir <dir>))`; one whose
directory is there but cannot be searched answers `(error
socket-dir-unreadable (dir <dir>) (reason <r>) (errno <e>))`. All exit 2,
before `--detach` and before anything is created. Only the default
socket's directory is made by the daemon. A socket path, given or derived,
with no room after it for the daemon's private name (`.d/` and ten digits,
see "The socket is a link") answers `(error socket-path-too-long (path <p>)
(length <n>) (max <m>))`, `<m>` the longest public path a start accepts, exit
2, before anything is created; the MCP shell refuses such a path before it
spawns. A client CONNECTING checks only the public path against `sun_path`,
so a daemon already listening there is reached whatever its private name.
Where the public path itself does not fit, a plain command asks whether
anything is at it. Nothing: no daemon is listening, and the command is
answered in process, as under a short path. Anything, or a path that cannot be
asked about: the same `socket-path-too-long`, exit 75, since a daemon started
under a shorter spelling of that directory may be listening there. A stream
verb needs a daemon and is refused either way.

**A store replaced under it.** Stop the daemon before switching the git
branch of a repository that holds its store, or restoring the store's files
in any other way: the daemon holds the store, and a swap under it makes the
working tree's store and the branch's fork. The guard for when it was not is
one rule. The daemon remembers each writer's current segment as it last
published it, by path. A write asks first, under the store's lock, about the
writer it appends for: when that segment, at that path, is no longer the same
file and is shorter than it was, the write is refused before anything is
appended,

    (error refused store-replaced (segment "<path>") (remedy restart-the-daemon))

and every write for that writer after it is refused the same way -- even after
a read has made the daemon read the store again, and even if the segment grows
past its old size -- until the daemon is started again on the store as it now
is. A publication whose current segment for a writer is another path, and
an earlier segment replaced, are not seen by this rule; neither is a writer
that takes no appends. Appends by another process only make the segment
longer, and a rotation leaves it as it was, so neither is taken for a swap.
Nor is the daemon's own write that cuts a torn tail back before it appends:
what the daemon itself left is what it knows. Any other process that puts a
shorter segment at that path -- a repair that replaces it whole, say --
changes the store under the daemon as a checkout does, and is refused the
same way, with no exemption: run such tools with the daemon stopped.

NEVER: **The guard detects; it does not prevent.** It sees a swap that has
already happened when a write asks, and nothing more. The store's lock binds
theourgia's own processes and does nothing to an outside rename, so a file
swapped in after a write has asked -- while that write reopens the segment
by its path to append a record, to flush it, or to rotate it -- can receive
the write's bytes, and the write can still be published. Stopping the daemon
before anything replaces a segment file is the contract that keeps a store
whole; the guard is a best-effort report for when it was not kept.

**Where the socket is.** With no `--socket`, it goes at
`<run-root>/<key>/socket`, where the run root is `THEOURGIA_RUN` or
`$HOME/.theourgia/run` and the key is the first 16 hex digits of the
sha256 of the store's resolved path. One function computes it, in
`(theourgia client)`, and both the daemon and every client import that
one -- written twice they would be two rules, and the day they differed a
client would start a second daemon for a store that already had one.

The key is the store's RESOLVED path, so every spelling of one store
reaches one socket, and it is the same key before the store exists as
after: the longest existing prefix is resolved and the components below
it are appended. NOTE: That last part is not a detail. `init` creates the
store, so a caller computing the socket path first and a caller computing
it afterwards are the ordinary case; when those two disagreed, the second
found no socket where it looked and ran the store locally instead --
giving a correct answer, from the right store, with no sign that it had
bypassed a daemon sitting right there.

NOTE: The reason it is the run root rather than beside the store:
`sun_path` holds 104 bytes on macOS and FreeBSD (108 on Linux), and a
store may sit anywhere and be arbitrarily deep, so a store-adjacent
socket under a long path simply fails to bind and the daemon reports
`listener-down`.
The address a client connects with is built from the platform's row --
a one-byte `sun_len` and `sun_family` on macOS and FreeBSD, a two-byte
`sun_family` and no length byte on Linux -- and the length it passes is
the whole struct on every platform.

**Detaching.** `--detach` is for a launcher, not for a person: the
process leaves the caller's session and replaces its standard streams,
and it does NOT fork. Typed at a prompt it stops there and prints
nothing, because the output it would have shown has already gone to the
log. It requires `--log <path>`, and refuses without one, answering `(error detach-needs-a-log (usage ...))`, exit 71 -- a detached
daemon with nowhere to write is one whose every startup refusal is lost,
and the client that started it could then only report that it did not
come up. The log is opened for APPEND, so several starts against one
store share it and a failed start's reason is still there afterwards.
In order: leave the session, replace the streams, then take the lock and
open the socket. A `serve` without `--detach` does none of it. If
leaving the session or opening the log fails, it writes `(error
detach-failed (step setsid|log) (path <log>) (errno <e>))` on stderr and
exits 71. The client that starts a daemon (the MCP shell) passes `--detach --log
<run-root>/<key>/serve.log`.

**A store that is not there.** A start for a path holding no store (no
`meta.sexp`) creates nothing: no `<run-root>/<key>` directory, no log and no
lock. The client that starts a daemon (the MCP shell) asks, after its socket
checks (a daemon already answering on the socket is used whatever the path
holds) and before it makes the run directory, and answers `(error
serve-start-failed (kind store-not-found) (store <path>))`; that wrapping,
`serve-start-failed` with the report's kind, is that start's, and a plain
command, which starts no daemon, never answers it (it answers `no-store` in
process). `serve` itself asks before `--detach` and before the lock,
answers `(error store-not-found (store <path>) (attempt <T>))` and exits 75;
under `--detach` that answer goes to stderr, as `detach-failed` does, since
a daemon a client started writes to the client's own stdout, which carries
the client's answer; without `--detach`, to stdout. When a store goes away
between the client's check and the daemon's, the daemon leaves with no report
in the log, and the client, asking once more, answers `(kind
store-not-found)` while the store is absent and `(kind exited)` otherwise.
A `meta.sexp` that cannot be asked about (a directory on the way that
cannot be searched) is not absence: the start goes on, and the store
process reports the unreadable entry as it always has. `--detach` without
`--log` is a usage error and is answered before the store is asked.
Nothing a start made is removed when it fails: the run directory, the log
once `--detach` ran, and the lock file once the lock was taken stay where
they are. The one exception is the start's own namespace directory and
marker, removed again when its `<socket>.d` link cannot be published (see
"The socket is a link"). The lock file is never removed (the lock on it,
not the file, is what says a daemon holds the store; it ends with the
process), and only a daemon's own socket and its own link are unlinked when
it leaves.

**Leaving when idle.** A daemon started with `--idle-exit <seconds>` (the
MCP shell starts its daemons so) leaves by itself after that long with no
connection open and no request running; an open subscription is an open
connection. The window restarts at every connection accepted, every request
completed and every connection closed. When it runs out, the daemon unlinks
its public link first: from then on a connect answers ENOENT, which a
client reads as no daemon, nothing sent. It keeps taking, for the grace
(`--idle-grace-ms`, default 200), the connections the kernel completed
before the unlink, then stops listening, and waits until each of those has
been handed over or has gone. If none arrived, it exits 0 with `(idle-exit
(after <seconds>) (refused-accepts <n>) (callback-raised <n>))`, the last
two the runtime's own accept failures during the leave. If one did, the exit
is CANCELLED: the daemon binds and publishes again, logs `(idle-resumed
(socket <path>))`, and serves the late connections as any other; until the
attempt is decided, a late connection is registered but reads nothing, so
its request is answered only after the resume (or refused `draining`, below)
-- the wait is the rest of the grace and the rebind. An unlink that fails
cancels the attempt at once, `(idle-cancelled (reason unlink-failed
<errno>))`, the link left and the daemon serving; `<errno>` is the errno's
name (`EACCES`), the number only for one the platform's row does not name,
here and in `resume-failed`'s `(link <errno>)`. A resume that cannot
happen -- the socket path taken by something else meanwhile, which is left
as it is, or the bind or the publish failing, or the runtime having retired
the listener -- drains the daemon: the late requests are answered `(error
draining)`, it exits 75 with `(idle-exit (reason resume-failed <cause>))`,
`<cause>` one of `path-occupied`, `(bind <errno>)`, `(link <errno>)`,
`listener-exhausted`; the field after `bind` or `link` is the errno when the
failure carries one and otherwise the runtime's own message text (a failed
bind is raised by the runtime with libuv's text, `(bind "permission
denied")`), both by design. A signal during a leave drains as it would anyway; the
late connections are then answered `draining`. Two losses remain and are
named: a connection the kernel completed before the unlink and that the
runtime has not delivered by the end of the grace is reset when the
listener stops, and an accepted connection whose handler dies before it is
handed over is closed; a client whose request was written there sees a
transport error, and nothing is resent. A daemon started with the idle
options reports them in its `serving` line, `(serving (store ..) (socket ..)
(idle-exit <seconds>) (idle-grace-ms <milliseconds>))`; one started without
them reports the line it always has.

**Every drain waits for the listener.** A drain stops the listener and waits
until each connection it had accepted has been handed over, so a connection
accepted just before the drain is answered `draining` (or served, when its
request was already running) rather than closed with nothing; the drain's
budget still bounds the wait, and a second signal still leaves at once. A
connection reads nothing until the daemon has admitted it: one admitted
while the daemon is draining reads one frame and is answered that frame's
refusal (a malformed frame, bad arguments or another store's request each
its own) or `draining`.

**Starting when one is already there.** The lock attempt never waits: a
second daemon answers `(error serve-busy (path <socket>))` and exits 75.
If the socket path is occupied by something that is not a socket, or by a
symbolic link that is not a daemon's publication, it answers `(error
serve-path-occupied (path <socket>))` and exits 75. Both are startup
reports: a `(written ...)` clause follows when this start created the lock
file, and `(attempt ...)` comes last. Any other filesystem failure while
starting is reported the same way, also with exit 75. A socket whose base
name is spelled as another endpoint's lock -- its lifetime lock
`.<name>.lock` or its reservation lock `<name>.d.reserve`, under the case
rule of the socket's directory (an unknown rule -- a directory not there
yet, a system that does not say -- counts as folding) -- is refused before
anything is made or locked, whether or not `<name>` serves, since that
endpoint would open its lock through the socket: `(error
serve-name-derived (name <base>) (of <name>) (shape lifetime-lock |
reservation-lock))`, exit 1, since no retry clears it. A LEFTOVER socket file
or publication link whose daemon is gone is cleared and taken over -- the
lock, not the file, is what decides which of those two it is. When it is up
it reports `(serving (store <path>) (socket <path>))`. A failure AFTER the
store is ready -- the bind of the private socket, or the publish of the
link when something has appeared at the socket path since the start
cleared it -- is not a startup report: it is `(exiting (reason
listener-down))`, exit 75, the entry found at the socket path left as it
is. With `THEOURGIA_TRACE=1` a refused publish is traced first, as
`(trace publish-refused (path <socket>) (reason <r>))`, `<r>` being
`exists` or the errno of the failed `symlink`.

**The socket is a link.** A daemon binds a PRIVATE socket file,
`<socket>.d/<pid>`, and publishes the socket path as a symbolic link to it
(`s.d/<pid>`, relative to the link's own directory, so a relative `--socket`
or `THEOURGIA_RUN` works from anywhere). A client connects through the link
as it always has. `<socket>.d` is itself a link to the daemon's own
directory, `<socket>.d.<pid>` (`-1`, `-2`, ... appended when that name is
taken), made by exclusive creation, which holds `.endpoint`: the endpoint's
identity (the directory of the socket path as the start's one look
resolved it, joined with its last name, compared under that filesystem's
case rule), the daemon's pid and the
directory's name. The marker is the reservation, and it outlives the daemon:
a controlled exit unlinks only the private socket, while it is still the
socket this daemon bound (by device and inode), and the public link (a
failure of either is logged `(cleanup-failed <path> <errno>)`, the errno by its name, and the exit
goes ahead; the listener's close on a drain also unlinks the private name,
as closing a bound pipe does, whatever is at that name in the daemon's own
directory by then), so `<socket>.d` and `<socket>.d.<pid>/.endpoint` stay until the
endpoint's next start. That start, under the lock, judges each entry by
lstat and reclaims what an earlier daemon of the SAME endpoint left: a
publication link at the socket path whatever it points at, a `<socket>.d`
link to a directory whose marker names this endpoint (or to a directory that
is gone), and every marked directory of this endpoint beside it -- its
sockets removed, any other file kept, the directory removed when only the
marker is left. Ownership is the marker, never the name: an unmarked or
foreign-marked directory spelled like one of these is left exactly as it is
and does not block a start, while a `<socket>.d` that is a real directory,
a link elsewhere, or a link to such a directory refuses the start
`serve-path-occupied` naming it; the refusal deletes nothing of the
namespace or its target. (A stale publication link at the socket path is
this endpoint's own, behind the lock the start holds, and was reclaimed
first, as at every start, whatever the start then answers.) So does a
marked directory of this endpoint that the start cannot sweep (one it may
not write) when the sweep removed nothing: its `<socket>.d` link is put
back as it was. Any other marked directory beside it that cannot be swept,
or cannot be read, is left and does not block the start, and a sweep that
removed something before it failed is not undone. A `.endpoint` that is
not a regular file is not a marker.
`.endpoint` is created exclusively: a directory whose marker name was taken
before the start wrote it refuses `serve-path-occupied` naming the
directory, and is left with what is in it. A `<socket>.d.reserve` file
beside the lock file serialises a reservation with the check below; it is
not named like a lock file, so it is never another endpoint's (`.s.d.lock`
is the lock file of the socket `s.d`). A public socket spelled like a lock
is refused `serve-name-derived` (above). One spelled like a link or a
backing directory is not. The link `s.d` is published by a create that
fails on any entry, so whichever of `s` and a public `s.d` starts second is
refused by occupancy, and a public `s.d` beside the socket `.s` serves. A
backing directory is made exclusively under the next free name, so `s`
steps around a public `s.d.7`, and a public start at a backing directory
that exists is refused by occupancy.

**A reserved namespace.** A start whose socket's directory, resolved, is
spelled `<name>.d` or `<name>.d.<digits>` (with an optional `-<n>`) is
inside the namespace of the endpoint `<name>`: under that endpoint's
`<name>.d.reserve` it reads the directory's marker, and a marker there,
whether its daemon is running or not, refuses the start with `(error
serve-path-reserved (endpoint <identity>) (remedy
serve-that-endpoint-or-remove-its-directory))`, exit 75, before this start
takes any lock of its own. A directory with no marker admits it. A
socket's directory that is not there by then (the endpoint's own reclaim
unlinks its `<name>.d` for a moment) is made only when nothing is at it,
none of the directories it would make is `..` or spelled as a namespace, and
the first directory above it that is there is not a namespace's directory;
otherwise the start is refused `(error socket-dir-missing (dir <dir>))`,
exit 75, so a start never makes a real `<name>.d` that the endpoint's
publish would then meet, nor anything inside its directory. That directory
is resolved once: a parent that did not resolve at the start's one look is
judged by what lstat finds at it, so an alias of `<name>.d` that reaches the
endpoint's directory again after its republish is still refused. A start whose working directory was removed, with
a relative socket, is refused the same way: nothing can be made or bound
there. What a start makes is made under the directory it resolved, by the
names it judged, never by the socket's spelling: a parent that resolved at
the start's one look makes nothing, and every later step makes one level on
the spelling, so a prefix that vanished in between (an endpoint's link
spelled into the path and unlinked by its reclaim) fails the start and
makes nothing. The names are made as they will resolve (a `.` in the
socket's path makes nothing and is not recorded), and each with an
exclusive mkdir: a name another start made after the look (on a volume
that folds case, `Run` for `run`) refuses the start with `serve-busy`
naming that directory; nothing is removed, and the next start resolves
what is there.

**Windows the namespace accepts.** The namespace `<socket>.d*` is the
daemon's own. What it defends against is its peers (other daemons, under
the reservation and lifetime locks) and stale residue; a concurrent
foreign writer inside it is outside the model, bounded by the first window
below and by the next start's reclaim. Every removal compares the entry's
device and inode, as read when this start made or judged it, with what is
there now, and acts only when they match. Nine windows remain, each with
its effect and what bounds it; the daemon's source names the same nine:

- The comparison and the removal are two calls on a path: an entry swapped
  between them is removed. Only a writer inside the endpoint's own,
  lock-protected names can do that, and the same holds between any two
  steps of one start (a directory swapped in after its marker is written
  is published unmarked; a residue swapped in after it was judged is swept;
  a public link replaced before its identity is read is removed at exit;
  the directory a start resolved and then makes its socket's directory
  under is taken as it is at the mkdir, so only a foreign rename replaces it
  in between, one inside a namespace having been refused at the start's
  look; a directory made by hand inside an endpoint's directory admits a
  start under it).
- The listener's close on a drain unlinks the private name, as closing a
  bound pipe does, whatever is at that name by then.
- A `.endpoint` swapped between its exclusive create and its open receives
  the marker's text. Only a writer inside the directory just made.
- A stale publication link at the socket path is reclaimed first, at every
  start, whatever the start then answers: it is this endpoint's, behind the
  lock the start holds.
- The identity of the directory a start made is read by path just after
  the mkdir: a directory renamed into its place in that instant is taken as
  the start's own, and a rollback may remove it.
- A failure right after the marker's exclusive create leaves an empty
  marker, so a directory nobody links stays reserved: a start inside it is
  refused naming the marker, and removing the directory is the remedy.
- An identity read that fails right after the publish leaves the public
  link as a kill after the publish would; the next start reclaims it.
- A release of the reservation lock that fails after a completed
  reservation leaves it published and marked, and the start fails, as a
  daemon dead after its publish; the next start reclaims it.
- An identity read that fails right after the exclusive mkdir of the
  daemon's own directory leaves that directory empty, unmarked and unlinked:
  it is never entered or swept, and the next start takes a fresh suffix.

**`SIGTERM` drains; a second one stops.** The first signal lets work that
has already begun run to its end, within a budget of five seconds, while
refusing new requests with `(error draining)`. It reports `(draining
(in-flight <n>))`, then `(exiting (reason drained))` and exits 0. A drain
still running at five seconds reports `(exiting (reason drain-timeout)
(in-flight <n>))` and exits 75. A second signal stops immediately with
`(exiting (reason second-signal))`, exit 75 -- a drain that is taking too
long is exactly when somebody needs to be able to end it.

**A store whose directory disappears is drained the same way.** About once a
second the daemon checks its store's resolved name -- the directory its socket
is keyed by, with symlinks followed, so a symlink spelling and its target share
one daemon. When that directory is absent on two checks in a row, the daemon
reports `(store-gone (store <path>))`, drains as for `SIGTERM`, and exits
`(exiting (reason store-gone))` with status 0, one to two seconds after (forty
polls plus the check: an approximate interval, not a deadline). Removing a
symlink spelling while the directory stays is not a disappearance. Nor is a
check that fails -- a permission or I/O error -- which never ends the daemon,
nor an atomic swap of the directory, which never leaves the name absent. A store
replaced under a running daemon, by another directory or by something that is
not a directory, is not detected. The check is one `stat` a second on the
daemon's own thread, so a filesystem that hangs holds the daemon while it does,
as any request on it would.

**`(error store-busy (path <path>))`** is an answer, not a crash: a
request waited for the store's lock past its five-second budget because
something else was holding it. That is an ordinary state of the world. A
lock file that is missing, or cannot be opened, is not busy: it is
answered at once by the table the calling process answers it with --
`absent` or `unreadable` on the lock's path, `incomplete` when something
was already written.

**While a daemon serves a store, write through it.** The daemon answers
reads from the state it last folded and published; it does not watch the
store. Before each answer from that state it checks whether the store
changed underneath it -- a record another process appended directly,
through `(theourgia log)` or `THEOURGIA_LOCAL=1`, or a segment a pull
brought in -- and if so asks for the store to be folded again. The answer
that noticed the change is still given from the earlier state, so a read
of the new record can answer `unknown-id` once; the reads after the fold
is published see it. A write is not answered from that state: the store
process decides it on the store as it stands under the lock. A fold that
fails keeps the earlier state. Writing one store from two machines is a
separate design.

**`THEOURGIA_TRACE=1`** makes the daemon, like any process started with it, write its filesystem and
dispatch events as `(trace <op> <path> <detail>)` lines on stderr.

## The MCP shell

`theourgia-mcp` speaks MCP `2025-11-25` over stdio in front of the same
dispatcher, one tool per catalogue verb it can carry out -- those routed to
the daemon, and the ones routed `child` (`eval`, `scope` and `collect`), run
as its own child. See
[`mcp/README.md`](mcp/README.md) -- what a tool returns, why a core
refusal comes back as a successful result, and how the shell branches on
the transport's tag rather than on the answer's text. A tool's result text is
exactly what the command line prints with `--wire`, its final newline
included (the query fixture compares the two byte for byte).

To make an agent keep its memory in a store -- moving a markdown memory in,
and the session hook, `CLAUDE.md` text and MCP registration that point Claude
Code at the store -- see
[`docs/claude-code-memory.md`](docs/claude-code-memory.md).

## Environment variables

| variable | read by | what it does |
|---|---|---|
| `CHEZSCHEMELIBDIRS`, `CHEZSCHEMELIBEXTS` | Chez itself | where the libraries are found. No source file here reads them; `eval --lang` WRITES them for its launcher, from the running process's own library directories and extensions (see `--lang`). |
| `THEOURGIA_STORE` | `theourgia.sc`, `core.sc`, `theourgiad.sc` | the store to use when `--store` (and, for `serve`, the positional) is absent. Falls back to `.`. The MCP shell sets it to its own store for the `eval` child it runs |
| `THEOURGIA_ACTOR` | `theourgia.sc`, `core.sc`, `mcp/server.sc` | who the requests are from when `--actor` is absent. Empty is unset. Falls back to `USER`, then `cli`. The MCP shell sets it to its own actor for the child it runs |
| `THEOURGIA_SOCKET` | `core.sc` | for `scope` and `collect`, the main store's daemon socket when `--socket` is absent. Empty is unset. The MCP shell sets it to its own socket for the child it runs, so the child reaches the daemon the shell does |
| `THEOURGIA_WRITER` | `core.sc`, `theourgia.sc`, `mcp/server.sc` | whose drafts a request reads and writes, `eval --working`'s view included. Unset or empty, the command line sends no writer, and a draft verb without `--writer` is refused `writer-required`; the MCP shell takes `--writer`, else derives a writer for the session (`mcp/README.md`, "Whose drafts"). The shell checks it at start and answers its usage line, exit 2, for a name a writer cannot have |
| `THEOURGIA_HOME` | `ffi.sc` | where the machine registry (`instances.sexp`) and its lock live. Empty is unset. Falls back to `$HOME/.theourgia`; with no `HOME` there is no machine home, and `theourgia`, the core, `serve` and the MCP shell each refuse to start with `(error no-home (needs "HOME" "THEOURGIA_HOME"))` (help and a verb's usage excepted). With neither `HOME` nor either variable, the datum answered is the machine home's (a fixed order). The refusals of use a program decides from its arguments alone come before this check: the thin client's no-verb and spelling refusals, the core's bare usage, serve's argument errors and not-a-daemon-verb; a `--help` the thin client hands to the core for a verb that has no usage (`bogus --help`) meets the core's check, status 1. A store registered while the home was `/tmp/.theourgia` answers `(mismatch machine)` under a new one; to keep it, set `THEOURGIA_HOME=/tmp/.theourgia` explicitly. When set, every process announces it on stderr at load as `(theourgia machine-home <value>)`, since it lets a process ignore a rollback the registry exists to catch |
| `THEOURGIA_RUN` | `client.sc` (for `theourgia.sc`, `theourgiad.sc`, the daemon and `mcp/server.sc`) | the run root holding daemon sockets, their logs and the MCP shell's `eval` call directories. Empty is unset. Falls back to `$HOME/.theourgia/run`; with no `HOME` there is no run root and the same four programs refuse to start with `(error no-home (needs "HOME" "THEOURGIA_RUN"))`, an explicit `--socket` included (serve refuses an empty or too long `--socket` from the argument first). A daemon under `/tmp/.theourgia/run` is no longer found by default; set `THEOURGIA_RUN=/tmp/.theourgia/run` to reach it. Neither home is ever taken under `/tmp` by default, unless `HOME` itself is there (`HOME=/tmp` makes both `/tmp/.theourgia...`; ledger F477): `/tmp` is writable by every account, and a socket directory another account made first is a socket it binds |
| `THEOURGIA_IDLE_EXIT` | `mcp/server.sc` | the idle window, in seconds, of a daemon the MCP shell starts (`--idle-exit`): 1800 when unset, 0 never; a value that is not a non-negative integer is the shell's refusal of the call that would start one |
| `THEOURGIA_LOCAL` | `theourgia.sc`, `core.sc` | `1` answers in process even when a daemon's socket is there. The thin client hands the request to `core.sc` for any non-empty value, but `core.sc` stays in process only for `1`; for any other value it still forwards to a daemon whose socket is there. Unset, the thin client still answers in process when no daemon is listening, through a `core.sc --frame` child it starts with `THEOURGIA_LOCAL=1` |
| `THEOURGIA_EVAL_SLOTS` | `eval-admission.sc` | how many evaluations one run root runs at once (the admission pool, `### eval`); a positive integer. Unset or empty, the number of online processors. Anything else answers `(error bad-request (reason eval-slots))` |
| `THEOURGIA_TEST_ANSWER_LIMIT` | `client.sc` | a test seam: a positive integer of bytes read once, at load, in place of the 32 MiB ceiling on an answer, so a row can exceed it without building an answer that large. Anything else is refused at load |
| `THEOURGIA_EVAL_SLOTS_DEFAULT` | `ffi.sc` | a test seam: a positive integer read in place of the online processors when `THEOURGIA_EVAL_SLOTS` is unset or empty, so a row can ask for a pool of a known size on any machine. Empty, it is unset; any other value that is not a positive integer answers `(error bad-request (reason eval-slots))` |
| `THEOURGIA_WIRE` | `core.sc` | `1` makes `eval` answer in wire form, as `--wire` does; read for `eval` only, and any other value, or none, leaves the mode to `--wire`. The MCP shell sets it for the `eval` child it runs |
| `THEOURGIA_MCP_PREPARATION_MS` | `mcp/server.sc` | a test seam: the preparation allowance, in milliseconds, in how long the MCP shell waits for an `eval` child (twice the timeout plus this; 70000 when unset). A value that is not a positive integer is refused at start with the usage line, exit 2 |
| `THEOURGIA_RUNNERS` | `core.sc` | `on` turns on `eval --lang`'s runners for another language; any other value, or none, leaves them off (`runners-disabled`). For an MCP caller the environment that counts is the MCP shell's -- the host's configuration for it -- since the shell's `eval` child inherits it; the daemon's is never consulted |
| `THEOURGIA_RUNNER_CHEZ` | `eval-runner.sc` | the operator's runner for `eval --lang chez`: one datum naming any of `argv`, `source-name` and `env`, each replacing the language table's field whole. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_RUNNER_C` | `eval-runner.sc` | the operator's runner for `eval --lang c`: one datum that is a whole runner, `argv` and `source-name` at least, replacing the language table's runner entire; nothing of the default survives it. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` naming this variable, and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_RUNNER_RUST` | `eval-runner.sc` | the operator's runner for `eval --lang rust`: one datum that is a whole runner, `argv` and `source-name` at least, replacing the language table's runner entire; nothing of the default survives it. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` naming this variable, and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_RUNNER_GO` | `eval-runner.sc` | the operator's runner for `eval --lang go`: one datum that is a whole runner, `argv` and `source-name` at least, replacing the language table's runner entire; nothing of the default survives it. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` naming this variable, and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_RUNNER_JAVA` | `eval-runner.sc` | the operator's runner for `eval --lang java`: one datum that is a whole runner, `argv` and `source-name` at least, replacing the language table's runner entire; nothing of the default survives it. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` naming this variable, and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_RUNNER_TYPESCRIPT` | `eval-runner.sc` | the operator's runner for `eval --lang typescript`: one datum that is a whole runner, `argv` and `source-name` at least, replacing the language table's runner entire; nothing of the default survives it. Empty is unset; a value that does not read or that the checks refuse answers `runner-config-invalid` naming this variable, and nothing runs. Read from the environment of the process that runs `eval`, never from the store |
| `THEOURGIA_SCHEME` | `theourgia.sc`, `core.sc`, `mcp/server.sc` | the Chez binary every program starts its Scheme children with: the thin client's `core.sc` and daemon, the MCP shell's daemon and `eval` child, and `eval`'s worker. A tree started under a particular Chez therefore starts its children under the same one. Falls back to `scheme` |
| `THEOURGIA_TRACE` | `ffi.sc` | `1` writes filesystem and dispatch events to stderr. NOTE: Read once when the library loads, so it is set per PROCESS and cannot be turned on by a call |
| `THEOURGIA_TIMING` | `timing-wrappers.sc` (the wrappers), `timing.sc`, `store.sc`, `code-project.sc` | `1` makes the write path print where a request's time goes, on stderr: each request phase once, `(timing request <phase> <microseconds>)` -- an import's capture of its intents and the frozen operation around it, the log's load and replay with the records delivered and applied, the verdict, premises, rules, the plan, applying the intents (the plan's phases included), the commit barrier, the end, the total -- and each window of 100 intents' phases summed, `(timing intents <n> ((<phase> <microseconds>) ...))`, the per-intent receipt among them; a rules rehearsal is neither counted nor printed, and every read's load and replay is a line too. Test-only, for measuring. READ AT EXPANSION TIME, as `THEOURGIA_INJECT` is: unset, every wrapped phase expands to the bare expression -- no call, no test -- and the seam, `(theourgia timing)`, is never loaded (from source, then, never compiled either). From source, expansion and run are one process, so it behaves as a run-time switch; a compiled build's wrappers are fixed when it is built -- the seam is called only in a build made with the variable set, though the build compiles `timing.sc` like any library |
| `THEOURGIA_DEGENERACY` | `degeneracy.sc`; its checks in `reduce.sc`, `log.sc`, `admission.sc`, `request.sc`, `landing-files.sc`, `store.sc` | which degeneracy checks run: each maintained structure checked against the computation it replaced, a difference raising where it appears. `1` runs every check; `only:<name>,<name>` those; `all-but:<name>,<name>` every check but those, the form a whole-suite gate uses so that a check added later is on in it; unset, empty or `0`, none. The thirteen names: `structure-per-record` (the reducer's structure recomputed after every applied record), `structure-restored` (the same, after a snapshot's rows are restored), `siblings-list` and `sibling-order` (the sibling questions an insert or move asks), `children-list` (a parent's children from the structure, what an export walks per file, against the outline's rows under it), `path-holders` (who holds a path, from the structure's table, against a walk over every block), `replay-scan` (a load's replay of a remembered segment against a scan of the same bytes, and every delivery watched), `kept-prefix` (after a committed append that keeps a prefix, the writer's log validated in full), `verdict-discoveries` (each writer discovery a write's verdict takes from the session's load, against a fresh discovery, every field), `admission-judgements` (the indexed judgement against the whole-bucket one), `changed-files-reference` (changed-files against its materialised reference), `slot-classified-once` (no slot classified twice in a judgement run), `index-fork` (in a write session's verdict, no record the evidence index files quarantined is within the session's delivered cut). An unknown or empty name and any other value refuse at expansion, naming it. `structure-per-record` and `kept-prefix` cost records times blocks and a pass over the log per write, so a whole-suite gate leaves them out; `test/structure-graph.sc` (SG-1) and `test/append-prefix.sc` (AP-D) switch them on for their own children. Test-only. READ AT EXPANSION TIME, as `THEOURGIA_INJECT` is: unset, the reference computations and the checks are not compiled at all. From source, expansion and run are one process, so it behaves as a run-time switch; a compiled build's checks are fixed when it is built |
| `THEOURGIA_DEGENERACY_WITNESS` | `degeneracy.sc`; set by `test/run-fixtures.sh` | a directory: when it is set, a degeneracy violation also writes its failure line into a file of the process's own there, named by its process id, so a violation in a child process whose error port nobody reads is still seen. The runner names a fresh one per fixture and counts its lines as the fixture's hard lines; a fixture that provokes a violation on purpose points its child at a directory of its own. A write that fails prints one more failure line and leaves the violation as it was. Test-only. Read at the violation |

**Test-only. Eleven of them -- `THEOURGIA_FAULT`, `THEOURGIA_NOFLOCK`,
`THEOURGIA_BARRIER`, `THEOURGIA_HOLD`, `THEOURGIA_HOLD_MS`,
`THEOURGIA_PLATFORM_KEY`, `THEOURGIA_SEND_BUFFER`, `THEOURGIA_READ_CHUNK`,
`THEOURGIA_PROBE`, `THEOURGIA_SILENCE_MS` and `THEOURGIA_KEEPALIVE_MS` -- are read only
by a build made with `THEOURGIA_INJECT=on`; an ordinary build does not read
them at all.**

| variable | what it does |
|---|---|
| `THEOURGIA_INJECT` | `on` at EXPANSION time builds the fault-injection branches and says `theourgia: EXPANDING WITH FAULT INJECTION ON` on stderr. With it unset or `off` there is no fault code in the object at all -- not a disabled branch, none. Any other value is refused at expansion |
| `THEOURGIA_FAULT` | `<fault>@<stage>` picks which fault, at run time, in a build that has them. The faults are the list `known-faults` in `ffi.sc`, and the stages the list `known-stages` beside it; a name in neither is refused when the library loads, so those lists, not this table, are the enumeration. The daemon's record of its own torn-tail repair takes its snapshot in stage `repair`, so `stat-fail@repair:file=<sub>` reaches that snapshot alone; in a write whose first stat of a segment is such a repair, a `stat-fail@commit` aimed at the segment therefore fails the rotation probe (a raise) where it used to be taken by the repair record (a version that could not be read). `rotation-probe-fail@commit:file=<sub>` fails the rotation probe once, and only in a write that cut a torn tail; the barrier `after-repair-cut` parks a write between that cut and the record |
| `THEOURGIA_NOFLOCK` | `1` removes the product's lock while keeping the barrier, so rows asserting mutual exclusion can be shown to fail without it. NEVER: Exists only inside the `THEOURGIA_INJECT=on` branch |
| `THEOURGIA_BARRIER` | `<name>:<fifo>` parks a process at a named point until a controller writes to the fifo |
| `THEOURGIA_HOLD` | the fixtures' hold seam: `<stage>:<path>`, several joined by `;`. At a named stage the process creates `<path>.held`, without recording it, and waits, polling every 20 ms, until `<path>` exists; once `<path>` exists, later passes through that stage do not wait. A hold yields to the daemon's other actors while it waits, except the two `leave-block-` stages and `executor-block-before-verb`, which block the whole process so that nothing is delivered meanwhile. The stages are the list `known-hold-stages` in `ffi.sc`, each placed as follows. A start and its client: `client-scan` (the client, before it reads the log of a start that exited), `report-write` (before a startup report's one write), `bind` (the listener, before its bind), `store-start` (the store process, before its first load), `frame-child-start` (the command line, after it found nobody listening and before it starts its `core.sc` child), `opener-after-probe` (the opener's ensure-daemon!, after its connect probe found nobody and before it starts a daemon). The socket's namespace (a start through `--socket` or the default socket): `serve-before-reserve-check` (after the starter's own check of the socket's directory, before the reservation check), `reserve-after-first-resolve` (the check, after its one resolution of the socket's parent), `walk-after-resolve` (the walk up an absent parent, after an ancestor's one resolution and before it is judged), `reserve-after-resolve` (the check, after the resolution repeated under the candidate's reservation lock), `serve-before-mkdir` (after the check, before the socket's directory is made), `reserve-before-identity` and `reserve-after-identity` (either side of the endpoint's identity), `namespace-after-mkdir` (after the backing directory is made, before its marker), `namespace-before-publish` (after the marker, before the namespace link is published), `reclaim-after-link`, `reclaim-after-sockets` and `reclaim-after-marker` (after each step of a reclaim of this endpoint's earlier namespace). The idle exit: `leave-before-unlink` and `leave-after-unlink` (the listener, either side of the public link's unlink), `leave-block-before-unlink` and `leave-block-after-unlink` (the same places, blocking), `adapter-before-report` (an accepted connection's adapter, before it reports to the listener), `resumed-adapter-before-report` (the same, for the listener bound again after a cancelled exit), `resume-before-bound` (that listener, after its rebind and publish, before it tells main), `listener-before-stop` (the listener, on a stop, before it closes). The store and its readers: `write-after-create`, `publish-after-link`, `after-discovery` (a load, right after discovery), `after-barrier` (a load, between the delivery barrier and delivery), `reload-before-publish` (the daemon's store process, between a refold and its publication), `executor-before-verb` and `executor-block-before-verb` (an executor, the store process or a writer's, after it was let begin a request and before the verb runs: held alive and making no progress, or with the whole process blocked), `commit-before-publish` (a commit, after its records and before its publication, inside the store's lock), `probe-before-ack` (the store process, after a change probe and before it acknowledges it), `stream-overflow` (a change stream, at its queue's overflow, before it latches lagging), `read-cut-before-replay` (a read at a cut, after the cut is judged and before the replay to it), `diff-cut-before-replay` (a diff, after its two cuts are judged and before they are replayed), `structural-move-before-write` (a structural draft's move, inside its lock, before its one write), `structural-list-before-read` (a listing of a writer's structural drafts, after the names are listed and before each is read). The shell: `shell-before-ensure` (the MCP shell, after a request's first connect found nobody, before its first start), `shell-after-ready` (the MCP shell, after a start answered ready, before the request's own connect), `mcp-child-wait` (the MCP shell, after starting an `eval` child and before its first poll). Evaluation: `eval-admission` (an evaluation, after making its pool's slot files and before it tries their locks). The tools: `freeze-after-dump` (tools/landing-freeze.sc, after the drafts are dumped and before the working view is read), `freeze-before-list` (the same, after the tree is written and before the draft list is read again), `freeze-before-move` (the same, before a structural draft is moved), `freeze-before-rebase` (the same, before a block draft judged moved or rebased is written again), `landing-before-tag` (tools/landing-commit.sc with `--start`, after the cut check and before the start tag is written), `import-before-batch` (tools/import-git.sc, after the batch's premises are computed and before the batch is sent). An unknown stage or a malformed entry is refused when the library loads |
| `THEOURGIA_HOLD_MS` | how long a hold waits before it goes on anyway and writes `(theourgia hold-expired <stage>)` on stderr: an exact non-negative integer of milliseconds, 30000 when unset; anything else is refused when the library loads |
| `THEOURGIA_PROBE` | `off` starts a daemon without its once-a-second probe for outside changes, so a change folds only when something asks for it (a read, a write, a refresh) and a fixture's frames do not race a timer fold; unset, the probe runs as always; any other value is refused when the library loads. Never set in use |
| `THEOURGIA_PLATFORM_KEY` | `<system>/<machine>[/<libc>]` replaces the platform key the table would select (`platform-numbers.sc`), read once when the table loads, so a fixture can run a FRESH child as if on another platform -- its layouts are built and read back as bytes, never handed to this kernel -- or as an unlisted one, which is refused with exit 75 |
| `THEOURGIA_SEND_BUFFER` | an exact positive integer: a daemon presses each accepted connection's send buffer to that many bytes, so a row can make a write the daemon cannot finish (`subscribe`'s blocked-write rows); refused at load if it is anything else |
| `THEOURGIA_READ_CHUNK` | an exact positive integer: the streaming client reads at most that many bytes at a time, so a row can cut its lines where it likes; refused at load if it is anything else |
| `THEOURGIA_SILENCE_MS` | an exact positive integer of milliseconds that replaces a client's 30 s silence window, so a row can make a client give up quickly; the silent answer's `(window ...)` carries it. NEVER in use: exists only inside the `THEOURGIA_INJECT=on` branch, has no effect elsewhere, and is refused at load if it is anything else |
| `THEOURGIA_KEEPALIVE_MS` | an exact positive integer of milliseconds that replaces the daemon's 5 s keepalive interval; it must be below the silence window in force, and a daemon refuses to load otherwise. NEVER in use: exists only inside the `THEOURGIA_INJECT=on` branch, has no effect elsewhere, and is refused at load if it is anything else |
| `THEOURGIA_IMPORT_STOP` | `tools/import-git.sc`'s interruption seam: an exact non-negative integer `<k>` makes the run send only the first `k` items of its batch -- none, after a fresh run's import block -- and exit 3 printing `(stopped (items <n>) (answer ...))`, leaving the prefix an interrupted run leaves; anything else is refused when the script starts. Read only by that script |
| `THEOURGIA_BASE_LIBDIR` | `test/change-stream-guard.sc`'s base: a library root holding the base tree's `theourgia/` and `igropyr/`, whose daemon the guard compares with this tree's. Unset, the guard prints why and runs nothing. Read only by `test/` |
| `THEOURGIA_TEST_ROOT` | where fixtures may create stores and write transcripts. Under `test/run-fixtures.sh` it is a directory the runner makes for the run, `<base>/run-<token>`, and removes at its end. Read only by `test/` |
| `THEOURGIA_TEST_OTHER_VOLUME` | a writable directory on another volume than `THEOURGIA_TEST_ROOT`, for `test/publish-landing.sc`'s PL-33 (a linked worktree whose repository is on another volume); unset, the fixture tries `/tmp`, `/dev/shm` and `/var/tmp`, and when none is on another volume the row prints SKIP and why. Read only by `test/` |
| `THEOURGIA_TEST_SOCK` | where fixtures put sockets, and the lock file and `serve.log` the product keeps beside one: a directory the runner makes with `mktemp -d /tmp/ths.XXXXXX`, at most 20 bytes so a socket path fits in `sun_path`, and removes at its end. Read only by `test/` |
| `THEOURGIA_SUITE_TOKEN` | set by `test/run-fixtures.sh` to the run's token, so every process the run starts carries it and a leak is counted by it. Read by no library |
| `THEOURGIA_LIBDIR` | read by `test/env.sh` and `test/paths.py`, not by any library. It is what makes a suite reading a PINNED one |
| `THEOURGIA_F54_SKIP_LOAD` | `1` makes `test/startup-ratio.sc` skip C3's loaded pass (one busy loop per core for about 30 s), and C3's rows then read `load-not-granted`, a red. For alone runs on a machine others are using; the suite never sets it |
| `THEOURGIA_A1_CORPUS` | `test/a1-import.sc` reads another Markdown corpus than the in-tree synthetic one (`test/a1/corpus`); the sha256 pins are then not checked. Set by an out-of-tree script that runs the same rows on a private corpus and prints only verdicts and counts. Read only by `test/` |
| `THEOURGIA_A1_EXPECTED` | the directory holding that corpus's expected lists, written by `test/a1/expected.py`; `test/a1` when unset. Read only by `test/` |
| `THEOURGIA_SEED_STORE` | a store, such as a split mirror's `store/`, that `test/drafts-tools.sc`'s SEED-2 copies, adopts, and writes a draft into and commits, on the copy only; unset, the row prints SKIP and runs nothing. Read only by `test/` |
| `THEOURGIA_MD_CORPUS_STORE` | a frozen copy of a private Markdown store that `test/ast-spans.sc` copies into its scratch root and reads at the cut its header pins: SP-5c's round trip over every Markdown block and SP-8's `refs` cost. Diagnostics name block ids and byte offsets, never text. Unset, those rows print SKIP and how to make the copy, and the in-tree corpus half still runs. Read only by `test/` |
| `THEOURGIA_MCP_X8` | `1` makes `test/mcp-shell.sc` run X8, eval past the socket's 30 s answer deadline (about 33 s of sleep); without it the row prints SKIP and runs nothing. Read only by `test/` |
| `THEOURGIA_ROUND_TRIP` | `1` makes `test/tree-round-trip.sc` run: the whole tree, split at its definitions, imported, exported and imported again -- about nineteen minutes, past the runner's per-fixture limit; without it the row prints SKIP and runs nothing. Read only by `test/` |
| `THEOURGIA_INSERT_COST` | `1` makes `test/insert-cost.sc` import 3500 files, 7000 blocks, under `THEOURGIA_TIMING=1` and print the per-window series at 1000, 3000 and 7000 intents; without it that part prints SKIP and only the seam's cheap rows run. The curve needs the seam expanded in: a run from source, or a build made with `THEOURGIA_TIMING=1`. Read only by `test/` |
| `APPEND_PREFIX_ROLE` | `child` makes `test/append-prefix.sc` run as its own degeneracy child: the fixture starts itself again with this and `THEOURGIA_DEGENERACY=1`, and the child runs only the in-process scenarios and prints their answers as one datum for the parent to compare. Set only by the fixture itself. Read only by `test/` |
| `THEOURGIA_FIXTURE_LIMIT` | the time limit of one fixture under `test/run-fixtures.sh`, in whole seconds; 900 when unset. Set only by tests that exercise the limit itself. Read by the runner, not by any library |
| `THEOURGIA_RUNNER_NORMALISED` | `test/run-fixtures.sh`'s own marker: the runner sets it to its pid and re-execs itself once through perl with signals 1 to 31, KILL and STOP aside, at their defaults and an empty mask, and unsets it as soon as it is back, so a runner started from inside a fixture does the same. Never set by hand. Read by the runner, not by any library |
| `TMPDIR` | the system's temporary directory, not one of ours. `test/run-fixtures.sh` makes its private snapshot directory there (`mktemp -d -t ths-snap.<token>`), and `test/runner-self.sc` reads it to find that directory. Read by no library |

## KNOWN OPEN

Each of these is a thing this tree does not do, recorded with where it
was found rather than left for a reader to discover.

  * **The machine registry never retires an entry.** Every daemon start
    rewrites `<home>/instances.sexp` whole, and entries for stores that
    have been deleted stay in it marked `active`. Measured on the
    development machine: 319 KB, 5421 records, all `active`.
  * **A past cut has no working export.** `export-md` and `export-code`
    take `--cut` for the committed state at a past cut, but not together
    with `--working` or `--writer` (`incompatible-cut-options`):
    `export-md --working` and `export-code --working` stand on the
    writer's pinned baseline, as `eval --working` does without options,
    and a historical cut with drafts over it (`eval --cut ... --working`)
    has no export. The rows for the working exports are in
    `test/export-working.sc`.
  * **Twenty-two fixtures define `want` as a procedure**, which evaluates
    both arguments before the call: a row that raises ends the file
    rather than failing. `run-fixtures.sh` counts and names them on every
    run. New fixtures use the `want`/`caught` macro pair instead.
