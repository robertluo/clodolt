# CloDolt for AI: a Claude Code mod

**Status:** design. Milestone 2 of the roadmap (data-model.md).

Agents work on code best when what they read is exact, what they write is
checked, and their work stays theirs until someone accepts it. CloDolt
already has those: references are edges, a write is refused with its
reasons, and work is a change (jj-style, undone through the operation log,
reviewed in the web interface). This milestone puts them in an agent's hands,
in Claude Code, through a mod: a plugin of function hooks that registers the
model's tools, hooks Claude Code's version control events, and draws a pane
beside the chat.

The API (api.md) stays the product. The mod holds no logic the API lacks: its
tools are the API's verbs, its pane a client like the web interface. What an
agent needs that the API cannot answer, the API grows (section 7), for every
client.

## 1. Decisions

- **A Claude Code mod, not MCP.** The mod registers tools the model calls
  directly, reaches `clodolt serve` through the host (`$.http.fetch`), and
  hooks Claude Code itself: version control (`vcs.*`), the system prompt, the
  status line, slash commands, a pane. Other agents use the HTTP API as it is.
- **Graph tools only.** An agent reads and writes code through the API, never
  through files: no view, no sync, nothing to drift.
- **The API's verbs.** `schema`, `pull` (a pattern) and `write`
  (`{coll {[query value] ?x}}`), as EDN. Nothing special, the same API the web
  interface uses; a section of the system prompt teaches the patterns.
- **Code as Clojure.** An agent reads and writes a definition as Clojure
  source, resolved as Clojure resolves it in its namespace, never by
  guessing (section 4).
- **In scope:** a change per agent, a pane beside the chat, `/diff` and
  slash commands, running a change's tests.

## 2. Shape of the mod

```
claude-mod/                    ; the mod, in this repository
  .claude-plugin/plugin.json   ; name clodolt; userConfig: server URL, project
  hooks/hooks.json             ; { "modules": ["./register.tsx"] }
  hooks/register.tsx           ; tools, vcs hooks, commands, status, pane
  types/index.d.ts             ; its $.state contract
```

Developed with `claude --plugin-dir claude-mod` (hot reloaded), type-checked
with `tsc -p claude-mod`, tested with `claude plugin test claude-mod`; shared
later as a plugin others install. The module runs sandboxed in Claude Code
(TypeScript, no Node): everything outside it goes through `$`, the server
through `$.http.fetch` (4 MiB a response). It needs `clodolt serve` running;
`/clodolt serve` starts it (`$.process.spawn`) where it does not answer.

## 3. The tools

| Tool | Input | Answers |
|---|---|---|
| `schema` | | the caller's schema, as EDN (`GET /api/_schema`) |
| `pull` | an EDN pattern inside the project, `{:changes ?cs}` | the bindings, as EDN |
| `write` | `effects`, an EDN vector of `[coll query value]`, and `why`; or one write, `{coll {[query value] ?x}}` | the operation, or the entity written; or the refusal and what to fix |
| `eval` | code and a namespace, or neither | what it answers in the change, run from the graph (section 10) |
| `test` | a change, optionally namespaces | the change's test results (section 6) |

**Built** (`claude-mod/`, step 2 of section 8). Patterns and writes are
written inside the session's project (userConfig `project`, or the server's
only one); `project` names another. Registered not deferred, so the model
has them from the start. Answers are
EDN text: the API's own shapes, `#uuid`, `#inst`, `#clodolt/bytes` as written.
Each call is one request; each write is one operation, undone like any other. A step
of work is one write, of all its effects: written one definition at a time, a
change took 153 operations, each a line of the log and 0.3 MB.

A section of the system prompt (`prompt.compose`) says what the model needs to
start: the project and the change it works in, the tree's collections, how a
pattern binds and looks up, the write shapes, code as text (section 4), and
that a refusal names what to fix. The schema answers the rest.

## 4. Code as text

**Built** (`api.code`). A definition, method or extension is read and
written as Clojure source, `:definition/code` (`:method/code`,
`:extension/code`): its form with the comments before it and the forms
after it, laid out, as its namespace writes it.

```clojure
;; Greets.
(defn greet
  "Greets with [[str/upper-case]]."
  [name]
  (str/upper-case (str "hi " name)))
```

The text is parsed by the syntax parser and never evaluated: the order of
maps and sets, comments and the reader's shorthands (`'`, `` ` ``, `#'`, `#()`,
`#?`, `^`, `#_`) are kept as written. (The first design was EDN data with a
`#clj/…` tag per shorthand, every reference qualified: EDN loses the order
of maps and sets past eight entries and comments, and qualifying every
reference made code 1.6 times its files; text as the namespace writes it is
0.95 times.)

Symbols resolve as Clojure resolves them in the namespace, the edges then
exact:

| Written | Is |
|---|---|
| `str/upper-case`, `clojure.string/upper-case` | a reference through an alias of the namespace (first) or a namespace's name. A project namespace's var must exist; a library's is added, and its namespace required |
| `str`, `greet`, `join` (referred) | a reference to what the bare name names: the namespace's own var, a refer, the language's core (`cljs.core` in a `:cljs` branch) |
| `name` above, `x` in `(let [x …] …)` | a local: bound by the form around it (below); also special forms, and names that name nothing |
| `greet` after `defn` | the definition's name: the second item of `def`, of the language's definers, of another macro named `def…`; each argument of `declare` but a var defined elsewhere; a protocol's method names |
| `"…[[str/upper-case]]…"` | a docstring at its position; its `[[links]]` read as the importer reads them |
| `::str/k`, `#::str{}` | an auto-resolved keyword through an alias: a reference to the namespace |
| `#clj/sym x`, `#clj/def x`, `#clj/ns my.ns` | a symbol that would otherwise resolve (in a macro the analyzer does not know, a protocol method's name); a name outside a name position; a reference to a namespace |

- **Locals** are told by the forms that bind: the bindings of `let` and its
  kin (`loop`, `for` with `:let`, `doseq`, `when-let`, `with-open`, …), the
  parameters of `fn`, `defn`, `defmacro`, `defmethod`, an arity `([x] …)`,
  a method of `reify`, `deftype`, `defrecord`, `extend-*`, `proxy`, a
  record's fields, `letfn`'s names, `as->`'s name, a `catch`'s name.
  Destructuring is followed (`{:keys [a] :as m}`, not `:or`'s defaults). A
  name bound so is a local over the whole binding form; where a var of
  that name is meant inside it, it is written qualified, `clojure.core/str`.
- **Spelling** is as written: bare, through an alias, or qualified. The
  printer writes each reference as the namespace did, and qualified where
  the bare name would not read back as the same var (a local shadows it).
  A reference to a library adds its require.
- **Writes:** `:definition/code` in place of form, before and after, on create
  and update. On update the code must still name the definition's var: a
  rename is a `:vars` write, which every use follows. Refused: a reference
  to a project's var that is not there (`No var a.util/nope`), unreadable
  text, any form the API refuses today.
- **Reads:** derived from the nodes, answered by reads of the collection
  (not by diffs and history, which compare nodes; a view ignores it).
  Printing and reading share one classifier, so what is printed reads back.
  Property, tested: over this project's code (1,250 units) `form → code →
  form` is the identity; over the corpus with Clojure's, rewrite-clj's,
  zprint's and next.jdbc's sources (4,377 units) too, but for 3 units where
  a local shadows a var's name elsewhere in the form, so the var is written
  qualified (`(let [vals (if … vals identity)] …)`): still the same var.

## 5. Changes, agents and review

- **The session's change.** Built. The mod keeps one change the session
  works in (`$.state`, through reloads), shown in the status line
  (`clodolt · <project> · <change> <description>`) and named in the system
  prompt. At start it is a new change on the base branch (userConfig `base`,
  `main`), described "Claude Code session"; one the session made and left
  empty is abandoned at its end. `/clodolt` says what it holds (the files it
  changes, lines added and removed); `/clodolt use <change or branch>`
  switches (an immutable one is refused), `/clodolt new [description]`
  starts one on it, `/clodolt describe <text>`, `/clodolt undo` (the
  project's last operation), `/clodolt diff [base]` prints its patches. A
  switch and an undo leave the model a note.
- **A change per agent.** Built. A subagent run with worktree isolation,
  in a folder the mod claims (`vcs.detect`), gets a change of its own in
  place of a Git worktree: `vcs.isolate` makes it, described "Agent
  <name>", and answers the session's folder (the agent is isolated in
  place: no files are made) with the change as its revision and branch.
  The change starts where the setting `worktree.baseRef` says: `fresh`
  (Claude Code's default) on the base branch, `head` on the session's
  change, or on the parent agent's for a nested one. Before its first
  request the agent is told which change is its own (`$.session.append`),
  and a write of its that names the session's change is refused with its
  own to use. `vcs.status` lists the files its change changed; one holding
  work is kept for review, and `vcs.release` abandons an empty one, or a
  discarded one (`/clodolt undo` brings it back). Parallel agents leave
  parallel changes, merged with first-class conflicts. Agent changes are
  kept by isolation name in `$.state`, so a resumed agent gets its own
  back.
- **`/diff`.** Built. `vcs.detect` names the `clodolt` system for the
  session's folder at its change (the change's short id as the branch the
  model is told), and `vcs.diff` answers the change's files against its
  parent (`head`) or the base branch (`default`), as unified patches of the
  printed files, from the API's `:files/diffs`. Claiming a folder drops
  Git's status block and commit steps there, so by default (userConfig
  `vcs`: `outside-git`) the mod claims only a folder no Git checkout holds;
  `always` and `never` the rest. `/clodolt diff` shows the same anywhere.
- **Review.** Built. The pane (beside the chat; `/clodolt pane` opens it,
  and it opens by itself where Claude Code docks panes, until the person
  closes it) shows the session's change and the agents' changes, each with
  its description and files (lines added and removed; a file pressed shows
  its patch), its conflicts with a button per side (`:conflict/take`), its stale uses
  (`:stale-uses`), what it adds that a decision is against (`:violations`), and
  the operation log with undo. It reads them again after every write the
  mod makes and every 15 s while open, so edits from the web interface or
  another session show too (polling: a mod's fetch answers once, so it
  cannot follow `/sync`). A person accepts an agent's change: folded into
  the session's when it was made on it (squash), else merged with it in a
  new change the session moves to (two parents, conflicts recorded); or
  works in it, or abandons it. Each press that changes the session's change
  or undoes leaves the model a note. Sending a change back to its agent is
  left for later.

### Working in a folder

Built after the six steps, so a person works on a project of their own,
new or brought in, with nothing to set up but the mod. Claude Code runs in
the project's folder, and CloDolt is its version control: the work is
done in changes, kept and undone as operations, and delivered by moving
`main`. The folder is a view of a change, for what reads files. Git is
not needed; where the folder is also a Git clone, git is one more thing
that reads the files: what is exported can be committed and pushed, and
a `git pull` synced in.

- **The server.** The mod starts it when it is not running, detached, and shares it
  between sessions: `clodolt serve` (8180; the API, `/sync`, the web
  client; data in `~/.clodolt/data`), through devenv in the CloDolt checkout (userConfig `home`, the folder
  above the mod by default), with no project of its own (`serve` makes
  `CLODOLT_DATABASE` a project only when it is set). In a Clojure folder or a
  linked one it starts with the session, in the background; `/clodolt
  start` and `stop` otherwise. Its log is `~/.clodolt/server.log`.
- **`/clodolt init [name]`** makes the folder a project: the project made
  in the registry (named after the folder), what the folder holds read
  onto its `main` (an empty folder starts an empty project), the folder
  recorded as `:project/directory` (the registry lists it, so a later
  session in the folder finds its project by it), and linked to the
  session's change. Any folder but `/` and the home folder.
- **Version control.** A linked folder is CloDolt's for Claude Code
  (`vcs.detect`), a Git clone or not: `/diff`, worktree isolation and the
  status line speak of the session's change. The guide tells the model a
  change is the unit of work, described as a commit is, and delivered by
  moving `main` to it once the person agrees, a new change on top for the
  next piece of work.
- **A linked folder** (`clodolt link`, `clodolt/view`) is a view of a
  change made of a directory the project lives in: refused unless its
  files say what the change says; `.clodolt/` (its records) kept out of
  Git through `.git/info/exclude` when there is a Git repository (the
  git-interop component). What is
  written into it keeps its own layout (`layout/view-writes`): a
  file whose code says what the change says is left as it is, in
  whatever way it says it (an ns form may be written in several); another
  is printed as CloDolt prints it, but for the top-level forms it held
  already, which keep their text and the space around them.
- **`export`** (a tool, and `/clodolt export`; `clodolt checkout <rev>
  <dir>`) writes the session's change into the folder's files, only those
  it made differ, when something needs them (a build, an editor, git);
  refused while the folder holds edits not synced.
- **`sync`** (a tool, and `/clodolt sync`; `clodolt sync <dir>`) reads
  what was done in the folder (an edit, a `git pull`) into the change the
  folder is a view of, renames inferred.
- **Guard.** In a linked folder an `Edit` or `Write` of a Clojure file is
  refused, naming the `write` tool: the code is CloDolt's.

Tried headless:
- In an empty folder, no Git in it, `/clodolt init` started both servers
  and an empty project. A session wrote a `deps.edn`, a namespace and its
  test, ran the tests (passing), described the change and moved `main` to
  it, all in CloDolt, writing no file into the folder.
- In a new Git repo, `/clodolt init` imported and linked it; a session
  added a function and its test, ran the tests, exported and committed,
  and the commit added the two definitions and touched nothing else; a
  commit made in the clone by hand was synced into the change, the clone
  left as Git had it.

## 6. Running a change's tests

Built (`robertluo.clodolt.runtime.test-run`, of the `runtime` component). `:test-runs {:change/id c}` is a
derived lookup: the run of the change's tests kept for its commit (and
`:test/namespaces`), or nil. With `:test/run? true` (a member or admin:
it runs the project's code on the server's machine) one is started when
none is kept; with `:test/wait-ms` the lookup waits that long at most. It
answers `{:test/state :test/passed? :test/exit :test/counts :test/failures
[{:test/var :test/kind :test/file :test/line :test/message :test/expected
:test/actual}] :test/output}`, read from what clojure.test printed, file
and line those of the printed file.

- **Where.** The commit's files are written to a temporary run directory,
  removed once the run is over. Its deps.edn resolves as in the project's
  own directory: a relative `:local/root` the run lacks is made absolute
  against it. The project's directory is a setting, `:project/directory`,
  recorded by an import (where it was imported from).
- **How.** The project's test command, `:project/test-command` (an argv;
  `clojure -X:test` by default), the namespaces added as `:nses [...]`.
  Both settings are a server admin's to set: they run commands on the
  server's machine. Settings live in the operation log's database, outside
  history and undo.
- **Kept.** By database, commit and namespaces, while the server runs: a
  commit is not run twice. Two runs at a time; a run stops after 30
  minutes.
- **The `test` tool**, given `command` or `namespaces` (section 11 is what it does
  without), asks for the run of its agent's change (or the
  session's, or one it names) and waits for it, asking again while a run
  outlasts one request (a fetch waits ten minutes at most).

## 7. What the API and server grow

1. **Code as text** in reads and writes (section 4): `api.code`, a reader
   and printer between nodes and text. Done.
2. **A project's directory**: `:project/directory` (where it was imported
   from), so a run can resolve its deps.edn. Done for test runs; an export
   elsewhere could rewrite relative `:local/root` deps against it the same
   way (`runtime.run-files/rewrite-deps`), which the file workflow does not yet.
3. **Test runs** (section 6). Done.
4. **Faster answers** for agents' many small reads: a change's graph kept
   warm between requests, beyond today's few.
5. **Text diffs** of a change's files: `:files/diffs` (api.md), for `/diff`
   and any client. Done.

## 8. Order of work

1. **Code as text** in the API: reader, printer, `:definition/code` reads
   and writes. Property over the corpus: `form → code → form`; every refusal
   names its symbol. Done.
2. **The mod's tools**: `schema`, `pull`, `write` against `clodolt serve`;
   the system prompt section; the status line; a server that does not answer
   says so. Done: validated, type-checked, tested with the server stubbed
   (`claude plugin test claude-mod`), and tried in a headless session with
   file tools taken away, which made a change, added a definition as code,
   read it back and found it in the diff, with no refused call.
3. **Changes and commands**: the session's change, `/clodolt …`, `/diff`.
   Done: tested with the server stubbed, and tried headless: a session
   renamed a var used across three files in its change, described it, and
   found the three files through `:files/diffs`; a session that wrote
   nothing left no change behind.
4. **A change per agent**: `vcs.isolate`, `vcs.status`, `vcs.release`.
   Done: tested with the server stubbed, and tried headless: a subagent
   with worktree isolation added a var in a change of its own, described
   it, and the change was kept; the session's change, still empty, was
   abandoned at its end.
5. **The pane**: changes, diffs, conflicts, the operation log, live.
   Done: tested with the server stubbed on every surface, and tried in an
   interactive session: the pane showed the session's change and the
   log, followed a definition written from outside within one refresh,
   and showed its patch when pressed.
6. **Tests**: `:project/directory`, `:test-runs`, the `test` tool.
   Done: a real run in the API's tests (a failing test read back with its
   line), the mod's tool and pane tested with the server stubbed, and
   tried headless: a session added a function and its deftest in its
   change, ran the test namespace with `test` (4 tests, 190 assertions,
   all passing, in 6 s) and reported it.

Reached when Claude Code, with the mod, finds, reads and changes a project's
code in its own change, checks it with its tests, and parallel subagents
each leave a change a person reviews and merges, with no file in between.

## 9. Open questions

- **Locals** are told by the binding forms of the language. A macro of a
  library that binds names another way (core.async's `go-loop`) leaves them
  resolved when they name a var: a wrong edge, the text unchanged. Analyzing
  locals (`:symbol/binding`, data-model.md, Deferred) would make it exact.
- **A bare symbol that names nothing** stays a symbol, so a typo is no
  error until the code runs; a warning in the write's answer could say so.
- **Compact reads.** A namespace's outline (vars, arities, first docstring
  lines) is a pattern over `:vars` and `:definitions` today; if agents spend
  too much on it, a derived lookup.
- **The `vcs.*` hooks are experimental** in Claude Code and may change.
- **Test runs**: kept in memory only, so a restarted server runs a commit
  again; a test command that is not clojure.test's is answered by its exit
  status and output alone; runs share the machine with the server, with no
  sandbox.

## 10. Evaluating

The graph is the truth and a process that runs it is derived from it
(decided 2026-12-27). So `eval` is no REPL: it is a function of a graph value
and an expression.

- **Nothing is defined by evaluating.** Code that would (`def` and whatever
  expands to it, `defmethod`, `extend`, `alter-var-root`, …) is refused before any
  of it runs: it is to be written to the graph. This guards against drift; it is
  no sandbox, and a function called may still do any of it.
- **An answer depends on nothing evaluated before.** The process is kept to be
  fast, and is to answer as a new one would, `defonce` included. Where that is not
  known to hold, a new one is started: right, and only slow.

Built, a component of its own (`runtime/`): `robertluo.clodolt.runtime`, and under it
`process`; `loader`, what runs in one, by `loader.rules`; `turn`, what one is asked and is after; `kept`, which is taken; `redo`, what a kept one evaluates again. Core
knows nothing of it: a server is given its collections (api.md, section 7).


- `require` asks `load` for a namespace, and `load` is what the loader replaces,
  with the graph: namespaces load when and in the order Clojure would load
  them, `requiring-resolve` too.
- The classpath is `clojure -Spath` of a deps.edn of the change: the one nearest to
  the file of the namespace asked for, in whose directory it then runs, as its tests
  do. Without a namespace it is the project's own, and what is not on the classpath
  of that is not loaded. What is no namespace (assets, EDN files, data_readers.clj) is
  written to a directory for it. A namespace's own source is no resource, so
  `(io/resource "a/util.clj")` is nil.
- Failures are told by definition, the innermost, once: name, id, and line in its text.
  So are the frames of an exception.
- `:jvm-opts` of the project's aliases are not used. ClojureScript is not run.

**A process that is kept** is brought from the graph it ran to the next one:

- Evaluated again are the units that read otherwise (or whose names stand for
  something else), those that ran such code as they loaded (`(def table (mapv f xs))`
  when `f`, or what it calls, was edited), and those a macro expanded that did. A
  function that calls an edited one is not: it finds it by its var.
- Vars that are gone are unmapped. An ns form is evaluated in place of the old one.
- A new process takes over when something evaluated once would have to be
  evaluated twice (a record, a protocol, a `defmulti`, an `extend`, a top-level call), a
  method is gone, a `set!` or the order of definitions is another, a var is used
  before its definition, what is compiled into callers changed (`^:const`,
  `^:dynamic`, private, type hints), or a file that is no namespace did. Of the
  1,932 units of CloDolt, editing one, its kind and place kept, asks for that in 12.
- What does not load is evaluated again next time, the rest stays.
- After an evaluation the vars of the project, and the atoms they hold, get back
  what they held. A process where a thread or future still runs is not used again,
  nor one that timed out.
- A namespace loaded earlier that adds methods or the like to those asked for now
  would not be there in a new process: another process is taken.
- Not undone: files written, the state of libraries, atoms inside other values.
  `:fresh true` starts a new one.
- Three are kept, each for 10 minutes after its last use. One serves any change of
  its project whose deps.edn, assets and EDN files are the same.

On CloDolt itself: 23 s for the first call at the gateway, 0.2 s for the next,
edited or not. Tested by random edits of a small project made of the hard cases,
each compared with a new process.

**For agents**: `:evals` where the server offers it, for members and admins, four at a time, and
the mod's one `eval` tool, in its agent's change by default. Without code it says
whether the change loads.


### A big answer

An answer is a value, so it is told as one form that reads back, whatever its size:
no text is cut, and there are no pages. In 20,000 characters at most, what there is
no room for is left out where it stands, with a mark in its place:

| Mark | Is for |
|---|---|
| `[a b #clodolt/more {:from 2 :of 214}]` | the items from the 2nd, counted from 0; `:of` where the count is known without going through them |
| `{:a #clodolt/more {:of 97}}` | a collection, all of it |
| `{:a 1, :clodolt/more {:from 1 :of 300}}` | the other entries of a map, in the order it prints |
| `#{#clodolt/more {:nth 0 :of 9}}` | a big item of a set, or key of a map, whole: which one |
| `#clodolt/more {:starts "ab" :chars 900}` | a long string, or what else is no collection |

The upper levels come first, as deep as there is room for eight items of each
collection; then every collection has as many items as fit, a map four times those.

To see more, `eval` takes a **pattern**, lasagna's, in the shape of the value, and
answers what its variables took. It is matched where the value is, before anything is
left out, and what it takes is told the same way:

```clojure
;; {:owners [{:name "sync" :vars [a b #clodolt/more {:from 2 :of 214}]} …]}
"{:owners [{:vars [(?_ :skip 2) ?more*]} ?_*]}"          ;=> {more (c d …)}
"{:owners [?_* {:name \"remote\" :vars ?vs} ?_*]}"        ; found by what it holds
"{:by-id [(?_ :skip 64) (?es* :take 20) ?_*]}"           ; a map, as its entries
```

- The code is evaluated again for it: nothing is held from one call to the next.
- Where the value is not as the pattern says, `:unmatched` has the path and what is there.
- Functions, `(?x :when #(< % 3))`, are of the namespace the code is evaluated in. In
  ClojureScript they are compiled beside the pattern, as nothing evaluates there.
- A sequence pattern goes to the end, so an endless sequence is taken from in the code.
- What code prints is text, and is cut as that.

### Platforms

Code with reader conditionals is several programs, and a branch that nothing runs is
checked by nothing. So `eval` takes a `:platform`, and says in each answer which one
ran: `:clj`, the default, is all of the above.

`:bb` is babashka, the `bb` on the PATH of whoever serves (devenv has it).

- It starts in some 30 ms, so each evaluation has a process of its own. Nothing is
  kept or put back, `:again` is empty, and there is never a reason to restart.
- The code is written to a directory, and babashka loads it from there as it always
  does: a `.bb` file before a `.clj`, that before a `.cljc`, and of a reader
  conditional the first branch of `:bb` and `:clj`. What fails is told by file and
  line, which `runtime.written` turns into definitions.
- What is on its classpath is what bb.edn says, when that has `:paths` or `:deps`;
  else what deps.edn does. Its `:pods` and `:tasks` are not looked at.
- `.bb` files are kept as they are, not in the graph: what fails there names no
  definition.

`:cljs` is ClojureScript, in the `node` on that PATH.

- A JVM compiles it, with the ClojureScript the project depends on (shadow-cljs brings
  one), and Node loads what that made. Both are new each time, so what is told is always
  so; that costs seconds. ClojureScript keeps what it compiled of libraries in jars
  (`~/.cljs`); the project's code, and libraries from git, are compiled each time.
- A name that is nothing does not load, as on the JVM, though the compiler only warns
  of it. Its other warnings are not told.
- What fails as it runs is told by definition too: Node goes by the source maps.
- A value that is a promise is waited for.
- There is no page: what asks for `js/document` as it loads does not load. Nor are
  npm packages looked for.

On either, without code or a namespace all namespaces there are for the platform are
loaded, those too that were only ever meant for another.

## 11. Results of tests

`(runtime/test-results db rev opts)` runs the tests `robertluo.clodolt/tests` tells
of, one by one, in a process kept for that as `eval` keeps one, and answers what
each came to. Built: `results` decides what is run, known and kept; `kept-results`
is the files; `loader.examples` matches.

- **On each platform the project is for**, or on `:platform` alone: the JVM,
  babashka, a new process each time, as it starts at once, and ClojureScript in Node.
  Those of no platform it is for are `:nowhere` (platform-tests.md).
- **ClojureScript is compiled once** for all tests that are not known, by the project's own
  compiler, and Node runs that as often as it takes. `cljs.test/async` is waited for. A
  loop cannot be stopped there, so another thread looks at the time and ends the process.
  What does not compile, or load, fails the tests that need it.
- **Where a platform is for some directories only**, a test runs, and code is evaluated, by the deps.edn, or for
  babashka the bb.edn, of the one it is in, or of the nearest above that has one.
- **A result is kept by the key of its test**, the hash of the code it reaches: not
  by commit, change or project. It is known again after a rebase, in another
  change, after a restart. Failures are kept too, and of a property test the
  `:seed` with it. Files under `.results` beside the databases, of this machine and
  its Java, `bb` or Node; deleting them only costs a run.
- **Not kept**: what a test that asks the world came to (it is `:left` out unless
  `:impure` is true), what did not end by itself or did not load, and anything
  while deps.edn, or for babashka bb.edn, names a library that may change under it (`:unpinned`: a
  directory outside the project, a SNAPSHOT, RELEASE or LATEST).
- **Examples** are `{[argument …] expected}`, matched by lasagna's matcher, loaded
  under another name so as not to meet the project's own. A function is a
  predicate, a map matches the keys it has, a sequence each element, a regular
  expression finds in a string; all else, a set, a record and an empty collection
  too, is equal. For variables, `match-fn` is a function.
- **All that a call throws is caught**, and is what came out: a function may look at
  it, `#(instance? ClassCastException %)`; nothing else matches it. A loose one
  (`some?`) would pass, so `:threw` tells of each.
- A test has `:limit-ms`. One that is late is stopped with its process, and the rest
  go on in another; one that ends the process is found by halves.
- A test's fixtures are run around it alone. No `:jvm-opts` are used.
- A namespace's source is no file there, so one that looks for it as it loads does not.

**Offered** as `:test-results` where a server runs code (api.md, section 5). To look
runs nothing. The tests that ask the world are not run through it: no `:jvm-opts`
hold there, so one would find the databases in use, not those for tests. The
mod's `test` tool asks for this by default, and with `command` for a run of the
project's test command (section 6); the pane, and the web client on a change's page,
show what is known, with a button for the rest.
