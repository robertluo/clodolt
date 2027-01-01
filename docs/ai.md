# CloDolt for AI

What CloDolt has for agents that work on code: definitions read and written as
Clojure text, code evaluated in a change, and its tests run with their results kept.
All of it is the API (api.md), the same for every client.

A Claude Code mod in this repository, `claude-mod/`, was the first client made for
agents. It was taken out on 2026-12-29: Mitosis, a project of its own that uses CloDolt,
takes its place. The mod and its design, sections 1 to 3, 5, 7 and 8 of this document,
are in the history before that; the other sections keep their numbers.

## 4. Code as text

**Built** (`robertluo.clodolt.clojure.text`). A definition, method or extension is read and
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
| `str/upper-case`, `clojure.string/upper-case` | a reference through an alias of the namespace (first) or a namespace's name. A project namespace's var must exist; a library's is added, and its namespace required. One through an alias that code makes as it runs, a comment's own `(require '[a.b :as x])`, is a symbol, and requires nothing |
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
  rename is a `:vars` write, which every use follows. What was attached and the
  code leaves out goes, and is told in the answer (`:definition/left-out`). Refused: a reference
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
- What runs ends with the server, busy or not, and even when that is killed
  (`runtime.running`): evaluation, on each platform, and the test command with all it
  started.
- `:jvm-opts` of the project's aliases are not used. ClojureScript is not run.
- An exception has its message and stack trace however often it was thrown: the JVM
  runs with `-XX:-OmitStackTraceInFastThrow`.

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
- Four are kept, each for 10 minutes after its last use. One serves any change of
  its project whose deps.edn, assets and EDN files are the same, so of several that
  could serve the same, one is stopped before the only one of its kind.

On CloDolt itself: 23 s for the first call at the gateway, 0.2 s for the next,
edited or not. Tested by random edits of a small project made of the hard cases,
each compared with a new process.

**For agents**: `:evals` where the server offers it, for members and admins, four at a
time. Without code it says whether the change loads.


### A big answer

An answer is a value, and is told whole or not at all (decided 2026-12-30): a part of
it, cut where there was no more room, is what nobody asked for. A value that is longer
than 4,000 characters printed is not told, unless who asks says with `:most-chars` that
it wants more, as a program may; one that reads it hardly does. The answer has its **shape** instead, and
that says also that the code did run:

```clojure
{:eval/too-big {:eval/value "{:users [:vector 9000 {:id :int, :name :string}], :total :int}"} …}
```

A collection says how many it has, where that is known without going through them, and
what its first eight are like, as one: of maps, every key that any of them has. Six
levels at most, and as many as 2,000 characters have room for.

What is printed is told by the same rule: `:eval/too-big` has `:eval/out ":string"`,
and there is no `:eval/out`. Printing is no way to answer: who wants what is printed
returns a value, or has `with-out-str` make it one.

Who asked then says what is wanted, in code: a function of the value,
`(map :id (take 5 (:users (report))))`. Or `eval` takes a **pattern**, lasagna's, in the shape of the value, and
answers what its variables took. It is matched where the value is, and what it takes
is told by the same rule:

```clojure
;; {:owners [:vector 12 {:name :string, :vars [:vector :symbol]}]}
"{:owners [{:vars [(?_ :skip 2) (?vs* :take 9) ?_*]} ?_*]}"  ;=> {vs (c d …)}
"{:owners [?_* {:name \"remote\" :vars ?vs} ?_*]}"        ; found by what it holds
"{:by-id [(?_ :skip 64) (?es* :take 20) ?_*]}"           ; a map, as its entries
```

- The code is evaluated again, for a function as for a pattern: nothing is held from
  one call to the next. Where that is slow, or does something, ask for what is wanted
  in the first call.
- Where the value is not as the pattern says, `:unmatched` has the path and what is there.
- Functions, `(?x :when #(< % 3))`, are of the namespace the code is evaluated in. In
  ClojureScript they are compiled beside the pattern, as nothing evaluates there.
- A sequence pattern goes to the end, so an endless sequence is taken from in the code.

What a failed test expected and got, what an exception holds, and what is there where a
pattern does not match, are told in part when they are big, as there is no asking for
more of them. What is left out has a mark in its place:

| Mark | Is for |
|---|---|
| `[a b #clodolt/more {:from 2 :of 214}]` | the items from the 2nd, counted from 0; `:of` where the count is known without going through them |
| `{:a #clodolt/more {:of 97}}` | a collection, all of it |
| `{:a 1, :clodolt/more {:from 1 :of 300}}` | the other entries of a map, in the order it prints |
| `#{#clodolt/more {:nth 0 :of 9}}` | a big item of a set, or key of a map, whole: which one |
| `#clodolt/more {:starts "ab" :chars 900}` | a long string, or what else is no collection |

The upper levels come first, as deep as there is room for eight items of each
collection; then every collection has as many items as fit, a map four times those.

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
web client shows what is known on a change's page, with a button for the rest. A run of
the project's test command is section 6.
