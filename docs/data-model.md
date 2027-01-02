# Data Model

Design record for how CloDolt stores Clojure source in Datahike.

## Principles

- **The graph is the source of truth; source text is a derived view.** A name
  is stored once, on what it names. Every use of it is an edge to that
  definition, not a copy of its text. Renaming a var or an alias changes one fact.
- **Syntactic fidelity, not textual fidelity.** The view reproduces what was
  written: token spelling (`0x10` vs `16`, `A`, string escapes), reader
  shorthands (`'x` vs `(quote x)`, `#(...)`, `@x`, `#'x`), metadata forms
  (`^:private` vs `^{:private true}`), `::kw`, namespaced maps `#:a{...}`, `#_`
  (uneval), reader conditionals `#?`/`#?@`, tagged literals, and how each
  reference is spelled (alias, refer, fully qualified).
- **Whitespace is not stored.** Indentation, blank lines and commas are layout;
  the view regenerates them with [zprint](https://github.com/kkinnear/zprint),
  configured by the viewer's preference.
- **Docstrings and comments are the knowledge.** There is no separate knowledge
  store; what is known about code is written in its docstrings and comments,
  and their links are edges like any other reference.
- **Resolve conservatively.** A wrong edge corrupts code, an unresolved symbol
  only stays as written. When in doubt, a symbol stays literal.

## The graph

### Entities

- **Namespace**: stable id, name. *External* namespaces (not stored here, such
  as `clojure.core`) exist as targets for edges.
- **Var**: stable id, its namespace, its name, the unit and node that define it.
  External vars (`clojure.core/map`) carry only a namespace and a name.
- **Require**: an edge from a namespace to a namespace, with its alias, its
  refers, `refer-all`, and an `origin` (see Namespaces and requires).
- **Unit**: a definition form plus what is attached to it (see Units).
- **Node**: one element of a unit's tree. Bodies are trees; the tree stays.

A var's identity is its id, never its name: the name is an attribute.

### Nodes

Each node has a `tag`, a parent and a position among its siblings.

- **Inner nodes**: `list vector map set fn quote syntax-quote unquote
  unquote-splicing var deref eval uneval meta meta* reader-macro
  namespaced-map`, with ordered children.
- **Literal leaves**: `symbol keyword string number char boolean nil regex
  map-qualifier`, with `value`, the raw token text as written. Symbols and
  keywords also carry their lexical parts, `ns` and `name`, and auto-resolved
  keywords and qualifiers carry `auto_resolved`.
- **Edge leaves**: a leaf with a `role` and a target instead of trusted text:
  - `definition`: the name position of a definition form; prints the var's name.
  - `reference`: a resolved use of a var (target var) or of a namespace (target
    namespace, as in `::str/k`, `#::str{}`, or a namespace symbol in `ns`).
    Prints according to its `spelling`.
- **Docstrings**: a `doc` node whose children are text segments (raw, escapes as
  written) and `[[...]]` link segments, which are reference edges.
- **Comments**: `comment` with its text (trailing whitespace trimmed) and a
  `trailing` flag when it ended a code line.

### Spelling

A reference remembers how it was written. The view prints it from the graph:

| spelling    | example               | printed as                                   |
|-------------|-----------------------|----------------------------------------------|
| `alias`     | `str/join`            | the require edge's alias `/` the var's name  |
| `refer`     | `join`                | the var's name (the var is in the refers)    |
| `qualified` | `clojure.string/join` | the namespace's name `/` the var's name      |
| `same-ns`   | `f`                   | the var's name                               |
| `core`      | `map`                 | the var's name (implicitly referred)         |

The same applies to alias-qualified keywords and map qualifiers, which refer to
a namespace through an alias.

### On another platform

In a `.cljc` file a symbol may be another var in ClojureScript. It has that in
`:targets`, `{:cljs var}`, besides its target, which is what it is on the JVM where it
is something there (platforms.md). Both are uses of the unit. While both print the same
it is one symbol; once one is renamed it prints as `#?(:clj s/go :cljs s/run)`. Where
what it is on one of the two is not known, it is literal: a rename could break it.

## Namespaces of one name

A name is one namespace's on a classpath, not in a project: each program of a
monorepo may have its own `build` or `user`, and a/b.clj may hold the macros of
a/b.cljs. Each file with an `ns` form is a namespace of its own, with its vars and
requires; a file that is only in one, by `in-ns`, is of the nearest of that name.

- **What a name means** follows from where it is: of the namespaces of that name,
  those the platform loads first (macros are Clojure's), then the file's own, then
  the nearest by directory (`twins.clj`). In a .cljc file a reference may so be to
  one var in Clojure and to another in ClojureScript.
- **Printing** needs only the name: an alias of one is an alias of the others.
- **Renaming** one leaves the others alone, but for what is the same thing on
  another platform, the file beside it that differs only in how it ends: that is
  renamed along, and so is its var of the same name.
- **On a merge** two that were added are one when they are in one file.
  A file both sides added at one path is one too, and so is what reads and means
  the same in it; of a file of data, what is in one place is, and a conflict where
  it differs.

## Resolution

Source enters the graph through an analyzer, clj-kondo used as a library under
our own rules: none of a project's clj-kondo hooks or `lint-as` config is read,
because they are a tool's convention, not Clojure's semantics.

A symbol becomes a reference edge only when all of these hold:

- It resolves to a var (or a namespace), and not to a local, a special form, a
  Java class, or nothing.
- It is not quoted data (`'foo`). `#'foo` is a reference.
- It is not a special form. (clj-kondo reports `def`, `if`, ... as usages of
  vars in `clojure.core`; they are not vars.)
- It is not inside the arguments of a call to an **unknown macro**. Known macros
  are those of `clojure.core` and `clojure.test` (and their ClojureScript
  counterparts `cljs.core`, `cljs.test`), whose semantics the analyzer knows
  natively, and test.check's `defspec`, which is like `deftest`: a test that nobody
  hears of is worse than an exception to the rule. Any other macro, or a call head whose macro-ness is unknown,
  leaves every symbol in its arguments literal. So does a head that is a reader
  conditional, `(#?(:clj a/x :cljs b/x) …)`, with one such name among its
  branches. Macro-ness of external vars
  comes from analyzing the dependencies on the classpath.
- Inside syntax-quote, a symbol is a reference when the reader would resolve it
  to an existing var, whatever macro is around: the reader, not the macro,
  resolves it. `x#` and `~'x` stay literal. The same holds for `::alias/k` and
  `#::alias{}`, which are edges anywhere.

Everything else stays a literal symbol, printed as written. Locals are not
resolved yet, but the analyzer's knowledge of them is used to keep a local that
shadows a var's name literal.

A var defined by an unknown macro is not a var in the graph; symbols naming it
stay literal everywhere, and renaming does not reach them.

A definition node may define more than one var: a record's name defines the
record and its constructors (`->R`, `map->R`), carried as `derived` vars of
that node. When a var is both declared and defined, the definition, not the
`declare`, says what the var is; the `declare` is a reference to it.

Docstring and comment links are resolved after all code, so that a link may
name any var the code reaches.

### Macro expansion

Unknown macros are resolved by running them, not by declaring them. The rules
above are the baseline; expansion, when a project opts in
(`clodolt import --expand`), only makes them more precise.

- **Where.** In an ephemeral JVM on the project's classpath, started for the
  import and thrown away after (`robertluo.clodolt.clojure.expansion`). Loading a
  namespace runs its top-level forms, so expansion is opt-in; without it the
  baseline holds.
- **No dependencies in the child.** The expander (`robertluo.clodolt.clojure.expander`)
  needs Clojure only, so it cannot clash with the project's dependencies. It
  walks fully expanded code itself: expanded code is made of special forms
  only, and macros get the locals as `&env`.
- **Forms come from the syntax tree.** Clojure's reader puts no position on
  symbols, so each top-level form goes to the child as a spec of its syntax
  tree, every symbol with its `[row col]`. The child rebuilds the form in the
  file's namespace, each symbol tagged `^{:clodolt/pos [row col]}` (metadata
  leaves `=` and hashing alone, so macros behave as usual), with the reader's
  own semantics: Clojure's syntax-quote, `::alias/k`, `#()`, the `:clj` branch
  of a reader conditional (only that branch is read).
- **Where a tag lands decides its role**: a var position is a reference, a
  `def` name a definition (vars that unknown macros define become real vars,
  with a unit of their own), a binding or its use a local; quoted or consumed
  by the macro, it is not reported. The head of a macro call is a reference to
  the macro. Symbols the macro makes itself carry no tag and are ignored.
- **Static first.** Expansion is consulted only where the static rules find
  nothing, and never in quoted code or syntax-quote, which the reader settles.
  It counts only when every executable occurrence of the symbol agrees (a
  quoted copy, as in `assert`'s message, does not count); a local anywhere
  keeps it literal. Its edges carry `resolved_by = expansion`.
- **Failure is safe.** A namespace that does not load, an exception while
  expanding, a tag lost (`with-meta` replaces metadata): the symbols concerned
  keep the static rules. `gen-interface` is never expanded: it defines a class
  as it expands. Import reports what was not expanded.
- **When.** Only when text becomes graph. Printing a view never runs code;
  stored edges are facts.
- **Staleness.** A unit records the macros outside clojure.core/clojure.test
  it was expanded through (`unit_macros`); sync is to re-resolve the units of a
  macro that changed. Same code, same result, so merges stay deterministic.
- **Scope.** JVM Clojure only. ClojureScript macros expect the cljs analyzer's
  `&env`; `.cljs` files and `:cljs` branches keep the baseline.
- **No declarations.** A project does not declare its macros (no `lint-as`
  equivalent). If what stays literal after expansion turns out to matter
  (unloadable code, cljs), declarations may come back as a fallback for those
  cases only.

## Namespaces and requires

A namespace's `:require` clause is printed from its require edges. The rest of
the `ns` form (`:import`, `:refer-clojure`, `:gen-class`, ...) stays a tree.

- **Requires follow references.** A reference to a var in another namespace
  needs a require edge to it. One is added when missing (alias defaulting to the
  namespace's last segment).
- **Origin.** A require is `derived` when some reference needs it, and is dropped
  with the last such reference. It is `explicit` when nothing references it,
  which is how a side-effect require (loading `defmethod`s, for example) is
  kept. On import, a require that is referenced is `derived`; one that is not is
  `explicit`.
- `:refer :all` and `:use` make a require `explicit` with `refer-all`.
- **On some platforms.** A require in a reader conditional says which branch it is
  in, `:on`, and which come before that, `:unless` (platforms.md). A namespace has
  one edge for each target and where it holds. One of some platforms is always
  `explicit`: it does not go by itself.
- **For macros.** An entry of `:require-macros` is an edge with `:macros? true`.

## Docstrings

The docstring of a known definition form (`ns`, `def`, `defn`, `defmacro`,
`defmulti`, `defprotocol` and its methods) is a `doc` node. cljdoc-style
`[[foo]]`, `[[str/join]]`, `[[clojure.string/join]]` and `[[clojure.string]]` links
are resolved like symbols in the namespace of the docstring, and become
reference edges with a spelling. A link that does not resolve stays text.
Renaming a var renames the links to it.

## Units

A **unit** is one definition form (the anchor) plus what is attached to it.
History reads per unit: "`my.ns/f` changed".

- An anchor is a top-level form of a known definition macro. It defines one or
  more vars (`defprotocol` defines the protocol and its methods; `defrecord` its
  constructors); the unit's primary var names it.
- A top-level reader conditional with a definition in a branch,
  `#?(:clj (defn f ...))`, is an anchor too, about the first its branches have.
- Any other top-level form (`(comment ...)`, `(set! ...)`, `(declare ...)`, a call
  to an unknown macro, another `#?(...)`) **attaches to the unit above it**.
- Which forms are one unit is worked out when code is read, and then kept: a file that
  says what it said keeps the units it has, however they came to be.
- Code in a `(comment ...)` never runs and **defines nothing**: in `(comment (def x 1)
  (f x))`, `f` is a reference and `x` text, or a reference to the `x` that is there
  without it. A project read before that was so has such names as vars: one goes, its
  uses becoming text, with the comment that defines it, or by a `:reread`.
- A standalone **comment attaches to the next item**; a trailing comment stays
  with the previous item.
- Anything before the first anchor (or in a file with none, such as EDN) goes
  into a synthetic **`head` unit** for the file.
- Comments left at the end of a file attach to the last unit.

## Import and export

A directory is connected to like a project, and what goes between them is
effects (`robertluo.clodolt.directory`; api.md, In process). An import is
`edits` of a directory that is no view: all of its project, onto a branch that
holds no graph yet, as one new change, its code sent as entities. An export is
`view`: what makes an empty or new directory show a change.

- **What a project is**: every file outside hidden directories, unless
  something else keeps the folder and tells its files
  (`:folder` of `connect`): with the git-interop component's,
  `robertluo.clodolt.git/folder`, as the command has it, those git tracks or would
  track (`git ls-files`, `.gitignore` respected). Paths are stored relative to the root.
- **Which go into the graph**: every Clojure file (`.clj .cljc .cljs .edn`),
  where ever it is: in the source paths or not (`.clj-kondo/` hooks and
  configs, scripts). A fact has one record, and a Clojure file's is its code:
  no Clojure file is stored as text. Files that declare one name are each a
  namespace (Namespaces of one name). A Clojure file that cannot be read stops the import
  (or a view's sync), naming the file and where: it is never stored as an
  asset instead, which would drop its code silently.
- **The project's own code** is every directory on its classpath under its
  root, a monorepo's components among them; the rest of the classpath is
  analyzed as dependencies. This does not decide what goes into the graph.
- **Every other file is an asset**, stored whole (`assets`: path, bytes,
  executable bit) and exported byte for byte, so an export is the whole
  project. Assets have no structure and no edges.
- **`clodolt/decisions.edn` is the decisions** (Decisions, below), and
  **`clodolt/platforms.edn` the platforms** the project is for (Platforms), and neither;
  so is a file of a kind the project declares (Kinds).
- **Dependencies are analyzed, not stored.** Which library vars are macros
  comes from the project's classpaths, analyzed by clj-kondo at import and sync: of
  each deps.edn in it, a monorepo's parts too, `clojure -Spath` with the aliases that
  only add to it, and once more with each that replaces its dependencies (as
  `:build` does). Of the jars there only those with a namespace the code names are
  looked into. Without that every library call would be an unknown macro and its
  arguments would stay literal, where no rename reaches them. A part whose
  classpath cannot be told is reported (`:libraries-unread`); the project's own
  stops the import. A project imported before its parts were asked has what is new
  by a `:reread`.
- **A branch** is addressed as `database/branch` on the connection.
- **Export lays out** with the viewer's zprint options; options that would
  change the syntax (comment wrapping, sorting map and set elements) are
  always off.
- Re-importing into a branch that has a graph is refused: matching the new
  text to the existing ids is sync's job.

## Editing through the file view

The view is a projection; editing it is sync, not truth. For now the view is a
directory: `view` writes it, you edit it, `edits` brings the edits back.
(Editing in place comes with a UI.) As in jj's working copy, **a view belongs
to a change, and sync amends it** (see Changes and rewriting).

- **A view knows its base.** Export writes the change and commit it came from
  (and the branch, when exported by one) to `.clodolt/base.edn` in the view;
  sync never stores it as an asset.
- **Sync amends the view's change**, rebasing its descendants. When the change
  is immutable (on `main`), sync makes a new change on top of it instead, and
  the view belongs to that one from then on; a branch the view was exported
  by moves along, unless it is protected.
- **A view follows its change.** When the change was rewritten since export
  (another view, a rebase, an edit), the view's edits are merged into it,
  three-way from the commit the view was exported from. A view whose change is
  gone (abandoned, undone) is refused: export again.
- **Graphs are compared, not text.** Sync builds a graph from the edited view
  with fresh ids and reconciles it with the base graph, so that what is the
  same keeps its id. Layout is never a change: a unit is unchanged when it
  prints the same as in the base view.
- **Matching**: namespaces by name, those of one name by file; files by path; a file whose path stays but
  whose `ns` name changes is a namespace rename; a file at a new path with the
  same namespace was moved; and one at a new path under a new name is the namespace
  gone that defines mostly the same names (three in five of both together), when no
  other is as like it. Vars by namespace and name; the rest are rename
  candidates.
- **Renames are inferred and applied when unambiguous**: old `foo` became new
  `bar` when the references moved (where the base had an edge to `foo`, in
  units that match, the view now has one to `bar` at the same place), or when
  its definition is the same apart from the name, and no other pairing fits.
  A rename keeps the var's id: one changed datom. Each is listed in the sync
  report and commit message; anything ambiguous is a deletion plus an
  addition, reported as such.
- **Renames cascade.** A unit whose text was not edited is kept as stored, its
  edges included; it prints the var's new name. So a rename made in the `defn`
  and some callers reaches the callers that were not edited, and sync rewrites
  those files in the view.
- **An edited unit keeps what its unedited parts meant.** Where its tree has
  the same shape as before and a symbol, a docstring or a comment still reads
  as in the base view, the stored edge is kept. So a rename reaches the
  unedited `[[link]]` in the docstring of the `defn` being renamed, and edges
  that expansion found survive a sync that does not expand.
- **Require origins** are worked out again from the reconciled graph: the
  untouched caller of a renamed var still uses its require.
- **Deleting a var that is still used is refused**, listing the uses, like a
  compile error: the graph stays consistent. A local of that name is no use of it.
- **Stale macros**: a kept unit expanded through a macro whose definition
  changed is re-resolved. Sync expands when asked (`--expand`) or when the
  branch's graph was built with expansion.
- **A view's files**: without git, hidden files are left out of a view as of a
  project, except those the branch already has (`.gitignore`, `.clj-kondo/`),
  so tool caches made in the view (`.cpcache/`) are not taken.
  A folder that becomes a view as it is has no list yet: the hidden files the
  change holds are looked for in it.
- **Library names no longer used** stay in a change's graph, as what is undone
  may name one by its id; that a view's files do not say them is no edit.

Renames through the API are exact. Renames through the file view are inferred.

## Diff and merge

Merging follows jj, not git: **conflicts are values in commits.** A merge
always succeeds and commits; what merges cleanly is merged, and each conflict
is recorded in the graph with all its sides, to be resolved later, in any
later commit. Every commit stays a valid graph.

- **The merge is computed on the graph**, three-way, from the merge base and
  both branches (they share ids), and committed with both as its parents.
  The merge base is the nearest commit both descend from; of several, the
  latest.
- **The unit is the unit of merging.** A unit changed on one side only takes
  that side; changed on both sides, differently, it is a conflict. A merge holds as many conflicts as units in
  conflict; they are resolved one by one.
- **Conflicts**:
  - *unit*: both sides changed a unit, or one deleted it while the other
    changed or still uses something it defines (the var stays alive);
  - *rename*: both sides renamed a var, differently;
  - *name clash*: both sides added a var of the same name to a namespace (two
    vars: the second is renamed with a marker until resolved);
  - *order*: both sides moved a definition within its file, to different places. It
    stands where ours has it; the conflict says what each side has it after.
    Definitions moved together are one conflict. Moved to two files it is a *unit*
    conflict;
  - *asset*: both sides changed a text file (git-style markers in it); a
    binary file keeps the target's version, reported;
  - *decision*, *entity*, *kind*: both sides wrote one thing of it (Decisions, Kinds).
- **In the view**, a conflict is written with markers inside comments, so the
  file still parses, base included:

  ```clojure
  ;; <<<<<<< conflict 3f2a: main
  (defn f [] 1)
  ;; ||||||| base
  (defn f [] 0)
  ;; ======= feature
  (defn f [] 2)
  ;; >>>>>>> conflict 3f2a
  ```

  Sync resolves a conflict once its markers are gone; the text left there is
  what it becomes. A branch with conflicts can be exported, synced and merged
  further; its conflicts go along.
- **Repairs, automatic and reported**: a require one side dropped while the
  other's code still uses its alias comes back; require origins are worked
  out again; units resolved against what the other side changed (a macro, a
  var turned macro) are re-resolved.
- **Stale uses are told, not recorded.** One side changes what `f` takes, the
  other adds a call to `f`: other units, so no conflict, and yet the call was
  written for the old `f`. `stale-uses` (`:stale-uses` in the API) finds the uses
  one side added of what the other changed, saying whether its arguments or
  only its body are others. It may be fine, so nothing is recorded in the
  commit; it is worked out from the two parents, and gone once the use, or
  what it uses, is edited in the merge. A rebase merges too,
  what the change did with what it sits on now, whether asked for or because
  a change under it was rewritten: its version before, which is never
  deleted, tells what it sat on. The versions compared are those that got
  here earlier, and a use counts as written on what the change sat on when it
  first held it, so undoing a rebase leaves none; one done on another
  machine is not known here.
- **A merge is a change with two parents** (jj's `jj new a b`); a branch is
  pointed at it by an effect after. Rebasing across a merge
  merges its new parents and carries over what the merge commit changed from
  the merge of its old parents.

## What a change affects

`affected` (`robertluo.clodolt.affected`, of code `robertluo.clodolt.clojure.affected`; `:affected` in the API) compares two
graphs and follows the edges of the later one back from what differs: what
changed, what uses that, what uses those, and which test namespaces are among
them.

- **How a unit changed decides how far it reaches.** A rename reaches
  nothing, since every use follows it; nor does a doc, a comment or a
  spelling, nor a definition's examples (`:examples`). Other arguments, or another body, reach every user. An added
  definition is used only by what changed too.
- **`:arguments` is what a caller must pass**: arities, the keys taken apart, a
  record's fields. A positional argument's name is none of theirs.
- **A part reaches the whole's users**: a method those of its multimethod; a
  record, a type or an extension those of the methods of the protocols it
  names.
- **A name resolved to nothing counts as a use of what it may name**, as it does
  for what tests reach (Tests): one in a macro that is not expanded, above all.
  What lists a namespace it names (`(ns-interns 'a.b)`) uses what is in it; when
  it is after `:examples`, only the definitions that have some.
- **It is nearly all that is affected, and more than that.** It does not know of
  a var looked up by a name that is made, a `reify`'s protocol, nor what an EDN
  file or other file is for. So a test it does not name may still fail: run all
  before a merge.
- **Measured** on this project (2027-01-01): 529 tests ran with each method telling
  when it was called, and what ran each of 2,119 functions was compared with what
  another body of it is said to affect. Of the tests that run a function 99.93% are
  told, and all of their namespaces: the 44 pairs missed are of fixtures. It tells
  of more: 37 tests in the middle where 9 run it, in `core` 129 where 20 do. What
  tests start in other processes was not followed.

- **It says which decisions to read again**: those about a var, or a
  namespace, whose doing changed or that is gone. So it does for what is of the
  project's own kinds (`robertluo.clodolt.mentions`), the sections of its docs say. A
  text that only names a namespace is told of when that is gone, not for all that is in it.

## Tests

A test is a `deftest`, a definition like others, or the examples a definition
gives of itself. `tests` (`robertluo.clodolt.clojure.reach`) says of each what its result
follows from, so that a result can be kept with the code it is of, not with a
commit.

- **Examples** are metadata, {[argument …] what is returned}:

      (defn split-name
        "\"a.b/c\" -> [\"a.b\" \"c\"]"
        {:examples {["a.b/c"] ["a.b" "c"], ["c"] [nil string?]}}
        [s] …)

  They are code, so what they name are edges and a rename follows. They tell of
  the definition and are no part of it: who uses it is not affected by them, and
  their key is their own. An input and what is returned can only be said of what
  is pure; `:impure` on such a test says it is not. A `deftest` is for what takes
  several steps, for made-up trials, and for whether things are connected.

- **In a conditional** at the top of a file, `#?(:clj (deftest …))`, a test, or a
  definition with examples, is part of the unit above it (Units), and is told of
  under its own name. What the unit asks of the world is what
  all that is in it does, each definition by its own mark.
- **On each platform** the project is for (Platforms) that reads it, a test is told of
  once, with a key of its own. One that none takes is told of too, `:nowhere?`.
- **The key** is the hash of the platform, of all the code a test reaches, by names, and
  of the deps.edn and data_readers files (for babashka bb.edn too, for ClojureScript
  package.json). How code reads is not in it. The same key is
  the same result: in another change, after a rebase or a merge, elsewhere.
- **Reached is never less than run.** A wrong "passed" is worse than a test run
  again, so what the graph does not resolve counts as a use of what it may
  name: a bare name that nothing in the definition binds, and any name inside a
  macro of the project's, a library's call, `thrown?` or a method's body. With a
  multimethod come its methods, with a protocol what implements it, with a
  namespace its methods for a library's. `reach-traced-test` runs core's own
  tests with every function telling when it is called, and compares.
- **Code is pure unless known not to be.** It asks the world when it calls what
  `reach` lists for the platform (files, processes, threads, the clock, chance, code
  found by name, a global `atom`), or when its name is marked: `(defn ^:impure send [x] …)`,
  for a library's or Java's doing that cannot be seen. Whatever reaches it is
  impure with it, and needs no mark. What is in a `(comment …)` or after `#_` never
  runs, and says nothing. `^{:impure false}` says that what is under a
  definition does not count, its answer being always the same. A new id
  (`random-uuid`) is not chance: no code may go by what it is.
- **A forgotten mark is the danger**: a library is taken to be pure where
  nothing marks its caller. `libraries` lists those, to be looked through once,
  and when there is a new one.
- **Made-up trials** (test.check) are `:chance?`: such a result is of its seed.

Core only tells; `robertluo.clodolt.runtime/test-results` runs them and keeps what they come to (ai.md, section 11).

`untested` says what no pure test reaches: that logic nothing checks, for a test that
asks the world only shows that things are connected. What asks the world itself is
told apart (`:impure? true`): it should hold no logic. Reaching is not calling, so
what is listed is surely not tested, and what is not listed may not be either.
Left out are the namespaces of tests, with all in directories that are there for
them, and ClojureScript.

## What nothing uses

`unused` tells the definitions nothing uses: those not reached from what runs by
itself. That is

- forms run as a file is loaded, and methods and extensions of what is a library's,
- files of data that name code (`deps.edn`),
- the functions of the project's views (views.md),
- `-main`, and what is marked `^:export`.

A definition only used by one that is unused is told too, with `:by`: those without it
are where to begin, and the others go with them. A method is used when its multimethod
is, an extension when its protocol is. To require, refer or declare a name does not use
it, nor does a test (`:tested? true` says one does), a doc or a ticket.

- **It is told of a change** as `untested` is: what it left without a use, or added
  without one. With no base, all there is.
- **What may be a use counts**, as in What a change affects. So what is told is named by
  nothing, and more may be unused.
- **A public one may be there for others**: the graph is one project's. `:private? true`
  are those that are not.
- **What it does not see**: a name made as the code runs, or in a string, such as the
  namespace in `:main-opts`; nor what is called of a namespace that code only names
  whole (`'a.b`).

## Decisions

A decision (`robertluo.clodolt.decisions`; `:decisions` in the API) is why the
code is as it is, kept with it: a name, the reason, the vars and namespaces it
is about, and, when it can be checked, a rule.

    {:name "core-internals"
     :why "Outside core, CloDolt is its gateway: what is under it may change."
     :about [robertluo.clodolt]
     :where [(uses-ns ?unit ?ns) (under ?ns "core/src/") (not (under ?unit "core/")) (not [?ns :ns/name "robertluo.clodolt"])]
     :enforced? true}

- **It is code's equal**: in the graph and in the id of a commit, branched,
  compared and merged with the code. What it is about is edges, so a rename
  needs no edit; what is deleted falls out. Merged attribute by attribute; one
  both sides wrote is a conflict, ours standing; one deleted on one side and
  written on the other stays.
- **A rule is a query for what must not be.** What it binds to `?unit`, else
  `?var`, else `?ns` is against it. It is written with relations
  (`robertluo.clodolt.rules`): `(uses unit var)` `(uses-ns unit ns)`
  `(defines unit var)` `(requires ns ns)` `(in-ns x ns)` `(named x name)`
  `(in-file x path)` `(under x dir)` `(test x)` `(macro var)`
  `(private var)` `(external x)`; with the attributes under Storage,
  `[?ns :ns/name "a.b"]`; and with `=` `not=` `<` `>` `<=` `>=` `contains?`
  `starts-with?` `ends-with?` `includes?`, as `[(= ?a ?b)]`; under `not`, `or`
  (its branches may be `(and …)`), `not-join`, `or-join`. Nothing else: Datalog would call any function
  on the classpath, and a rule may be fetched from anyone. So it is checked
  whenever it runs.
- **A rule may have examples**, so that a wrong one is seen: a rule that finds
  nothing looks like code that keeps to it. `:reports` is code it is to find
  something in, `:passes` code it is to find nothing in; each is a vector of small
  projects, forms by file, for a rule asks where code is:

      :reports [{"core/src/a.clj" [(ns a (:require [b.git :as git])) (defn f [] (git/x))]
                 "git-interop/src/b/git.clj" [(ns b.git) (defn x [])]}]
      :passes [{"web/src/a.clj" [(ns a (:require [b.git :as git])) (defn f [] (git/x))]
                "git-interop/src/b/git.clj" [(ns b.git) (defn x [])]}]

  They are data, as EDN reads it (`(var x)`, not `#'x`), and no code of the project's:
  a rename does not reach them, as it does not reach the names in a rule. A rule that is
  not as they say is told of as one that does not run is, and an enforced one keeps a
  protected branch from moving; it is no reason to refuse a write. Merged, a rule and
  its examples may come from two sides, and are tried together.
- **A check may stand in the place of a rule** (checks.md): `:check :proofs` names a
  function that whoever runs CloDolt gives it, for what no query can tell. What it
  finds is told, and kept to, as what a rule finds; so is that it is not worked out yet.
- **Only what a change adds is told** (`violations`): what the rule finds in it
  and not in what it sits on, by the same rule. A new rule starts with what is
  there already accepted; `(violations db nil rev)` lists all of it.
- **A write is never refused for one.** Work passes through states no one would
  keep. What is refused is a protected branch moving, by hand or by a push, to
  what adds one to it that is `:enforced?`. A change may loosen the decision
  it breaks: that is in its diff, for who reviews it. Not checked: the first
  code a branch gets, and a fetch, which only follows what was accepted
  elsewhere.
- **In a directory they are `clodolt/decisions.edn`**, a vector of maps as
  above, which goes along with an export, and with Git. `clodolt check DIR`, or
  `violations` of a directory's value, reads any directory and tells all that is
  against them, in memory: for a project whose `main` moves elsewhere. As
  for any import, `a.b/c` in a file that does not require `a.b` is no reference,
  so no rule sees it; clj-kondo does. Read back, one is known
  by its name, or when only that was edited by what it says.

## Platforms

Which platforms a project is for (`robertluo.clodolt.platforms`; `:platforms` in the
API) is kept with its code too, one entity for each, known by its name: `:clj`, `:cljs`
or `:bb`, and the directories it is for when it is not for all. In a directory they are
`clodolt/platforms.edn`:

    {:clj {}
     :cljs {:in ["web"]}}

- **None declared is the JVM alone**, and any declared is the whole list.
- **One CloDolt does not run**, as `:cljr`, is kept like the others, and nothing is run
  for it.
- **Merging has no conflict.** What either side added is there; one deleted on one side
  and changed on the other stays; where one side says all code and the other some, it
  is all. When what the two sides took out leaves no directory, what either has left
  stays, since none would be all code.
- What it decides is which tests run where (Tests; platform-tests.md, being built).

## Kinds

A project declares kinds of things of its own (`robertluo.clodolt.kinds`; `:kinds` in
the API), tickets say, and keeps those things with its code: in the graph, in the id of
a commit, in every change as it was then.

    {:tickets {:ticket/title  {:type :string :required? true}
               :ticket/state  {:type [:enum :open :closed]}
               :ticket/labels {:type :string :many? true}}}

- **A kind is a name and its attributes**, which share a namespace no other kind has,
  and none of CloDolt's own. A type is `:string`, `:text`, `:int`, `:double`, `:boolean`,
  `:keyword`, `:inst`, `:uuid`, `:data`, `[:enum keyword …]` or `[:ref …]`. An entity is known by `id` in
  that namespace (`:ticket/id`), a UUID made for it.
- **Every entity fits its kind**, in every change: that is checked when either is
  written, after a merge, and when a commit comes from elsewhere. So a kind may be
  given more attributes, or be changed in any way that leaves what there is of it as
  it is; else the write is refused. In one transaction the entities may be changed
  first. A kind with entities is not deleted.
- **An entity may refer to code and to other entities.** `[:ref :var/id :ticket/id]` is
  a reference to a var or a ticket, `{:var/id id}` say; there are `:var/id`, `:ns/id` and
  the id of any kind, the entity's own too. It is to the thing, not to its name, so it
  follows a rename or a move, and is found from either end (`:mentions`).
  - What is referred to is there, in every change. Deleting it takes the reference out,
    which the diff of that change says; so no reference is `:required?`, and none keeps
    code from being deleted.
  - It is the project's own: a library's vars are in the graph only while code uses them.
- **A `:text` may name code** (`robertluo.clodolt.prose`). A name between backticks,
  alone there, is a reference to the thing: `a.b.util/helper`, `util/helper` where one
  namespace of the project ends so, or `a.b.util`. So a rename reaches the text, and
  `:mentions` finds it from the code.
  - What is short stays short, unless that would name another too. A bare `helper` is a
    word, and so is what is fenced, a library's, or nothing's.
  - Code that a text names may be deleted: its name stays, as text.
  - What a text names that is nothing, as it says `util/gone` where `util` is a namespace
    of the project, is told: `dead-names`, `:dead-names` in the API, `clodolt check`.
    It is worked out when asked, so what was so before is found too.
  - A name is looked up when the text is written. What something is called only later is
    found when the text is written again, or by a `:reread`.
  - In the graph, and to a merge function, it is a vector of strings and links.
  - A text both sides wrote is merged by its blocks (`robertluo.clodolt.paragraphs`): a
    paragraph, an item of a list, a row of a table, or what is fenced, whole. What both
    added at one place is there, ours first. The text is a conflict, whole, where both
    wrote one block, one wrote or moved what the other took out, both moved one to
    different places, or the blocks together would read as others.
- **A `:data` is any plain value** (`robertluo.clodolt.data`; data-attributes.md): maps,
  vectors and sets of strings, numbers, keywords and the like, read back equal. What is no
  such value is refused, with its place. It is one value, opaque to code: nothing in it is a
  reference. Equal ones are written alike, since a commit's id is a hash of them. It
  is merged by its parts (`robertluo.clodolt.parts`; data-attributes.md, 4).
- **Files may be the entities** (`robertluo.clodolt.formats`; formats.md). A kind with a
  `:kind/format`, `{:markdown ["README.md" "docs/*.md"]}`, has the files there, of that
  format, each an entity with its parts, of a second kind, `:kind/part-of` the first. Both
  have the attributes the format says. In a glob `*` is within one name, `**/` any directories.
  - In a directory each is its file, byte for byte; `clodolt/pages.edn` says the kind only.
  - A file the format does not read, or that is not UTF-8 or may be run, stays an asset. One
    written there later, as an asset, becomes an entity.
  - Deleting the kind makes them assets again, with the text they have then.
  - In a file brought back from a directory a part is known by its title, its text or its
    place (formats.md, 4); what was known by other than its title, or in another file, is told.
  - A conflict of a part is in its file, both sides and the base between markers in
    comments; one of the file itself, its path say, is a line before it. While they are there
    it is open, and what is between them is not read; it is resolved when they are gone.
  - A merge gives each part one file, and each file a path of its own (formats.md, 5).
  - An edit after which the file would not read as the entity says, a heading in the text of
    a section say, is refused.
  - Where a program was not given the format, they are read as any entities are; what
    needs the files, or would write such an entity, is refused.
- **Several values are a set, or in order**: with `:many? true`, `:ordered? true` says that
  their order counts, of a list of references too. Each is there once.
- **It belongs to a change**, as code does: a branch may have a kind, or an attribute,
  that another has not. What should not follow the code is kept on a branch of its own.
- **Merging is attribute by attribute.** An entity deleted on one side and changed on
  the other stays. What both sides wrote differently is as the attribute's `:merge`
  says, else a conflict, ours standing, with the entity as each side has it; taking a
  side takes the attributes in conflict, and leaves the others:
  - `:union`, which `:many?` values are merged by anyway: what either side added is
    there, what either took out is not;
  - `:ordered?` ones too, and their order (`robertluo.clodolt.clojure.lists`): what one side added
    is after what it stood after there, ours first where both added at one place, and
    what one side moved is where it moved it. One that both moved, to different places, is
    a conflict, ours standing with all else merged;
  - `:max`, `:min`, of an `:int`, `:double` or `:inst`;
  - `[:furthest :open :fixed :closed]`, of keywords: the one that comes last there. One
    not in the list, or taken out on a side, is a conflict.
- **A kind may have a merge function**, `(fn [base ours theirs] …)`, for what no rule
  of one attribute says. It is asked for an entity both sides wrote differently, `base`
  being nil where both made it, several values being sets; it answers a map of the
  attributes it decides, nil for none:

      (fn [base ours theirs]
        {:ticket/votes (- (+ (:ticket/votes ours 0) (:ticket/votes theirs 0)) (:ticket/votes base 0))})

  What it does not mention is merged as above, so it may leave a conflict be. Where it
  fails, or answers what the kind may not have, the entity is merged as without it, and
  what both sides wrote differently is a conflict that says why.
- **It can only answer** (`robertluo.clodolt.functions`): whoever may write a change may
  write one, elsewhere too, and merges run it. It is kept as text and interpreted (SCI),
  with `clojure.core`'s pure functions, `union`, `intersection`, `difference`,
  `starts-with?`, `ends-with?`, `includes?`, `blank?`, `lower-case`, `upper-case`,
  `trim`, and no other: no Java, no files, no clock, no chance, no `for` nor `#()`. What
  it does is counted, not timed, so it answers alike on every machine, or is stopped.
- **Kinds are merged too**, `:type`, `:required?`, `:many?` and `:merge` of an attribute
  each by itself, and what both added to an `:enum` is all in it. One of them written
  differently on both sides is a conflict of the kind, ours standing; so are two merge
  functions. What one side took
  out while the other used it stays: a kind, an attribute, a value of an `:enum`,
  what a `:ref` may be to. So
  that every entity fits still:
  - what an entity of the other side lacks is not required any more, a conflict of the
    kind;
  - a value the merged kind has another type for is out of its entity, a conflict of the
    entity.

  Taking a side is refused while what there is does not fit it: write that first, in the
  same transaction if need be.
- **Refused is only a merge of two namespaces**: a kind whose attributes are in one here
  and in another there, or two kinds both declared in one.
- **In the database they are attributes like CloDolt's own**, so Datalog joins them
  (Storage).
- **In a directory each kind is a file**, `clodolt/tickets.edn`, that says what it is and
  all there is of it, which goes along with an export, and with Git:

      {:kind/name :tickets
       :kind/attributes {:ticket/title {:type :string :required? true} …}
       :entities
       [{:ticket/id #uuid "…"
         :ticket/about [a.util/helper]
         :ticket/title "Crash"}]}

  - A file there that has a `:kind/name` is a kind; another is data of the project's, and
    may not be where a kind declared has its own.
  - A `:text` is a string there, the names in it as they are now.
  - What is code is told by its name, so another project that reads it finds its own. Read
    back, a name the code had before is still what it was. A name that is nothing's is
    refused.
  - An entity written without an id is a new one. One that is not there any more is
    deleted, and so is a kind whose file is.
  - A conflict is a comment before what it is about, resolved by deleting it.

## Changes and rewriting

CloDolt's history follows jj: work happens in **changes**, which are
rewritten freely until they are published, and rewriting a change rebases
everything built on it. CloDolt is used as an API (`robertluo.clodolt`); the
`clodolt` command is a thin layer over it.

- **A change keeps its id while its commit is rewritten.** A rewritten commit
  keeps its author and date. Change ids are written with the letters k–z, so
  they never read as commit ids.
- **A commit is a small record**: the snapshot holding its code (see
  Storage), its parents in order, its change, description, author and date.
  Its id is a hash of all that, so the same commit made twice is one.
  Describing a change, or rebasing one over the same code, writes no code.
- **Revisions** are branches, change ids or commit ids, or prefixes of them.
- **Visible changes** are those some branch reaches. A change no named branch
  reaches is kept by a hidden branch, `clodolt/change/<id>`, managed by
  CloDolt. Hidden branches are
  ordinary branches, so the operation log and undo cover them.
- **Immutable** are the commits a protected branch (`main` by default, the
  repo's `:immutable`) reaches: they cannot be rewritten,
  and a protected branch only moves forward. Work happens in changes above
  `main`; pointing a branch at them publishes them by moving `main` up.
- **What is done to changes** is effects as data (api.md, In process): made (one
  parent, or two for a merge), their code written (the result must be a
  consistent graph, checked before it is stored), described, abandoned
  (children move to the parent), squashed (into the parent, descriptions
  joined), rebased; branches pointed and deleted (their changes stay visible).
  A transaction is one operation: all or nothing, undone as one.
- **Automatic rebasing.** Rewriting a commit rebases every visible commit
  descending from it, in order: when its new parents have the same content as
  the old ones (a description changed, a squash) the commit's content is kept
  as it is, without merging; otherwise what the commit changed from its old
  parents is merged onto the new ones, three-way, with conflicts as values.
  Branches on rewritten commits move to the new ones; branches on an abandoned
  commit move to its parent.
- **Conflicts flow down and are resolved where convenient**: a descendant may
  carry a conflict after a rebase; resolving it in that change (through its
  view) is an amend, which rebases what is above it in turn.

## Operation log

As in jj, every CloDolt command that moves branches is an operation, recorded
with how it moved them: import, sync, merge, undo, restore. `clodolt op log`
lists them; `clodolt undo` restores every branch as it was before the last
operation (again: before the one before it), as jj does; `clodolt op restore
<op>` restores every branch as it was after any operation. An undo is itself
an operation, so it can be restored over too.

- **Where.** In the project's database, beside the commits and the branches,
  not in the code's snapshots: undoing an operation does not undo the log.
- **Atomic.** An operation's commits, the branches it moves and its record
  are one transaction, so it happens whole or not at all. Until then what it
  does is seen by itself only; one that fails, or dies half way, leaves at
  most snapshots no commit names. Operations on a database take its lock, in
  this process and between processes, so two never interleave. One that
  moves no branch (a sync with nothing to sync) is not recorded.
- **No other way.** Branches move within operations only, so the log is
  complete: where the branches are is where the last operation left them.
- **Views after an undo.** A view whose change an undo removed is refused by
  sync: export it again. A view whose change an undo took back to an earlier
  commit merges its edits into that one, as after any rewrite.

## Storage

[Datahike](https://github.com/replikativ/datahike), in process: no server.
It replaced Dolt on 2026-12-26, for three reasons: Datalog as the query
engine, the database as a value, and being native to Clojure. A database is
a directory under `CLODOLT_DATA` (`~/.clodolt/data`), one per project. More
than one process may have it open: `clodolt serve` and the `clodolt` command
work side by side.

- **A snapshot is the code of a commit**: a database value of its own, which
  never changes (`robertluo.clodolt.store`). Snapshots share what they have
  in common, so one costs what it changes.
- **A project is a value too** (`robertluo.clodolt.value`): the Datahike value
  of its database, with what effects tried on it would add (snapshots,
  commits, an operation) held in memory. What reads a project takes one in
  place of a connection. Transacting effects makes such a value, writes its
  snapshots, then its commits, branches and record as one transaction.
- **The log** holds the rest (`robertluo.clodolt.ops`): commits, branches,
  operations and the project's settings, on Datahike's main branch. CloDolt's
  branches are entities there, not Datahike's branches: that is what makes an
  operation that moves many of them one transaction.

`robertluo.clodolt/code` answers the code of a change as a value, for
Datalog, across versions if need be:

```clojure
(require '[datahike.api :as d])
;; who uses clojure.string/join
(d/q '[:find ?ns ?name
       :where [?s :ns/name "clojure.string"] [?v :var/ns ?s] [?v :var/name "join"]
              [?u :unit/uses ?v] [?u :unit/var ?w] [?w :var/name ?name] [?w :var/ns ?n] [?n :ns/name ?ns]]
     (clodolt/code repo "main"))
;; what a change renamed
(d/q '[:find ?was ?is :in $a $b
       :where [$a ?v :var/name ?was] [$b ?v :var/name ?is] [(not= ?was ?is)]]
     (clodolt/code repo "main") (clodolt/code repo change))
```

The attributes of code (`things/schema`), each entity known by its first:

```
:ns/id        :ns/name :ns/external?
:var/id       :var/ns> :var/name :var/macro? :var/external? :var/unit>
:file/id      :file/path :file/dialect :file/ns>
:unit/id      :unit/file> :unit/pos :unit/kind :unit/var> :unit/ns> :unit/anchor
              :unit/body                      its tree, EDN
              :unit/defines>> :unit/uses>> :unit/uses-ns>> :unit/macros>>
:require/id   :require/ns> :require/pos :require/target> :require/item :require/refers>>
              :require/on :require/unless
:asset/path   :asset/content :asset/executable?
:decision/id  :decision/name :decision/why :decision/about :decision/where
              :decision/check :decision/enforced? :decision/reports :decision/passes
:platform/name  :platform/in
:kind/name    :kind/item                      a kind the project declares, EDN
:conflict/id  :conflict/kind :conflict/unit> :conflict/var> :conflict/item :conflict/units>>
                                              > a reference, >> many
```

- **A unit's tree is one value, its edges are datoms.** One entity per node
  made the corpus (4.7k units, 1.5M datoms) take over two minutes to import,
  against seconds. So Datalog reaches everything between definitions; what is
  inside a body is asked of the graph in Clojure. The edges are derived from
  the body whenever it is written, never written apart from it.
- **The entities of a project's kinds** have that kind's attributes, each of its type
  (`things/schema-of`): `[?t :ticket/state :open]`, a reference being one of Datahike's,
  `[?t :ticket/about ?v] [?v :var/name "parse"]`. A snapshot has those of its own
  change. One is retyped only once nothing has it.
- **Edges are checked by CloDolt** before a snapshot is written
  (`things/check`), and names are unique where they must be. Datahike does
  neither: it takes a reference to nothing, and retracting an entity silently
  drops the references to it.
- **Ids** are UUIDs. A snapshot's is a hash of its content (`:crypto-hash?`).
- **Fractional index keys** order units and requires
  (`robertluo.clodolt.order`), so inserting one touches it alone: the keys
  stored are kept as long as the order allows, and a new one gets two random
  digits so that two branches inserting at one place rarely make the same.
- **Asset bytes** are kept once per content, beside the datoms, by hash.
- **The schema is additive**: attributes missing from an older snapshot are
  added when the next is made from it.
- **Nothing is collected.** Datahike's garbage collector knows its own
  branches only, and would take every snapshot but the last: do not run
  `gc-storage` on a project's database. Collecting is to root the snapshots
  of the commits the log names first.
- **Two parts of Datahike's API are not settled**: branching (`beta`), on
  which `write-held!` rests, and `diff` (experimental), used by
  `store/changes` alone.
- **Databases are never copied between machines.** What travels is commits
  (below), so each side may store them as it likes.

On the corpus (4.7k units, 197k nodes): an import takes ~12 s, a rename of a
var 0.2–0.4 s, a load ~0.7 s. With Dolt, 13.4 s, 11.4 s and 1.1 s.

## Other machines

Clones, fetches and pushes (`robertluo.clodolt.remote`; what they bring is
`robertluo.clodolt.exchange`'s) go through the API another CloDolt serves,
so a role there decides who may read and who may push.

- **A commit is the same everywhere.** Its id is a hash of what it says: its
  code, parents, change, description, author and date. The code counts by
  `things/id-of-sum`, a hash of all it states (derived edges left out), not by
  the snapshot's id, which depends on how the snapshot was made. The first
  commit is the same in every database, so any two share an ancestor.
- **That sum is kept up to date by difference**: each entity weighs a
  2048-bit hash, and the weights are summed, so an edit costs what it
  changes. Changing what `things/stated` answers changes every commit's id.
- **A pack** is what a commit's code changes from its first parent
  (`things/pack`): entities with their order keys and asset bytes, gzipped
  EDN. Whoever receives one makes the snapshot itself, checks it like any
  other, and refuses it unless it adds up to the id the commit names.
- **Remote branches**, `main@origin`, are where a remote's branches were when
  last seen. Only fetch and push move them, and what they reach is
  immutable: others have it.
- **Fetch** stores commits first, then moves branches as one operation, so
  one cut short goes on where it was. A local branch moves along when
  nothing was added to it here; otherwise it stays, and `main@origin` is
  merged into it like any branch.
- **Push** only moves branches forward, from where they were last seen, all
  or none. A change with open conflicts is refused.
- **What stays home**: the operation log, settings, and changes on no pushed
  branch. Undoing a push takes back what is noted here, not what the remote
  has; the next fetch notes it again.
- **Paths are checked** (`things/check`), since code now comes from
  elsewhere: none leads out of a view's directory, or into `.git`, `.jj` or
  `.clodolt`.

`clodolt serve` answers only its own machine and asks no one who they are.
To reach it from another, tunnel (`ssh -L 8080:127.0.0.1:8080 host`), or
serve `http/handler` from an application that authenticates, passing
`:headers` to `connect`; they are never stored.

As effects (`incoming` and `outgoing`; api.md, In process), a fetch is commits and one `:fetch` operation transacted here, a
push commits and one `:push` operation transacted there. A fetch's commits are
all in memory as packs, gzipped, before the first is stored.

## Roadmap for the core

### ✔ Milestone 0: a Clojure repo in a database

Built on Dolt, moved to Datahike since.

1. ✔ Syntax: rewrite-clj → whitespace-free tree with lexical leaves; printer
   with zprint layout. `parse → print → parse` is the identity over a corpus.
2. ✔ Graph in memory: analysis under the resolution rules, positions mapped to
   nodes, entities and edges, units anchored by definitions, requires with
   origin, docstring and comment links; the view printed from the graph.
   Property: `graph → view → graph` is the identity, and the view of the
   corpus re-parses to the same tree as its source (the `:require` clause aside).
3. ✔ Schema and storage. Property: `graph → database → graph` is the identity, ids included.
4. ✔ Import a directory; export a branch as a file view. Property: the export
   of an imported project re-parses to the same trees as its sources (the
   `:require` clause aside), and imports to the same graph.
5. ✔ Macro expansion in an ephemeral JVM (see Resolution). Unknown macros'
   arguments resolve where expansion says what they are; 75% of what the
   static rules left literal on the corpus.
6. ✔ Sync from the file view, with rename inference: `clodolt sync`. A rename
   made in a `defn` only is one changed datom; unedited callers follow.
7. ✔ Merge with first-class conflicts (see Diff and merge); conflicts are
   resolved in a view.
8. ✔ An operation log, with undo, as in jj (see Operation log):
   `clodolt op log`, `clodolt undo`, `clodolt op restore`.
9. ✔ Changes and rewriting, with automatic rebasing of descendants, as in jj
   (see Changes and rewriting), as an API: `robertluo.clodolt`.

Then the API in the lasagna-pattern style, schema first (docs/api.md): reads,
writes on history and on code, served over HTTP, with change paths for sync
from the operation log, live editing of a change (`:replica`), and the
directory view as a client of the API.

Reached: a Clojure repo is kept as a graph in a database, one database per
project, worked on as in jj, through a programmable API, from a directory
view or live.

Deferred: locals, node-id matching,
jolt specifics (Compatibility phase).

### ✔ Milestone 1: a web interface for people

Design and what was built in web.md. A ClojureScript client (Replicant,
lasagna-remote and lasagna-sync) served by `clodolt serve`, for one local
user:

1. ✔ Shell: build, static serving, routing, projects.
2. ✔ Browse: code rendered from nodes, namespaces, vars, files, references.
3. ✔ History: subscriptions over HTTP (`/sync`), the change graph, history
   writes, the operation log.
4. ✔ Review: diffs by entity (`:diffs` in the API), conflicts resolved.
5. ✔ Edit: structural editing of a change over its live replica, one amend
   per unit edited.

Reached: a person reads a project, works its history as in jj, reviews a
change and resolves its conflicts, and writes code in a change, in a
browser, typing nothing but tokens. Closed 2026-12-10.

Grown on the way, from trying it: two panes (the project's structure on the
left, what is chosen on the right); the history of a var, a namespace or
another file (`:history`); other files viewable (`:assets/index`); a
namespace's file shown as how it is exported, not as content; every Clojure
file in the graph, where ever it is; `:project` a collection like any other
(schema version 4).

People keep working on files too: `export`, edit, `sync` (a change of its
own when the one exported is immutable) is the file workflow, and it works
through a served API. What it lacks is next (web.md, section 10).

### Milestone 2: for AI

Done 2026-12-10, as a Claude Code mod over the API; the mod was taken out on
2026-12-29, as Mitosis, a project of its own, takes its place. What the API has from it stays (ai.md):
code as text (`:definition/code`), a change's patches (`:files/diffs`) and its tests
(`:test-runs`, `:project/directory`).

## Known gaps


- **Protocol method implementations** in `defrecord`, `deftype`, `reify` and
  `extend-*` name their method by a bare symbol the analyzer does not report as
  a use; the name stays literal, so renaming a protocol method does not reach
  them. What a method's body uses is references like any other; code read
  before that was so has them after a `reread`.
- **Renaming reaches only edges.** A literal symbol with the renamed var's name
  (inside an unknown macro's arguments) keeps the old name. A rename operation
  must report such occurrences rather than pretend it renamed everything.
- **Cost of the unknown-macro rule**, measured on the corpus (the files of this
  repo, clojure, rewrite-clj, zprint and next.jdbc): of ~32k symbols the
  analyzer resolved, 4,224 (13%) stay literal under the static rules because
  they sit in arguments of macros outside clojure.core/clojure.test.
  **With expansion, 1,048 remain** (expansion of the corpus takes ~6 s), and
  40 vars that only macros define become vars. What remains:
  - 521 went through a `:require` inside a reader conditional (`.cljc`), which
    was literal then (it is edges now; not counted again);
  - 284 name vars the corpus source does not define (clojure.core's `*out*`,
    `in-ns`, defined in Java): an artifact of the corpus holding clojure.core's
    own source;
  - 228 are not in expanded code (macros consuming them as data, a namespace
    that does not load, `gen-interface`);
  - 15 are locals or in files with errors.

## Settled details

- **Links in comments** (`;; see [[foo]]`) are edges, exactly as in docstrings.
- **`:require` is normalized**: printed from edges, one libspec per required
  namespace, in stored order, prefix lists expanded, `:require-macros` after it.
  This is the one accepted exception to syntactic fidelity.
- **Reader conditionals inside `:require`**, around it, or in an entry are printed
  around entries, neighbours in one. Where the JVM or babashka would find nothing in
  the clause, they are around the clause: both refuse an empty `(:require)`.
- **What stays literal in an ns form's requires**: an entry that names no namespace
  (`["react"]`), a conditional with a comment in it, and all of a namespace's
  `:require-macros` when one of them is no edge.
- **An alias of two namespaces** on two platforms names both in code, but none in a
  keyword (`::s/k`) or a `[[link]]`: those have one target.
- **A require that new code needs** is added for the platforms that read the code: in a
  branch of a conditional, on that branch. Code that never runs (`(comment …)`, `#_`) asks
  no other platform for what one has, nor any for a name written in full that nothing
  requires, and a `[[link]]` asks for nothing.
- **The tests of a `case`** are data, as what is quoted is: `empty?` in `(case x empty? 1)`
  names no var. A graph stored before that was so may have one as a reference; it is
  printed as written, and is data once its definition is written again.
