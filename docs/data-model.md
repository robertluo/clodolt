# Data Model

Design record for how CloDolt stores Clojure source in Dolt.

## Principles

- **The graph is the source of truth; source text is a derived view.** A name
  is stored once, on what it names. Every use of it is an edge to that
  definition, not a copy of its text. Renaming a var or an alias changes one row.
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
  natively. Any other macro, or a call head whose macro-ness is unknown,
  leaves every symbol in its arguments literal. Macro-ness of external vars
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
  import and thrown away after (`robertluo.clodolt.expansion`). Loading a
  namespace runs its top-level forms, so expansion is opt-in; without it the
  baseline holds.
- **No dependencies in the child.** The expander (`robertluo.clodolt.expander`)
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
- Any other top-level form (`(comment ...)`, `(set! ...)`, `(declare ...)`, a call
  to an unknown macro, a bare `#?(...)`) **attaches to the unit above it**.
- A standalone **comment attaches to the next item**; a trailing comment stays
  with the previous item.
- Anything before the first anchor (or in a file with none, such as EDN) goes
  into a synthetic **`head` unit** for the file.
- Comments left at the end of a file attach to the last unit.

## Import and export

`import!` reads a project onto a branch that holds no graph yet, as one
change; `export!` writes the file view of a change into an empty or new
directory (the API, `robertluo.clodolt`; files and views in
`robertluo.clodolt.project`).

- **What a project is**: the files git tracks or would track (`git ls-files`,
  `.gitignore` respected); without git, every file outside hidden directories.
  Paths are stored relative to the root.
- **Which go into the graph**: every Clojure file (`.clj .cljc .cljs .edn`),
  where ever it is: in the source paths or not (`.clj-kondo/` hooks and
  configs, scripts). A fact has one record, and a Clojure file's is its code:
  no Clojure file is stored as text. A namespace declared by more than one
  file is one namespace. A Clojure file that cannot be read stops the import
  (or a view's sync), naming the file and where: it is never stored as an
  asset instead, which would drop its code silently.
- **Source paths** (deps.edn's `:paths` and its aliases' `:extra-paths`, or
  `src` without a deps.edn) say which namespaces are the project's own when
  analyzing the classpath; they no longer decide what goes into the graph.
- **Every other file is an asset**, stored whole (`assets`: path, bytes,
  executable bit) and exported byte for byte, so an export is the whole
  project. Assets have no structure and no edges.
- **Dependencies are analyzed, not stored.** Which library vars are macros
  comes from the project's classpath (`clojure -Spath` with those aliases),
  analyzed by clj-kondo at import. Without it every library call would be an
  unknown macro and its arguments would stay literal.
- **A branch** is addressed as `database/branch` on the connection.
- **Export lays out** with the viewer's zprint options; options that would
  change the syntax (comment wrapping, sorting map and set elements) are
  always off.
- Re-importing into a branch that has a graph is refused: matching the new
  text to the existing ids is sync's job.

## Editing through the file view

The view is a projection; editing it is sync, not truth. For now the view is a
directory: `export!` writes it, you edit it, `sync!` brings the edits back.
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
  (another view, a rebase, `amend!`), the view's edits are merged into it,
  three-way from the commit the view was exported from. A view whose change is
  gone (abandoned, undone) is refused: export again.
- **Graphs are compared, not text.** Sync builds a graph from the edited view
  with fresh ids and reconciles it with the base graph, so that what is the
  same keeps its id. Layout is never a change: a unit is unchanged when it
  prints the same as in the base view.
- **Matching**: namespaces by name, files by path; a file whose path stays but
  whose `ns` name changes is a namespace rename; a file at a new path with the
  same namespace was moved. Vars by namespace and name; the rest are rename
  candidates.
- **Renames are inferred and applied when unambiguous**: old `foo` became new
  `bar` when the references moved (where the base had an edge to `foo`, in
  units that match, the view now has one to `bar` at the same place), or when
  its definition is the same apart from the name, and no other pairing fits.
  A rename keeps the var's id: one changed row. Each is listed in the sync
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
  compile error: the graph stays consistent.
- **Stale macros**: a kept unit expanded through a macro whose definition
  changed is re-resolved. Sync expands when asked (`--expand`) or when the
  branch's graph was built with expansion.
- **A view's files**: without git, hidden files are left out of a view as of a
  project, except those the branch already has (`.gitignore`, `.clj-kondo/`),
  so tool caches made in the view (`.cpcache/`) are not taken.

Renames through the API are exact. Renames through the file view are inferred.

## Diff and merge

Merging follows jj, not git: **conflicts are values in commits.** A merge
always succeeds and commits; what merges cleanly is merged, and each conflict
is recorded in the graph with all its sides, to be resolved later, in any
later commit. Every commit stays a valid graph.

- **The merge is computed on the graph**, three-way, from the merge base and
  both branches (they share ids), not by Dolt's row merge, which knows nothing
  of trees. It is committed as a real Dolt merge commit, both branches its
  parents, so Dolt keeps the history and finds the next merge base.
- **The unit is the unit of merging.** A unit changed on one side only takes
  that side; changed on both sides, differently, it is a conflict, even when
  the rows would have merged. A merge holds as many conflicts as units in
  conflict; they are resolved one by one.
- **Conflicts**:
  - *unit*: both sides changed a unit, or one deleted it while the other
    changed or still uses something it defines (the var stays alive);
  - *rename*: both sides renamed a var, differently;
  - *name clash*: both sides added a var of the same name to a namespace (two
    vars: the second is renamed with a marker until resolved);
  - *asset*: both sides changed a text file (git-style markers in it); a
    binary file keeps the target's version, reported.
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
- **A merge is a change with two parents**, `new!` with two revisions (jj's
  `jj new a b`); `merge!` also points a branch at it. Rebasing across a merge
  merges its new parents and carries over what the merge commit changed from
  the merge of its old parents.

## Changes and rewriting

CloDolt's history follows jj: work happens in **changes**, which are
rewritten freely until they are published, and rewriting a change rebases
everything built on it. CloDolt is used as an API (`robertluo.clodolt`); the
`clodolt` command is a thin layer over it.

- **A change keeps its id while its commit is rewritten**: a `Change-Id:` line
  in the commit message, which travels with the commit through Dolt pushes and
  clones. A rewritten commit keeps its author and date. A commit made outside
  CloDolt has a change id derived from its hash. Change ids are written with
  the letters k–z, so they never read as commit hashes.
- **Revisions** are branches, change ids or commit hashes, or prefixes of them.
- **Visible changes** are those some branch reaches. A change no named branch
  reaches is kept by a hidden branch, `clodolt/change/<id>`, managed by
  CloDolt (Dolt would collect an unreached commit). Hidden branches are
  ordinary branches, so the operation log and undo cover them.
- **Immutable** are the commits a protected branch (`main` by default, the
  repo's `:immutable`) or a remote branch reaches: they cannot be rewritten,
  and a protected branch only moves forward. Work happens in changes above
  `main`; `set-branch!` publishes them by moving `main` up.
- **Operations**: `new!` (one parent, or two for a merge), `amend!` (the
  content of a change becomes `(f graph)`; the result must be a consistent
  graph, checked by the storage's foreign keys), `describe!`, `abandon!`
  (children move to the parent), `squash!` (into the parent, descriptions
  joined), `rebase!`, `set-branch!`, `delete-branch!` (its changes stay
  visible), `transact` (several calls as one operation). Each is one
  operation: all or nothing, undone by `undo!`.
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
with the state of every branch after it: import, sync, merge, undo, restore.
`clodolt op log` lists them; `clodolt undo` restores every branch as it was
before the last operation (again: before the one before it), as jj does;
`clodolt op restore <op>` restores every branch as it was after any operation.
An undo is itself an operation, so it can be restored over too.

- **Where.** A database next to the project's on the same Dolt server
  (`<db>_ops`): a log inside a branch would be undone with it. Dolt versions
  the log itself; everyone using the server sees the same log.
- **Atomic.** Operations take a server-wide lock (`GET_LOCK`), so two never
  interleave. An operation that fails puts every branch back where it was
  (branches it created are deleted). An operation is recorded as running
  before it moves anything; one that dies half way is found by the next
  command, which puts the branches back where the last operation left them.
  An operation that moves no branch (a sync with nothing to sync) is not
  recorded.
- **Outside changes.** Every command, `op log` too, first compares the
  branches with where the last operation left them, and records any
  difference (plain `dolt` commits, branches made by hand) as an operation of
  its own, which can be undone like any other.
- **Uncommitted changes.** Moving a branch discards its uncommitted changes,
  so undo and restore refuse to move a branch that has some.
- **Views after an undo.** A view whose change an undo removed is refused by
  sync: export it again. A view whose change an undo took back to an earlier
  commit merges its edits into that one, as after any rewrite.

## Tables

The schema is `resources/robertluo/clodolt/schema.sql`; `store/migrate!`
creates it. In outline:

```sql
namespaces     (ns_id PK, name UNIQUE, external)
vars           (var_id PK, ns_id FK, name, UNIQUE (ns_id, name), macro, external,
                unit_id FK NULL)                  -- NULL for external vars
files          (file_id PK, path UNIQUE, dialect, ns_id FK NULL)
units          (unit_id PK, file_id FK, pos NULL,  -- NULL: a version a conflict holds
                kind,                             -- head ns def method extend
                var_id FK NULL, ns_id FK NULL, anchor)
nodes          (unit_id FK, node_id, PK (unit_id, node_id),
                parent_id,                        -- FK to nodes; NULL = top-level item
                pos, tag, value, ns, name, auto_resolved,
                role, target_var_id FK, target_ns_id FK, spelling,
                resolved_by,                      -- static | expansion
                trailing_comment)
derived_vars   (unit_id, node_id) FK nodes, pos, var_id FK   -- ->R, map->R
requires       (ns_id FK, pos, PK (ns_id, pos), target_ns_id FK NULL,
                UNIQUE (ns_id, target_ns_id), alias, alias_kind, refer_all,
                extra, origin, literal)
require_refers ((ns_id, target_ns_id) FK requires, pos, var_id FK NULL, name NULL)
unit_macros    (unit_id FK, var_id FK)            -- for macro expansion
assets         (path PK, content LONGBLOB, executable)  -- other files, whole
conflicts      (conflict_id PK, kind, unit_id FK NULL, var_id FK NULL, path NULL,
                ours, theirs, detail)             -- open conflicts
conflict_sides (conflict_id FK, side, unit_id FK NULL)  -- base ours theirs
```

- **Ids** are UUIDs as `CHAR(36)`, readable in `dolt diff`.
- **Fractional index keys** for every `pos` (`robertluo.clodolt.order`), in
  binary collation, so inserting a sibling touches one row.
- **Node ids** are tree order within a unit. A changed unit replaces its node
  rows; node-level matching across edits (GumTree-style) comes later.
- **Every edge is a column with a foreign key**: node targets, derived vars,
  refers, requires, a unit's var. A merge that leaves one dangling is a
  constraint violation.
- **A `:refer` name that names no known var** is kept as a `name`, not a `var_id`.
- **Asset bytes travel as hex** (`UNHEX(?)` in, `HEX(content)` out): Dolt
  (2.8.0) reports a blob column as text, so the driver reads it as a string;
  2.5.0 also refused a byte-array parameter.
- **The schema is additive**: every table is created if missing, so
  `migrate!` brings an older database up to date.
- **A literal require entry** (`#?(...)`, an unparsable libspec) and a libspec's
  other options (`:rename {...}`) are stored as the EDN of their syntax: they
  hold no edges.

### Writing

`store/save!` replaces the branch's graph whole and makes one Dolt commit
(`store/write!` writes without committing, in the caller's transaction when
given a connection: a merge commit is made that way). Unchanged rows are
written identical: ids come from the graph, node ids from tree order, and the
order keys of units and requires already stored are kept as long as the order
allows; a new unit gets a key between its neighbours, with two random digits
so that two branches inserting at one place rarely make the same key. So Dolt
records only what changed: renaming a var is one modified `vars` row, adding
a function one added `units` row. Saving an unchanged graph makes no commit.

Rows are inserted with foreign keys checked, in dependency order (a var's unit
is set once the units exist); a violation fails its statement and the
transaction rolls back. `DOLT_VERIFY_CONSTRAINTS` is avoided: in Dolt 2.5.0 and
2.8.0, rolling back after it has found a violation leaves the database failing later
large writes with "dangling ref".

On the corpus (3.5k units, 197k nodes): a save takes ~9.5 s, a load ~0.8 s.

## Roadmap for the core

### ✔ Milestone 0: a Clojure repo in Dolt

1. ✔ Syntax: rewrite-clj → whitespace-free tree with lexical leaves; printer
   with zprint layout. `parse → print → parse` is the identity over a corpus.
2. ✔ Graph in memory: analysis under the resolution rules, positions mapped to
   nodes, entities and edges, units anchored by definitions, requires with
   origin, docstring and comment links; the view printed from the graph.
   Property: `graph → view → graph` is the identity, and the view of the
   corpus re-parses to the same tree as its source (the `:require` clause aside).
3. ✔ Schema and storage in Dolt: `save!` and `load-graph`. Property:
   `graph → Dolt → graph` is the identity, ids included.
4. ✔ Import a directory; export a branch as a file view. Property: the export
   of an imported project re-parses to the same trees as its sources (the
   `:require` clause aside), and imports to the same graph.
5. ✔ Macro expansion in an ephemeral JVM (see Resolution). Unknown macros'
   arguments resolve where expansion says what they are; 75% of what the
   static rules left literal on the corpus.
6. ✔ Sync from the file view, with rename inference: `clodolt sync`. A rename
   made in a `defn` only is one changed `vars` row; unedited callers follow.
7. ✔ Merge with first-class conflicts (see Diff and merge); conflicts are
   resolved in a view.
8. ✔ An operation log, with undo, as in jj (see Operation log):
   `clodolt op log`, `clodolt undo`, `clodolt op restore`.
9. ✔ Changes and rewriting, with automatic rebasing of descendants, as in jj
   (see Changes and rewriting), as an API: `robertluo.clodolt`.

Then the API in the lasagna-pattern style, schema first (docs/api.md): reads,
writes on history and on code, served over HTTP, with change paths for sync
from the operation log, live editing of a change (`:replica`), and the
directory view as a client of the API (`working-copy`).

Reached: a Clojure repo is kept as a graph in Dolt, one database per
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

Design in ai.md. A Claude Code mod (not MCP): the model's tools are the API's
verbs (`schema`, `pull`, `write`), code is written and read as Clojure text,
each agent works in a change of its own, and a pane beside the chat shows the
changes for review:

1. **Done:** code as text in the API (`:definition/code`, `api.code`);
   `form → code → form` is the identity over this project's code, and over
   the corpus but for a reference kept qualified where a local shadows its
   name (3 of 4,377 units).
2. **Done:** the mod's tools against `clodolt serve` (`claude-mod/`), the
   system prompt section, the status line.
3. **Done:** the session's change, `/clodolt` commands, `/diff` (with the
   API's `:files/diffs`).
4. **Done:** a change per agent (`vcs.isolate`, `vcs.status`, `vcs.release`).
5. **Done:** the pane: changes, diffs, conflicts, the operation log, live.
6. **Done:** a change's tests (`:test-runs`, `:project/directory`, the `test` tool).

## Known gaps


- **Protocol method implementations** in `defrecord`, `deftype`, `reify` and
  `extend-*` name their method by a bare symbol the analyzer does not report as
  a use; they stay literal, so renaming a protocol method does not reach them.
- **Renaming reaches only edges.** A literal symbol with the renamed var's name
  (inside an unknown macro's arguments) keeps the old name. A rename operation
  must report such occurrences rather than pretend it renamed everything.
- **Cost of the unknown-macro rule**, measured on the corpus (the files of this
  repo, clojure, rewrite-clj, zprint and next.jdbc): of ~32k symbols the
  analyzer resolved, 4,224 (13%) stay literal under the static rules because
  they sit in arguments of macros outside clojure.core/clojure.test.
  **With expansion, 1,048 remain** (expansion of the corpus takes ~6 s), and
  40 vars that only macros define become vars. What remains:
  - 521 go through a `:require` inside a reader conditional (`.cljc`), which
    stays literal, so their alias cannot be printed from the graph;
  - 284 name vars the corpus source does not define (clojure.core's `*out*`,
    `in-ns`, defined in Java): an artifact of the corpus holding clojure.core's
    own source;
  - 228 are not in expanded code (macros consuming them as data, a namespace
    that does not load, `gen-interface`);
  - 15 are locals or in files with errors.

## Settled details

- **Links in comments** (`;; see [[foo]]`) are edges, exactly as in docstrings.
- **`:require` is normalized**: printed from edges, one libspec per required
  namespace, in stored order, prefix lists expanded. This is the one accepted
  exception to syntactic fidelity.
- **Reader conditionals inside `:require`** (`#?(:clj [a.b :as c])`) stay literal
  syntax for now; references that go through them stay literal too. A platform
  on the require edge comes with the Compatibility phase.
