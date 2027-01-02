# CloDolt API: the schema

**Status:** schema version 21, built: projects and grants (`registry`),
reads, writes on history and on code, diffs, serving over HTTP, and change
paths for sync (`robertluo.clodolt.api`; shapes in `api.shape`, writes in
`api.edits`, on code by the `clojure` component (clojure.md), the Malli schemas, read and write, in `api.schema`,
and in the `server/` component Jetty in `server`), subscriptions over HTTP
(`subscriptions`), and live editing (`live`). The web interface (web.md) is a client of it. The functions of
`robertluo.clodolt` (see data-model.md, Changes and rewriting) stay as the
lower-level, in-process layer this API is built on.

CloDolt is used as an API in the style of
[lasagna-pattern](https://github.com/flybot-sg/lasagna-pattern): one data tree
of collections, read with patterns, written through a key of its own, `{collection
{[query value] ?written}}`.
Its success depends on the schema staying stable, so this document is about
data shapes, not operations.

## 1. Principles

- **Nouns only.** The tree holds collections. A read is a pattern; a write
  is a pattern too, with a key `[query value]` in a collection: it creates
  (`[nil value]`), updates (`[query value]`) or deletes (`[query nil]`) one
  entity, and what stands at the key reads what was written, `?x` or
  `{:change/id ?id}`. It is the only key of its map. A request may hold
  several writes, one to a collection, and reads, which see what they did.
  Every write is one CloDolt operation: all or nothing, recorded in the
  operation log, undone with it; several are one as the effects of a
  `:transact` (section 4).
- **Specialized shapes, not text.** Each kind of thing has a shape of its own:
  a namespace, a var, a definition, a syntax node. Code is data: a use of a
  var is a reference to its id, never a name to look up.
- **Concepts, not storage.** The schema holds what Clojure programmers know:
  namespaces, vars, definitions, forms, files. Storage rows, node ids,
  positions, order keys and resolution internals stay out of it.
- **Identity is what survives an edit.** A change id survives rewrites, a var
  id renames, a namespace id renames. Commit hashes and paths are attributes.
- **Server, project, collections.** The root holds the projects; a project
  holds flat collections at fixed paths. Every pattern names its project:
  `{:projects {:alpha {:changes ?cs}}}`. An entity of a change carries
  `:change/id`, and is looked up with it.
- **Roles are invisible: access control is schema difference.** A caller
  gets its own tree and schema: the projects it holds a role in, each with
  the tree of its role there. A role removes what it may not reach, from
  the tree and from the schema, so a pattern reaching for it is rejected
  as one reaching for something that does not exist. Nothing is checked by
  hand that the tree's shape can say.
- **Errors are data**: `{:errors [{:code … :reason … :path …}]}`, beside the
  bindings of what did not fail. Nothing is written when any part of a
  request is not in the schema. A write answers the whole entity.
- **The schema grows, never changes.** New collections, new optional
  attributes, new node kinds are added; nothing is renamed, retyped or removed.
  Readers ignore node kinds and attributes they do not know. The root schema
  carries `:version`.

## 2. Projects and roles

```clojure
{:projects {:alpha {:project … :changes … :branches … :operations …
                    :namespaces … :vars … :definitions … :methods … :extensions …
                    :files … :assets … :decisions … :platforms … :kinds … :conflicts … :references … :files/text … :diffs …
                    :assets/index … :history …
                    :grants …}         ; an admin's tree only
            :beta  {…}}
 :registry … :admins …}                ; a server admin's root only
```

A project is one database: its code, its files, its history and its
operation log. Its name is a key of `:projects`:
lowercase letters, digits, `-` and `_`, starting with a letter. The
registry, a database of its own (`clodolt_registry`, or
CLODOLT_REGISTRY), says who holds which role in each, so every change to it
is a commit.

A caller holds at most one role in a project, and sees only the projects it
holds one in. Its root schema (`api.schema/root`, served at `_schema`)
names those projects, each with one of three fixed trees
(`api.schema/trees`); a project it holds none in is not in it, just like
one that does not exist. The schema of each collection says what keys it takes, reads and
writes alike (the key of its `:map-of`, which is beside a `:vector` in an `:or`
for a collection that is also listed whole): an `:orn`
of `:read`, `:create`, `:update` and `:delete`, those the role may do, and the
collection takes those and no others:

| Role | Its tree |
|---|---|
| reader | every collection, taking no writes |
| member | the same, its changes, branches and code taking writes; sending commits; `:operations` takes squash, reread, push and sync |
| admin | what a member's holds, protected branches writable, `:operations` taking undo and restore too (jj-exact: they move every branch); `:project` taking writes; and `:grants` |

A reader's write is outside its schema (`:schema-violation`);
a member moving a protected branch is `:forbidden` (which branches are
protected is data, not shape).

### `:project`

The project itself, a collection like any other holding one entity,
`{:project/name :project/description :project/created :project/directory
:project/test-command :project/remotes :project/trusted?}`: listed, `{:project ?ps}`, or looked up,
`{:project {{:project/name n} ?p}}`. An admin describes it with
`[{:project/name n} {:project/description d}]` and deletes it with
`[{:project/name n} nil]`: a deleted project is no one's to see, grants and
all, until a server admin restores or purges it. `:project/directory`
(where it lives on the server's machine; an import records it) and
`:project/test-command` (an argv, `["clojure" "-X:test"]` by default) are
how its tests run (`:test-runs`). `:project/remotes`, `{name {:url :project}}`,
are the projects elsewhere it exchanges changes with; the server itself never
goes there. Since `:version` 36 one may have `:kind :git`: a Git repository, with `:branches`
(a set; every branch without), `:starts` and `:failing` (git.md, The remote), and since 39
`:out`, the branches that go out, `:sent` and `:unsent`. **A project that cannot be read**, its
database damaged or gone, has `:project/unreadable`, why, since `:version` 37: what is
asked of it is an error, `:unreadable`, and the others are as they were. It is not
trusted meanwhile, and can be deleted. `:project/trusted?` is true unless the project was cloned from another
server and no one has said yet that its code may run by itself, as a view's does (views.md).
A server admin sets these, nil removes one of the first three. They are settings, outside history: undo does not touch them.

### `:grants` (admin)

Who holds which role: `{:grant/user :grant/role}`, looked up by
`{:grant/user u}`. Create grants a role to someone who holds none, update
changes it, delete revokes it. A project keeps an admin: a write leaving it
none is `:invalid-mutation`. Grants name users by `:user/name`.

### `:registry` (server admin)

Every project, deleted ones too: `{:project/name :project/description
:project/created :project/database :project/deleted?}`, looked up by
`{:project/name n}`.

| Write | Does |
|---|---|
| `[nil {:project/name n}]`, optional `:project/description`, `:project/database` (`n` by default), `:project/admin` (the caller by default) | creates project `n`: a new database with CloDolt's tables, or an existing one holding a CloDolt graph |
| `[{:project/name n} {:project/description d}]` | describes it |
| `[{:project/name n} {:project/deleted? false}]` | restores a deleted project |
| `[{:project/name n} nil]` | purges a deleted project: drops its databases |

A server admin holds no role in a project by being one: to see one, it is
granted a role like anyone.

### `:admins` (server admin)

Who is a server admin, since `:version` 34: `{:admin/user u}`, looked up by the same.
`[nil {:admin/user u}]` makes `u` one, `[{:admin/user u} nil]` takes that away. The first
is who connects first with `:founder? true`. A server keeps one: to remove the last is
`:invalid-mutation`.

### A server's own collections (server admin)

What a server holds besides, given to `connect` as `:server-collections`: `{name {:schema
:read :write}}`, beside `:registry` in a server admin's root. The `backup` component has
two, `:backups` and `:backup-files` (backup.md, Elsewhere).

### Who asks

Who a request is from is the application's to say, as an identity:
`{:user/name "ann" :user/email "ann@example.com"}` (`api.schema/identity`).
Its name finds its roles. What it writes is done on its behalf:

- a commit it makes, a new change or a merge, has it as author, name and
  email;
- a rewrite (amend, describe, rebase, squash) keeps the author, as in jj:
  the change is still its author's;
- every operation records the name of who did it, `:op/user`, so the
  operation log says who rewrote what.

## 3. Ids and values

| Id | Form | Example |
|---|---|---|
| change | string, letters k–z | `"kmoqtzuvwlxs…"` (a prefix of 12 is enough in lookups) |
| operation | string (UUID) | `"3f2a…"` |
| namespace, var, definition, method, extension, conflict | UUID | `#uuid "…"` |
| branch | its name | `"main"` |
| file, asset | its path, relative to the project root | `"src/a/core.clj"` |

A list is answered lazily: a pattern that takes a part of one has no more of it worked
out, or sent, than that (since `:version` 30; a list is a sequence, not always a vector).

```clojure
{:operations [(?x* :take 20) ?_*]}                 ; the first 20
{:operations [(?_ :skip 20) (?x* :take 20) ?_*]}   ; the next
{:diffs {{:change/id c} {:diff/entries [(?x* :take 50) ?_*]}}}
```

How many a list has, without the list, `:totals` says (since 40), of those where that is no
work: `:total/of` the collection, and what it is looked up by beside it.

```clojure
{:totals {{:total/of :changes} ?a, {:total/of :operations} ?b
          {:total/of :changes/found :change/matching "merge"} ?c
          {:total/of :diffs :change/id c :diff/units? true} ?d}}
```

Dates are `java.util.Date`, which transit and EDN carry natively (`#inst`);
asset content is bytes, which transit carries natively too, and EDN as
`#clodolt/bytes "…"`, base64, in answers and in what is sent.

## 4. History

### `:changes`

| Attribute | Type | |
|---|---|---|
| `:change/id` | change id | key |
| `:change/parents` | `[change-id]` | one, or two for a merge |
| `:change/parent-commits` | `[string]` | read-only: the parents' commits, there only when a parent is a change of several versions |
| `:change/description` | string | |
| `:change/author` | `{:author/name :author/email}` | read-only |
| `:change/date` | instant | read-only |
| `:change/commit` | string | read-only: the commit now |
| `:change/immutable?` | boolean | read-only: a protected or remote branch reaches it |
| `:change/branches` | `[string]` | read-only: the named branches on it |
| `:change/conflicted?` | boolean | read-only |

`(seq changes)` is every change some branch reaches, newest first. One that was
rewritten here while a remote's branch still has what it was is there once per
version, by its `:change/commit`, and its id looks up none. Lookups:
`{:change/id c}`, `{:change/commit c}` for the version that commit is, and
`{:branch/name b}` for the change a branch points at. A write names one version
by giving its commit's id where a change's goes, as
`[{:change/id commit} nil]`, `{:branch/change commit}`.

Some of them are `(:changes/found q)`, since `:version` 35, in the same order:
with `{:change/id c}` or `{:branch/name b}`, that change and all it sits on (nil
when it is not there); with `{:change/matching text}`, those of which each word
of the text is in the description or a branch's name, or starts the id,
whatever the case; with both, those among these. Branches move and changes come
while one watches: it is told again.

| Write | Means |
|---|---|
| `[nil {:change/parents [p] :change/description d}]` | a new change on top of `p`; two parents merge them, conflicts recorded |
| `[{:change/id c} {:change/description d}]` | describe |
| `[{:change/id c} {:change/parents [p]}]` | rebase `c` and its descendants onto `p` |
| `[{:change/id c} nil]` | abandon: children move to its parent |

Writing an immutable change is `:invalid-mutation`. Descendants are rebased
by every write that rewrites a change. An update giving both a description
and a parent is one operation. Rebasing onto two parents is not supported yet.

### `:remotes`

Since `:version` 38: how each remote of `:project/remotes` and the project are to each other,
listed, or looked up by `{:remote/name n}`. Read-only, and as of the last fetch: nothing is
asked of the remote.

| Attribute | |
|---|---|
| `:remote/name`, `:remote/url`, `:remote/project`, `:remote/kind` | as they are set; `:kind` is `:git` or not there |
| `:remote/only` | the branches it is for, a set; not there: all |
| `:remote/out` | those that go out, a set; not there: none |
| `:remote/away` | `{:why :since}`: it does not answer |
| `:remote/left` | `{branch why}`: those that cannot be followed |
| `:remote/branches` | each `{:branch/name :branch/state}`, with `:branch/here` and `:branch/there`, commits; `:branch/ahead` and `:branch/behind`, how many each has that the other lacks; and `:branch/failing`, `{:commit :why :since}`, what could not be brought, and `:branch/unsent`, `{:change :why :since}`, what did not go out |

`:branch/state` is `:even`, `:behind`, `:ahead`, `:diverged`, `:rewritten` (git.md, section 1),
`:there` (no branch of that name here), `:here` (one that goes out and is not there yet) or `:none` (never brought).

### `:branches`

| Attribute | Type | |
|---|---|---|
| `:branch/name` | string | key |
| `:branch/change` | change id | |
| `:branch/commit` | commit id | read-only: the commit it is at |
| `:branch/protected?` | boolean | read-only |

Create, point elsewhere (`{:branch/change c}`), delete (its changes stay). A
protected branch only moves forward. A branch named `main@origin` is where a
remote's was when last seen, and is no one's to write. Hidden branches are not in the schema.
A member writing a protected branch is `:forbidden`; creating one that exists
is `:invalid-mutation`. A write answers the branch.

### `:commits`

Commits as another CloDolt takes them (docs/data-model.md, Other machines).
They are for clone, fetch and push; everything else works with changes.

| Attribute | Type | |
|---|---|---|
| `:commit/id` | commit id | key: a hash of the rest, the same on every machine |
| `:commit/code` | string | a hash of all its code says |
| `:commit/parents` | `[commit-id]` | |
| `:commit/change` | change id | |
| `:commit/description` `:commit/author` `:commit/date` | as a change's | |
| `:commit/pack` | bytes | what its code changes from its first parent |

Looked up only: `{:commit/id c}` answers one with its pack; `{:branch/name b
:commit/since [c …]}` answers those `b` reaches and none of `since` does,
parents first, without packs. A member creates one, `[nil commit]`, its
parents being there: it is refused unless it is what its id says. It is on no
branch until an operation of kind `:push` moves one to it.

### `:operations`

| Attribute | Type | |
|---|---|---|
| `:op/id` | operation id | key |
| `:op/kind` | `:init :import :new :change :amend :describe :abandon :squash :reread :rebase :branch :sync :merge :undo :restore …` | `:change`: an update of `:changes` (describe and rebase, as one) |
| `:op/description` | string | read-only |
| `:op/user` | string | read-only |
| `:op/time` | instant | read-only |
| `:op/branches` | `{branch-name change-id}` | read-only: where every branch is after it |
| `:op/change` | change id | squash: the change folded into its parent; reread: the change read again |
| `:op/undoes` | operation id | read-only for undo: the operation undone |
| `:op/restores` | operation id | restore: the operation whose state is restored |
| `:op/tempids` | `{keyword id}` | answered by a `:transact` alone: what its temporary ids became |
| `:op/left-out` | `{id [string]}` | answered by a `:transact` alone: what its writes as code left out of definitions (`:definition/left-out`), by id; not there when nothing was |

`(seq operations)` is newest first. The operations that are verbs are written
here, as records of what they do:

| Write | Role | Means |
|---|---|---|
| `[nil {:op/kind :squash :op/change c}]` | member | fold `c` into its parent |
| `[nil {:op/kind :reread :op/change c}]` | member | read the code of `c` again, from what its files say, as this CloDolt reads it: the same code, with what an older one did not understand (platforms.md). Ids stay, and what only the graph knows. To have it apart, make a change first and read that again |
| `[nil {:op/kind :sync :op/change c :op/base commit :op/entities {...} :op/removed {...}}]` | member | write a directory view into `c` (below) |
| `[nil {:op/kind :push :op/moves {branch {:from commit-or-nil :to commit}}}]` | member | move branches forward to commits sent before, all or none; refused when one is no longer at `:from`. A protected branch is an admin's to push |
| `[nil {:op/kind :fetch :op/remote r :op/seen {branch commit} :op/moves {branch {:from commit :to commit}}}]` | admin | note where all branches of remote `r` are (`branch@r`), their commits sent before, and move local ones along: forward only, but for an unprotected one rewritten there with nothing added here |
| `[nil {:op/kind :transact :op/description why :op/effects [[collection query value] …]}]` | member | do these effects in order, all or none, as one operation that says why: what `transact` does in process (section 8), each effect what the role may write. Answers `:op/tempids` too. A refusal says which effect it is about |
| `[nil {:op/kind :undo}]` | admin | every branch back to before the last operation not undone yet |
| `[nil {:op/kind :restore :op/restores o}]` | admin | every branch where operation `o` left them |

A write answers the operation recorded. Operations are only created: updating
or deleting one is outside the schema (section 2), which is checked before
anything runs: a member's `:operations` takes squash, reread, push, sync and transact only.

**A view written back.** A directory view of a change is files, but what it
sends is entities: `:op/entities` holds, by collection, the entities it
holds that commit `:op/base` of change `c` (the one it was taken from; when
left out, what `c` is now) did not, `:op/removed` the ids of those it no longer holds (`:conflicts` among
them: conflicts resolved). The change gets the view as one operation:
amended with it; merged with it when the change moved since `:op/base`,
conflicts recorded in the change (labelled `change …` and `view`); or, when
the change is immutable, a new change on top holds it, and `:op/branch`,
when it pointed at it, moves along. What the view did not touch is kept as
stored. The operation answered names the change written, `:op/change`.

## 5. Code

Every entity here belongs to a change: it carries `:change/id`, and lookups
include it. Looking up `{:change/id c}` alone answers all of that change's
entities in the collection.

**Writing code.** A create's value names its change (`:change/id`); an update
or delete names it in the query. Every write amends the change, as one
operation, rebasing its descendants; an immutable change is
`:invalid-mutation`. A write answers the entity as it now is (`true` for a
delete, and for resolving a conflict). Writes keep the graph consistent or are
refused: a var still used cannot go (the message names the uses), a name
cannot be taken twice in a namespace, nor by a rename where one it refers has it, a var is defined by one definition.
Requires follow references: a reference to another namespace adds the require
it needs (aliased by the namespace's last segment, unless that alias is
taken), on the platforms that read it, and a derived require no reference needs any
more is dropped. Code that never runs, in `(comment …)` or after `#_`, makes do with a
require that one of its platforms has, and a name written in full there that nothing
requires stays as it is; a link in a docstring or a comment adds none.

### `:namespaces`

| Attribute | Type | |
|---|---|---|
| `:ns/id` | UUID | key, with `:change/id`; also `{:change/id :ns/name}` |
| `:ns/name` | string | |
| `:ns/external?` | boolean | read-only: a library's (`clojure.core`) |
| `:ns/file` | path | read-only, project namespaces |
| `:ns/meta` | node | metadata on the name, as written (`^:no-doc`) |
| `:ns/more-meta` | `[node]` | the marks that follow the first, of `^:no-doc ^:deprecated a.b` |
| `:ns/doc` | doc | see Nodes |
| `:ns/requires` | `[require]` | |
| `:ns/clauses` | `[node]` | the rest of the `ns` form: `:import`, `:refer-clojure`, `:gen-class` |
| `:ns/requires-at` | int | where among the clauses the requires print (0, first, when absent) |
| `:ns/before`, `:ns/after` | `[node]` | comments before the `ns` form; forms attached after it (`(set! *warn-on-reflection* true)`) |

A require:

| Attribute | Type | |
|---|---|---|
| `:require/ns` | namespace id | or `:require/form`, a node, for a libspec that names no namespace (`"react"`, a prefix list) |
| `:require/as` | string | optional |
| `:require/as-alias` | string | optional |
| `:require/refer` | `[var-id]` | optional |
| `:require/refer-names` | `[string]` | optional: referred names that are no known var |
| `:require/refer-all?` | boolean | optional |
| `:require/on` | keyword | optional: the branch of a reader conditional it is in, `:clj`, `:cljs`, `:bb`, `:default`, …; without it, it holds everywhere |
| `:require/unless` | `[keyword]` | optional: the branches before that one, which a platform might take instead |
| `:require/macros?` | boolean | optional: from `:require-macros` |
| `:require/options` | `[node]` | optional: other options, keys and values as written |
| `:require/origin` | `:derived` or `:explicit` | read-only: derived requires come and go with the references that need them |

Writes: create (a namespace and its file), update (`:ns/name` renames: one
row, and its file goes along where it was at the path of the old name; `:ns/doc` and `:ns/meta`, nil for none; explicit requires; clauses), delete (refused while used).

### `:vars`

| Attribute | Type | |
|---|---|---|
| `:var/id` | UUID | key, with `:change/id`; also `{:change/id :var/ns :var/name}` |
| `:var/ns` | namespace id | |
| `:var/name` | string | |
| `:var/macro?` | boolean | read-only |
| `:var/external?` | boolean | read-only |
| `:var/definition` | definition id | read-only, project vars |

Writes: update `:var/name` (an exact rename: one datom; every reference follows).
Vars come and go with the definitions that define them.

### `:definitions`

A top-level definition form (`def`, `defn`, `defmacro`, `defmulti`,
`defprotocol`, `defrecord`, …) with what is attached to it: the comments before
it, and the other top-level forms after it (`(comment …)`, `(declare …)`, a call
to an unknown macro).

| Attribute | Type | |
|---|---|---|
| `:definition/id` | UUID | key, with `:change/id` |
| `:definition/file` | path | |
| `:definition/form` | node | its name positions are `:name` nodes; nil while the definition is in conflict (its versions are in the conflict) |
| `:definition/vars` | `[var-id]` | read-only: what it defines, the primary first |
| `:definition/before` | `[node]` | comments before it |
| `:definition/after` | `[node]` | forms attached after it |
| `:definition/macros` | `[var-id]` | read-only: the macros it was expanded through, when it was |
| `:definition/code` | string | before, form and after as Clojure source, resolved as its namespace resolves it (ai.md, section 4). Derived: answered by reads of `:definitions` (not in diffs or history) |
| `:definition/left-out` | `[string]` | answered by a write of `:definition/code` alone: the comments and forms that were attached to the definition and that the code is without (below) |

`:methods` (`defmethod`, with `:method/multi`, the multimethod's var id) and
`:extensions` (`extend-protocol`, `extend-type`, with `:extension/protocol`)
have the same shape, under their own prefixes. A file's forms before its first
definition are its `:file/head`.

Writes: create (`:definition/file`, its place after `:definition/follows`, an
id of the file's order, and the form), update the form or what is attached,
delete. A `:name` node with `:name/var` keeps that var; one with `:name/new`
defines a new one. In place of form, before and after, a write may give
`:definition/code`, the three as Clojure source: read, never evaluated, into
the same nodes (a symbol is what it names in the namespace, unless a form
around it binds it); an update whose code no longer names the definition's var is refused
(a rename is a `:vars` write). As the code is the whole of it, a comment above
the form or a test after it that the code does not hold is gone: the write is done, and
its answer has them as `:definition/left-out`, to be put back if they were not meant to
go. One that was rewritten is not told: comments on a side that still has some,
forms when there are as many as before. A form that leaves a used var undefined, or whose
references do not resolve, is `:invalid-mutation`, with the places.

**An update of `:definition/file` moves the definition** to the namespace of
that file, after `:definition/follows` or, without it, before the first thing
there that uses it. Its id and its vars' ids stay, so whatever uses it, or a decision
about it, goes on doing so; what changes is how it reads:

- each use is spelled as its namespace now reaches the var, and that namespace
  requires the new one; a `:refer` stays a refer, and a full name in a docstring,
  a quoted form or an EDN file is the new full name;
- the new namespace requires and imports what the definition needs, under the aliases it
  had where those are free; requires no longer needed go;
- `::k` in the definition is written in full, so it stays the same keyword; a
  `declare` of it goes, and others attached to it stay where they were.

It is `:invalid-mutation`, saying what is in the way, when: a private var
would be used from another namespace; namespaces would depend on each other
in a circle; the name is taken there; something would be used before it is
defined; it is a `defrecord` or `deftype`, or uses the class of one in its
namespace; the files are of different dialects; or, inside a macro that is
not understood, a symbol may be the var or a local. A var looked up by a
computed name is not seen.

### `:files`

| Attribute | Type | |
|---|---|---|
| `:file/path` | path | key, with `:change/id` |
| `:file/dialect` | `:clj :cljs :cljc :edn` | |
| `:file/ns` | namespace id | read-only |
| `:file/head` | `[node]` | forms before the first definition; all of an EDN file |
| `:file/order` | `[id]` | the file's definitions, methods and extensions, in order |

Writes: create, update `:file/order` (reorder) or `:file/path` (move), delete.

### `:assets`

Every file of the project that is not code, whole.

| Attribute | Type | |
|---|---|---|
| `:asset/path` | path | key, with `:change/id` |
| `:asset/content` | bytes | |
| `:asset/executable?` | boolean | |

### `:decisions`

Why the project is as it is (data-model.md, Decisions).

| Attribute | Type | |
|---|---|---|
| `:decision/id` | UUID | key, with `:change/id` |
| `:decision/name` | string | one decision's in a change; looks it up too |
| `:decision/why` | string | |
| `:decision/about` | `[{:var/id} or {:ns/id}]` | what is gone from the change is gone from here |
| `:decision/where` | string, absent for none | a rule, its clauses as text: what must not be |
| `:decision/check` | keyword, absent for none | in the place of a rule (since `:version` 41): the name of a check the server was given, which finds what must not be (checks.md) |
| `:decision/enforced?` | `true`, absent otherwise | only with a rule or a check |
| `:decision/reports` | string, absent for none | examples of the rule (since `:version` 32): code it is to find something in, `[{path [form …]} …]` as text |
| `:decision/passes` | string, absent for none | the same, of code it is to find nothing in |

Writes: create (`:decision/name` at least), update, delete.
`{:decision/where nil}` takes the rule out, and its examples. A rule that is none is refused. It is text because a
pattern takes no variable, as a `?unit` in it would be, in a key; an effect, in
process, may hold the clauses themselves; so it is with the examples.

### `:platforms`

Which platforms the project is for (platform-tests.md). None is the JVM alone; any
is the whole list.

| Attribute | Type | |
|---|---|---|
| `:platform/name` | `:clj`, `:cljs` or `:bb`; another, as `:cljr`, is kept and ignored | key, with `:change/id` |
| `:platform/in` | `[string]`, absent for all code | the directories whose code it is for |

Writes: create, update, delete. `{:platform/in nil}` makes it for all code.

### `:kinds`, and what the project declares

Kinds of things of the project's own (data-model.md, Kinds).

| Attribute | Type | |
|---|---|---|
| `:kind/name` | keyword, `:tickets`; not a collection's | key, with `:change/id` |
| `:kind/attributes` | `{:ticket/title {:type :string :required? true :many? false :ordered? false}}` | in one namespace, the kind's; `:type` is `:string :text :int :double :boolean :keyword :inst :uuid :data`, `[:enum keyword …]` or `[:ref :var/id :ns/id :ticket/id …]`, a reference to what is known by one of these; `:merge`, which it may have, is `:union`, `:max`, `:min` or `[:furthest keyword …]` |
| `:kind/merge` | string, absent for none | a function, `(fn [base ours theirs] …)`, of what both sides of a merge wrote (data-model.md, Kinds) |
| `:kind/format` | `{:markdown ["README.md" "docs/*.md"]}`, absent for most | its entities are the files there, of that format, with the attributes it has: written without `:kind/attributes` and `:kind/merge` (data-model.md, Kinds) |
| `:kind/part-of` | `:pages`, absent for most | read only: what those of that kind, which are files, are made of; declared and deleted with it |

Writes: create, update (`:kind/attributes` is then all it has; `{:kind/merge nil}` takes
the function out), delete. An effect, in process, may hold the function as a form.

Each kind declared in any change of the project is a collection by its name. An entity has
the kind's attributes and `:ticket/id`, a UUID; several values are a vector, sorted unless they are `:ordered?`:

```clojure
[:kinds nil {:change/id c :kind/name :tickets
             :kind/attributes {:ticket/title {:type :string :required? true} :ticket/state {:type [:enum :open :closed]}}}]
[:tickets nil {:change/id c :ticket/id :t :ticket/title "Crash" :ticket/state :open}]   ; :t is temporary
[:tickets {:change/id c :ticket/id :t} {:ticket/state :closed}]                         ; nil takes one out
{:tickets {{:change/id c} ?all}}
{:tickets {{:change/id c :ticket/id id} {:ticket/title ?t}}}
{:tickets {{:change/id c :ticket/state :open} ?open}}                                    ; all that say so
{:tickets {{:change/id c :ticket/labels "ui"} ?ui}}                                      ; among several, too
```

A `:text` is written as a string. A name of the project's code between backticks in it is a
reference (data-model.md, Kinds); one that has any is told as strings and links, which have the
name as it is now, and may be written so too. Joined, with each `:name`, it is what to read:

```clojure
["Crashes in `" {:var/id v :short 1 :name "util/helper"} "` on nil"]
```

A `:data` is a map, a vector or any other plain value, and a pattern reaches into it. In a
lookup it is found by all of it:

```clojure
[:tickets {:change/id c :ticket/id id} {:ticket/learnt {:owner "a.b" :checks [{:expr "(f 1)" :is "2"}]}}]
{:tickets {{:change/id c :ticket/id id} {:ticket/learnt {:checks ?checks}}}}
```

Of many entities, `:entity/only` says what is wanted of each: attributes, and paths into
those that are data. Each is found again by the same path, `get-in`; what an entity has not
is absent, and its id is always there:

```clojure
{:tickets {{:change/id c :entity/only [:ticket/title [:ticket/learnt :checks]]} ?tickets}}
;; [{:ticket/id … :ticket/title "Crash" :ticket/learnt {:checks […]}} …]
```

In a write a path into a `:data` stands where an attribute does, and only that part is
written; nil takes it out. Places in a vector are those before the write, and the next
after its last adds one. And of any kind `:entity/was` says what was read, by attribute or
path: when it is something else by now, the write is refused (`:conflict`), and all of the
transaction with it. A nil there says that there was none:

```clojure
[:tickets {:change/id c :ticket/id id} {[:ticket/learnt :checks 0 :is] "3" [:ticket/learnt :runs] nil}]
[:tickets {:change/id c :ticket/id id :entity/was {[:ticket/learnt :checks] read :ticket/state :open}}
          {[:ticket/learnt :checks] (conj read another)}]
```

What is referred to is told by its id, `{:var/id id}`, `{:ns/id id}` or `{:ticket/id id}`,
and found from either end:

```clojure
[:tickets {:change/id c :ticket/id id} {:ticket/about [{:var/id v}] :ticket/blocks [{:ticket/id other}]}]
{:tickets {{:change/id c :ticket/about {:var/id v}} ?tickets}}                           ; by that attribute
{:mentions {{:change/id c :var/id v} ?all}}                                              ; of any kind, by any
```

The schema has them as maps of anything: what an entity is, the kind in its change
says, and a write that does not fit it is refused.

### `:conflicts`

| Attribute | Type | |
|---|---|---|
| `:conflict/id` | UUID | key, with `:change/id` |
| `:conflict/kind` | `:unit :rename :name-clash :order :decision :asset :entity :kind` | |
| `:conflict/subject` | `{:definition/id}`, `{:var/id}`, `{:decision/id}`, `{:asset/path}`, or, of what the project declares, `{:kind/name :entity/id :entity/attributes}`, without `:entity/id` for the kind itself | |
| `:conflict/sides` | `{:base :ours :theirs}` | each the side's definition (its full shape) or nil, the side's name, decision, entity or kind |
| `:conflict/definitions` | `[{:definition/id}]`, of `:order` only | what both sides moved, together; each of `:conflict/sides` is what the first stands after there, `{:definition/id}`, nil when it is the first |
| `:conflict/labels` | `{:ours :theirs}` | |
| `:conflict/paths` | `[[:ticket/learnt :checks 1 :is]]`, absent otherwise | where in a `:data` attribute both sides wrote something differently, the attribute first, as `get-in` takes it on the entity as it is with ours standing |
| `:conflict/error` | string, absent otherwise | why the kind's merge function decided nothing |

Writes: update `{:conflict/take :base|:ours|:theirs}` resolves a unit,
rename, order, decision, entity or kind conflict with that side (a side that deleted the definition deletes
it); delete resolves with the subject as it is now (write it first: a unit
conflict whose definition has no form yet is refused). Name clashes and asset
conflicts are resolved by delete, once their subject is as wanted.

### Derived, read-only

| Lookup | Answers |
|---|---|
| `:references` `{:change/id :var/id}` | where the var is used: `[{:reference/in key :reference/count n}]`, `key` naming a definition, method, extension, namespace (`{:ns/id}`) or file head (`{:file/path}`) |
| `:files/text` `{:change/id :file/path}` | the file as printed, for display |
| `:history` `{:change/id :var/id}`, `{:change/id :ns/id}`, `{:change/id :asset/path}` or `{:change/id :entity/id}` | the item's history as seen from the change: `[{:history/change :history/base :history/description :history/author :history/date :history/entries}]`, newest first, one per change before it (itself included) whose diff touched the item, with those `:diffs` entries about it. A var's are its own and its definition's (a multimethod's methods, a protocol's extensions); a namespace's are its own, its file's, its vars' and the units in its file; another file's are its own; `:entity/id` is the id of one of a kind the project declares. A commit's diff is computed once and kept |
| `:assets/index` `{:change/id}` | the change's assets without their content, by path: `[{:asset/path :asset/size :asset/executable?}]`, size in bytes |
| `:evals` `{:change/id}` (of the `runtime` component), with `:eval/ns`, `:eval/code`, `:eval/pattern`, `:eval/platform` (`:clj`, the JVM, by default, `:bb`, babashka, or `:cljs`, ClojureScript in Node), `:eval/most-chars` (4000 by default, 1000000 at most), `:eval/fresh?` and `:eval/timeout-ms` (120000 by default) | what `:eval/code` answers in namespace `:eval/ns` of the change, its code running as the graph has it (a member or admin; section 8, Running code): `{:eval/change :eval/commit :eval/platform :eval/value :eval/out :eval/loaded :eval/again :eval/restarted}`, `:eval/value` printed, whole; in place of one that is too big, and of such an `:eval/out`, `:eval/too-big {:eval/value :eval/out}`, the shape of each, printed: the code did run, and is to be asked for what is wanted of it (ai.md, section 10); with `:eval/pattern`, a lasagna pattern as text, a map of what its variables take of the value (ai.md, section 10); in its place `:eval/unmatched {:eval/message :eval/path :eval/found}`, the value is not as the pattern says, `:eval/failed [{:eval/name :eval/unit :eval/line :eval/message :eval/type}]`, definitions that do not load, `:eval/refused`, when the code would define something, or `:eval/thrown {:eval/message :eval/type :eval/data :eval/at [{:eval/name :eval/unit :eval/line}]}`. Without `:eval/code` the namespace, or all, is loaded only. Four run at a time. Not told by `watch`: asking runs it |
| `:test-results` `{:change/id}` (of the `runtime` component), with `:result/only` (names), `:result/platform` (`:clj`, `:bb` or `:cljs`; all the project is for, unless said), `:result/run?`, `:result/fresh?` and `:result/limit-ms` (60000 by default) | what the change's tests come to, each `deftest` and the examples of each definition, by the code it reaches: `{:result/change :result/commit :result/passed? :result/counts {:passed :failed :kept :unknown :left} :result/by-platform {:clj {:passed …} …} :result/failed-tests [{:result/in :result/name :result/file :result/kept? :result/failures …}] :result/threw :result/nowhere :result/ignored :result/unpinned}`, a test with its `:result/platform`; `:result/nowhere` are those no platform of the project's takes, `:result/by-platform` is there when they run on several, `:result/ignored` platforms it is for that nothing runs on here. To look runs nothing, and a reader may; with `:result/run? true` those `:unknown` are run (a member or admin). `:left` counts the tests that ask the world, which `:test-runs` is for. A test that passed is only counted; `:result/passed?` is absent while none failed and some are unknown. In place of `:result/failures` a test may have `:result/failed` (a definition does not load), `:result/late` or `:result/ended`. ai.md, section 11 |
| `:excerpts` `{:change/id :excerpt/of [var-id]}` (of the `web` component) | what these definitions take to run in a browser (views.md): `{:excerpt/change :excerpt/namespaces [{:excerpt/ns :excerpt/units [{:excerpt/unit :excerpt/name :excerpt/text}]}] :excerpt/outside [{:excerpt/name :excerpt/by [name]}]}`, they and what they reach as ClojureScript reads it, each namespace's `ns` form first, with the requires still needed; `:excerpt/outside` is what is used of libraries and of the language, and by which of them. In process it is `(clodolt/excerpt db rev names platform)` |
| `:test-runs` `{:change/id}` (of the `runtime` component), with `:test/namespaces`, `:test/run?` and `:test/wait-ms` | the run of the change's tests kept for its commit and namespaces, or nil: `{:test/change :test/commit :test/namespaces :test/state :test/started :test/finished :test/passed? :test/exit :test/counts {:tests :assertions :failures :errors} :test/failures [{:test/var :test/kind :test/file :test/line :test/message :test/expected :test/actual}] :test/output}`, or `:test/error` when it could not run. `:test/run? true` starts one when none is kept (a member or admin; `:not-found` when the project has no directory); `:test/wait-ms` waits that long at most for it. The project's test command runs in a directory holding the commit's files, its deps.edn resolving as in the project's directory; failures are read from what clojure.test printed, in the printed files' lines |
| `:files/diffs` `{:change/id}`, with `:diff/base` (another change) and `:file/path` (one file) | the files whose text the change changed from its first parent (or from `:diff/base`), by path: `[{:file/path :diff/status :text/old :text/new}]`, a text absent on the side without the file; another file's bytes that are no UTF-8 text are `:file/binary? true` instead. Only files whose file, units or requires changed, or that print a renamed var or namespace, are printed to be compared; kept per pair of commits |
| `:entities` `{:change/id}` | all there is of the project's own kinds, whichever: `[entity]` |
| `:mentions` `{:change/id}` with `:var/id`, `:ns/id` or a declared kind's id, `:ticket/id` | what of the project's own kinds refers to it: `[{:mention/kind :tickets :mention/attributes [:ticket/about] :mention/entity entity}]`; nil when it is not there |
| `:affected` `{:change/id}`, with `:diff/base` (another change) | what the change has different from its first parent (or from `:diff/base`), and what in it depends on that: `{:affected/changed :affected/direct :affected/reached :affected/tests :affected/decisions :affected/entities}`, the first three `[{:affected/in key :affected/name :affected/file}]`, `key` as in `:references`, or `{:asset/path}`. `:affected/changed` says `:affected/how` (`:added :removed :renamed :arguments :body :examples :requires :text`), `:affected/direct` which of the changed it `:affected/uses`; `:affected/tests` names test namespaces, those with a test for a platform the project is for, as `:test-runs` takes them in `:test/namespaces`; `:affected/decisions`, `[{:affected/in :affected/name :affected/why :affected/about}]`, those about something whose doing changed or that is gone, to be read again; `:affected/entities`, `[{:affected/in {:section/id id} :affected/kind :affected/name :affected/about}]`, those of the project's own kinds that refer to such a thing. At least these: data-model.md, What a change affects. Kept per pair of commits |
| `:dead-names` `{:change/id}` | the names in texts of the project's own kinds that are said as those of its code and are nothing's: `[{:dead/in {:section/id id} :dead/kind :dead/name :dead/attribute :dead/names ["util/gone"]}]` (data-model.md, Kinds). Kept per commit |
| `:untested` `{:change/id}`, with `:diff/base` (another change, or nil) | the definitions no pure test reaches, new since what the change sits on (or `:diff/base`; with nil, all there are): not there before, doing something else now, or reached before. `[{:untested/in {:definition/id} :untested/name :untested/file :untested/impure? :untested/connected?}]`: `:untested/impure? true` asks the world, or uses what does; `:untested/connected? true` is reached by a test that asks the world. data-model.md, Tests. Nothing is run. Kept per pair of commits |
| `:unused` `{:change/id}`, with `:diff/base` (another change, or nil) | since `:version` 33: the definitions nothing in the project uses, that were used in, or are not in, what the change sits on (or `:diff/base`; with nil, all there are). `[{:unused/in {:definition/id} :unused/name :unused/file :unused/private? :unused/tested? :unused/by [name]}]`: `:unused/private? true` can be used from nowhere else, `:unused/tested? true` is used by tests only, and `:unused/by` names the unused that use it. data-model.md, What nothing uses. Kept per pair of commits |
| `:stale-uses` `{:change/id}`, or with `:change/with` (another change) | uses in the change written for what the used was before someone else changed it: one side of a merge added a use of what the other changed, or the change was rebased onto other code. `[{:stale/in key :stale/name :stale/file :stale/side change-id :stale/uses [{:affected/in key :affected/name :affected/how}]}]`, `:stale/side` being who added them, `:affected/how` of `:arguments` and `:body`; gone once the user or the used is edited there. With `:change/with`, what merging the two would make |
| `:violations` `{:change/id}`, with `:diff/base` (another change, or nil) | what the change adds that its decisions are against: what their rules find in it, and by the same rules not in what it sits on (or in `:diff/base`; with nil, all there is). `[{:violation/decision {:decision/id} :violation/name :violation/why :violation/enforced? :violation/found [{:violation/in key :violation/item :violation/file :violation/with}]}]`, `key` as in `:references`, or `{:var/id}`, `:violation/with` naming what else the rule bound; `:violation/error` when a rule does not run. Of a decision with a check, `:violation/check` names it, what it found may say `:violation/says`, and `:violation/state` is `:unknown` where that is not worked out yet, for the change or for what it is compared with, `:running` while it is being so. `:check/run?` `true` has it worked out (a member's; a reader is refused), once however many ask, and `:check/wait-ms` (at most 600000, 0 if absent) waits for it; a run that failed says why in `:violation/error`, and may be asked for again. Before a branch is moved, ask with `:diff/base` the change it is at: that is what the move compares with (checks.md) |
| `:diffs` `{:change/id}`, with `:diff/units?` | what the change did to its first parent: `{:diff/change :diff/base :diff/entries}`, an entry `{:diff/collection :diff/status :diff/old :diff/new}` per entity added, removed or changed (`:namespaces :files :vars :definitions :methods :extensions :assets :decisions :platforms :kinds`, and each kind the project declares), both sides in full; `:diff/base` nil for a change with no CloDolt parent. With `:diff/units? true` only the entries of `:definitions`, `:methods` and `:extensions`, which are most of a large diff, with `false` only the others |

## 6. Nodes

A node is a map with `:node/kind`, one closed shape per kind (a Malli `:multi`).

| Kind | Attributes | Written |
|---|---|---|
| `:list` `:vector` `:set` `:map` `:fn` | `:node/items [node]` | `()` `[]` `#{}` `{}` `#()`; a map's items alternate keys and values, comments aside |
| `:namespaced-map` | `:map/qualifier` (`{:map/ns "a"}`, `{:map/auto? true}` with `:map/ns` the alias as written, or `{:map/ns-ref id :ref/spelling s}`), `:node/items` | `#:a{…}` `#::{…}` `#::s{…}` |
| `:quote` `:syntax-quote` `:unquote` `:unquote-splicing` `:var` `:deref` `:eval` `:discard` | `:node/form node` | `'` `` ` `` `~` `~@` `#'` `@` `#=` `#_` |
| `:meta` | `:meta/value node`, `:node/form node`, `:meta/old-style?` | `^m form`, `#^m form` |
| `:reader-conditional` | `:conditional/splicing?`, `:node/items` | `#?( … )`, `#?@( … )` |
| `:tagged` | `:tagged/tag`, `:node/form` | `#inst "…"` |
| `:symbol` | `:symbol/ns` (optional), `:symbol/name` | a symbol that is no var: a local, a special form, data |
| `:keyword` | `:keyword/ns` (optional), `:keyword/name`, `:keyword/ns-ref` (a namespace id, for `::s/k`), `:keyword/auto?` | `:a/k` `::k` `::s/k` |
| `:string` `:number` `:char` `:regex` | `:literal/text`, as written | `"a\n"` `0x10` `\a` `#"x"` |
| `:boolean` | `:boolean/value` | |
| `:nil` | | |
| `:ref` | `:ref/var` (var id), `:ref/targets` (`{:cljs id}`, where it is another var in ClojureScript), `:ref/spelling` | a use of a var |
| `:ns-ref` | `:ref/ns` (namespace id), `:ref/spelling` | a use of a namespace as a symbol |
| `:name` | `:name/var`, or `:name/new` (a string) when writing; `:name/ns` for an `ns` form's name | where a definition names its var; prints the var's name |
| `:doc` | `:doc/segments [{:doc/text s} or {:doc/link ref}]` | a docstring; `[[links]]` are references |
| `:comment` | `:comment/text`, or, when `[[links]]` in it are references, `:comment/segments` as those of a `:doc` (since `:version` 31); `:comment/trailing?` | `; …` |

`:ref/spelling` is how a reference is printed: `:alias` (`s/join`), `:refer`
(`join`), `:qualified` (`clojure.string/join`), `:same-ns` (`f`), `:core`
(`map`). Renaming a var changes no node.

**Written nodes are exact.** A `:symbol` is never resolved: it stays a symbol
(a local, a special form, data). References are `:ref` nodes, naming their
var by id, or by qualified name (`:ref/name "clojure.core/inc"`) for a var
the change does not hold yet: a library's var is then added, a project's must
exist. `:ns-ref` likewise takes `:ref/ns-name`, a require `:require/name`.
A `:ref` without `:ref/spelling` is spelled the plainest way that works
(`:same-ns`, `:core`, an existing alias or refer, else a new alias). A
`:name` node defines a new var with `:name/new`; it is a macro when the
definition's head is `defmacro`. Vars that definitions derive (a `defrecord`'s
constructors) are kept when a definition is rewritten; a new `defrecord`
written through the API does not derive them yet.

Later, as optional attributes: local bindings on `:symbol`
(`:symbol/binding`); specialized shapes of definitions (a `defn`'s arities,
params and conditions, a `defrecord`'s fields, a protocol's method
signatures).

## 7. Serving and sync

**Over HTTP.** This is the `server` component's; core has none of it, and a program that
embeds CloDolt asks its connection (section 8). `robertluo.clodolt.http/handler` is a Ring handler speaking lasagna-remote's
protocol (`POST /api` with `{:pattern :params}`, transit or EDN; the
caller's schema at `GET /api/_schema`). It takes `:identity-of`, request ->
identity (or nil): authentication is the application's. Refusals carry their
status: `:forbidden` and `:schema-violation` (a key, attribute or write the
schema does not have) 403, `:not-found` 404, `:invalid-pattern` (a value of the
wrong shape) and `:invalid-mutation` 422. A request that did some of what it
asked is a 200 with `:errors` beside its bindings.
`server/start!` serves it with Jetty on 127.0.0.1 (and, as `:web`, a Ring
handler for every path that is not the API's), and `clodolt serve
[--port p] [--user u] [--email e]` takes every request as from one user, for a server
only you reach. The served schema refers to `api.schema`'s registry
(`[:ref ::change]`), which a client needs to resolve it.

**Collections a server is given.** What is not the graph, its history or the API
is no part of core. Whoever makes a server gives it, once, what its projects are to
hold besides, wherever it is served:

```clojure
(clodolt/connect {:registry nil :user ann :collections robertluo.clodolt.runtime/collections})
;; {:evals {:schema [:map-of query answer], Malli forms
;;          :read (fn [db query] answer), db the project's value as the asker's role holds it
;;          :follows-code? true when what changes a change's code changes the answer}}
```

A project connected to in process has them too: those of the server it is connected through
(`{:project "alpha" :registry server}`), or its own `:collections`, for a program that embeds
CloDolt and serves nothing.

**Formats are given in the same way**: `:formats [robertluo.clodolt.markdown/format]`, for
a server, a project or a directory, are what the files of a `:kind/format` may be in.

**And checks**: `:checks {:proofs {:known (fn [db commit] …) :find (fn [db commit] …)}}`, for a server or a project, are
what its decisions may name (checks.md).

Collections are looked up, never written, and are in the served schema. `:evals`,
`:test-results`, `:test-runs` and the web client's `:excerpts` come this way: a server not given them runs no code, and says so by
not having them.

- **Subscriptions** (`:view` mode) read any part of the tree; over HTTP at
  `/sync` (`robertluo.clodolt.subscriptions/handler`, served by
  `server/start!`), lasagna-remote's SSE transport, the tree the caller's
  as for a pull. A project's
  operation log says what changed: `clodolt/watch` polls it (operations from
  any process, and branches moved outside CloDolt) and gives each new
  operation's paths (`api.reads/changed-paths`), as lasagna-sync's `notify`
  takes them: `[:projects p :changes]`, `[:projects p :branches]` and
  `[:projects p :operations]` when any branch moved, and `[:projects p
  <collection> {:change/id c}]` for the code of each change rewritten,
  rebased descendants included, and of each change a named branch moved to
  (`:references`, `:files/text` and `:diffs` too). `[:projects p :project]`, its
  description and settings, comes without an operation: none records them. A
  code lookup covered is one by the full change id: a subscription naming
  a change by a prefix of its id is not told.
- **Editing live** (`:replica` mode, `robertluo.clodolt.live`) works on one
  change, at `/live/<project>/<change-id>` (its full id) over Server-Sent
  Events: one sync server per change, made when its first client connects;
  who holds no role in the project finds nothing there (404). The source
  is the change's code, its collections keyed by their own id
  (`live/layout`: `:namespaces :vars :definitions :methods :extensions
  :files :assets :decisions :platforms :conflicts`, without `:change/id`). A client connects
  with `live/handlers` (an asset's bytes travel as `#clodolt/bytes`, base64),
  subscribes with `{:mode :replica}` and edits its replica; the accept
  function writes the whole change as one amend, under the API's write
  schemas: a read-only attribute (`:definition/vars`, an id) is
  `:forbidden`, a write the graph refuses `:invalid-mutation`, and either
  rolls the edit back on the client. A project's readers read only. A new
  entity's id is the client's (`:definition/id`, `:ns/id`). What a write
  changes besides, and every other operation on the change, reach the
  clients through the operation log. Bytes compare by value (lasagna-sync's
  `same-value?`): the same bytes again are no edit. Edits merge per attribute, last
  writer wins: two clients rewriting the same definition's form keep one.
- **A directory view** may be of a project served: `edits` and `view` (section
  8) take a connection to it. What was edited is matched here with the
  entities the view was taken from (renames inferred, macros expanded on the
  view's own classpath) and sent as one `:sync` operation. Text never goes to
  the server, and the server never runs a project's code (`clodolt export
  <rev> <dir> --server <url> --project <p>`; the view remembers its server).

## 8. In process: values and effects

`robertluo.clodolt` is the way in for a program; the namespaces under it are
details. A project is a value, and what is to be done to it is data:

```clojure
(require '[robertluo.clodolt :as clodolt])
(def conn (clodolt/connect {:project "alpha" :user {:user/name "ann" :user/email "ann@example.com"}}))
(def db (clodolt/db conn))                     ; the project now; it never changes
(clodolt/pull db '{:changes ?cs})              ; a project's collections, as above
(clodolt/code db "main")                       ; a change's code, for Datalog

(def effects
  [[:changes  nil {:change/id :fix :change/parents ["main"] :change/description "Rename helper"}]
   [:vars     {:change/id :fix :var/id helper} {:var/name "assist"}]
   [:branches {:branch/name "main"} {:branch/change :fix}]])
(clodolt/with db effects)                      ; what they would make of it: nothing is written
(clodolt/transact conn effects)                ; does them
;; both => {:db-before … :db-after … :tempids {:fix "kmo…"} :operation {:op/id …}}
```

- **An effect is `[collection query value]`**, a write of this schema: query
  nil creates, value nil deletes. Roles say what is taken, as over HTTP.
- **Effects are one operation**: done in order, each seeing those before it,
  all or none. A refusal is thrown, with `:type`, `:effect` and `:index`.
- **A keyword as an id is temporary**: what an effect creates, for those after
  it. `:tempids` says what each became.
  A UUID, for what is known by one, is the id it is to have.
- **Effects on one change's code that follow each other** are one amend of it:
  the graph is checked, stored and its descendants rebased once.
- **Computed from a value, checked against now**: a query may hold
  `:change/commit` (on `:changes` and code) or `:branch/commit`; when the
  change or branch is elsewhere by the time of the transaction, the effect is
  refused as `:conflict`.
- **`with` and `transact` agree but for what is made anew each time**: change
  ids, new entities' ids and dates, so commit ids too.
- **`:commits` are stored as they come**, before the rest is done: they never
  change, and nothing shows them until a branch moves to them. A transaction
  cut short, or refused, leaves those it had, so the next goes on from there.
- **A protected branch keeps to what is decided**: moving it to what adds
  something an enforced decision is against is refused, `:violations` in the
  ex-data. `(clodolt/violations db rev)` says so beforehand, of a value `with`
  answered too.
- Undo and restore are transactions of their own. `:project` takes its
  directory, test command and remotes, from a server admin; they are outside the
  history, so undo leaves them. Its description, its deletion and its
  `:grants` are its registry's: each is a transaction of its own.

**What a change holds**, for what works beside core: `graph`, `sources` (each
definition's text, as laid out in its file), `files` (all of them, by path) and
`settings` (the project's directory, test command and remotes) of a value;
`classpath` of a directory.

**A refactoring is a function from a value to effects**, to be tried, looked at, and
done like others. `move` takes a definition to another namespace (section 5,
`:definitions`):

```clojure
(def effects (clodolt/move db change "a.util/helper" "a.text"))
(clodolt/affected (:db-after (clodolt/with db effects)) change)   ; what it would touch
(clodolt/transact conn effects)
```

`squash` folds a line of changes into the one under them, as one operation:

```clojure
(clodolt/transact conn (clodolt/squash db "kmoq" "topic"))   ; all after kmoq, up to topic, into kmoq
```

It answers `{:tx-data :tx-meta}`, a `:squash` (section 5) for each change, the
newest first.

`tests` says of each test of a change what its result follows from, `libraries`
what is called that may need a mark (data-model.md, Tests):

```clojure
(clodolt/tests db change)
;; => [{:name "a.util-test/helps" :in {:definition/id …} :file "test/a/util_test.clj"
;;      :key "9f2c…" :reaches #{"a.util/helper" …}}
;;     {:name "a.db-test/connects" … :impure [{:name "a.db/open" :asks ["clojure.core/slurp"] …}]}]
```

**Running code** is a component of its own, `runtime/` (`robertluo.clodolt.runtime`).
Its `eval` loads the code of a change from the graph, writing
no source file, into a process of its own, and evaluates an expression there
(ai.md, section 10):

```clojure
(runtime/eval db change {:ns "a.util" :code "(helper 3)"})
;; => {:value "4" :out "" :loaded ["a.util"] :again [] :platform :clj}
(runtime/eval db change {})                    ; does all of it load?
;; => {:failed [{:name "a.util/helper" :id … :line 2 :message "…"}] …}
```

`db` may be what `with` answered: code is tried before it is written. The
process is kept for the next call, which evaluates only what differs, `:again`;
`:loaded` is what was loaded for this one. It answers as a new process would, and
where that is not certain is replaced by one, `:restarted` saying why; `:fresh
true` asks for that. `:platform :bb` runs it in babashka, `:cljs` in
Node (ai.md, section 10).
Over HTTP it is `:evals` (section 5),
where a server offers it (section 7).

**Backups** are of a project's value, and a database is made from one: `stored` says where
a value is kept, `connect` with `:from` makes another of it, `unsound` tells what of a
project is not there or not what its hash says. The `backup` component keeps points in time
with them (backup.md).

**Directories** are connected to like projects. What goes between the two is
effects, worked out from the values of both and data like any other:

```clojure
(def dir (clodolt/connect {:directory "/work/alpha"}))

;; a project read in: a directory that is no view yet, onto a branch without code
(clodolt/transact conn (clodolt/edits (clodolt/db dir) (clodolt/db conn)))
;; a directory made a view of a change
(clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) "main"))
;; its edits brought back, and what they changed elsewhere shown in it
(let [d (clodolt/db dir)
      r (clodolt/transact conn (clodolt/edits d (clodolt/db conn)))]
  (when-let [{:op/keys [change]} (:operation r)]
    (clodolt/transact dir (clodolt/view d (:db-after r) change {:edits-taken? true}))))
```

- The project may be elsewhere (below), but for reading one in: `view` reads the
  change there, `edits` answers one effect, done there.
- `edits` also answers a `:report`: units written, and `:besides` what else, `{:tickets
  {:changed 1 :added 2}}`, renames inferred, what was ambiguous,
  macros not expanded.
- **Effects on a directory** are on `:files` (`:file/text`), `:assets` and
  `:view`, what it is a view of. One on a file holds a hash of what the file
  held when it was read, so an edit made since is never written over: the
  transaction is refused as `:conflict`, and nothing is written.
- A directory is files: unlike a project's, its transaction can be cut short
  by a crash. What it shows is written last, so files written by then are
  edits of the view, and nothing is lost.
- What is read of a directory is its files. The project's classpath, asked
  for by `edits`, is that of the directory when it is called.

**A project elsewhere**, which another CloDolt serves, is connected to as
well. What goes between it and one here is what each has and the other has
not:

```clojure
(def origin (clodolt/connect {:url "https://code.example.com" :reach robertluo.clodolt.http/pull :project "alpha" :headers {…}}))

;; a clone: into a new project. Later on, what is new there (a fetch)
(clodolt/transact conn (clodolt/incoming (clodolt/db conn) (clodolt/db origin)))
;; what is new here (a push), then a note here of where it is there
(let [r (clodolt/transact origin (clodolt/outgoing (clodolt/db conn) (clodolt/db origin)))]
  (clodolt/transact conn (clodolt/incoming (clodolt/db conn) (:db-after r))))
```

- `incoming` moves `main@origin`, and `main` along with it when nothing was
  added here; `:report` says which. Diverged, merge: a change whose parents are
  `["main" "main@origin"]`.
- A clone is not trusted (`:project/trusted?`, section 2); a later fetch changes nothing of that.
- The first `incoming` keeps the URL as remote `origin` (`:remote` names
  another): `(clodolt/connect (get (clodolt/remotes db) "origin"))`, with
  `:headers`, which are never kept.
- **Its value** is where its branches are; commits never change, and are read
  when asked for. It is not queried or tried effects on: bring it here. Its
  connection answers `pull` and `change`, as of now.
- **Its transactions** are commits, then one effect at most: that one happens
  or not, and is checked there, by the role held there.
- Two projects here exchange changes the same way, connections to both given.
- **From a Git repository** the `git-interop` component brings them (git.md):
  `robertluo.clodolt.git.remote/start`, `fetch`, and `keep-up` for the projects of a
  server (`project-names`). It uses `commit-of`, the effect that
  stores what a folder says as a commit with an author, a date and parents given, and
  `incoming` of `{:tips {branch commit}}`, where branches are once their commits are here.

**A server** holds projects: `{:registry name}` here (nil is the configured
one), `{:url url}` elsewhere. `pull` asks it for `:projects` and, a server
admin, `:registry`; its one kind of effect, alone in a transaction, is on
`:registry`. `:founder? true` makes `:user` its admin when it has none.
To serve one: `handler` (Ring), `api` (data and schema, for lasagna-remote and
lasagna-sync), `watch` (what changed), `schema` (what a role may write).

## 9. Not in the schema

Node ids and positions, order keys, storage rows, `resolved-by` and the rest
of resolution, hidden branches, commit hashes as identity, text as a way to
write code.
