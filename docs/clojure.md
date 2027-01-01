# The clojure component

What knows Clojure is a component of its own, `clojure/`, and core is built on it.
It makes a graph of files, prints one, matches an edited file with what it was, and
says what uses what. This is how the rest of core that knows Clojure, its editing,
came to it too, and what core then calls.

## 1. Where it stands (2027-01-01)

- ✔ Reading, printing and matching (`graph`, `view`, `sync` and what they use).
- ✔ What uses what: `affected`, `reach`, `unused`, `excerpt`.
- ✔ Editing: `text` (a definition as text, and read from it), `edit` (a write on a graph)
  and `move`. They were core's, `api.code`, `api.edit` and `api.move`; what follows is how
  they came.

## 2. What was in the way

Editing is pure and about Clojure, but spoke the API: it took and gave the nodes of
api.md, section 6, as the graph has its own. So a definition written as text went

    text -> graph nodes -> API nodes -> graph nodes, in the graph

Reading text made the API's nodes of what it read, for the write to make graph nodes of
them again. One function, `internal`, did two things on that last
way: it translated a node's shape, and it settled what the node names: the var of a
name, how a reference is spelled, the require that asks for, the var a definition makes.
The first is the API's, the second is Clojure's.

**Measured**: the two kinds of nodes say the same. Of 4,411 forms and comments of this
repo's 3,816 definitions each was made an API node and back: 4,405 are what they were,
and the 6 others lack only the constructors of a record, which are carried over from the
definition as it was.

## 3. An open node

A node that is read and not yet in a graph is a graph node that may leave open

- `:ref-name "a.b/f"` in place of `:target-var`, a var the graph may not have yet,
- `:ns-name "a.b"` in place of `:target-ns`,
- `:new "f"`, a name that defines a var,
- `:spelling`, asked for and not yet promised.

Reading text gives these already. So there is one way in, for both:

    text      -> open nodes   the component's, `read-unit`
    API nodes -> open nodes   core's, `api.shape/open-node`: no graph, the inverse of `api.shape/node`
    open nodes -> the graph   the component's, `edit`: settles them, adds requires and vars

## 4. What goes where

| Now | Then | |
|---|---|---|
| `api.code` | `clojure.text` | all of it; `read-unit` gives open nodes |
| `api.move` | `clojure.move` | all of it |
| `api.edit`: units, namespaces, files, vars, requires | `clojure.edit` | takes open nodes, under plain keys: `{:file :follows :before :form :after}`, or `:text` |
| `api.edit`: `internal`'s shapes, `internal-require`'s | `api.shape` | |
| `api.edit`: assets, conflicts | `api.edit` | no Clojure in them |
| `defined-vars`, `definitions-by-var`, `ns-unit`, `ns-form-parts` of `api.shape` | `clojure.definition` | `shape` calls them |

Three things of core's were in the middle of it:

- **Pruning.** `finish` also took out of decisions, and of the project's own kinds, what
  names what is gone. Core does that after the write, in one place: `api.edits/edited`.
- **Where a file may not be**, beside `clodolt/decisions.edn`: core asks before.
- **Refusals** in the API's words. Only two had any: what is refused says why, `:because`,
  and core adds the API's advice, a write to use in its place. They read as they did.

## 5. What stays

The API: no name, shape, refusal's `:type` or answer of api.md changes, nor what is
stored. `api.edits/edited` is still where a write begins.

## 6. Steps

Each is a commit that works, and no step moves and changes at once.

1. ✔ **Open nodes, in place.** `api.shape/open-node`; `edit` takes open nodes; text goes straight in.
   Checked beyond the tests: every definition of this repo written back as text and as
   nodes, by the old code and the new, gives the same graph.
2. ✔ **Core's three things out** of the middle (section 4).
3. ✔ **The move** of the three namespaces, with their tests: those of `move` go whole, of
   `code` what is asked in graph nodes; those that write through the API stay.

Core was 11,212 lines after it, and 17,400 before; the component 6,307. Core called 65 of its
functions. What they became is section 7.

## 7. One public namespace

`robertluo.clodolt.clojure` is what the component offers, 43 names in place of 65, and
core calls nothing under it. `g` is a graph, `id` what the name before it says. All are
pure but for two, marked !, which run `clojure` and read jars.

**Reading**

```
graph        [sources known]             -> g          sources: [{:path :text}]
reconcile    [old new opts]              -> {:graph ..report}     old ids kept
known      ! [root sources expand?]      -> {:externals :expansion :unread}
classpath  ! [root]                      -> [entry], nil without a deps.edn
```

**Printing**

```
text         [g file-id options?]        -> a file's text
unit-text    [g unit]                    -> a definition's text, which put-unit reads back
sources      [g wanted?]                 -> [{:path :ns :units [{:id :name :kind :text}]}]
called       [g unit-id]                 -> "f"
conflict-tag [conflict-id]               -> "conflict 1a2b3c4d"
same-code?   [text text]                 -> whether they differ in layout only
keep-layout  [ours said theirs]          -> theirs, with the forms of ours as ours lays them out
```

**Looking at a graph**

```
named        [node]                      -> #{var-id} it refers to or defines
defines      [unit]                      -> [var-id]
definitions  [g]                         -> {var-id unit-id}
ns-form      [g ns-id]                   -> {:before :meta :more-meta :doc :clauses :requires-at :after}
edges        [unit]                      -> {:defines :uses :uses-ns}
check        [g base]                    -> nil, or refuses what is no graph
```

**Merging**

```
merged       [base ours theirs opts]     -> {:graph :theirs :report}, of code alone
merged-list  [base ours theirs]          -> [list clash?], of any items
```

**Writing**, each to a new graph, from open nodes or text

```
assemble     [open]                      -> g, of a whole graph of open nodes
put-unit     [g kind id v]               delete-unit      [g kind id]
put-ns       [g id v]                    delete-ns        [g id]
put-file     [g path v]                  delete-file      [g path]
rename-var   [g id name]                 move             [g id path follows]
settled      [before after]              -> after, its requires and ns forms made to fit
left-out     [before after unit-id]      -> the comments a write lost, as text
```

**Asking**

```
affected     [before after ..]           what a change reaches
stale-uses   [base ours theirs merged]   uses written for what the other side changed
stale-since  [under g versions]          the same of a rebase
entry        [g unit]                    -> {:in :name :file}
tests        [g]                         what each test reaches
untested     [g] [before after]
unused       [called g] [called before after]
libraries    [g]                         what is called of them
excerpt      [g platform vars]           what these take to run there
privates     [g]                         -> #{var-id}
holds?       [edge platform]
```

**Platforms**: `platforms`, those code runs on here, and `in-order [names]`.

### What becomes one

| now | then |
|---|---|
| 9 calls of `robertluo.clodolt.project`, for a classpath and what is on it | `known`, `classpath`: they move, with the processes they start |
| 5 of `api.unshape`, each on a part | `assemble` |
| 5 of `robertluo.clodolt.findings`, in a loop that reads old versions | `stale-since`: the loop moves; what reads a version is a function it is given |
| `parse`, `code-children` and 50 lines of `robertluo.clodolt.layout` on forms | `same-code?`, `keep-layout` |
| the ns form, and its parts | `ns-form` |
| two ways to work out requires and orders | `tidied`, which step 3 took inside |
| `refuse`, `not-found`, `file-at` | core's own, a line each |

### Steps

1. ✔ The logic that moves, in place, with its tests: `known`, `layout`, `assemble` are
   namespaces of the component now.
2. ✔ The namespace; core calls it alone; the decision `clojure-internals` says so for core too.

3. ✔ Merging, and whether a graph is one: `merged` and `check`. Core's `merge3` and
   `things/check` ask them of the code, and see to what is beside it. Five names went, which
   only these had used or are in them now.

`merged-list` is not about Clojure: units in a file and a kind's ordered attributes are
merged by the same rule, and core is built on this component, so it is here.
