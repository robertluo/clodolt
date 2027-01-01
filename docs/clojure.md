# The clojure component

What knows Clojure is a component of its own, `clojure/`, and core is built on it.
It makes a graph of files, prints one, matches an edited file with what it was, and
says what uses what. This is how the rest of core that knows Clojure, its editing,
comes to it too, and what core then calls.

## 1. Where it stands (2027-01-01)

- ✔ Reading, printing and matching (`graph`, `view`, `sync` and what they use).
- ✔ What uses what: `affected`, `reach`, `unused`, `excerpt`.
- Editing is in core: `api.code` (a definition as text, and read from it), `api.edit`
  (a write on a graph) and `api.move`, 2,100 lines.

## 2. What was in the way

Editing is pure and about Clojure, but spoke the API: it took and gave the nodes of
api.md, section 6, as the graph has its own. So a definition written as text went

    text -> graph nodes -> API nodes -> graph nodes, in the graph

`api.code/read-unit` made the API's nodes of what it read, for `api.edit/put-unit` to
make graph nodes of them again. One function there, `internal`, did two things on that last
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
| `api.shape/defined-vars`, `definitions-by-var`, `ns-form-parts` | `clojure.definition` | `shape` calls them |

Three things of core's are in the middle of it now:

- **Pruning.** `finish` also takes out of decisions, and of the project's own kinds, what
  names what is gone. Core does that after the write, in one place: `api.edits/edited`.
- **Where a file may not be**, beside `clodolt/decisions.edn`: core asks before.
- **Refusals** in the API's words. The component refuses with the same `:type`, in
  Clojure's words: "`greet` is no longer named by its definition". Where the API has
  advice, a write to use in its place, core adds it, by a key of what was thrown.

## 5. What stays

The API: no name, shape, refusal's `:type` or answer of api.md changes, nor what is
stored. `api.edits/edited` is still where a write begins.

## 6. Steps

Each is a commit that works, and no step moves and changes at once.

1. ✔ **Open nodes, in place.** `api.shape/open-node`; `edit` takes open nodes; text goes straight in.
   Checked beyond the tests: every definition of this repo written back as text and as
   nodes, by the old code and the new, gives the same graph.
2. **Core's three things out** of the middle (section 4).
3. **The move** of the three namespaces, with their tests: those of `move` go whole, of
   `code` what is asked in graph nodes; those that write through the API stay.

After it core is about 11,500 lines, and calls about 55 functions of the component,
those of reading, analysis and editing. What they become, one public namespace with
fewer and broader ones, is the step after, and is counted then.
