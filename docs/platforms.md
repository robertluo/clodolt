# Platforms in the graph

Status: agreed 2026-12-28; being built in the order of section 5. It is the third of four steps to support
code for several platforms; `eval` in babashka and in ClojureScript (ai.md, section
10) are the first two, tests per platform the last, which needs this one.

## The gap

In a `.cljc` file a name may mean something else on each platform:

```clojure
(ns a.x
  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))

(defn both [x] (s/go x))      ; j.s/go on the JVM, c.s/go in ClojureScript
```

The graph keeps that `:require` as text, and knows of no use of either `go`. So:

- renaming `c.s/go` leaves this code as it is, and breaks it;
- `affected`, `untested` and rules about `requires` and `uses` do not see it;
- a kept test result may be told as good though what the test reaches has changed.

`:require-macros` is not read at all, with the same effects.

How common it is: of 836 different `.cljc` files among the git libraries on one
machine, 335 have a conditional in their `ns` form.

| Where it stands | Files | Here |
|---|---|---|
| around entries of a `:require` | 217 | edges |
| around a whole `:require` clause | 45 | edges |
| around another clause (`:import`, `:require-macros`, …) | 179 | `:require-macros` edges, others stay text |
| inside one entry (`[#?(:clj a :cljs b) :as x]`) | 28 | edges, one for each platform |
| *one alias for two namespaces* | 45 | a reference with two targets |

(A file may count in several rows. Counted by text, so roughly.)

## 1. A require says where it holds

A require edge gets two optional keys: `:on`, the branch it is in, and `:unless`, the
branches before that one.

```clojure
#?(:bb [a.b :as x] :clj [c.d :as x])
;; => {:target a.b :alias "x" :on :bb}
;;    {:target c.d :alias "x" :on :clj :unless [:bb]}
```

`:unless` is needed since babashka takes `:bb` *or* `:clj`, whichever comes first:
without it the second would seem to hold there too. An edge that says this by itself
can be merged, moved and asked about by itself, with no group to keep together.

An edge without them holds everywhere, so what is stored today stays valid.

**Printing** puts neighbours whose branches fit together in one `#?(…)`, or `#?@(…)`
where a branch has several. The clause is normalized already (data-model.md, Settled
details); this widens that: a conditional around the whole clause, or inside an entry,
is printed around the entries. But Clojure and babashka refuse a `(:require)` that is
empty once read, so where one of them would find nothing in it, the conditional is
printed around the clause: `#?(:cljs (:require [c.s :as s]))`.

**`:require-macros`** entries are edges with `:macros? true`, printed in a clause of
their own.

## 2. A reference may have a target for each platform

A symbol keeps `:target-var`. Where another platform makes it something else, it also
has `:targets`, by platform:

```clojure
{:tag :symbol :role :reference :target-var j.s/go :targets {:cljs c.s/go}}
```

- In a branch of a conditional there is one target, that of the branch.
- clj-kondo tells both already; only the first is used now.
- When it finds none on one of them, and the names differ, the symbol stays text.
- It reads `:clj` and `:cljs`. In a `:bb` or `:cljr` branch symbols stay text, as they
  are today, but for requires, which CloDolt reads itself.

**Renaming one of the two.** `s/go` can no longer be one symbol when `c.s/go` becomes
`c.s/run`, so it is printed `#?(:clj s/go :cljs s/run)`. Right on both, and seen in
the diff.

## 3. Who asks for it

| What | Change |
|---|---|
| `affected`, `untested`, `violations`, stale uses | all targets count, on whatever platform |
| keys of kept test results | the same, until tests have a platform (step four) |
| `eval` on the JVM | goes by the edges that hold for `:clj` |
| the API | `:require/on`, `:require/unless`, `:require/macros?`; `:ref/targets` on references |
| the store | the same as attributes, additive; `:unit/uses` has all targets |
| merging | an entry is known by its target, `:on` and `:unless`, not by its target alone |

Counting all platforms can say too much is affected, never too little.

## 4. Projects there are

What is in a database was read without this, and stays text until it is read again.
Nothing breaks by that; the gap stays. `reread` is an effect that reads the files of a
change again and makes what is new a change like any other, to be looked at and
undone. The text of the files stays the same but for how `ns` forms are printed.

- `clodolt reread main` makes a change on top of `main` with it; the effect is
  `[:operations nil {:op/kind :reread :op/change c}]`.
- Ids stay, and so does a use that only the graph knows, which the text alone does
  not tell.
- Work begun before merges with it: an edit of a definition goes over the same
  definition read again. What it wrote is read by the next `reread`.

## 5. Order of work

1. Requires: reading, printing, storing, merging, the API. Round trips over the corpus
   tell whether anything is lost. *Done 2026-12-28.*
2. References with several targets, and renaming. *Done 2026-12-28.*
3. What asks for them (section 3). *Done with 2.*
4. `reread`. *Done 2026-12-28.*

Each is of use alone and committed apart. The first two change how code is kept, so
they come with property tests: what is read and printed is the same on each platform,
branch by branch.

## 6. Decided

1. **Renaming one of two targets** prints a conditional, `#?(:clj s/go :cljs s/run)`.
2. **A conditional around a whole `:require`** is printed around its entries, unless
   the clause would be empty somewhere (section 1).
3. **`reread`** is done by hand, project by project: nobody gets a change they did not
   ask for.

## Not in this

- How a project says which platforms it is for: an entity in the graph, as decided,
  with step four, which is the first to need it.
- `:import`, which names classes, not code in the graph.
- npm packages, `["react" :as r]`, which stay text.
