# Tests on each platform

Status: agreed 2026-12-28; being built in the order of section 6. The last of four steps to support code for
several platforms; `eval` in babashka and ClojureScript (ai.md, section 10) and
platforms in the graph (platforms.md) are the others.

## The gap

Code with reader conditionals is several programs, and only the JVM's is tested:

- `test-results` runs no test in a `.cljs` file, and a `.cljc` one on the JVM alone.
  "Passed" says nothing of the `:cljs` branch.
- Nothing says that a project is meant for ClojureScript at all.
- A test that stands in a conditional, `#?(:clj (deftest …))`, is not told of, on the
  JVM either: it is never run, and nobody hears of it. (Step 1 of section 6 mended
  this for the JVM.)
- What asks the world in ClojureScript is not known: a test there that goes by
  `js/Date.now` or `rand-int` counts as pure, so its result would be kept.

Of 1,949 different test files among the git libraries on one machine, 259 are `.cljc`
and 91 `.cljs`; 47 of the `.cljc` have a test in a conditional.

## 1. A project says which platforms it is for

An entity in the graph, `:platforms`, one for each, known by its name:

```clojure
{:platform/name :clj}
{:platform/name :cljs, :platform/in ["web"]}
```

- **`:platform/name`** is `:clj`, `:cljs` or `:bb`. Another, as `:cljr`, is kept and
  otherwise ignored: nothing is run for it, which is no failure. `test-results` names it,
  `:ignored`, as it may be a slip of the pen. A project only for such runs nowhere.
- **`:platform/in`**, optional, are directories. The platform is for the code in them,
  and runs by the deps.edn (or bb.edn) that is there. Without it, it is for the whole
  project, by the files at its root. CloDolt needs this itself: its ClojureScript
  is in `web/`, and only `web/deps.edn` names a compiler.
- **None declared is `:clj` alone**, as today. What is declared is the whole list: a
  project with only `:cljs` is not run on the JVM.

In a directory it is a file, `clodolt/platforms.edn`, beside the decisions:

```clojure
{:clj {}, :cljs {:in ["web"]}}
```

It branches, merges and is undone with the code. Merging needs no conflict: a platform
added on either side is there, and so is a directory; one deleted on one side and
changed on the other is kept, as decisions are.

## 2. Which test runs where

What a platform reads, and what the project declares, decide. Nothing is marked.

| The test stands in | Runs on, where declared |
|---|---|
| `.clj` | `:clj`, `:bb` |
| `.cljs` | `:cljs` |
| `.cljc` | all of them |
| a branch of a conditional | those of the above that take that branch |

So **a test for one platform is simply not there on the others**: it is no failure and
is not listed as left out. One that no declared platform takes, such as a `.cljs` test
in a project that declares nothing, is listed, as `:nowhere`: silence is how tests get
lost.

A `.clj` file that uses Java babashka does not have fails to load there. That is told as
a failure, since the project said the code is for babashka; `:platform/in` narrows it.

Examples (`:examples`) are tests like others, and run wherever their definition is.

## 3. Results

`(clodolt/tests db rev)` tells each test once for each platform it runs on, with
`:platform`, its own `:key`, and its own `:impure`. `test-results` runs them on all, or on
one with `:platform`, and `:passed?` is true when all passed on all.

**The key** has the platform in it, and the hash is of all the code reached, on whatever
platform, as today. So a change to a `:clj` branch also runs the `:cljs` test again:
more than needed, never less. It can be narrowed later, now that the graph knows which
use is whose; how often it would help is to be measured first.

**Kept with** what ran it: the version of Java, of Node or of `bb`, as Java's is now. The
ClojureScript version is in deps.edn, which the key has already. bb.edn joins it
for babashka, and package.json with its lock for ClojureScript.

**What asks the world** has a list for ClojureScript: `js/Date`, `js/Math.random`,
`js/fetch`, timers, `js/process`, `js/require`, what a page has (`js/document`,
`js/window`, its storage), the modules of Node that do (`"fs"`, `"http"`, …), and of
`cljs.core` what is listed of `clojure.core`. `^:impure` marks the rest, as on the JVM.
A name counts where it is one: `js/Date.now` in a `:cljs` branch does not make the
JVM's test impure, nor `slurp` the ClojureScript one. What both have, as `rand-int`,
counts on all when Clojure's branch has it, and so does a mark.

A test in a branch the analyzer does not read, `:bb` or `:cljr`, is told of too: such a
file is analysed once more for each such key, that branch in place of its conditional
(`branches/bared`), and what is new there is added. It runs where the project is for
the platform and it runs here; elsewhere it is `:nowhere`. What asks the world in a
`:bb` branch counts on the JVM as well: a test is run again more often, never less.
A project imported before needs a `reread`.

## 4. Running them

Measured on a project of two tests, with nothing kept from before but libraries:

| | Start, load or compile | Run |
|---|---|---|
| `:bb` | 25 ms in all | |
| `:cljs` | 4.5 s, once for all tests | 0.15 s |

- One process for all tests of a platform that are not known, none if all are. The
  platforms run one after another: each may take all of the machine.
- Each test runs alone, with its fixtures, as on the JVM.
- One that never ends takes its process with it, and what was not told is run again in
  another, as on the JVM. Node cannot stop a loop, so it is always so there. The
  compiled code is used again: that costs 0.15 s, not 4.5.
- `cljs.test/async` is waited for, up to `:limit-ms`.
- Examples use the same matcher: lasagna's loads in babashka and compiles to
  ClojureScript; both were tried.
- What does not compile fails the tests that reach it, not those beside it.

## 5. Who shows it

- The API: `:platforms`, read and written like `:decisions`; `:result/platform` on each
  result, and as a question.
- The mod's `test` tool, its pane and the web page of a change group by platform when
  there is more than one, and are as they are when there is not.
- `untested` counts ClojureScript where it is declared. A pure test on any of the
  project's platforms is enough for a definition.
- `eval` stays on the JVM unless told. Without a namespace it loads what is there for
  the platform: then only what is in `:platform/in`, and by the deps.edn there.

## 6. Order of work

1. **Tests in conditionals are told of**, and run on the JVM. A gap today, of use alone.
   *Done 2026-12-28.*
2. **The entity**: stored, merged, printed and read back, in the API.
   *Done 2026-12-28 (data-model.md, Platforms).* Nothing goes by it yet.
3. **`tests` tells platforms**: section 2, the keys, what asks the world in
   ClojureScript. *Done 2026-12-28.*
4. **Running on babashka**, *done 2026-12-28 (ai.md, section 11)*, then
5. **on ClojureScript**, *done 2026-12-28 (ai.md, section 11)*.
6. **Showing it**: mod, web, `untested`, and CloDolt declaring its own platforms.
   *Done 2026-12-28.*

1 to 3 are pure logic, with unit tests alone. 4 and 5 have one connected test each. Each
is committed apart.

Results kept until then are not used after 3, since keys change: every pure test runs
once more.

## 7. Decided

1. **The declaration is the whole list**: a project with only `:cljs` is not run on the
   JVM.
2. **`test-results` runs all platforms** unless told, as "passed" is to mean all.
3. **A test that no declared platform takes is listed**, and the change passes. Else an
   existing project with `.cljs` tests would stop passing before it declared anything.

## Not in this

- Code for a page: tests that need `js/document` fail in Node. A browser may come later,
  as a platform of its own.
- npm packages, not looked for by `eval` either.
- `:cljr` and jolt.
- Refusing to move `main` when a test fails. Results only tell, as they do now.
