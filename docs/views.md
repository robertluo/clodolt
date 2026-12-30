# Views: pages an extension brings

Status: agreed 2026-12-30, built in the order of section 8. A project declares kinds of things of its own
(data-model.md, Kinds). How those are best looked at is its own matter too: CloDolt gives a
place for such pages, and knows none of them.

## The gap

The web interface shows any kind alike: a table of its entities, a page for each. For the
tickets of lasagna-pattern, over a hundred, that is a poor list. Making it a good one
here would put into CloDolt what a ticket is, and the next extension would need its own.

## 1. What a view is

**Something to pull, and a pure function that draws it.** Both are definitions of the
project:

```clojure
(ns mitosis.ui.tickets
  (:require [mitosis.ui.parts :as parts]))

(def wanted '{:tickets {{} ?tickets}})

(defn- row [{:ticket/keys [number title state]}]
  [:tr [:td number] [:td title] [:td (parts/badge state)]])

(defn page
  "The tickets, of the state that `ui` says."
  [{:keys [tickets]} {:keys [state]}]
  [:div
   [:button {:on {:click [[:ui/set :state :open]]}} "Open only"]
   [:table [:tbody (map row (filter #(or (nil? state) (= state (:ticket/state %))) tickets))]]])
```

An entity says that these are a view:

| `:views` | | |
|---|---|---|
| `:view/name` | `:string`, required | what it is called in the menu |
| `:view/draw` | `[:ref :var/id]` | the function: `(fn [data ui] hiccup)` |
| `:view/pull` | `[:ref :var/id]` | what it needs, a pattern |
| `:view/shows` | `:keyword`, may be absent | the kind whose plain page it stands in for: `:tickets` |

- **No code is in a string.** The function and the pattern are in the graph as all code is:
  a rename reaches them, `affected` tells of them, they are merged and have a history.
- **They are tested as all code is.** Hiccup is data, so `:examples`, a `deftest` and `eval`
  need no browser.
- **`:views` is a kind like any other**, declared by the project. So a view is versioned,
  merged, referred to and exported by what is there already, and core learns nothing of
  views. The `web` component has the declaration as data, `robertluo.clodolt.web.brought/kind`,
  to be written into a change, and goes by it: a kind called `:views` with other attributes is just a kind.
- **A view belongs to a change.** On a branch where `page` is another, that one is drawn.
- **It need not be about a kind.** One without `:view/shows` is a page of its own, tickets by
  namespace, say.
- Where `page` is deleted the reference falls out of the entity, as any does; what is left
  draws nothing, and the plain page is back.

## 2. What it is given

**`data`** is what the pattern takes, by its variables: `{:tickets […]}`. The pattern is
written as within the change: the page adds `:change/id` to each lookup. It is asked as the
person who looks, through the subscriptions the other pages have, so what it shows follows
what happens.

**`ui`** is a map of its own, empty at first, for what is chosen or typed. It lasts while
the page is open, also when the code of the view changes under it.

## 3. What it answers

Hiccup, as Replicant takes it. What a view cannot make alone, it names:

| Element | Is |
|---|---|
| `[:clodolt/link {:to {:ticket/id id}}]` | a link to the page of a var, a namespace, an entity or a change, with the name that has |
| `[:clodolt/text v]` | a `:text`, its names links |
| `[:clodolt/code {:definition/id id}]` | a definition as CloDolt shows it: not yet |

What is clicked is data too, as in the client itself:

| Action | Does |
|---|---|
| `[:ui/set k v]` | `(assoc ui k v)`, and draws again |
| `[:go {:ticket/id id}]` | opens that page |
| `[:transact effects]` | writes, a list of `[collection query value]`, as the person who clicks |

A write is said as within the change, as the pattern is: the page adds the `:change/id`. All
of one list is done or nothing, as one operation, "View Tickets", which can be undone; what is
refused is told. `:event.target/value`, anywhere in an action, is the value of the input it
is of. A form that is sent does not load the page again:

```clojure
[:button {:on {:click [[:transact [[:tickets {:ticket/id id} {:ticket/state :closed}]]]]}} "Close"]
```

CloDolt draws the frame: the menu entry (**Views**, in the Code tab above the namespaces),
the title, a button to the plain page. A view that fails, or takes too long, is replaced by
the plain page, with what went wrong and where. So is one that draws what is no hiccup, or
has an attribute no element can have.

## 4. How its code gets to run

A view is drawn in the browser, by an interpreter (SCI), so that nothing is built and a
filter answers at once.

1. The server takes `page`, `wanted` and what they reach out of the graph: only those
   definitions, each namespace's `ns` form, as text. Text is how they travel, not how they
   are kept.
2. The client loads them, read as ClojureScript, so a view's namespaces are `.cljc` or
   `.cljs`.
3. It draws, and draws again when `data`, `ui` or the code changes.

Tried on 2026-12-30 with a page over the 113 tickets of lasagna-pattern, in Chrome:

| | |
|---|---|
| taking the code out of the graph (a project of two files) | 41 ms |
| loading it in the browser | 10 ms, then 3 ms |
| drawing 113 tickets | 3.8 ms; compiled 1.7 ms |
| drawing 2,260 tickets | 81 ms; compiled 34 ms |
| what the interpreter adds to the page, compressed | as built: 41 kB on top of 168, and 191 kB when a view is first opened |

A time limit on drawing cost nothing that could be measured, and ended each endless loop
tried. It is there for mistakes.

## 5. Whose code it is

`eval` and the tests run a project's code with all it may do. A view gets no less: **the
code of a project that is trusted is trusted.** There is no list of what it may call.

**Code from the outside world does not run until someone says so.**

| A project | Is |
|---|---|
| made or imported on this server | trusted |
| cloned from another server | not trusted, until a server admin says so, once |
| that trusted one, after a later fetch | trusted: who trusts a project trusts where it comes from |

- Who may write to a project was let in, and is not outside.
- Of a project not trusted no view is drawn. In its place is the plain page, with a note and
  a button, "Trust this project".
- It is a setting of the server's, `:project/trusted?`, beside the project's directory and
  test command: outside the history, so no project says it of itself.
- What is on a server already stays trusted. That a project has a remote does not tell: one
  made here may have it to push to.

The interpreter is **no wall**. Tried as one, a view got through `aget` at JavaScript's
`Function`, and with that at the network. That could be closed by a list of what may be
called, but only for code that should not be running at all. A trusted view can do what the
page can: write too, and not only by `[:transact]`.

`eval` and tests stay as they are: they run only when asked to, trusted or not. A view runs
because its page was opened.

## 6. Other namespaces

What a view may require:

1. **Any namespace of the project**, by being reached.
2. **A library compiled into the client**: medley. To add another is a line in
   `web/libraries.cljs`, its dependency in `web/deps.edn`, and `bb web-build`; it goes into
   the interpreter's module, not the main one. Its functions are had so, not its macros. This
   is the one thing to configure.
3. `clojure.string`, `clojure.set` and what else the interpreter has; and what it lacks of
   ClojureScript's own: `clojure.zip`, `clojure.data`, `cljs.reader`, `format` of
   `goog.string`, `Math`, `MapEntry`, `swap-vals!`. With these lasagna's patterns run as
   a project's own code.

The graph knows every outside name that a view reaches. So what none of these has is told by
name, with what uses it, where the view would be.

**No library is run as source**, off the project's classpath. That was the plan, and was
counted first, 2026-12-30: of 47 common libraries the main namespace of 4 loads so, of 9 with
the gaps above filled. The others are made of ClojureScript's insides: types of their own,
macros that ask the compiler, Google's library. So a project cannot bring a library to its
views by itself: the client is built again.

## 7. Where it goes

- **`core`**: one new function of `robertluo.clodolt`, from a change and a var to the
  definitions it reaches and the outside names they use. It is about code, not views.
  And `:project/trusted?`, set to false by what makes a clone.
- **`web`**, the server's side: a collection, given to `connect` as `runtime` gives its
  own, that answers a view's code.
- **`web`**, the client: the interpreter, in a module of its own, loaded when it is needed;
  the page, the menu, the elements and actions above. All that decides is pure.

## 8. Order of work

1. ✔ **Trust**: the setting, a clone's default, the button (on the project's page).
2. ✔ **A view's code out of the graph**: `clodolt/excerpt`, what is reached and what it
   uses of others; `:excerpts` of a server with the `web` component. Of 400 definitions
   of CloDolt taken so, 395 loaded where nothing else of it was; the 5 are for
   ClojureScript's compiler or a page. What is missing is for the client to tell, that
   knows what it has.
3. ✔ **Drawing**: the kind, the interpreter, the page and the menu, `[:ui/set]`, links
   (`web.brought`, `web.interpreter`). Not yet `[:clodolt/code]`.
   From here on an extension can bring its own pages, to be read.
4. ✔ **Libraries**: compiled in, medley first (section 6).
5. ✔ **Writing**: `[:transact effects]`.

## 9. Decided

By the user, 2026-12-30:

- The pages of an extension are no part of CloDolt; a general way to have them is.
- A view is independent of a kind, is drawn in the browser, and first only read.
- No code in strings: a view refers to definitions.
- Other namespaces can be allowed: compiled into the client, medley alone at first; no
  library as source.
- Code is trusted unless it is from the outside world, as section 5 draws the line.
- A write from a view does not ask first: the view is trusted, a click is what the person
  wants, and it can be undone, as with CloDolt's own buttons.

Open:

- **The merge function of a kind is code in a string** (`:kind/merge`). It could refer to a
  definition too, but in a merge that may be another on each side. To be settled apart.
