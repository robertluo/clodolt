# CloDolt for people: the web interface

**Status:** built; Milestone 1 of the roadmap (data-model.md), closed
2026-12-10. What is not yet there is in section 9.

The API (api.md) is the product; the web interface is its first human
client. It holds no logic the API lacks: what it shows is subscribed to,
what it does is one write. Where it needed
something the API did not answer, the API grew (section 6), so other
clients have it too.

`clodolt serve` serves it at http://127.0.0.1:8080 once built.
It is a component of its own, `web/`. `web-build` compiles it into
`web/resources/public/js` (shadow-cljs through the `:cljs` alias of its deps.edn; no Node needed); `web-dev` watches it,
hot reloaded, at http://localhost:8280, proxying to `clodolt serve` on 8080.

## 1. Decisions

- **Scope:** browse code and files, a history workbench, review of changes and
  conflicts. Code is not written here: the structural editor there was is gone
  (2026-12-31). What it worked on, a live replica of a change, is still served
  (`/live`, api.md).
- **Stack:** ClojureScript with shadow-cljs and Replicant, as lasagna's
  kanban example: lasagna-sync over Server-Sent Events for subscriptions,
  lasagna-remote's protocol (transit) for writes.
- **Local, one user.** `clodolt serve` serves the interface, every request
  as the configured user. Login comes with multi-user serving, later;
  nothing in the client assumes one user: the projects it sees and its
  role in each come from its schema (`GET /api/_schema`).
- **Layout width:** 80 columns, fixed.

## 2. Shape of the client

```
core/src/robertluo/clodolt/
  wire.cljc        ; shared with the server: bytes on the wire, the live layout
web/src/robertluo/clodolt/
  web.clj          ; the Ring handler serving the client's files
  web/
    core.cljs      ; entry: the state atom, rendering, history, running effects
    route.cljc     ; path <-> route
    state.cljc     ; the state; what each page needs, as subscriptions
    actions.cljc   ; what actions do: state -> [state effects]
    code.cljc      ; a change's index (names), how a node prints
    layout.cljc    ; node -> layout tree, a span per node
    colours.cljc   ; what highlight.js says of a text, as parts with their class
    content.cljc   ; what a file that is no code holds: text, a picture
    marked.cljc    ; Markdown as hiccup
    diff.cljc      ; tree diff of two forms
    graph.cljc     ; the change graph's lanes
    operations.cljc ; what an operation was done to, and what it moved
    brought.cljc   ; pages a project brings: what one asks for, how what it draws is a page's
    libraries.cljs ; the libraries those pages may require: the place to add one
    interpreter.cljs; runs their code; a module of its own, loaded when one is opened
    views.cljc     ; the panes and pages, Replicant hiccup
    views/code.cljc; code as hiccup
web/resources/public/  ; index.html, css, the compiled js (not in git)
```

Everything that decides something is `.cljc` and pure, tested on the JVM
with `bb test web` (`web-test`, `web.layout-test`, …). `core.cljs` only
renders and runs effects; it is checked in a browser (section 8).

State is one atom: the route, arrived data by key (`[:schema]`,
`[:log p]`, `[:code p c]`, `[:units p c path order]` …), what is on its
way, what failed, UI state (inputs, confirmations) and messages. Views are functions of the state. What is fetched follows
from it: `state/needs` says which data the page shows; the client
subscribes to what it does not hold (`to-fetch`) and unsubscribes from
what no page needs (`to-drop`). Actions are data; `actions/act` answers the
new state and effects (a write, a navigation), which
`core.cljs` runs.

## 3. Panes, pages and routes

In a project the window is two panes. The left is of one level at a time
(`state/side-level`), as files are of a change and changes of the project:

- **the project**: the change graph, under **Changes** and **Operations**, a
  link to the log. A change clicked opens on the right, the graph staying;
  while rebasing or merging, it is the one picked. It is of all changes, or of
  one line, a branch's or that of the change shown: the change and all it sits
  on, which is then leftmost (`:changes/found`, api.md).
- **a change**: which one it is, with the way back to the changes, over what is in it:
  the views the project brings, the tree of its files, and the kinds it declares. The
  tree has code, data, pages and others alike, directories first (`web.files`). A
  directory that holds only another is one line with it; those the right
  pane's file is in are open. A file of code folds open on its vars, and opens its
  namespace.

Beside a change's own page is the project, until "Browse files" there; beside
anything in a change, wherever it was opened from, that change. The right pane
shows what is chosen, by route; the left keeps its scroll as the right
changes, and scrolls to what the right shows. It is resized by its corner.

| Route | Right pane |
|---|---|
| `/` | projects the user holds a role in (one pane) |
| `/p/<project>` | the project: its branches, and for each remote how its branches are to ours (`:remotes`) |
| `/p/<project>/ops` | the operation log, with undo and restore (admin) |
| `/p/<project>/c/<change>` | a change: what it says of itself, as Markdown (`web.marked`), the first line its title; parents, what can be done to it, conflicts, what its tests come to, what differs marked in the values a check compared (`web.compared`), and a button for those not run yet (where the server runs code), what it changed, decisions among it |
| `/p/<project>/c/<change>/ns/<ns>` | a namespace: its `ns` form, then its definitions in file order |
| `/p/<project>/c/<change>/v/<ns>/<name>` | a var: its definition, where it is used, what of the project's kinds refers to it |
| `/p/<project>/c/<change>/f/<path>` | a namespace's file as exported, or a data file (`:files/text`) |
| `/p/<project>/c/<change>/a/<path>` | another file: Markdown as it reads, its links leading to the pages of the change's files and its pictures shown (one from elsewhere is a link: it is not loaded); a picture; or its text. A text has its lines numbered, `#L12` being one of them. All can be downloaded, a text copied, and one that reads as more be seen as its text (`web.marked/document`, `web.content`) |
| `/p/<project>/c/<change>/k/<kind>`, `…/k/<kind>/<id>` | what the project declares (data-model.md, Kinds), of any kind: all of one, a table of its attributes; or one entity, with what refers to it. To be read, not edited. A big value is folded (`web.printed`), here and among what a change changed: a long text is known by its first line, data printed as text by its keys or how many items, each part opened by itself. So is a `:data`, which the table has not and is asked for by its own page only; of one that a change changed, what differs is told, by its path (`web.within`) |
| `/p/<project>/c/<change>/views/<id>` | a page that the project brings itself (views.md), drawn by its own code; it stands in for the page of a kind too, where it says so |
| `/p/<project>/c/<change>/h/v/<ns>/<name>`, `…/h/ns/<ns>`, `…/h/a/<path>`, `…/h/k/<kind>/<id>` | the history of a var, a namespace, another file or an entity (`:history`): each change before this one that touched it, newest first, with what it did to it, drawn as on a change's page |

A change in a route is its id, a prefix of it, or a branch name
(`/p/clodolt/c/main/…`), which follows the branch. Every reference in
rendered code links to its var's page. The search box finds what the left pane
is of (`web.search`). Beside a change's files it is its vars, namespaces and
files: what is called so before what only has it in its path. Beside the
project's changes it is a change, by words of its description, the start of its
id or a branch's name; while picking one, that picks it.

## 4. Showing code

Code is rendered from nodes, a span per node in a `pre`, not from text:
a diff marks nodes, and a reference links to its var by id.
`layout.cljc` lays a node out: a collection that fits in the width stays
on one line; one that does not keeps its head (and, for a form with a
body, what comes before the body) on its first line and indents its body
by 2, or lines its arguments up under the first; maps, binding vectors and
`cond` clauses go a pair a line; comments end their line. It is close to
zprint's layout, not the same; a file as zprint prints it is the file page.
Over this repo's code, every node is one element at its path, the text is
the code's (whitespace aside), and under 2% of lines go past the width
(long strings, mostly).

`:ref` and `:ns-ref` print by their spelling, from the names of the
change's index (aliases from the namespace's requires); `:name` prints its
var's name. A node kind the client does not know prints as `#<kind>`.

**Files.** The file of a namespace is not content: it is how the namespace
is exported (its path, dialect, what comes before its definitions, their
order). It is never listed as an entry of its own. A change to it is told
on its namespace's line ("definitions reordered", "now exported to …"), and
the namespace page links it as "exported to <path>", printed as it would
be. An EDN file has no namespace: all of it is its head, so it is data,
listed as a data file. Other files (assets) are stored whole: listed by
path (`:assets/index`, without their bytes), each viewable as text when it
is UTF-8, or as the picture it is (else downloaded).

A file's text, and code in Markdown that says its language, is coloured by
highlight.js. It is in `resources/public/vendor/highlight` as published, so the build
needs no npm, and is loaded once a page has a text for it. What it answers is read
(`web.colours`), not put in the page as it is; a text of over 200,000 characters, or in a
language it has not, stays plain.

What a change did to a file that is no code is told by lines, each with its number
before and after, in the colours above, the words that differ marked where a line took
the place of one like it (`web.diff/words`); of a picture by both, and of others by their size.
What is
left out between is opened 20 lines at a time or all at once. One that was added or
taken out is folded. Data has no text of its own in a diff: that of
each side is asked for (`:files/text`).

## 5. Pages that change under you

Every page's data is a subscription (`:view` mode, `/sync`): when an
operation touches its paths (`reads/changed-paths`), its result is pushed
again. Operations from anyone, the CLI and directory views included, show
without reloading.

**Long lists.** A list shows its first 50, and "Show more" 50 more. Of the changes,
the operations, a history and the units of a diff, that is all that is asked for: a
pattern takes as many and one, which says there is more, so the part shown stays live and
grows from the top (`state/listed`). Beside the button is how many are shown, and of how
many: `:totals`, asked for with the list. A history says only how many are shown, as to count
it is to go through every change there is. The other lists are here whole and are shown the same way
(`state/part`). All changes are asked for only where all are needed: to squash down to one,
and when the change of a page is not found, which one of several versions is not.

## 6. What the API grew

1. **The web client beside it.** `robertluo.clodolt.web/handler`, given to
   `server/start!` as `:web`, serves `public/` from the
   classpath and `index.html` for every other GET asking for HTML.
2. **Subscriptions over HTTP**, `/sync` (`robertluo.clodolt.subscriptions`):
   a lasagna-sync server in `:view` mode over the caller's API tree,
   notified from `clodolt/watch`, one watch per project subscribed in.
   `reads/changed-paths` now also tells the code of the change a named
   branch moved to (a rewrite of a change on main moves main): before, a
   subscription to such a change's code was never told.
3. **Diffs**, `:diffs {:change/id c}` (schema version 3): what the change
   did to its first parent, per collection, entities added, removed and
   changed, both sides in full. For a merge, that is what it brings over
   its first parent, not over the merge of its parents. The page diffs a
   changed unit's two versions itself (`diff.cljc`) to mark the nodes that
   changed.
4. **Bytes in the browser**: `wire/handlers`, `#clodolt/bytes` on both
   sides; `live` uses it.

## 7. History workbench and review

- **Changes:** the change graph newest first, a lane per line of
  descent, each row's text right after the lanes it has; immutable changes filled, conflicted ones marked. A change's
  page has what can be done to it: new change on top, describe, squash
  into parent, squash down to… (it and all between into a change under
  it), rebase onto… and merge with… (then pick the other change in the
  graph), abandon (asks twice), set, move or delete a branch. Each is
  one write; a refusal shows the API's message.
- **Operations:** who did what, to which change, and which branches it moved,
  from where to where; a change that is there no more is struck out. The newest
  is marked **now**: the project is as it left it. Undo the last operation,
  restore any (admin, asks twice).
- **Change page:** what it changed, by entity: namespaces, renames, data
  and other files, and every definition, method and extension added,
  removed or changed,
  a changed one before and after with the changed nodes marked (50 shown,
  then all on request).
- **Conflicts:** each with its sides (base, ours, theirs) under their
  labels, as code for a definition; take a side, or mark it
  resolved once its subject is changed (through the API).

## 8. How it was checked

The pure parts by the JVM suite: routes both ways; what each page
subscribes to and how leaving a page drops it; history actions write the
patterns the API takes; the graph's lanes; diffs of forms; layout over this repo.

The browser by driving Chrome over its DevTools protocol against a served
import of this repo: browsing (log, change, namespace, var, back, search,
file, operations); a new change, described, opened, the
diff marked, undo; a rename conflict made through the API, shown and
resolved by taking a side. No console errors.

## 9. Not yet

- Pages that a project brings cannot show a definition as CloDolt does (`[:clodolt/code]`,
  views.md).
- Refusals show the API's message, not the places it names marked on the
  nodes.
- A merge's diff is against its first parent only.
- Large changes: a change's namespaces, vars and files are pulled at
  once (about 340 KB of transit for this repo), units per file; of a diff
  all is pulled but its units, so an import's names all come at once.
- History is computed from the diffs of the changes that may have touched the
  item, kept once made: the first look loads the code of each of these (about
  0.4 s each here).
- The file workflow (`clodolt export`, edit, `clodolt sync`) works, through
  a served API too, but: sync builds the view's classpath in the view, so a
  deps.edn with relative `:local/root` deps fails in a view exported
  elsewhere; a run is slow (14 s export, 26 s sync here, mostly starting
  and analyzing); nothing says what a sync would write before it does
  (`status`), and its summary leaves other files out; the web interface
  neither exports nor syncs. Beyond: sync on save, as jj snapshots its
  working copy, and a view that is a git work tree.
