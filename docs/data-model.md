# Data Model

Design record for how CloDolt stores Clojure source in Dolt.

## Principles

- **Syntactic fidelity, not textual fidelity.** What the reader sees is preserved
  exactly as written: token spelling (`0x10` vs `16`, `A`, string escapes),
  reader shorthands (`'x` vs `(quote x)`, `#(...)`, `@x`, `#'x`), metadata forms
  (`^:private` vs `^{:private true}`), `::kw`, namespaced maps `#:a{...}`, `#_`
  (uneval), reader conditionals `#?`/`#?@`, tagged literals, and comments.
- **Whitespace is not stored.** Indentation, blank lines and commas are layout;
  the file view regenerates them with [zprint](https://github.com/kkinnear/zprint),
  configured by the viewer's preference.
- **The unit is the identity of history.** Diffs and merges should read as
  "`my.ns/f` changed", not as line changes.

## Units

A **unit** is one *named anchor form* plus what is attached to it.

- A top-level form is **named** when a recognizer gives it a name (see below).
- An **unnamed** top-level form (`(comment ...)`, `(set! ...)`, `(declare ...)`,
  a bare `#?(...)` in a cljc file) **attaches to the unit above it**.
- A standalone **comment attaches to the next item** (a comment above a `defn`
  documents that `defn`). A trailing comment (same line as the previous form)
  stays with the previous item.
- Anything before the first named form (or in a file with no named forms, such as
  EDN) goes into a synthetic **`head` unit** for the file.
- Comments left at the end of a file attach to the last unit.

### Naming recognizers

Extensible list; first match wins. `name` is qualified with the current `ns`.

| Form                                        | kind           | name                     |
|---------------------------------------------|----------------|--------------------------|
| `(ns a.b ...)`, `(in-ns 'a.b)`               | `ns`           | `a.b`                    |
| `(defmethod m dispatch ...)`                | `defmethod`    | `a.b/m dispatch`         |
| `(x/def :kw ...)` (spec-like, keyword name) | head as written| `:kw` (`::kw` resolved)  |
| `(extend-protocol P ...)`                   | `extend-protocol` | `P`                   |
| `(extend-type T ...)`                       | `extend-type`  | `T`                      |
| `(def… sym ...)`, `(x/def… sym ...)`         | head as written| `a.b/sym` (meta skipped) |

The same `(kind, name)` appearing twice in a file gets an increasing `ordinal`.

## Syntax tree

Each node is one of:

- **Inner node**: `tag` + ordered children. Tags: `list vector map set fn quote
  syntax-quote unquote unquote-splicing var deref eval uneval meta meta*
  reader-macro namespaced-map`.
- **Leaf**: `tag` + `value`, the raw token text as written, so printing never
  depends on anything else. Tags: `symbol keyword string number char boolean
  nil regex map-qualifier`. Lexical parts are split out for querying:
  - symbols and keywords: `name`, plus `ns` when qualified (`s/join` → `s`, `join`);
  - auto-resolved keywords (`::k`, `::alias/k`) and map qualifiers (`#::{}`,
    `#::a{}`): `auto_resolved`, with `ns` being the alias *as written*.
  These parts are lexical only: resolving `::k`, aliases or what a symbol refers
  to is semantic and belongs to the analysis layer.
- **Comment**: `tag comment`, `value` (the text including `;` or `#!`, trailing
  whitespace trimmed), and a `trailing` flag when it ended a code line.

Whitespace, newlines and commas are dropped while parsing.

The file view (`robertluo.clodolt.view`) prints the tree compactly and lets zprint lay it
out. zprint's comment wrapping is always disabled, whatever the viewer's
options, because it would change comment text.

## Tables

```sql
files  (file_id PK, path, dialect ENUM('clj','cljs','cljc','edn','jolt'), ns)

units  (unit_id PK, file_id FK, pos VARCHAR,   -- fractional index key
        kind, name, ordinal,                    -- identity within a file
        anchor_id,                              -- node of the named form
        hash)                                   -- over the syntax tree, comments included

nodes  (unit_id, node_id, PK (unit_id, node_id),
        parent_id,       -- NULL = top-level item of the unit
        pos VARCHAR,     -- fractional index key among siblings
        tag,
        value TEXT,      -- leaves and comments only: raw text as written
        ns, name,        -- symbols, keywords, map qualifiers (lexical parts)
        auto_resolved BOOL,
        trailing BOOL)   -- comments only
```

- **Fractional index keys** for `pos` so that inserting a sibling touches one row.
- **Node ids** are stable within a unit only. Initially a changed unit replaces
  all its node rows; node-level matching across edits (GumTree-style) comes later.
- **Derived data** (references, call graph from clj-kondo analysis) lives in
  `dolt_ignore`d tables and is rebuilt after sync, so it never pollutes diffs.
- **Merge safety**: foreign keys on `parent_id` plus a post-merge validation pass
  for orphans and tree validity.

## Roadmap for the core

1. In-memory model: rewrite-clj → units/nodes; printer with zprint layout.
   Property: `parse → print → parse` yields the same tree, comments included.
   Corpus: this repo, `clojure/core.clj`, and the cljc sources of rewrite-clj.
2. Schema migrations and unit row read/write.
3. Import a file/directory into the DB; export a branch to a file view.
4. Sync file view → DB: match units by `(kind, name, ordinal)`, fall back to
   `hash` for `head`; untouched units stay untouched; Dolt commit.
5. Post-merge validation.

Deferred: node-id matching, derived tables, the lasagna-pattern API shape (API
phase), jolt specifics (Compatibility phase).
