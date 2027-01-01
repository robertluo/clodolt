# Formats: other text files as data

Status: agreed 2026-12-29, built in the order of section 8. A format is a kind
(data-model.md, Kinds) plus how its files are read, written and matched; Markdown is
the first; formats are components given to core.

## The gap

CloDolt makes data of Clojure code and leaves other text files as they are, assets:
merged as a whole, and saying nothing of what they name. The docs of this repository
have 102 sections that name a namespace or a function of ours exactly 59 times. When
`changed-paths` moved to another namespace every use in the code followed, and
`docs/web.md` still said "api/changed-paths", twice.

## 1. What a project says

    [:kinds nil {:change/id c
                 :kind/name :pages
                 :kind/format {:markdown ["README.md" "docs/*.md"]}}]

The format has the attributes, so none are given. The files there become entities in that
change; any other file stays an asset. It is versioned with the code, as every kind is, and
in a directory `clodolt/pages.edn` says it, without the entities: those are in their files.

Taking the kind away, or its file, makes the pages plain files again. No text goes with it.

## 2. What a Markdown file becomes

Two kinds, declared together:

| `:pages` | |
|---|---|
| `:page/path` | `"docs/web.md"` |
| `:page/sections` | its sections, in order |

| `:sections` | |
|---|---|
| `:section/level` | 1 to 6; 0 for what stands before the first heading |
| `:section/title` | text |
| `:section/text` | all up to the next heading |

- **Sections are a flat list.** What is within what follows from the levels, as in the
  file, so no merge can leave a tree that contradicts them.
- **The file is its sections put together**, so it comes back byte for byte. A heading
  written in another way (underlined, or closed by `#`) is no heading here: it stays
  in the text it stands in. A file with a fenced block that is never closed stays an asset,
  as the block would take in what comes to stand after it; the report says so.
- `#` in a fenced block is no heading. No more of Markdown is parsed than headings,
  fences and code between backticks, so no library is needed.

## 3. Names in the text are references

(Built, for a `:text` of any kind: data-model.md, Kinds.) Text is kept as strings and links: `["Worked out by `" {:var/id …} "`, …"]`. It prints the
name the thing has now, so **a rename reaches the prose**, and `:mentions` and "Referred
to by" find a section from the code.

- **Only a whole span between backticks is one**, and only as `a.b.util/helper`,
  `util/helper` or `a.b.util`. `util` must be the end of one namespace only; what is
  short stays short after a rename, unless it would name another too, then it is longer.
- **A bare name is none.** Of the words in backticks here, 45 are the name of one var of
  ours and 64 of several, and `log` or `view` is often the plain word. They stay text.
- Names in fenced blocks stay text at first: they are examples, often of other code.
- **Prose never keeps code from being deleted.** The name stays, as text.
- **What names nothing any more is told**: a span like "api/changed-paths" where `api` is
  a namespace of ours and has no such var. That is worked out when asked, not stored, so
  it finds what was stale before the project came here. Of a library's names nothing is said.
- A name is looked up when its section is written. One that only later becomes a
  function's is found when the section is next edited, or by a `:reread`.

## 4. Which section is which

The file has no ids, so an edited one is matched with what was there, in this order:

1. in the same page, by title, where that is one section's on both sides;
2. by text: retitled, or moved to another page;
3. by place: between two that are matched, where one stands on each side.

What is left is deleted, or new. A page is known by its path, or by most of its sections
when it moved. What was matched by 2 or 3 is in the report, as a rename is.

**Tried on this repository's history**: 171 versions of its Markdown files. All came back
exactly. Of 3,053 sections that were there before an edit 3,024 were matched by title,
1 by text, 4 by place; 24 were not, nearly all in files written anew.

## 5. Merging

- **Sections merge each by itself**: two edits in different sections are no conflict. Two
  in one section are none either when they are in different paragraphs, items of a list or
  rows of a table (data-model.md, Kinds); in the same one the section is, whole.
- **The order merges too** (built, `:ordered?` of any kind): what either side added is there, after what it stood after;
  what either took out is not. Two that both added at one place are both there, ours first. One
  section moved to two places is a conflict of the page.
- A section deleted on one side and edited on the other stays, in its page, after what it
  stood after. A page deleted on one side stays whole when the other edited a section of it.
- **A side where the files were plain is no other case**: they become pages there first, with
  the ids they have on the side that says so, and then sections merge. Where a side took the
  kind out, all are plain files, and merge as those.
- Two pages made at one path are one. Two moved to one path are both kept, theirs under
  another name, `docs/a-<side>.md`. A section both moved is where ours has it.
- **In the file a conflict is as in code**, both sides and the base between markers, in
  `<!-- … -->`, resolved once they are gone.

## 6. What it gives

- `affected` names the sections to read again: those that mention what changed, or is gone,
  as it does for decisions.
- The names in the docs that are nothing's any more, for a project's own check.
- History of a section, across a new title or another file.
- In the web client the pages kinds have already, text shown as text with its links. Showing
  Markdown laid out is another matter, and not in this.

## 7. A format, to core

A map of data and pure functions, given to `connect` as the `:collections` of a server are:

    {:format/name  :markdown
     :format/kinds {:pages {…} :sections {…}}
     :format/file  {:kind :pages :path :page/path :parts :page/sections} ; one of which is a file
     :format/alike [[:section/title] [:section/text]]  ; section 4, in order
     :format/comment ["<!-- " " -->"]           ; what a marker of a conflict stands between
     :format/read  (fn [text] …)       ; its sections, in order, or nil: it is left alone
     :format/write (fn [sections] …)}  ; the text

- **A format knows no graph.** Names between backticks are for core to find, by one rule
  for every `:text`, a ticket's too, so a format says nothing of them. It touches no file
  either: core hands it text.
- **Core gets** two types for attributes, text with links and a list whose order counts,
  which any kind may use: a ticket's text can then name a function. And it gets the matching
  and `:kind/format`. It gets no Markdown: that is a component, `markdown`, beside `web`.
- Reading Clojure is a component too, `clojure` (2027-01-01), and like a format: it reads
  files, prints them and matches an edited one with what it was. It is not given to core
  but what core is built on. A name is known only with all files read, and core looks
  inside what they become: it merges definitions, moves them and says what uses them.
- **Where a format is not there**, the change is still read, merged and pulled, its
  entities being like others. Writing it to a directory is refused, saying which format is
  missing: a view without those files would look like one where they were deleted. Text
  written there through the API gets no links until a `:reread`. The `clodolt` program has
  all formats.
- A format may as well be of a folder: `docs/decisions/*.md`, one file each, is one page each.

## 8. Order of work

1. ✔ Text with links, for any kind: rename, deletion, merge, `clodolt/<kind>.edn`.
2. ✔ A list whose order counts, and its merge.
3. ✔ The `markdown` component: read and write. Pure, with the trial of section 4 as a test.
4. ✔ `:kind/format`: import, view, sync, matching, merging, conflicts in the file.
5. ✔ `affected`, names that are nothing's, the web client; and our own docs, as
   `clodolt/pages.edn` says.

1 and 2 are of use without the rest; 4 is the big one.

## 9. Decided

1. **Short names, `util/helper`, are references** where one namespace ends so. Of our 30
   references to a var 23 are short.
2. **Bare names are none.** It leaves out some real ones, and never links a wrong one.
3. **A section is the smallest piece**, not a paragraph, as a function is in code.
