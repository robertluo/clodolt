# `:data`: values of a project's kinds that are data

Status: agreed 2026-12-31, built in the order of section 8; all of it is done. A project
declares kinds of things of its own (data-model.md, Kinds). Their attributes are strings, numbers, keywords, references; none is
a map or a vector. This adds one that is.

## The gap

What has a structure of its own can only be printed into a `:string` today. So it is with
the tickets of lasagna-pattern (measured 2026-12-31): 22 of 144 have a `:ticket/learnt`, a
printed map, 1.0 million characters in all, the biggest 137,227. Some 60% of that is data
printed once more, into strings within. What follows from it:

- **No part can be asked for.** Who wants the `:checks` of every ticket gets, and reads, all.
- **No part can be written.** All is read, changed and written back, and the later of two
  writers wins, untold.
- **Two changes always conflict**, whichever parts they wrote.
- **A diff says that the string is another**, not what in it is.

All 22 read as plain data, with no tagged value in them, and print back to an equal value.

## 1. The type

```clojure
{:ticket/learnt {:type :data}}

[:tickets {:change/id c :ticket/id id}
 {:ticket/learnt {:owner "a.b" :checks [{:expr "(f 1)" :is "2"}]}}]
```

- **A value is** nil, within others only, a boolean, an integer, a finite double, a string, a
  character, a keyword, a symbol, a UUID, an instant; or a map, a vector or a set of those,
  the keys of a map being any of them.
- **Anything else is refused**, with the place it is at: `[:checks 3 :is]`. A function, a
  record, a tagged value, a ratio, a day after the year 9999 or an object would not be read
  back equal, or not everywhere.
- **It is read back equal.** A list is kept as a vector, which is equal to it. Metadata is not kept.
- **It is one value**: no `:many?`, since a vector or a set is a value already.
- **It is opaque to code.** A string in it that is source is a string: no rename reaches it,
  and `{:var/id id}` in it is a map, not a reference. What should follow the code is an
  attribute of its own, `[:ref :var/id]` or `:text`.
- **A temporary id** is made the real one where the value is a reference, or a vector of
  them, and not further within: the keywords in data are its own.
- **It has no schema.** What keys there are is the project's matter. A kind says that it is data, no more.

## 2. Reading a part

A pattern reaches into an entity's data as it does into all else; this needs nothing new:

```clojure
{:tickets {{:change/id c :ticket/id id} {:ticket/learnt {:checks ?checks}}}}
```

Of many entities, the query says what is wanted of each, as `:result/only` does for test results:

```clojure
{:tickets {{:change/id c :entity/only [:ticket/number [:ticket/learnt :checks]]} ?tickets}}
;; ?tickets => [{:ticket/id … :ticket/number "7" :ticket/learnt {:checks […]}} …]
```

An attribute, or a path into one that is data, as `get-in` takes it, which finds it by that
path in the answer too. The id is always there; what an entity has not is absent, and an
attribute that the kind has not is refused. It is for every kind, so a list of tickets need not carry their
texts either.

## 3. Writing a part

In a write, a path stands where an attribute does, as `assoc-in` takes it:

```clojure
[:tickets {:change/id c :ticket/id id} {[:ticket/learnt :checks] checks
                                        [:ticket/learnt :runs]   nil}]    ; nil takes the key out
```

- Maps that are missing on the way are made. A number is a place in a vector, which is
  there, or the one after its last; nil takes that element out. Places are those before the
  write, however many are written. A path through anything else is refused.
- What is made anew is written whole.
- To write one attribute whole and by a path at once, or by two paths of which one is
  within the other, is refused: which is first would not be said.

**Not to write over what another wrote**, a write says what it read:

```clojure
[:tickets {:change/id c :ticket/id id :entity/was {[:ticket/learnt :checks] checks-read}}
          {[:ticket/learnt :checks] (conj checks-read another)}]
```

When it is something else by then, all of the transaction is refused, `:conflict`, and the
writer reads again. A nil there says that there was none. It is for any attribute of any
kind, not only for data.

## 4. Merging

By its parts, with no rule to declare:

- **A map** key by key, and so on within. A key one side took out and the other changed stays.
- **A set**: what either side added is there, what either took out is not.
- **A vector** by its stretches, as lines of a text are: what the two sides wrote at
  different places is all there; what both added at one place is there, ours first, and once
  if it is the same. What one side took out and the other changed stays. An element that
  both changed is merged within when both sides kept as many elements there.
- **Anything else** both wrote differently is a conflict of the attribute, ours standing there
  and all else merged. The conflict tells the paths, `:conflict/paths`. Taking a side takes
  those parts of that side, and leaves what else was merged; what was written to the
  attribute since is not kept, as with any other.
- **Where one side took out the whole attribute** and the other changed it, that is a
  conflict of all of it, as with any other.

A kind's `:kind/merge` is given the values as data, and may decide otherwise.

## 5. Where it is kept

- **In the database it is text**, one value, as a unit's tree and a `:text` are. Datalog finds
  the entity, not what is within its data; that is Clojure's to ask of the graph.
- **Printed in one way**, keys and sets in order, since the id of a snapshot is a hash of
  what it holds: equal values are one text, whoever wrote them.
- **In a directory** it is data in `clodolt/tickets.edn`, laid out as the rest of that file,
  so that a line diff of it says something.
- It is not smaller for being data. Written, all of the attribute is stored again, as now.

## 6. The web interface

It shows data folded, part by part (web.md). A change's page says what differs within, by
its path, in place of the old and the new value. What is asked for of all entities is
without data, by `:entity/only`: a table has no column of it, and an entity's page asks
for that one whole.

## 7. From a string to data

A string is data too, so changing `:type :string` to `:type :data` leaves every entity
fitting, each value being the string it was. Then each is written as what it says, in the
same transaction or later. Old changes keep their kind, and their strings.

CloDolt does not read strings into data by itself: a text that happens to read as a map may
be meant as text. For the tickets that is a few lines, Mitosis's to run.

A CloDolt from before this knows no `:data`. So all that use one project are updated before
a kind there has it: the server, and any program that has CloDolt within it.

## 8. The order to build it in

1. The type: written, kept, read back, in the API, in a directory, in a backup, in the diff.
2. Merging by parts.
3. Paths in a write, and `:entity/was`.
4. `:entity/only`.
5. The web interface.

Each is of use without the next. All of it but the storing is pure, and tested as such.

## 9. Left out

- **A schema for data**, malli's say. A kind may be given one later, without changing what is here.
- **References within data**, and finding an entity by what is within: an attribute of its own does both.
- **Big values stored apart**, by their hash, as an asset is. The tickets' are stored whole
  today, as strings; to be measured if values grow.
