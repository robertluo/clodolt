# Backup and restore

Status: agreed 2026-12-29, and built in the order of section 7 (`robertluo.clodolt.backup`).

## What is missing

Two things exist, and neither is a backup:

- **A push** (data-model.md, Other machines) sends what the pushed branches reach. The
  operation log, settings, changes on no pushed branch, grants and the list of projects
  stay home.
- **Copying the data directory** by hand has all, but in no order: copied while
  something writes, its root may name what was not copied yet.

## 1. What a store is

A database is a set of values under keys. All but three are kept under a hash of what
they say and never change; the three (`:db`, `:branches`, `:clodolt/snapshot`) are roots
that say which is the latest. Nothing is ever collected. So:

- **What is under a hash is copied once.** A second backup copies what is new.
- **No lock, and no server stopped.** The root is read first, then what is there is
  copied, then the root is written: whatever the root reaches was there before it.
- **A backup is whole or is not there**, since its root comes last. One cut short goes
  on where it was.

Tried on a small project with a writer at work: five backups, four of them opened, each
commit's code there to the last value. A project of 69 commits, 53 MB in 5,224 files, took
1 to 4 s the first time and under 0.1 s the next; restoring it 1.5 s, checking it 7.

## 2. What a backup is

**A place** holds the backups of many databases: a directory, on another disk say, with the
files of each store as they are, `stores/STORE/`, and a file for each point,
`points/ID.edn`. It is no export: nothing in it is to be read by hand.

**A point** is a database as it was at one time: its name, the time, its store's id, and
the commit (Datahike's) it was at. That is enough for a root, as every commit is kept
under its hash beside being the latest once. Points share what they have in common, so
all are kept, and one costs what changed since. When nothing did, there is no new one.

What is backed up is a project, or a whole server: the registry (projects, grants,
admins) and every project in it, deleted ones too. A server is one point, with the commit
of each project. The registry is read first, so a project made meanwhile is not in it.
Databases that no project is in are not in it either: they are told of
(`:besides`), to be backed up by name.

## 3. Restoring

- **Never over what is there.** A point is restored as a project of a name that is free.
  To go back in place, restore beside, look, then delete the old one.
- **A server** is restored where none of its databases are: all of them, or none. Its
  registry is made last, so one cut short is no server. One project of it can be
  restored alone.
- **All of it comes back**: every change, the operation log (so `undo` works on), settings,
  and for a server its grants. A project restored alone has the restoring user as admin.
- **It is given an id of its own.** Datahike knows a store by its id: a copy opened in
  the process that has the original open is answered *the original's connection*, and
  what is written to it goes there. A copy with only `clodolt.edn` changed is refused,
  since the root says the id too. So restoring makes a new database, and writes the
  point's commit as its root with the new one's settings.
- **It can be checked**: `clodolt/unsound` hashes again all that is stored, values, files'
  bytes and commits, and names what is not there or not what its hash says. Some
  two dozen of the 398 files in use in a small project were damaged, and taken away, one
  at a time: each was told. What only
  older states of the log had is not looked at, since nothing reads it.

## 4. As the API has it

A project's value is what is backed up, and what a database is made from:

```clojure
(def place "/Volumes/disk/clodolt")
(backup/transact place [[:backups nil {:backup/of (clodolt/db conn)}]])   ; {:backup point :copied n}
(backup/points place)       ; [{:backup/id :backup/name :backup/at :backup/store :backup/commit}]
(def again (clodolt/connect {:database "demo-2" :from (backup/source place id)}))
(clodolt/unsound (clodolt/db again))                                      ; nil
(clodolt/transact registry [[:registry nil {:project/name "demo-2" :project/database "demo-2"}]])
```

A server is told by its connection, for its admin:

```clojure
(backup/transact place [[:backups nil {:backup/of server}]])
(clodolt/connect {:registry nil :from (backup/source place id)})          ; where there is none
(clodolt/connect {:database "demo-2" :from (backup/source place id "demo")})   ; one project of it
(clodolt/unsound (backup/source place id))                                ; checked, not restored
```

`clodolt/unsound` of a point makes the databases of it in the data directory, and drops them.

```
clodolt backup DIR [PROJECT]            all of the server, unless a project is said
clodolt backup list DIR
clodolt backup check DIR [POINT]
clodolt backup restore DIR POINT            the server
clodolt backup restore DIR POINT NAME       a project, as a new one
```

It is a component, `backup/`. Core gives it the little that only core can: where a value is
kept (`clodolt/stored`), a database made from that under a new id (`connect` with `:from`),
and the check.

Existing words are near: `op restore` moves branches back, and a deleted project is
restored by an admin. Hence `backup restore`, never `restore` alone.

**By itself**: `(backup/keep-up server place {:tell f})`, or `clodolt serve --backup DIR`. Each
minute it is looked whether the server is as it was at its last point. If not, a point is
made once a minute went by without a change, and at the latest after an hour, so that
steady work does not put it off for ever. It sees what other processes write too, since it
looks at what is stored. The place is to be there, and is never made: a disk that is away
would be taken for a new place on the one that is there. What fails is told, once, and
tried again each minute.

## 5. Elsewhere

A place may be on another machine, held by a server that takes backups. Its connection is
then what a directory is elsewhere here, for `transact`, `points` and `keep-up`:

```clojure
;; there
(clodolt/connect {:registry nil :user ann :server-collections (backup/collections "/Volumes/disk/clodolt")})
;; here
(def place (clodolt/connect {:url "http://air:8080" :reach robertluo.clodolt.http/pull}))
(backup/transact place [[:backups nil {:backup/of server}]])
;; to restore, a point is brought to a directory first: from any place to any other
(backup/transact "/tmp/back" [[:backups nil {:backup/from place :backup/id id}]])
```

```
clodolt serve --takes-backups DIR       there
clodolt backup http://air:8080          here; list, check, restore, serve --backup too
```

- **What goes over is what is not there.** The place says which files of a store it has
  (`:backup-files {{:backup/store id} ?sizes}`) and is sent the others, some 4 MB at a
  time, then the point. One cut short goes on where it was.
- **It is a server admin's**: whoever reads a place can read every project in it. The two
  collections, `:backups` and `:backup-files`, are the server's own, beside `:registry`. A
  name that leads out of the place is outside their schema.
- **What arrives is not hashed there.** `backup check` does that, best on the machine that
  has the place: of an address it fetches the whole point first.
- `clodolt serve` answers only its own machine, so the way there is a tunnel or an
  application's (data-model.md, Other machines).

A server with two projects, 160 MB in 19,291 files, went over HTTP within one machine in 15 s.

## 6. Not in this

- Encryption, and object stores (S3).
- Taking old points away: it needs collection of what no point reaches.
- Reading a backup with another version of Datahike's storage than wrote it. A push does
  not depend on that; a backup does.

## 7. Order of work

1. ✔ A project to a directory and back: points, the new id, the check.
2. ✔ A whole server and back; the `clodolt backup` command.
3. ✔ `clodolt serve --backup DIR`: a point after work has paused, if anything changed.
4. ✔ A place on another machine.

Old snapshots say the old id in their settings, and open under the new one all the same.
