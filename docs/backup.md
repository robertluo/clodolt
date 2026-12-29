# Backup and restore

Status: a proposal, 2026-12-29. Nothing of it is built.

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
commit's code adding up to its hash; the first took 171 ms, the later ones about 72.

## 2. What a backup is

**A place** holds the backups of many databases: a directory, on another disk say, laid
out as a store. It is no export: no format of its own, nothing to be read by hand.

**A point** is a database as it was at one time: its name, the time, and its root. Points
share what they have in common, so all are kept, and one costs what changed since.

What is backed up is a project, or a whole server: the registry (projects, grants,
admins) and every project in it, deleted ones too.

## 3. Restoring

- **Never over what is there.** A point is restored as a project of a name that is free.
  To go back in place, restore beside, look, then delete the old one.
- **A server** is restored into a data directory that is empty.
- **All of it comes back**: every change, the operation log (so `undo` works on), settings,
  and for a server its grants. A project restored alone has the restoring user as admin.
- **It is given an id of its own.** Datahike knows a store by its id: a copy opened in
  the process that has the original open is answered *the original's connection*, and
  what is written to it goes there. A copy with only `clodolt.edn` changed is refused,
  since the root says the id too. So restoring writes a new id in both.
- **It is checked**: each commit's code is added up and compared with its hash. The same
  check can be asked of a point without restoring it.

## 4. As the API has it

A place is one more thing to connect to, and a project's value is what is backed up:

```clojure
(def place (connect {:backups "/Volumes/disk/clodolt"}))
(transact place [[:backups nil {:backup/of (db conn)}]])          ; a project, or a registry
(pull (db place) '{:backups ?all})      ; [{:backup/id :backup/name :backup/at :backup/size}]
(transact registry [[:registry nil {:project/name "demo-2" :project/from point}]])
```

```
clodolt backup DIR [PROJECT]            all of the server, unless a project is said
clodolt backup list DIR
clodolt backup check DIR [POINT]
clodolt backup restore DIR POINT NAME
```

It is a component, `backup/`. Core gives it the little that only core can: the values of
a store by key, and a database made from them under a new id.

Existing words are near: `op restore` moves branches back, and a deleted project is
restored by an admin. Hence `backup restore`, never `restore` alone.

## 5. Elsewhere

A place on another machine is served as a project is: it says which keys it lacks, and
takes those. It checks each against its key, which is a hash of it. Whoever can read a
place can read every project in it, so it is a server admin's.

## 6. Not in this

- Encryption, and object stores (S3).
- Taking old points away: it needs collection of what no point reaches.
- Reading a backup with another version of Datahike's storage than wrote it. A push does
  not depend on that; a backup does.

## 7. Order of work

1. A project to a directory and back: points, the new id, the check.
2. A whole server and back; the `clodolt backup` command.
3. `clodolt serve --backup DIR`: a point after work has paused, if anything changed.
4. A place on another machine.

To settle in step 1: that old snapshots, which say the old id in their settings, open
under the new one; and that a place refuses what does not match its key.
