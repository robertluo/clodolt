# A remote that is Git

Status: design agreed 2027-01-01, nothing built yet. Names of new attributes and functions
are proposals until their step is done.

A project here and a repository on GitHub, say, are kept in step by the running server, in
the background. CloDolt stays the version control and needs no Git: this is for a project
that others reach through it.

## What is missing

- **By hand it is work, and goes wrong.** Bringing this repository's own code into the
  project `clodolt` (2027-01-01) took a clone, a linked folder, a sync, an export to
  compare, and more than one round. It came as one change, its many commits lost, and
  a bug that had code refer to the wrong namespace was found only because what came in
  was compared with what was there.
- **Nothing says how far apart the two are.** `main@origin` is where another CloDolt's
  branch was when last seen; of a Git repository there is no such thing.

## 1. Honest

What the two sides are said to be is what they are:

- **`main@github` is what GitHub has**, as of a time that is told. What could not be read is
  not said to be here: the branch stays at the last commit that was, and the one it
  failed on is named, with why and since when.
- **Nothing is overwritten.** Never a forced push. A local branch moves along only when
  nothing was added to it here.
- **What crosses is compared after.** A commit brought in is printed again and read, and has
  to say what Git's files say; a change going out is read back from the Git tree made of it
  before that is pushed. When they differ, it does not cross, and that is told.
- **One state for each branch**, always there to ask for:

| State | Here and there |
|---|---|
| even | the same |
| behind | there is more there; the local branch moves along |
| ahead | there is more here; it goes out, if the branch is one that does |
| diverged | each has what the other lacks: a person merges |
| rewritten | what was there is there no more (a forced push): nothing moves here |
| failing | since when, on which commit, and why; with the state it was in |

These are what an exchange between two CloDolts tells already, but for the last two.

## 2. The remote

A project's remotes are its settings, outside history (api.md, `:project`). One that is Git
says so, and which branches it is for:

```clojure
{"github" {:kind :git
           :url "https://github.com/owner/repo.git"
           :project "owner/repo"
           :in  ["main"]                  ; brought here, by itself
           :out []}}                      ; sent there, by itself: none unless named
```

- **In is by itself, out is by name.** Pushing makes public, so a branch goes out only when
  an admin has named it, and `main` is no exception.
- **Logins are Git's own** on the machine, its credential helper or ssh. CloDolt stores none,
  and a URL with a password in it is refused. Git is run so that it never asks: a login that
  is missing fails, and is told.
- **The server's copy** is a bare repository in its data directory. It is a cache: thrown
  away, it is fetched again. No folder of files is kept, and none of a person's is touched.
- **One CloDolt reads a repository.** What a definition's id is cannot be told from Git, so
  two that read it make two projects. Others clone the one that does.

## 3. Coming in

Every minute the server fetches. GitHub cannot call a server on one's own machine, so it is
asked. Then, for each commit that is new, parents first:

1. Its files are taken from the Git tree as values, `{path text-or-bytes}`.
2. They are read into a graph and matched with its parent's, as a view's edits are
   (data-model.md, Editing through the file view): what is the same keeps its id, renames
   are inferred.
3. It is stored as one commit with Git's message, author and date, and its parents.
4. It is compared (section 1).

When all are there, one operation moves `main@github`, and `main` with it where nothing was
added here. So it is one step to undo, and one cut short goes on where it was.

- **Which Git commit it is** is kept beside the commit, not in it: a commit's id is a hash of
  what it says, and GitHub is not what it says. Core keeps it as a string it does not read.
- **A merge** is matched with what CloDolt makes of its two parents, not with the first alone:
  else what the second brought would be new, under new ids. What Git's result says wins.
- **A commit that does not read** (a parenthesis missing, a var deleted that is still used)
  is passed over when a later one does: the change of the later stands for both, and says
  so. At the tip there is no later one: the state is failing until there is.
- **A squash merge** is a new commit that says what ours do. Where `main` here and there have
  parted but their code is the same, `main` moves to theirs. It is the one move that is not
  forward: nothing is lost by it, it is told, and undone as one operation.
- **What CloDolt cannot hold**, a symbolic link or a submodule, makes a commit one that does
  not read. Neither this repository nor lasagna-pattern has any.
- **Libraries are looked up** by running `clojure -Spath` on the commit's `deps.edn` in a
  folder of its own, thrown away after. That fetches what it names and runs none of the
  project's code. Macros are not expanded in the background, as that would.

## 4. Where it starts

At a Git commit that says what a change here does. The two are named, compared, and noted to
be each other; when they differ it is refused, with the files. From there on, only what comes
after is brought. History before it may be added later, below; it is not part of this.

An empty project starts at any commit: that one is its import.

## 5. Going out

For a branch in `:out` that is ahead, each change not there yet becomes one Git commit:

- **The Git tree is the parent's, with what the change edits.** A file it does not touch keeps
  its bytes. In one it does, each top-level form that says the same stays as it is laid
  out there, so a diff on GitHub shows what was changed and no more.
- **The message is the description**, the author and date the change's. **The author's email
  goes along, and is public from then on**: naming a branch in `:out` shows the
  names and emails that would go first.
- **Forward only.** When GitHub refuses, someone was faster: it is fetched, and the state says
  what is so now.
- **A change with an open conflict stays**, and so do those on top of it.
- **What went out is immutable here**, as what any remote's branch reaches: an edit after
  that is a new change on top. A branch whose changes are still being rewritten is
  better not named.

Of each that went out the Git commit is noted, so that it is known when it comes back.

## 6. In the background

As a backup is (`backup/keep-up`): the server is given a function that keeps up, and one
that ends it. One remote at a time, so a large one does not slow what people do; what fails
is told once and tried again each minute. A server that was off catches up when it starts.
A fetch can be asked for at once too.

It is the `git-interop` component's, over the API in process. Core gets three things: a
remote's kind, a commit's name elsewhere, and its state to ask for. It runs no Git.

## 7. Steps

1. **In, by hand.** The remote, the start (section 4), and a command that brings in what is
   new, with each commit compared and the state kept. Tried on a copy of the project
   `clodolt`; and on one of lasagna-pattern, which has merges and other people's layout,
   to measure what a commit takes.
2. **In the background**, for `clodolt`, in only.
3. **The state in the web client**, and where it failed.
4. **Out**, tried against a bare repository on this machine before any on GitHub.

What decides, which commits are new, what a branch's state is, what is passed over, what
may go out, is a pure function of what both sides hold, and tested as one. Running Git is
the rest.

## Open

- **How long a commit takes.** Reading one analyzes the whole project. An import of 4,700
  definitions took about 12 s; what a small commit takes, its parent being known, is not
  measured. When it is long, only the files it touched have to be read again.
- **Pull requests** as something of their own: a branch goes out, and the request is made on
  GitHub.
- **Tags** are not brought.
