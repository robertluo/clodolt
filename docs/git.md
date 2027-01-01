# A remote that is Git

Status: design agreed 2027-01-01; all four steps are built (section 7).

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
           :branches #{"main" "next"}     ; kept in step; without it, every branch there is
           :out #{"main"}                 ; go out; without it, none
           :sent {"4941dafb…" "90aa21c7…"} ; Git commits made of commits here, and those
           :starts {"8354fc83…" "117eebe2…"} ; a Git commit, and the one here it is (section 4)
           :failing {"main" {:commit "…" :why "…" :since #inst "…"}}}} ; only where it is so
```

- **Every named branch is kept in step, unless a set says which** (decided 2027-01-01). One
  that is there and not here is seen as `next@github`; no local branch is made of it. One
  deleted there is no longer said to be there; its commits stay. An empty set is none.
- **What cannot be followed is told**: a branch that parted before the commit this starts at,
  one with an `@` in its name, one the set names and that is not there.

- **Out is by name.** The set is about what comes in. Pushing makes public, so a branch goes
  out only when an admin has named it for that, and `main` is no exception (decided
  2027-01-01).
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

- **Which Git commit it is, its change id says**: the first 32 digits of Git's hash, each
  written as one of the letters `k` to `z`. So nothing is kept beside a commit, and a fetch
  cut short knows what is here. Only where it starts, and later what goes out, has to be noted.
- **A merge** is matched with what CloDolt makes of its two parents, not with the first alone:
  else what the second brought would be new, under new ids. What Git's result says wins.
  Git may merge more than two; here such a commit sits on the first two, and says so.
- **A commit that does not read** (a parenthesis missing, a var deleted that is still used)
  is passed over when a later one does: the change of the later stands for both, and says
  so. At the tip there is no later one: the state is failing until there is.
- **One whose files are those of a commit known already**, the same Git tree, says what that
  one does, and is not read: a branch of ours merged or folded there, or something taken
  back, keeps every id.
- **A squash merge** is a new commit that says what ours do. Where `main` here and there have
  parted but their code is the same, `main` moves to theirs. It is the one move that is not
  forward: nothing is lost by it, and it is undone as one operation. Not where theirs was
  rewritten. When others' work went into `main` there before the squash, its files are no
  commit's of ours: what the branch added is new, and the state is diverged.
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

    clodolt remote github https://github.com/owner/repo.git --git 8354fc83
    clodolt fetch --remote github
    clodolt remote github --branches main,next     # '*': every one again

## 5. Going out

For a branch that goes out (section 2) and is ahead, each change not there yet becomes one Git commit:

```
clodolt remote github --out main          # what would go, and whose names and emails
clodolt remote github --out main --yes    # let it; '' for none
clodolt push --remote github              # now; the server does it by itself, each minute
```

- **The Git tree is the parent's, with what the change edits.** A file it does not touch keeps
  its bytes. In one it does, each top-level form that says the same stays as it is laid
  out there, so a diff on GitHub shows what was changed and no more.
- **The message is the description**, the author and date the change's. **The author's email
  goes along, and is public from then on**: letting a branch out shows the
  names and emails that would go first.
- **Forward only.** When GitHub refuses, someone was faster: it is fetched, and the state says
  what is so now.
- **A change with an open conflict stays**, and so do those on top of it.
  The state is then that of the branch there; what Git refused is told with it (`:unsent`).
- **One deleted there goes out no more**, as GitHub does with a branch that was merged: it is
  taken off the names, and not made again.
- **The commit is the change's in all**: its committer and the time of it too, so making it
  again makes the same one. Nothing in it says CloDolt.
- **What went out is immutable here**, as what any remote's branch reaches: an edit after
  that is a new change on top. A branch whose changes are still being rewritten is
  better not named.

Of each that goes out the Git commit is noted (`:sent`), before it is pushed, so that it is
known when it comes back.

## 6. In the background

As a backup is (`backup/keep-up`): the server is given a function that keeps up, and one
that ends it. One remote at a time, so a large one does not slow what people do; what fails
is told once and tried again each minute. A server that was off catches up when it starts.
A fetch can be asked for at once too. `serve` does it for every project that has such a
remote (`robertluo.clodolt.git.remote/keep-up`), and prints what it did.

- **Where nothing is new, nothing is read again and nothing is written.** A tip that does
  not read is read once, not each minute. What stopped for another reason, a library
  that could not be looked up, is tried again after an hour, or with the next commit.
- **What was undone stays so** until there is something new there, or the server starts anew.
- **A commit that stops** holds up those after it, and no other branch.
- **A project that cannot be read**, or a repository that does not answer, is told of and is
  no hindrance to the others.
- **A remote changed while it was fetched from** is as it was set: the fetch notes nothing.
- **The state is there to ask for** (`:remotes`, api.md), and on the project's page: each
  branch as in section 1, what failed, which are left alone, and that the repository does
  not answer, since when. It is as of the last fetch. That one was rewritten there is kept
  until the branch here no longer has what was there.

It is the `git-interop` component's (`robertluo.clodolt.git.remote`), over the API in process.
Core has a remote's kind and where it fails, and makes a commit of what a folder says
(`robertluo.clodolt/commit-of`). It runs no Git.

## 7. Steps

1. ✔ **In, by hand.** The remote, the start (section 4), and a command that brings in what is
   new, with each commit compared and the state kept. Tried on a copy of the project
   `clodolt`; and on one of lasagna-pattern, which has merges and other people's layout,
   to measure what a commit takes.
2. ✔ **In the background**, for `clodolt`, in only.
3. ✔ **The state in the web client**, and where it failed: on the project's page.
4. ✔ **Out**, tried against a bare repository on this machine before any on GitHub.

What decides, which commits are new, what a branch's state is, what is passed over, what
may go out, is a pure function of what both sides hold, and tested as one. Running Git is
the rest.

## Open

- **How long a commit takes.** Reading one analyzes the whole project: about 5 s each for
  lasagna-pattern, 11 s for this repository, and some 10 s more for the first of a fetch and
  where a `deps.edn` changed, to read the libraries (2027-01-01). That does for what comes
  in a day; lasagna-pattern's whole history would take about 25 minutes. To be faster, only
  the files a commit touched have to be read again.
- **Pull requests** as something of their own: a branch goes out, and the request is made on
  GitHub.
- **Tags** are not brought.
- **`:sent` grows**, by some 90 bytes for each commit that goes out, in the project's settings.
