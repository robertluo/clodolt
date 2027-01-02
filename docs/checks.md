# Checks: what only a program can tell, kept to by a protected branch

Status: agreed 2027-01-02, built in the order of section 6.

A decision may have a rule, and one that is enforced keeps `main` from moving to what is against
it (data-model.md, Decisions). A rule is a query, so it finds what the graph says at once: who
uses what, and where. This lets a decision name a **check** instead: a function that whoever
runs CloDolt gives it, which may take its time.

## The gap

- **Proofs.** A language whose definitions are kept here, and proved rather than tested, wants
  `main` to hold only what is proved. Tried 2027-01-02 with 1,834 of its definitions: one branch
  used a definition, the other asked more of whoever uses it. Each was proved by itself, and
  they merged with no conflict; what came of it was not proved. No rule can say so: it takes
  the language's own prover, and 21 seconds.
- **Tests.** That `main` passes its tests is a habit here, and nothing keeps to it.

CloDolt knows of neither. It asks something that knows, and keeps to the answer.

## 1. What a project says

    [:decisions nil {:change/id c
                     :decision/name "proved"
                     :decision/why "What is on main is proved: others build on it."
                     :decision/check :proofs
                     :decision/enforced? true}]

A decision has a rule (`:decision/where`) or a check, not both. All else is as it was:

- It is versioned with the code, merged, and in `clodolt/decisions.edn`.
- **A write is never refused for one.** What is not proved may be stored on any other branch.
- **Only what a change adds is told**: what is found in it, and not in what it sits on.
- **A change may loosen it**, or take it out. That is in its diff, for who moves `main`.
- Not checked are the first code a branch gets, a fetch, an undo and a restore.

## 2. What a program gives

Like formats and collections, as a value, to `connect`:

    {:checks {:proofs {:known (fn [db commit] …)     ; what is found, or nil: not worked out yet
                       :find  (fn [db commit] …)}}}  ; works it out, and keeps it

What is found is a list, empty when all is well:

    [{:in {:def/id id} :name "zz/two" :why "low is owed"}]

- **`:known` answers at once.** It looks up what was kept, and works nothing out.
- **`:find` may take minutes.** It is asked once for the same thing, however many wait, and for
  one thing at a time. It answers by keeping what it found, for `:known` to tell. A check
  without it is one that something else works out.
- **The check keeps what it found, not CloDolt**, by a key of its own: the hash of the code it
  read, and of what read it. So a rebase, or a new description, often needs no new run.
  `runtime` keeps the results of tests so already.
- **`db` may be what `with` answered**, so a merge can be checked before it is made.

## 3. When `main` moves

A transaction holds its project's lock, and everybody else's writes wait for it. So nothing is
worked out there:

1. Someone asks for the check of a change, compared with the one `main` is at, as the move
   compares it (`:diff/base`, section 4). It runs beside everything else, and nobody waits but
   who asked.
2. They move `main`. Within the lock only `:known` is asked.

| `:known` says | the move |
|---|---|
| nothing found that was not there before | is done |
| something found | is refused, naming it |
| not worked out yet, for the change or for where `main` is | is refused, saying so |
| there is no such check here | is refused, as with a rule that does not run |

Where nothing is found in the change, `main` is not asked about. Where something is, it is told
only once it is known which of it `main` has already.

**No answer can be out of date.** A commit never changes, so what was found in it stays so. When
`main` has moved on meanwhile, the change does not descend from it any more, and the move is
refused as it is today. It is merged, which is another commit, and that one is checked.

## 4. Asking for it

`:violations` has what rules find, and gets what checks find beside it:

    {:violations {{:change/id c} ?v}}                                       ; what is known
    {:violations {{:change/id c :check/run? true :check/wait-ms 30000} ?v}} ; work it out
    {:violations {{:change/id c :diff/base m :check/run? true} ?v}}         ; before `main`, at m, moves to c

- One not worked out has `:violation/state`, `:unknown`, or `:running` while it is being
  worked out. It is never left out, since silence would read as "all is well".
- To look runs nothing. To run one takes a member, as running tests does.
- A run that fails or is cut short has found nothing out: `:violation/error` says why, and it
  can be asked for again. Why is told until then, or until the server stops.
- Where something is found in the change, what it is compared with is worked out too, unless
  that is known: only so can it be told what the change adds.
- A change's page shows each, with a button for what is not worked out yet.

## 5. What it is not

- **Not a vote of another machine.** What was found is this machine's, and does not travel with
  commits: who receives them works it out anew.
- **No queue.** Nothing moves `main` by itself once a check is through. Who asked does.
- **Not a sandbox.** A check is the server's own code, given by who runs it. A project can only
  name one.

## 6. Steps

Each is of use without the next.

1. ✔ `:decision/check`, `:checks` to `connect`, and the move (sections 1 to 3). Tried with checks
   made up for the tests.
2. ✔ Working it out: `:check/run?`, waiting, one run for all who ask (section 4).
3. The first real one: `:tests`, of the `runtime` component. It finds the tests that fail, by
   the results `runtime` keeps.
4. The web client.

`:proofs` belongs to the language's project, and needs 1 and 2. So does Mitosis, to ask of
a proposal what a check finds in it.

## 7. Decided

1. **A check is a kind of decision**, not a setting of the project for an admin alone to
   change: that could not be loosened by a change, but would be no part of the history, and a
   second way to say what `main` keeps to.
2. **What is not worked out is refused**, and is asked for first. The move does not wait for
   it: a request would stay open for minutes, and the change may have moved on by then.
3. **A project with checks of its own has a small server program of its own**, made of the same
   parts as `clodolt serve`, which gives them to it. `clodolt serve` loads no code it is told
   the name of: a language's prover is not for the process that serves all projects.

A project that names no check is as it was.
