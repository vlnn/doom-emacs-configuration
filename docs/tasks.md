# Tasks: from idea to merge

Each repo in the agent flow keeps a `tasks.org` at its root. A started task
gets its own branch, its own git worktree and its own jailed pi session; the
main checkout stays on main. For `$DOOMDIR` that is the config Emacs loads,
so a restart mid-task never loads the agent's code. One menu, `SPC 5`, moves
tasks along. Agents can read `tasks.org`; only Emacs writes it, and
[the jail](jail.md#what-stays-read-only-inside-the-project) holds them to that.

Related: [the commands in detail](tasks-reference.md),
[the plan](tasks-plan.md) (the interview and `PLAN.md`),
[the views](tasks-views.md) (Board, Projects, schedules),
[coding agents](coding-agents.md), [the jail](jail.md),
[one task end to end](flow-walkthrough.md).

## Set a repo up

`M-x +tasks/init` at the project:

- writes the `tasks.org` skeleton and opens it;
- adds `tasks.org`, `tasks.org_archive`, `.worktrees/` and `/PLAN.md` to
  `.git/info/exclude`, so they stay out of git without touching `.gitignore`;
- offers, asking before each, the `grilling` skill (`.agents/skills/`) and an
  `AGENTS.md` holding the plan gate. It never overwrites what the repo has.

The skeleton:

```org
#+TODO: IDEA(i) TODO(t) PLAN(p!) RED(r!) GREEN(g!) REVIEW(v!) WAIT(w!) | DONE(d!) DROPPED(x@)
#+COLUMNS: %45ITEM %8TODO %18BRANCH %7MODEL %12CLOSED
#+PROPERTY: MODEL_ALL local claude
#+PROPERTY: PLAN_MODEL_ALL local claude
#+ARCHIVE: %s_archive::* Archived

* Ideas
* Active
* Backlog
* Branches
#+BEGIN: branches
#+END:
* Journal
```

Then tell `t` and `d` how to test the repo. Either a `test` recipe in its
justfile (needs `just` installed):

```just
test:
    bin/test
```

or projectile's test command in a committed `.dir-locals.el`:

```elisp
((nil . ((projectile-project-test-cmd . "bin/test"))))
```

The justfile wins when both are there: the tests then run as `just test`.
Without `just` on `exec-path` Emacs says so and uses projectile's command.

## One task, in keys

1. `SPC 5 i`, type `Board says whether agents are jailed`. It lands under
   `* Ideas` as an IDEA.
2. `SPC 5 s` on it. Accept the branch name, give the acceptance line. Once the
   [repo review](coding-agents.md#the-repo-review) lets pi start, the task
   reads:

   ```org
   * Active
   ** PLAN Board says whether agents are jailed
   :PROPERTIES:
   :BRANCH:   feat/board-says-whether-agents-are-jailed
   :ACCEPT:   the first line of the Board says jail on, off or unavailable
   :MODEL:    local
   :END:
   - State "PLAN"       from "IDEA"       [2026-12-11 Fri 10:02]
   ```

   Its worktree is `.worktrees/feat-board-says-whether-agents-are-jailed`,
   and a pi session there holds the [interview](tasks-plan.md) in its input.
3. Send the input, answer pi's questions. pi writes `PLAN.md` and stops; the
   Board row says `approve!`.
4. `SPC 5 n`, read the plan, `y`. The task is RED and pi starts on the first
   test.
5. When pi says it is done: `SPC 5 n` runs the worktree's tests in the jail.
   They pass: GREEN.
6. pi cannot commit. Stage and commit its work in magit, in the worktree.
7. `SPC 5 n` shows the branch's whole diff against main and moves the task to
   REVIEW. `SPC 5 R` asks the local model for a second opinion.
8. `SPC 5 n` again: tests once more, merge `--no-ff`, session ended, worktree
   and branch removed, DONE.

`SPC 5 n` works from the task's heading, its Board row, or any buffer of its
worktree. `SPC 5 x` at any point throws the branch away and puts the task
back where step 2 found it.

## The menu

`SPC 5` anywhere, `SPC m w` inside `tasks.org`. `SPC m n` in `tasks.org` and
on agenda rows is `n` without the menu.

### Capture and start

| key | does |
|---|---|
| `i` | capture an IDEA into this project's `tasks.org` |
| `I` | add a sub-IDEA under the open task at point, or under a picked one |
| `a` | set `:ACCEPT:`, on ideas and in-flight tasks |
| `A` | set `:AGENT:`, who works the task: pi when unset, or [Hermes](tasks-reference.md#agents) |
| `s` | start a leaf IDEA/TODO: see [what `s` does](tasks-reference.md#what-s-does) |
| `c` | continue a started task: open its worktree (adding one for a branch without) and focus its pi session |
| `p` | put the interview draft back into a PLAN task's pi input: see [the plan](tasks-plan.md#when-the-draft-is-lost) |

### Move along

| key | does |
|---|---|
| `n` | next: whatever moves the task one stage on, per the [stage table](#stages) |
| `t` | run the tests: see [what `t` does](tasks-reference.md#what-t-does) |
| `r` | magit diff `main...feat/x`, task → REVIEW; echoes `:ACCEPT:`, a [guard note](jail.md#agent-guards) when the diff touches agent guards, and `plan: 4/5 tests ticked` when the worktree has a `PLAN.md` |
| `R` | AI review of that diff against `:ACCEPT:` and the task's `PLAN.md` (gptel `review` directive, fast model) into `*tasks-review:<branch>*`, the guard note first; task → REVIEW |
| `d` | done: see [what `d` does](tasks-reference.md#what-d-does) |
| `w` | wait: park the task, asking why; the reason is kept in `:REASON:` and shown on the Board until the task moves again |
| `x` | abort: see [what `x` does](tasks-reference.md#what-x-does) |

### Look

| key | does |
|---|---|
| `o` | the [Board](tasks-views.md#the-board) |
| `O` | flip the Board between this project and every project |
| `P` | [Projects](tasks-views.md#projects): each project's open tasks, schedules first |
| `f` | visit `tasks.org` |
| `l` | on a `branches` row: link that branch to a task, or to a new IDEA named after it |
| `b` | refresh the [`branches` block](tasks-views.md#the-branches-block) (also done on every save) |

## Stages

The keywords are the pipeline, and the commands move tasks along it.

| state | means | set by | `n` does |
|---|---|---|---|
| `IDEA` | captured, not committed to | `i`, `I`, `l` | `s` |
| `TODO` | ready: a leaf you intend to start | you | `s` |
| `PLAN` | started: pi is interviewing you, or `PLAN.md` waits for your approval | `s`, `n` on WAIT while the plan is not approved | [approve the plan](tasks-plan.md#approving) |
| `RED` | plan approved, pi is working; or the last test run failed | approval, `t`, `d`, `n` on WAIT once the plan is approved | `t` |
| `GREEN` | last test run passed | `t` | `r` |
| `REVIEW` | the diff is yours to read, with or without an AI verdict | `r`, `R` | `d` |
| `WAIT` | parked; `:REASON:` says on what | `w`, `d`, a keyword change by hand (asks why) | back to RED (PLAN while the plan is not approved), reason dropped, pi resumed |
| `DONE` / `DROPPED` | merged / abandoned | `d` / you | archive the subtree |

- Typing a keyword by hand works (`SPC m t`), but then nothing else happens.
- Every transition is timestamped (`!`), so the "Last week" agenda view is a
  log of the flow.
- `x` is the way back: it undoes `s`.
- After approval every step is still a key of yours.
  [autopilot.md](autopilot.md) is the design for running that stretch on
  events instead; none of it is built yet.

## Which task a command acts on

`r`, `R`, `d`, `c`, `p`, `w` and `x` look, in this order, for:

1. the linked task at point in `tasks.org`;
2. the task linked to the `branches` row at point;
3. the task on the current branch, so any buffer of a worktree: its pi chat,
   its source files;
4. a task you pick.

Two differ:

- `n` takes the heading at point in `tasks.org` or the row at point on an
  agenda, started or not, and refuses a heading without a keyword. From any
  other buffer it follows steps 3 and 4.
- `t` takes steps 1 and 3 and never asks: with no task found it runs the
  current project's tests and marks nothing.
