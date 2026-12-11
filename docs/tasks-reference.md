# Tasks: the commands in detail

What `s`, `t`, `d` and `x` do step by step, and the settings behind the
[task flow](tasks.md).

Related: [the plan](tasks-plan.md), [the views](tasks-views.md),
[the jail](jail.md).

## What `s` does

On a leaf IDEA/TODO at point; on a parent it asks for one of its leaves;
elsewhere it asks for any leaf.

1. Asks the branch name, proposing `feat/<slug of the heading>`, and
   `:ACCEPT:` if the task has none.
2. Goes through the repo review if one is due. Cancel it and nothing changes.
3. Creates the branch in a new worktree, `.worktrees/<branch>` with slashes
   as `-`. The directory is excluded from git and left out of lsp's file
   watching in the main checkout.
4. Sets `:BRANCH:`, defaults `:MODEL:` to `local`, moves the task to PLAN and
   refiles its whole tree under `* Active`.
5. Opens a pi session in the worktree, named after the branch, on the task's
   `:PLAN_MODEL:` (else `:MODEL:`), with the interview draft in its input. A
   session whose input already has text gets the draft on the kill ring
   instead.

`C-u s` also asks which model runs the interview and stores it as
`:PLAN_MODEL:`. A `tasks.org` without a top-level `* Active` heading stops `s`
before anything changes; tags, cookies and a priority on that heading are
fine. A task already linked keeps its `:BRANCH:`.

## What `t` does

Runs the tests of the tree at hand, in the jail: the task's worktree for a
task in `tasks.org` or from any buffer of that worktree, else the current
project. The command is that tree's own, looked up as under
[Set a repo up](tasks.md#set-a-repo-up), with the tree's dir-locals applied whatever
buffer you are in.

A task's run leaves it GREEN or RED when the compilation finishes and echoes
the plan's tick count:

```
Tape loader: GREEN, but plan: 2/3 tests ticked
```

A GREEN while plan tests are unticked is flagged like that, since it only
says the existing tests pass.

## What `d` does

In order, stopping at the first refusal:

1. refuses if the main checkout is dirty, or the worktree holds uncommitted
   or untracked work;
2. refuses while the task's `PLAN.md` lists anything under `## Open`
   (`C-u d` merges anyway);
3. asks before merging a diff that touches [agent guards](jail.md#agent-guards);
4. runs the worktree's tests there, in the jail. Failing tests leave the task
   RED;
5. fetches `origin/main` before deciding whether the branch already landed
   there, then merges `--no-ff` into main as `Merge feat/x: <heading>`. A merge that cannot finish (main cannot
   fast-forward to origin, conflicts) leaves the task WAIT with the obstacle
   as `:REASON:`;
6. ends the task's pi session, removes the worktree, deletes the branch
   (asking about `origin/<branch>` if it exists), marks the task DONE.

Nothing is pushed, except the deletion of `origin/<branch>` when you say yes
to it. A task left RED or WAIT keeps its session.

## What `x` does

Throws the agent's work away and undoes `s`:

- asks first, naming how many commits go;
- ends the task's pi session and every process it started;
- removes the worktree, uncommitted files included;
- deletes the branch, keeping its tip at `refs/aborted/<branch>` for reading:

  ```sh
  git log refs/aborted/feat/tape-loader
  ```

- returns the heading to the state it was started from (by its own state
  log, else TODO), dropping `:BRANCH:`, `:REASON:` and `:SESSION:`, keeping
  `:ACCEPT:`, `:MODEL:` and `:AGENT:`.

It refuses a branch main already contains: that is `d`'s job.

## Nested tasks

A sub-heading with a TODO keyword is a part of its parent:

```org
** IDEA Tape support
*** IDEA Tape loader
*** IDEA Tape saver
```

- Only leaves start. Here `s` on `Tape support` asks which of the two.
- Pickers list trees in file order, each tree's deepest leaves first. The
  Board's Ready and Ideas blocks skip parents until their children close.
- Starting a leaf moves its whole tree, ancestors still IDEA, under
  `* Active`. Each leaf gets its own branch, and the interview draft carries
  a `PART OF: Tape support` line.
- A parent cannot be marked DONE or DROPPED while a sub-task is open
  (`org-enforce-todo-dependencies`, buffer-local). `:NOBLOCKING: t` on a
  heading opts out. A parent becomes startable once its parts are closed.

## Agents

A task is worked by pi unless it says otherwise. `SPC 5 A` on the task picks
among the agents the `ai` module provides and keeps the choice in `:AGENT:`:

```org
** IDEA Tape loader
:PROPERTIES:
:AGENT:    hermes
:END:
```

Set it before `s`. The flow is the same keys; what differs:

| | pi | Hermes |
|---|---|---|
| session | pilish, named after the branch | an [agent-shell](coding-agents.md#hermes) at the worktree |
| the interview opens with | `/skill:grilling <heading>` | `Load your grilling skill and interview me about: <heading>` |
| the skill lives | in the worktree; `s` and `c` offer to copy it in | in Hermes' jail profiles; `M-x +ai/hermes-install-skill` once |
| a draft for an input that has text | goes to the kill ring | is appended to it |
| `p` | replaces what the input held | appends, since the input cannot be cleared from outside |
| a line sent while the agent is busy | queued by pilish | queued by agent-shell |
| `:MODEL:` picks | pi's flags | a Hermes profile: `claude` is `jail`, `local` is `jail-local` |
| after an Emacs restart, `c` | finds the session by its name | reopens the conversation `:SESSION:` names |

`:SESSION:` is written by Emacs once the shell has a session. Delete the
property to make `c` start a new conversation. `x` drops it with the branch.

An `:AGENT:` nobody provides stops the command and lists the names there are.
Changing it on a started task does not end the other agent's session: `x` and
`s`, or end that session yourself.

## Models

`:MODEL:` runs the work, `:PLAN_MODEL:` the interview (absent, it is
`:MODEL:`). Their values map to pi flags through `+ai-pi-model-args`, to a
Hermes profile through `+ai-hermes-model-profiles`, and to a jail network
through `+ai-pi-model-networks`:

| value | pi runs with | Hermes runs as | network in the jail |
|---|---|---|---|
| `local` | `--model qwopus-coder` | `jail-local` | llama-server's port on loopback only |
| `claude` | `--provider anthropic --model claude-sonnet-4-6` | `jail` | open |

To add one for pi:

```elisp
(add-to-list '+ai-pi-model-args '("local-think" "--model" "qwopus-reason"))
(add-to-list '+ai-pi-model-networks '("local-think" . "local"))
```

For Hermes a model is a profile, and a profile needs its own write rule in
`agent.sb`, so adding one is an edit to both.

The flags apply when a task's session starts. A value missing from the list
stops `s` and `c` before the review, rather than starting pi on its default
model with the network open.

## Branch prefixes

`+tasks-branch-prefixes` (default `("feat/")`) picks the branches the
`branches` block lists and the prefix `s` proposes; with more than one, `s`
asks which. It is safe as a dir-local:

```elisp
((nil . ((+tasks-branch-prefixes . ("feat/" "fix/")))))
```

## Leftovers from the old flow

A branch the old flow left checked out in the main checkout keeps working
there; `d` then tests it there, as before.

## Where the code is

All under `modules/my/tasks/`:

| file | holds |
|---|---|
| `config.el` | the variables you set, capture, `s` and `+tasks/init` |
| `autoload/flow.el` | next, review, test, done, abort |
| `autoload/plan.el` | the plan gate |
| `autoload/worktree.el` | worktrees |
| `autoload/branches.el` | the `branches` block |
| `autoload/agenda.el` | the Board and the agenda files |
| `autoload/projects.el` | the Projects view |
| `menu.el` | the `SPC 5` menu |
