# Seeing the tasks: Board, Projects, branches

Three views over every project's `tasks.org`: the Board (what is at which
stage), Projects (which project has what, and when), and the `branches` block
inside each `tasks.org` (which branch belongs to which task).

Related: [the task flow](tasks.md), [scratchpad frames](scratchpad.md) (the
Board in a frame of its own).

## The Board

`SPC 5 o`, or `b` in the agenda dispatcher (`SPC o A b`). One block per stage
in pipeline order, ideas at the top, DONE and DROPPED gathered at the bottom
as the pile to archive:

```
Ideas
 zf80:                                 IDEA Tidy the README

Ready
 zf80:                                 TODO Disassembler listing

Plan: interview running, or waiting for your approval
 zf80:        plan?                    PLAN Board says whether agents are jailed

Red: pi is working
 zf80:        feat/tape-loader         RED Tape loader

Green: tests pass, review it

Review: needs you

Waiting: on something outside the repo
 zf80:        jail-check on the Mac    WAIT Autopilot on agent events

Done: archive when ready
 zf80:                                 DONE Ship the jail
```

The column after the project shows, in this order of preference:

| shows | when |
|---|---|
| the `:REASON:` | the task is WAIT |
| `plan?` | the task is PLAN and the interview has not written `PLAN.md` |
| `approve!` | the task is PLAN and `PLAN.md` has no `Approved:` line |
| the branch | otherwise, once the task has one |

Ready and Ideas list leaves only. `SPC 5 n` on a row moves that task one
stage on. `SPC 5 O` narrows the Board to the project it was opened from and
back; it is the agenda's category filter, so `|` clears it.

## Projects

`SPC 5 P`. Each known project with open tasks gets a block headed
`<repo>: N open`, work in flight above TODOs and ideas:

```
Scheduled and due
Friday     11 December 2026
 zf80:       In   9 d.:  TODO Disassembler listing
Monday     14 December 2026 W51
 kobold:     Scheduled:  RED Dice roller
Sunday     20 December 2026
 zf80:       Deadline:   TODO Disassembler listing

kobold: 3 open
              the printer profile      WAIT Map export
 12-14        feat/dice-roller         RED Dice roller
                                       IDEA Saving throws

zf80: 2 open
 !12-20                                TODO Disassembler listing
                                       IDEA Tape loader
```

- A row shows the task's dates, then what the Board shows (reason, plan mark
  or branch), then its state and heading.
- `12-14` is the day it is `SCHEDULED`, `!12-20` the day of its `DEADLINE`.
  Set them as anywhere in org: `SPC m d s` and `SPC m d d` on the heading.
- The first block appears only when an open project has a date. It covers the
  next two weeks and leaves empty days out; today carries overdue items and
  org's warnings of deadlines ahead (`In   9 d.` above).
- Finished tasks are left out, and a project with nothing open gets no block.
- `SPC 5 n` works on its rows as on the Board's.

The list of projects is read when the view opens: a project added since shows
on reopening, not on `g`.

## Other agenda views

| key in the dispatcher | view |
|---|---|
| `b` | the Board |
| `w` | Last week: the log of state changes, so of the flow |
| `r` | Needs my review: every REVIEW task |

They join `org-agenda-custom-commands`, replacing only commands of yours
under those keys.

## Which files the agenda reads

`org-agenda-files` is extended, not replaced. Every agenda command:

- adds the `tasks.org` of each known projectile project, remote projects
  skipped, to whatever the variable holds (`org-directory` when it holds
  nothing);
- drops the ones a project no longer has.

Each file's agenda category is its repo name, which is the first column on
the Board.

## The `branches` block

Under `* Branches` in each `tasks.org`, refreshed on every save and by
`SPC 5 b`:

```org
* Branches
#+BEGIN: branches
| Branch           | Last commit   | Task        | State   |
|------------------+---------------+-------------+---------|
| feat/spare-idea  | 6 minutes ago | NONE        | merged  |
| feat/tape-loader | 6 minutes ago | Tape loader | ahead 2 |
#+END:
```

| State | means |
|---|---|
| `ahead N` | N commits not on main |
| `merged` | main contains the branch; a branch with no commit of its own yet reads so too |
| `DONE! …` | its task is done; `DONE! delete branch` marks a leftover |

- `NONE` in the Task column: no task links to the branch. `SPC 5 l` on the
  row links it to a task, or to a new IDEA named after it.
- The block only matches headings with a TODO keyword, so a stray `:BRANCH:`
  on `* Branches` itself shows as `NONE`.
- It lists the branches under `+tasks-branch-prefixes`
  ([Branch prefixes](tasks-reference.md#branch-prefixes)).
- Main is `origin/HEAD`, else `main`, else `master`.
- `r`, `R`, `d` and `c` with point on a row act on the task linked to it.
