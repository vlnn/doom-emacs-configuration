# The plan: an interview, then `PLAN.md`

`SPC 5 s` does not hand pi the task; it hands pi an interview. The agent maps
the decisions the task forces, looks facts up itself, and asks you only what
you alone can settle. What comes out is `PLAN.md`, which you approve before
any code is written.

Related: [the task flow](tasks.md), [why it is built this way](planning-flow.md),
[a real round of questions](flow-walkthrough.md).

## What `s` puts in pi's input

For the task from [tasks.md](tasks.md#one-task-in-keys):

```
/skill:grilling Board says whether agents are jailed

ACCEPT: the first line of the Board says jail on, off or unavailable

When the frontier is empty, write PLAN.md at the repo root:

# Plan: <heading>

ACCEPT: <the acceptance line>

## Decisions
- Q: <question as asked> → A: <the user's answer>

## Tests, in order
- [ ] `<test name>`: <X> should <Y>

## Functions
- `<name>` in `<file>`: <one line>

## Touches guarded files
- none | <paths>

## Open

Leave "## Open" bare when nothing is unresolved. Then say "PLAN.md written; waiting for approval." and stop.
```

A nested task also gets a `PART OF: <parents>` line after the first. The
shape comes from `+tasks--plan-format`, the same constant the checks below
read. For a task on [Hermes](tasks-reference.md#agents) only the first line
differs: `Load your grilling skill and interview me about: <heading>`.

## The interview

`/skill:grilling` loads the skill in `.agents/skills/grilling/` (upstream; its
README names the commit). pi asks a round at a time, each question with the
answer it would pick:

```
❓ Q1 - Where does the line go: a block of its own, or the Ideas header?
➡️ The Ideas header: no empty block when all is well.

❓ Q2 - What counts as unavailable?
➡️ No sandbox-exec, or pilish no longer starting pi where the jail hooks in.
```

Answer by number. When nothing is left open pi writes `PLAN.md` at the
worktree root and stops. Until you approve, `AGENTS.md` keeps it from editing
anything else.

## A plan

```markdown
# Plan: Board says whether agents are jailed

ACCEPT: the first line of the Board says jail on, off or unavailable
Approved: 2026-12-11

## Decisions
- Q: Where does the line go: a block of its own, or the Ideas header? → A: The Ideas header, so there is no empty block when all is well.
- Q: What counts as unavailable? → A: No sandbox-exec, or pilish no longer starting pi where the jail hooks in.

## Tests, in order
- [x] `+tasks--jail-line/says-on-when-the-jail-applies`: jail-line should read "jail on" where sandbox-exec is there and jailing is on
- [ ] `+tasks--jail-line/says-why-it-is-unavailable`: jail-line should name the missing piece
- [ ] `+tasks--board-block/puts-the-jail-line-in-the-ideas-header`: the Ideas header should end with the jail line

## Functions
- `+tasks--jail-line` in `modules/my/tasks/autoload/agenda.el`: the jail's state in a few words

## Touches guarded files
- modules/my/tasks/autoload/agenda.el

## Open
```

- `Approved:` is the line Emacs writes when you say `y`.
- pi ticks a test when it goes green. This plan reads `plan: 1/3 tests ticked`.
- `PLAN.md` is excluded from git and goes away with the worktree.

## Approving

The Board row of a PLAN task says `plan?` until the file exists, `approve!`
once it does. `SPC 5 n` on the task:

1. Without a `PLAN.md`: reopens the session and says the interview is still
   running.
2. With one that lacks a required line: stops and names it, as in
   `PLAN.md has no "## Open"`.
3. Otherwise shows the plan read-only beside the chat and asks
   `Approve this plan? (y, n, e to edit)`.

| answer | does |
|---|---|
| `y` | writes `Approved: <date>` under `ACCEPT:`, moves the task to RED and tells pi to start on the first test. It refuses over unsaved edits to the plan |
| `n` | reopens the session with `Plan not approved: ` in the input, for you to finish |
| `e` | opens the plan writable; each save asks pi to read it again and wait. The task stays PLAN; `n` again when ready |

Only the `Approved: <date>` line right under `ACCEPT:` counts. One the agent
writes elsewhere does not, and the plan is opened with file-local variables
off.

## What reads the plan afterwards

| command | reads |
|---|---|
| `R` | reviews the diff against the plan, as well as `:ACCEPT:` |
| `r`, `t`, `d` | show how many tests are ticked. Shown, not enforced |
| `d` | refuses while `## Open` has any line; `C-u d` merges anyway |
| `n` on WAIT | goes back to RED when the plan is approved, to PLAN when not |
| `c` | starts the session on the plan model until the plan is approved, on `:MODEL:` after |

Decisions the plan did not settle go through the same interview later and
land under `## Decisions`. Approval is not reopened for them.

## A better model for the interview

`:PLAN_MODEL:` can run the interview on a better model than the work; the
plan is the handoff.

```org
:PROPERTIES:
:MODEL:      local
:PLAN_MODEL: claude
:END:
```

`C-u SPC 5 s` asks for it and stores it. On `y`, when the two differ, the
session is stopped and started again on `:MODEL:`, and the go line is sent
once it is up. Values are listed under [Models](tasks-reference.md#models).

## When the draft is lost

`SPC 5 p` opens a PLAN task's pi session and puts the interview draft in its
input, replacing whatever was there; the old text goes to the kill ring. `c`
does this itself when it starts a fresh session for a PLAN task with no
`PLAN.md`.

## A worktree without the skill

`/skill:grilling` resolves only where the skill is: not in a worktree cut
before the skill reached the repo, nor in any worktree of a project that
never had it. `s` and `c` offer to copy it in, from the project's own copy
when it has one, else from this config's
(`$DOOMDIR/.agents/skills/grilling/`).

The copy is untracked work on the branch: commit it, and `d` asks about it as
an [agent guard](jail.md#agent-guards). For a task already open: `c`, say
yes, then `p` for the draft; or `x` and `s` for a fresh start.
