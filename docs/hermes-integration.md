# Hermes: a second agent, over ACP

Status: steps 1 to 3 are in `modules/` (`SPC 6`, the jail profiles, the
guards, Hermes as a task's agent, the session kept on the task); the rest is
design. Facts checked 2026-12-11 against Hermes' docs and agent-shell 1.0.2
(`43bb57a`). Nothing here has run on a Mac, or against a real agent-shell or
Hermes: the code is tested against stand-ins. See "To check on the Mac".

This file is not called `hermes.md`: Hermes loads a file of that name as
context, so the guards below treat the name as an agent input.

## Why

- `docs/autopilot.md` stalls on one fact: pi cannot tell Emacs anything, so
  the design needs a pi extension writing `.pi-settled` and file watches on
  the worktree. An ACP client is told: agent-shell emits `turn-complete`
  (with the stop reason), `permission-request` and `tool-call-update` as
  events in Emacs. "Settled" and "pi asks" stop being guesses read off files.
- Hermes has sub-agents (`delegate_task`), so the grilling skill's "dispatch a
  sub-agent for facts" has something to call; `AGENTS.md` works around their
  absence in pi.
- `+tasks-agent` is already the one seam between the flow and an agent. A
  second agent is a second plist, not a second flow.

## Facts the design rests on

- Hermes runs as an ACP server on stdio: `hermes acp`. The process is started
  by the client, so Emacs starts it and the jail wraps it. The other Emacs
  route, the `hermes` package on NonGNU ELPA, talks to Hermes' gateway, a
  daemon Emacs does not start and the jail cannot wrap, and offers an eval
  endpoint into Emacs, which `agent.sb` exists to deny.
- agent-shell ships a Hermes entry (`agent-shell-hermes-make-agent-config`,
  `agent-shell-hermes-acp-command`, default `("hermes" "acp")`).
- `agent-shell-command-prefix` is put before every agent command and every
  shell command agent-shell runs; a function gets the shell buffer, whose
  `default-directory` is the session's directory. The prefix is applied when
  the client is made, so on restarts too. agent-shell's own "is the agent
  installed" check then sees `sandbox-exec`, not `hermes`; `SPC 6` checks for
  `hermes` itself.
- With `agent-shell-text-file-capabilities` on, an agent may ask the client
  to read and write files: Emacs would do it, with your rights.
- ACP binds the session's directory to Hermes' file and terminal tools.
  Dangerous commands come to the editor as permission requests (once, session,
  always, deny); "always" is written to the profile's allowlist. Edit
  approval has session modes: default, `accept_edits`, `dont_ask`.
- A Hermes profile (`hermes -p <name>`, `~/.hermes/profiles/<name>/`) has its
  own config, `.env`, memory, sessions, skills, logs and allowlist; the code
  install and root OAuth logins are shared. `hermes profile create` copies the
  model and API keys, not bot tokens. Hermes' docs say profiles are not
  sandboxes; here the jail is.
- Hermes writes skills and memory for itself, and its config holds hooks, MCP
  servers and the command allowlist. A jailed Hermes writing the default home
  would be writing what your unjailed Hermes and its gateway run later.
- Context files, first match wins: `.hermes.md` / `HERMES.md` (looked for up
  to the git root), `AGENTS.override.md`, `AGENTS.md`, `CLAUDE.md`,
  `.cursorrules`; `.cursor/rules/*.mdc` in the working directory. More
  `AGENTS.md`, `CLAUDE.md` and `.cursorrules` are picked up from
  subdirectories as tools touch them. So this repo's `AGENTS.md` (house
  rules, the plan gate) reaches Hermes as it reaches pi, unless a
  `.hermes.md` shadows it.
- ACP's default toolset has files, terminal, web, memory, skills,
  `execute_code` and `delegate_task`; no messaging, no cron.
  `platform_toolsets.acp` in the profile's `config.yaml` narrows it.
- Local models (read 2026-11-29, not rechecked): Hermes refuses a local
  endpoint under a 64k context. `qwopus-coder` (65536) passes;
  `qwopus-reason` (32768) does not.

## Pieces

### 1. `SPC 6` (done)

`+ai/hermes` in `modules/my/ai/autoload/hermes.el`: refuses without `hermes`
on `PATH`, focuses the project's Hermes shell when it has one, else goes
through the trust review as agent `hermes` (reviews are kept per agent) and
starts agent-shell at the project root. `+ai--agent-shell-jail-prefix` is
`agent-shell-command-prefix`; `+ai--require-agent-shell-jail` refuses to
start where the jail applies and the prefix is something else. File
capabilities are off. Packages: `shell-maker`, `acp`, `agent-shell`.

### 2. The jail profile (done)

`+ai-hermes-profile` is `jail`; `agent.sb` allows writes under
`~/.hermes/profiles/jail` and no other part of `~/.hermes`. What a jailed
session learns stays with jailed sessions. Setup is `hermes profile create
jail` once, outside Emacs.

### 3. Hermes' inputs join the guards (done)

`.hermes.md`, `HERMES.md`, `.cursorrules` and `.cursor/rules` are scanned by
the trust review, denied to jailed writes by name (any case) and count as
agent guards at `r`/`R`/`d`. They apply to pi and hax runs too: whoever
writes them, Hermes reads them.

### 4. Hermes as a task's agent (done)

`+tasks-agents` names the agents; a task picks one with `:AGENT:`
(`SPC 5 A`), and a task that names none gets pi. Every call the flow makes
goes to the task's own agent. What each key is:

| key | pi | Hermes |
|---|---|---|
| `:launch` | pilish session named after the branch | agent-shell at the worktree; one shell per directory, so the worktree is the session name |
| `:send` | pilish input, `pilish-send` | `agent-shell-prompt-queue`: sent now, or queued while the agent is busy |
| `:prefill` | pilish's input when empty, else the kill ring | `agent-shell-insert`, appended to whatever the input holds |
| `:input-buffer` | pilish's input buffer | none, so `p` cannot clear the input first |
| `:stop` / `:live-p` | process tree, chat and input buffers | the shell buffer; killing it shuts the agent's process group down |
| `:jail` | `+ai--jailed` | the same |
| `:models`, `:check-model` | `+ai-pi-model-args` | `+ai-hermes-model-profiles`: a profile per model |
| `:interview-opening` | none: `/skill:grilling <heading>` | `Load your grilling skill and interview me about: <heading>` |
| `:own-skills` | none: the skill is copied into the worktree | set: Hermes reads skills from its profile, `M-x +ai/hermes-install-skill` puts it there |

A profile holds its model, so `:MODEL: claude` runs as `jail` and
`:MODEL: local` as `jail-local`, the latter on the loopback-only jail
network. The shell remembers its profile and network, so a restart of the
shell starts the same way. Approving a plan whose two models differ stops the
shell and starts one as the other profile, as a new conversation.

### 4b. The session on the task (done)

An ACP session has an id. When a task's shell has one, Emacs writes it to
`:SESSION:` on the heading; `c` with no shell running asks agent-shell to
reopen that session. `x` drops the property with the branch. pi has no ids:
pilish finds its session by the branch name.

### 5. Autopilot on events

`docs/autopilot.md` with its signals replaced: `turn-complete` is "settled";
a turn that ends without `## Done` in `PLAN.md` is "pi asks"; a
`permission-request` while you are away is a WAIT reason of its own; the
stall timer restarts on `tool-call-update`. No extension, no `.pi-settled`,
no watches. The loop, the tries and the Board prefixes stay as designed.

## Order of work

1. `SPC 6`, the profile, the guards. Done; `bin/jail-check` on the Mac next.
2. The seam: an agent per task, its own interview opening and skills. Done.
3. Hermes' plist, a profile per model, the session id on the task. Done.
4. The Board and Projects rows show the session's state (working, asks,
   your turn) from agent-shell's events. Next.
5. Autopilot's settle and stall on those events, for Hermes first; pi keeps
   its keys until `settled.ts` exists or pi goes.

## To check on the Mac

- `bin/jail-check`: the new probes (profile writable, default home not,
  `.hermes.md` / `.cursorrules` / `.cursor/` denied, `hermes -p jail acp
  --check` starts).
- A real session under `log stream --predicate 'sender == "Sandbox"'`: what
  else Hermes writes (lock files next to the root `auth.json`, caches, a
  browser profile) and whether `-p jail` reads the default home's `.env`.
- Whether `~/.hermes/.env` and the root `auth.json` should join the read
  denials: they hold your bot tokens, and every jailed run can read them
  today, pi and the tests included.
- That agent-shell's permission prompts appear for a dangerous command, and
  that `accept_edits` is bearable inside the jail.
- `jail-local`: Hermes pointed at `http://127.0.0.1:8080/v1` starts with the
  loopback-only network, which allows no name lookups.
- The skill: that Hermes finds `skills/grilling/SKILL.md` in a profile, and
  that the opening line makes it load it.
- The session: that `init-session` fires with the id in the shell's state for
  new and reopened sessions, and that reopening by id works after a restart
  of Emacs.

## Decisions

- Q: Does Hermes replace pi in the flow, or sit beside it per task? → A: Beside it; `:AGENT:` picks, pi when absent.
- Q: Which session mode inside the jail? → A: `accept_edits`; dangerous commands still ask.
- Q: Models: a profile per model, or one profile and the model set over ACP? → A: A profile per model, `jail` and `jail-local`.
- Q: Who writes `tasks.org`? → A: Emacs alone; the jail denies it to every agent.

## Open

- Q4: The task flow itself: keep the nine keywords and enforce them
  (`autopilot.md`), or keep IDEA/TODO/ACTIVE/WAIT/DONE/DROPPED and read the
  stage from facts (branch, `PLAN.md`, last tested commit)?
