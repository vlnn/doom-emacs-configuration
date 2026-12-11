# The agent jail

On macOS, pi, hax, Hermes and the tests `SPC 5 t` / `SPC 5 d` run through
`sandbox-exec` with the Seatbelt profile `modules/my/ai/agent.sb`.
`modules/my/ai/jail.el` builds the command. The profile is read from the live
config, so an agent editing its project's copy changes nothing until you
merge and reload.

Related: [coding agents](coding-agents.md), [the task flow](tasks.md),
[testing the jail](testing.md#the-jail).

## What a jailed run looks like

pi started in `~/src/zf80` becomes:

```sh
sandbox-exec -f $DOOMDIR/modules/my/ai/agent.sb \
  -D PROJECT=/Users/you/src/zf80 -D HOME=/Users/you -D TMPDIR=/private/var/folders/… \
  -D NETWORK=open -D SSH_AUTH_SOCK=… -D EMACS_SOCKET_DIR=… \
  env UV_CACHE_DIR=/Users/you/.cache/agent-jail/uv GITLIBS=/Users/you/.cache/agent-jail/gitlibs \
  pi
```

`PROJECT` is the one tree it may write. For a task that is the task's
worktree, not the repo.

## What it may write

Only:

- the project;
- the temp dirs;
- `~/.pi/agent/sessions`, hax's state and cache, Hermes' jail profiles
  (`~/.hermes/profiles/jail` and `jail-local`);
- `~/.cache/agent-jail`, where jailed runs keep their own uv cache and
  gitlibs.

The shared `~/.cache/uv`, `~/.m2` and `~/.gitlibs` stay read-only, since your
REPLs and dape run what they hold. A test that needs a new Maven dependency
fails until you fetch it outside, after reading the diff:

```sh
clojure -P
```

## What stays read-only inside the project

These run or load later with your rights, so an agent may read them and not
write them:

| path | why |
|---|---|
| `.git` of the project and of any repo nested in it | hooks, config, refs. Agents read git but cannot stage or commit; that stays yours, in magit |
| `.pi/`, `.agents/`, `.cursor/` | inputs agents load |
| any `AGENTS.md`, `AGENTS.override.md`, `CLAUDE.md`, `.hermes.md`, `HERMES.md`, `.cursorrules` | context files agents load |
| `.dir-locals.el` | Emacs evaluates it |
| `tasks.org`, `tasks.org_archive` | the record of what you decided: states, `:ACCEPT:`, which branch and agent. Agents read it, Emacs alone writes it |
| `.worktrees/` | other tasks' worktrees, when the agent runs in the main checkout |

Names match in any case, since macOS disks ignore it. Under the temp dirs
repos and those files stay writable, so tests can create them as fixtures.

## What it cannot read

ssh, gpg, AWS, gcloud, kube, gh, docker, npm, PyPI and cargo credentials,
`~/.git-credentials`, `~/.authinfo*`, `~/.netrc` and any `secrets.el`.

Reads outside those paths, other repos included, stay open.

## What it cannot talk to

- the Emacs server socket (`emacsclient --eval` would reach your Emacs): the
  default dir by pattern, `server-socket-dir` by name;
- ssh-agent, both launchd's and whatever `SSH_AUTH_SOCK` names, and gpg-agent;
- the Docker socket;
- LaunchServices and AppleEvents, so `open` and `osascript`.

## The network

| session | reaches |
|---|---|
| a task on `:MODEL: local` | llama-server's port 8080 on loopback, with no name lookups |
| every other | everything |

No name lookups means a local provider in pi's `models.json` must say
`127.0.0.1`, not `localhost`. `+ai-pi-model-networks` maps models to
networks: see [Models](tasks-reference.md#models).

## How the jail reaches each agent

| agent | hook |
|---|---|
| pi | advice on `pilish--start-process`, so every pi process pilish starts is jailed: `SPC 3`, task sessions, `M-x pilish`, and restarts (`/reload`, `C-c C-p R`, a session revived after its process died) |
| hax | `SPC 4` wraps the command it hands to eat |
| Hermes | `agent-shell-command-prefix`, so every agent agent-shell starts, restarts included |
| tests | `SPC 5 t` and `SPC 5 d` wrap the test command |

- A pi restart keeps what the session started with: its jail network, its
  `:MODEL:` flags and its trust flag. A pi pilish starts on its own gets the
  open network and your plain pilish settings.
- Should pilish stop starting pi through that function, `SPC 3` and task
  starts refuse instead of running pi unjailed. `SPC 6` refuses likewise when
  agent-shell's prefix is not the jail.
- The pi opened to record a trust decision runs outside, since it writes
  `~/.pi/agent/trust.json`. A jailed pi may take the lock dirs next to
  `auth.json` and `trust.json` but not write the files. It takes them before
  reading either, the latter once the project has `.agents/` or `.pi/` to
  load.

## Where there is no jail

Without `sandbox-exec` (Linux) or for remote projects agents start as before,
and Emacs says so once. To turn it off yourself:

```elisp
(setq +ai-jail-enabled nil)
```

## When the jail denies something an agent needs

1. Watch what Seatbelt refuses while you repeat the step:

   ```sh
   log stream --style compact --predicate 'sender == "Sandbox"'
   ```

2. Widen `agent.sb`. A new writable directory goes in the first
   `(allow file-write* …)` list:

   ```scheme
   (subpath (home "/.cache/some-tool"))
   ```

3. Check what the profile now allows, on the Mac:

   ```sh
   bin/jail-check
   ```

`agent.sb` is an agent guard, so `d` asks before merging a branch that
changes it.

## Agent guards

The jail covers what runs inside it. Merging, `C-M-x` on the agent's elisp and
anything else you run on its output afterwards run with your rights. What
stands there is reading the diff, and the guard: a note at `r` and `R`, a
question at `d`, whenever a branch changes a file that widens what agents may
do.

```
Touches agent guards: modules/my/ai/agent.sb, AGENTS.md
```

The guarded files (`+tasks-guarded-files`), names in any case:

| file | holds |
|---|---|
| `modules/my/ai/`, `modules/my/tasks/` | the jail, the repo review and the flow itself |
| `.pi/`, `.agents/`, `.cursor/` | agent inputs; the `grilling` skill lives in `.agents/` |
| any `AGENTS.md`, `AGENTS.override.md`, `CLAUDE.md`, `.hermes.md`, `HERMES.md`, `.cursorrules` | context files; this repo's `AGENTS.md` holds the house rules and the plan gate |
| `.dir-locals.el`, the justfile | what Emacs and the test run act on |

The jail already keeps agents off the inputs, the context files and
dir-locals. The guard catches their edits to the rest, and whatever you or
others commit.

One consequence for docs: a file named `agents.md`, `hermes.md` or
`claude.md` in any directory is one of these to the jail and to the guard,
and on a case-insensitive disk it is the context file itself. That is why the
pages here are `coding-agents.md` and `hermes-integration.md`.
