# Doom Emacs configuration

Private `$DOOMDIR` for Doom Emacs. Clojure, Python (uv + pylsp), Dyalog APL
via ride-apl, Forth, Lua, a local llama-server behind gptel, and a task flow
that hands work to jailed coding agents.

## Start here

```sh
git clone https://github.com/vlnn/doom-emacs-configuration ~/.config/doom   # your $DOOMDIR
cd ~/.config/doom
cp secrets.el.example secrets.el   # API keys, machine-local values; git-ignored
doom sync
bin/test && bin/compile-check      # no Doom needed for either
```

A missing `secrets.el` is tolerated. What tends to live in it:

```elisp
(setenv "ANTHROPIC_API_KEY" "sk-ant-...")
(setq +obsidian-vault "~/path/to/vault")
```

## Where to read

| you want to | read |
|---|---|
| run a task from idea to merge with an agent | [docs/tasks.md](docs/tasks.md), then [docs/flow-walkthrough.md](docs/flow-walkthrough.md) for one task end to end |
| know exactly what `s`, `t`, `d` and `x` do, or set models and branch prefixes | [docs/tasks-reference.md](docs/tasks-reference.md) |
| know what the interview and `PLAN.md` are | [docs/tasks-plan.md](docs/tasks-plan.md) |
| see every project's tasks: the Board, Projects, schedules | [docs/tasks-views.md](docs/tasks-views.md) |
| start pi, hax or Hermes, and pass the repo review | [docs/coding-agents.md](docs/coding-agents.md) |
| know what a jailed agent can and cannot touch | [docs/jail.md](docs/jail.md) |
| explain, summarize or write code with the local model | [docs/ai.md](docs/ai.md) |
| have a model review buffers as you save | [docs/ai-review.md](docs/ai-review.md) |
| serve local models | [llama-server/README.md](llama-server/README.md) |
| browse files yazi-style | [docs/dirvish.md](docs/dirvish.md) |
| give a window manager scratchpad frames | [docs/scratchpad.md](docs/scratchpad.md) |
| eval Lua, or a running LÖVE game | [docs/lua.md](docs/lua.md) |
| run or write tests for this config | [docs/testing.md](docs/testing.md) |

Design records, each the reasoning behind something above:
[docs/planning-flow.md](docs/planning-flow.md) (the plan gate),
[docs/autopilot.md](docs/autopilot.md) (the stretch after approval; not built),
[docs/hermes-integration.md](docs/hermes-integration.md) (Hermes over ACP;
step 1 built).

## Leader keys

| key | opens | more |
|---|---|---|
| `SPC 1` / `SPC 2` | aider / opencode | [coding agents](docs/coding-agents.md#the-others) |
| `SPC 3` / `SPC 4` / `SPC 6` | pi / hax / Hermes | [coding agents](docs/coding-agents.md) |
| `SPC 5` | the tasks menu | [tasks](docs/tasks.md#the-menu) |
| `SPC e …` | explain: line, line by line, buffer, defun | [ai](docs/ai.md) |
| `SPC o l …` | implement at point, AI review | [ai](docs/ai.md#implement-at-point-spc-o-l-i), [review](docs/ai-review.md) |
| `SPC d d` / `SPC d T` | dape: smart debug in Python, plain `dape` elsewhere / the test at point | `modules/my/python/dape.el` |
| `SPC g w` | why-this | `modules/my/vc` |
| `SPC i w` | wrap the region's lines in a snippet | `modules/my/snippets` |
| `SPC n j` / `k` / `i` | Obsidian entry points | `modules/my/obsidian` |

## Modules

Every feature is a private Doom module under `modules/my/<name>/`, enabled by
the `:my` block at the end of `init.el`, listed in load order.

| module | owns |
|---|---|
| `lib` | helpers more than one module needs (`+git-lines`, `+read-file`, `+main-checkout`, `+justfiles`, `+project-root`), named without a scope |
| `system` | macOS shell/modifiers, `secrets.el`, global auto-revert |
| `appearance` | fonts, theme, cursor, scrolling, mini-ontop, beacon |
| `editing` | corfu/abbrev, `jkl;` evil layout, key chords, avy actions, projectile, small editing packages |
| `casual` | casual transient menus |
| `lsp` | global lsp-mode settings, flycheck, jsonian |
| `python` | uv REPL (`SPC o z`), pylsp, dape, refactors under `SPC m r` |
| `ai` | llama-server backend and gptel ([docs/ai.md](docs/ai.md)), the Flymake review ([docs/ai-review.md](docs/ai-review.md)), the agents and their repo review ([docs/coding-agents.md](docs/coding-agents.md)), `jail.el` + `agent.sb` ([docs/jail.md](docs/jail.md)) |
| `notes` | denote |
| `obsidian` | obsidian.el on the vault `+obsidian-vault` names in `secrets.el` (off when unset or missing); entry points on `SPC n j/k/i`, the rest on `SPC m` inside vault notes; `#tag` completion through corfu |
| `tasks` | per-repo `tasks.org` and the flow around it ([docs/tasks.md](docs/tasks.md)) |
| `pasta` | loads [pasta-system](https://github.com/vlnn/pasta-system) from `~/src/pasta-system` when it is there and turns on `pasta-mode`: the engine behind the Alfred `t`, `p`, `s`, `n` lists |
| `apl`, `forth` | language setups mirroring Doom's cider wiring |
| `lua` | REPL with inline results, busted runners, LÖVE games as the REPL ([docs/lua.md](docs/lua.md)) |
| `dirvish` | dired/dirvish, yazi-style ([docs/dirvish.md](docs/dirvish.md)) |
| `scratchpad` | one named frame each for the Board, calc and dirvish ([docs/scratchpad.md](docs/scratchpad.md)) |
| `vc` | magit-todos, magit-delta, why-this, github-explorer |
| `snippets` | yasnippet helpers (`+snippets-body`); snippet files stay in `snippets/` |

### Inside a module

- `config.el` holds the variables you set, the hooks, the keys and the
  `after!` blocks.
- `packages.el` is there when the module needs packages. The root
  `packages.el` only keeps `unpin!`/`disable-packages!` overrides.
- `ai` and `tasks` keep their functions in `autoload/*.el`, every definition
  cookied, so Doom loads a file the first time one of its functions is called.

### Adding or removing one

A new directory plus one line in `init.el`:

```elisp
       :my
       lib
       ...
       hello)            ; modules/my/hello/config.el
```

Removing is the reverse, and `doom sync` drops its packages with it.

### Naming

Doom's: `+scope/command` (interactive), `+scope--helper` (private),
`+scope-var`. `lib`'s shared helpers alone drop the scope.

### The seam between tasks and agents

`tasks` reaches the coding agent only through `+tasks-agent`, a plist of
functions `ai`'s `config.el` fills with pi's. Without it drafts go to the kill
ring and tests run unjailed.
