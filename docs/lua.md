# Lua and LÖVE

lua-mode wired the way Doom wires cider: results inline, printed output in
the REPL, a cider-shaped localleader, busted runners. The REPL is run by
`modules/my/lua/evaluator.lua`, not `lua -i`, with inline results and
file-based interrupts. A LÖVE game can be the REPL.

## Eval

In a Lua buffer:

| key | does |
|---|---|
| `SPC m '` | switch to the REPL, starting it if needed |
| `SPC m e e`, `C-x C-e`, `C-c C-e` | eval the line or region, result inline |
| `SPC m e d`, `C-M-x`, `C-c C-c` | eval the defun |
| `SPC m e r` | eval the region |
| `SPC m e b`, `C-c C-k` | load the buffer |
| `SPC m e E` / `SPC m e D` | put the line or region / the defun into the REPL instead |
| `SPC m p p` / `SPC m p P` | eval the line or region into a popup / into a comment |
| `SPC m h d` | search the Lua documentation |
| `C-c C-b` | interrupt a running eval |

For example, with point on the second line, `SPC m e e` shows the result,
6, beside it; the `print` output goes to `*lua*`:

```lua
local function area(w, h) print("area", w, h); return w * h end
area(2, 3)
```

## The REPL

`SPC m r` in a Lua buffer:

| key | does |
|---|---|
| `SPC m r b` | switch to the REPL |
| `SPC m r l` / `SPC m r L` | load the buffer / load it and switch to the REPL |
| `SPC m r c` | clear the REPL |
| `SPC m r i` | interrupt |
| `SPC m r R` | restart |
| `SPC m r q` | quit |

Inside `*lua*`: `C-c C-c` interrupts, `C-c C-z` (or `SPC m b`) goes back to
the source buffer you came from.

## Tests with busted

| key | runs |
|---|---|
| `SPC m t t` | the test at point |
| `SPC m t n` | this file |
| `SPC m t p` | the project |
| `SPC m t a` | the last run again |

`+lua-busted-program` names the runner, `busted` by default.

## LÖVE

`love.*` only exists inside a running game, so a LÖVE project needs this line
at the top of its `conf.lua`. `M-x +lua/add-love-hook` puts it there:

```lua
if os.getenv("EMACS_LOVE_REPL") then dofile(os.getenv("EMACS_LOVE_REPL")) end
```

It does nothing unless Emacs started the game. With it in place, `SPC m '` or
any eval starts the game as the REPL:

- evals run between frames, on the main thread, so they can touch the game's
  state: in a game with a global `player`, eval `player.x = 100` and it moves;
- the game's output shows up in `*lua*`.

LÖVE is `love` on `PATH`, else the macOS app. To say otherwise:

```elisp
(setq +lua-love-command '("/opt/love/love"))
```

The game's root is appended to that command.
