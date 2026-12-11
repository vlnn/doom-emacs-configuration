# AI review through Flymake

A model reads each code buffer, lines numbered, and what it says comes back
as Flymake diagnostics on the line it named. Buffers are reviewed when the
mode turns on, when they open and when they are saved; never on edits alone.

Related: [asking the model directly](ai.md), [the task review](tasks.md#move-along)
(`SPC 5 R`, a diff against its acceptance line).

## Keys

| key | does |
|---|---|
| `SPC o l r` | `+ai-flymake-global-mode`: review every file-backed code buffer |
| `SPC o l b` | `+ai-flymake-mode`: review this buffer only |
| `SPC o l R` | `+ai/flymake-toggle-provider`: switch the reviewer between `llama` and `claude`, and review again |
| `SPC o l m` | `+ai/flymake-toggle-display`: cycle where findings show, `column`, `margin`, `eol` |
| `SPC o l l` | list this buffer's findings (`flymake-show-buffer-diagnostics`) |
| `SPC o l ?` | `+ai/flymake-status`: who reviews, how many buffers are on, whether this buffer's review is still out, and whether it is off, on its own or with its project |
| `SPC o l x` | `+ai/flymake-mute-buffer`: mute this buffer; again to resume |
| `SPC o l X` | `+ai/flymake-mute-project`: mute every buffer of this project; again to resume |

## A first run

1. Open a source file and press `SPC o l r`. The echo area says
   `AI review by llama…`, the lighter reads `AIrev[llama…]`, and
   doom-modeline's checker shows Flymake running.
2. When the reply lands the echo area says how many findings there were, or
   `nothing to flag`. Each sits beside its line:

   ```
   (defun area (w h)                         no guard for negative sizes
     (* w h))
   (assert (= 6 (area 2 3)))                 bare assert: say what should hold
   ```

   The layout is real; the wording is whatever the model says.

3. Fix, save: the buffer is reviewed again.

Nothing is reviewed at startup unless your config says so:

```elisp
(+ai-flymake-global-mode 1)
```

`flymake-mode` is turned on with the mode and off with it.

## Kinds of finding

| kind | for |
|---|---|
| `error` | bugs, unhandled cases |
| `warning` | non-idiomatic code, oversized functions, weak tests, bare asserts |
| `note` | the rest |
| `idea` | improvements and more idiomatic alternatives |

Ideas are their own Flymake type, `+ai-flymake-idea`, filed under notes so
they never inflate the error count, and drawn in a quiet italic face.

## Who reviews

`+ai-flymake-provider` is `llama` (llama-server, `+ai-fast-model`, the
default) or `claude`. `SPC o l R` switches and reviews every buffer the mode
is on in again; pressed before any review is on, as in a fresh Emacs, it
turns `+ai-flymake-global-mode` on with that reviewer.

Claude needs a key in `secrets.el`:

```elisp
(setenv "ANTHROPIC_API_KEY" "sk-ant-...")
```

It runs `+ai-flymake-claude-model` through a gptel backend of its own,
`Claude-review`, made on first use. A `Claude` backend Doom's llm module may
register is left alone.

## Where findings show

| `+ai-flymake-display` | findings appear |
|---|---|
| `column` (default) | in a column just past the code: two columns right of the longest line or `fill-column`, whichever is wider, or at `+ai-flymake-column` when set |
| `margin` | in the window's right margin, `+ai-flymake-margin-width` (48) wide, cut with `…` |
| `eol` | as `⟵ …` straight after each line: Flymake's own end-of-line display on Emacs 30, an overlay of ours on 29 |

```elisp
(setq +ai-flymake-display 'margin
      +ai-flymake-margin-width 60)
```

In `column`:

- a finding wider than the room wraps at words onto the rows below, as long
  as those lines carry no finding of their own; where the next finding begins
  it stops with `…`;
- `+ai-flymake-wrap-width` fixes the width, else it is what is left of the
  window.

Whatever the display, the underline, fringe mark, tooltip and `SPC o l l`
are Flymake's as usual and carry the full text.

### Findings follow the code

They are placed by the line number the model named when they land. After
that they follow Flymake's underline: a line added above moves them down with
their code, a deleted line takes its finding with it, and a newline typed at
the end of an annotated line does not drag the finding onto the next one.

### Findings step aside from point

With `+ai-flymake-yield` on (the default), the line point is on keeps its end
clear. Its findings are drawn on the nearest free row instead, below before
above, led by `↑` or `↓` pointing back, and nothing from the lines above
wraps onto it. Move off the line and they come back.

This holds for `column` and `eol`; `eol` then uses an overlay of ours on
every Emacs, since Flymake's own cannot move. The margin blocks no typing, so
there nothing moves. To keep every finding on its own line:

```elisp
(setq +ai-flymake-yield nil)
```

## What is never sent

| skipped | setting |
|---|---|
| buffers over 400 lines, with a note in `*Flymake log*` | `+ai-flymake-max-lines` |
| files that hold secrets: `secrets.el`, `.env*`, `.authinfo*`, `.netrc`, `*.pem`, `*.key` | `+ai-flymake-ignore-regexps` |
| anything git ignores | `+ai-flymake-skip-ignored` (on) |

## Switching it off

| scope | how | lasts |
|---|---|---|
| this buffer | `SPC o l x` | until pressed again |
| this project (`project-current`, else the directory) | `SPC o l X` | the session |
| one file, for good | `+ai-flymake-off` as a file-local variable | always |
| a project, for good | `.dir-locals.el`, below | always |

```elisp
((nil . ((+ai-flymake-off . t))))
```

Muting removes the findings and turns `flymake-mode` off; neither the global
mode nor a later save brings them back. `SPC o l b` still reviews a muted
buffer on purpose.

## When a request fails

No key, a 401, a model the account cannot use, or a request that cannot
start: that run ends empty and says why in the echo area and `*Flymake log*`.
The next save or `SPC o l R` tries again.

It never reports `:panic`, which would have Flymake disable the backend for
the buffer until the mode restarts. A reply that arrives after a newer review
started is dropped.
