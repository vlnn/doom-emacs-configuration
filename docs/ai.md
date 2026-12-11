# Asking the local model: explain, summarize, implement

gptel talks to a local llama-server. These commands send code to it and put
the answer where you are looking.

| key | command | answers |
|---|---|---|
| `SPC e e` | `+ai/quick` | what this line or region is, in a couple of dozen words |
| `SPC e a` | `+ai/annotate` | one explanation per line, beside the code |
| `SPC e A` | `+ai/annotate-popup` | the same, as comments over a copy of the code |
| `SPC e b` | `+ai/summarize` | what the buffer does, in a popup you can ask further |
| `SPC e d` | `+ai/explain-defun` | what the defun at point does, in a bubble |
| `SPC o l i` | `+ai/implement` | code you asked for, written at point |

Related: [the AI review](ai-review.md) (a model reviews buffers as you save),
[coding agents](coding-agents.md), [llama-server](../llama-server/README.md).

## Models

| name | set in | used for |
|---|---|---|
| `+ai-fast-model` (`qwopus-coder`) | `modules/my/ai/config.el` | everything here by default, the review, `SPC 5 R` |
| `+ai-think-model` (`qwopus-reason`) | the same | `C-u SPC e b` |

The served list comes from the running llama-server when gptel loads. After
editing `llama-server/config.ini`:

```
M-x +ai/refresh-llama-models
```

Four gptel directives are defined beside the defaults: `review`, `plan`
(failing tests first, then the functions), `test` (pytest in the house style)
and `clojure`.

## Explain a line: `SPC e e`

Sends the active region, else the current line, to gptel-quick. `C-u` sends
the defun.

## Explain line by line: `SPC e a`

Sends the active region (else the current line; the defun with `C-u`), lines
numbered, and shows one explanation per line beside the code, streamed in as
each arrives.

```
(defun +tasks--slug (heading)                      makes a branch-safe name from a heading
  (let ((slug (or (+tasks--join-within …           joins whole words up to the length cap
    (substring slug 0 (min (length slug) …         cuts a single over-long word
```

The layout is real; the wording is whatever the model says.

- The layer is transient: the next edit, `ESC` or `SPC e a` again clears it,
  and a reply that arrives after a clear is dropped.
- Where the text goes is `+ai-annotate-display`: `column` (past the longest
  line, the default), `margin` (the right margin) or `eol` (the end of each
  line). The review's `+ai-flymake-column`, `+ai-flymake-wrap-width` and
  `+ai-flymake-margin-width` apply.

  ```elisp
  (setq +ai-annotate-display 'margin)
  ```

- `SPC e A` shows the same explanations as comments over a copy of the code
  in a `*gptel-annotate*` popup, for when you want to take them away.

## Summarize a buffer: `SPC e b`

Sends the active region, else the whole buffer, lines numbered as in the
file, and streams what the program does into a `*gptel-summary*` popup:
purpose, entry points, inputs and outputs, side effects, flow. Style, bugs
and improvements are out of scope by directive.

- Each entry point is written as `name (line N)` and is a button that shows
  the source at that line.
- The popup is a gptel chat with the source as its context: type a question
  under the prompt the summary ends with, `C-c RET` sends it. `q` closes it.
- The summary is remembered until the buffer changes. Its one-sentence
  purpose sits in the header-line (when nothing else holds it), and
  `SPC e b` again shows the remembered summary without asking.
- `C-u SPC e b` asks afresh, with `+ai-think-model`. To change the default:

  ```elisp
  (setq +ai-summarize-model 'qwopus-fast)
  ```

- A source over `+ai-flymake-max-lines` goes as an outline: top-level lines,
  `def`/`class` signatures at any depth and the docstring line after each,
  still numbered as in the file. The prompt says so. An outline still over
  the cap is refused, as is any file on `+ai-flymake-ignore-regexps`.

## Explain a defun: `SPC e d`

Asks what the defun at point does, in at most 60 words, and shows the answer
in a gptel-quick bubble at the function's head.

## Implement at point: `SPC o l i`

1. Put point where the code should go. Select a region to limit the context;
   without one the whole buffer is sent.
2. `SPC o l i`, then say what to write:

   ```
   Implement: a function that counts the ticked tests of a plan
   ```

3. The reply lands where point was, on lines of its own, and the echo area
   says `Implemented: 9 lines at line 42`.

A line point sat inside is split around the reply. The region that served as
context stays as it was. A fence in the reply is dropped. A failed request
says so and writes nothing.

## Changing what is asked

Each command's instructions are a variable: `+ai-summarize-directive`,
`+ai-summarize-followup-directive` (the questions you type in the summary
popup) and `+ai-implement-directive`.

## Where the code is

All under `modules/my/ai/`:

| file | holds |
|---|---|
| `config.el` | the llama-server backend, gptel settings, the variables you set, the keys |
| `autoload/annotate.el` | `SPC e a`, `SPC e A` |
| `autoload/summarize.el` | `SPC e b`, `SPC e d` |
| `autoload/implement.el` | `SPC o l i` |
| `autoload/flymake.el` | the [AI review](ai-review.md) |
| `autoload/overlay.el` | text beside code; the review and the annotations both draw through it |
| `autoload/pi.el`, `autoload/hermes.el`, `autoload/trust.el` | the [coding agents](coding-agents.md) and their repo review |
| `jail.el`, `agent.sb` | [the jail](jail.md) |

## Commit messages

gptel-magit drafts a commit message from the staged diff with the fast model.
With nothing staged it refuses and says to stage what you want described.
