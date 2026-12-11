# Scratchpad frames

Three Emacs frames with fixed titles, so a window manager can tell them from
other Emacs frames and file them into its scratchpads.

| command | frame title | shows |
|---|---|---|
| `+scratchpad/agenda` | `scratch-agenda` | the tasks [Board](tasks-views.md#the-board), alone in its frame |
| `+scratchpad/calc` | `scratch-calc` | `full-calc` |
| `+scratchpad/files` | `scratch-files` | [dirvish](dirvish.md) |

## Opening them

The frames are made a moment after startup. From outside Emacs, which is what
a window manager's key runs:

```sh
emacsclient -n -e '(+scratchpad/open-all)'   # make whichever are missing, without taking the focus
emacsclient -n -e '(+scratchpad/files)'      # focus the files frame, making it if needed
```

Called again, `+scratchpad/agenda` and its siblings focus the frame they
already have and run nothing.

## They stay

- Closing one (`:q`, `:wq`, the close button, `SPC q f`) sends it back to its
  home view instead of deleting it. A file opened from the dirvish frame is
  left with `:wq` and dirvish returns. Other frames close as usual.
- `M-x +scratchpad/home` does the same on demand, for when `q` in dirvish or
  calc leaves the frame on another buffer.
- `M-x +scratchpad/close` really deletes the frame.

## Settings

| variable | holds | default |
|---|---|---|
| `+scratchpad-homes` | each title's home view | the three above |
| `+scratchpad-frame-size` | columns and lines of a new frame | `(160 . 45)` |
| `+scratchpad-files-layout` | the files frame's dirvish layout | parent, directory and preview a third each |

```elisp
(setq +scratchpad-frame-size '(200 . 55))
```

Under a daemon each new frame also runs `server-after-make-frame-hook`, as a
frame from `emacsclient` would, so it gets Doom's font and theme.

## The files frame

It has its own dirvish layout and a second mode, two listings side by side as
in Midnight Commander.

| key | does |
|---|---|
| `M-t` | switch between the three panes and two listings (`+scratchpad/toggle-two-panes`; refuses in any other frame) |
| `TAB` | in two-pane mode go to the other listing; otherwise toggle a subtree, as everywhere else |
| `F5` / `F6` | copy / move the marked files or the one at point. With two listings the other one is the suggested target. These two work in every dirvish buffer |
| `(` | show the `ls -l` details for the listing at hand |

Listings in this frame hide their `ls -l` details in both views, leaving
icon, name and size. Going home (`:q`, `+scratchpad/home`) brings the three
panes back.

Copying between two directories is then: `M-t`, go to the source in one
listing and the target in the other, mark with `m`, `F5`, `RET` on the
suggested target.
