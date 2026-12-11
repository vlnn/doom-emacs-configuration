# Dirvish, yazi-style

`modules/my/dirvish` lays dirvish out like [yazi](https://yazi-rs.github.io):

- parent, current directory and preview at 1:4:3;
- icon, git state and size per file;
- the path in a header, and permissions, owner and position in a mode line,
  both spanning all three panes.

The keys are yazi's, with its `hjkl` moved onto this config's `jkl;`.

Related: [the files scratchpad frame](scratchpad.md#the-files-frame), which
adds a two-pane mode.

## Move

| key | does |
|---|---|
| `j` / `;` | parent directory / open |
| `k` / `l` | down / up |
| `H` / `L` | back / forward in history |
| `gH` | pick from history |
| `gh` / `gd` / `gc` | go to `~`, `~/Downloads`, `~/.config` |
| `TAB` | toggle a subtree |

## Find

| key | does |
|---|---|
| `f`, `/` | narrow the listing |
| `s` | find by name with fd |
| `S` | search contents under this directory |
| `,` | sort |
| `.` | show hidden files |

## Change

| key | does |
|---|---|
| `a` | create; a trailing `/` makes a directory (`+dirvish/create`) |
| `r` / `R` | rename / rename in bulk with wdired |
| `d` / `D` | trash / delete for good (`+dirvish/delete-permanently`) |
| `p` / `P` | copy / move the marked files here |
| `y` / `Y` | copy / open the yank menu |
| `cc` / `cf` | copy the path / the file name |
| `F5` / `F6` | copy / move the marked files or the one at point |
| `?` / `q` | dirvish's own menu / quit |

## Two things that stay dired's

- Files are marked with `m`, not yazi's `SPC`, which is the leader.
- There is no clipboard step.

So moving three files is: `m` on each, go to the target directory, `P`.
Making a directory and a file in it is: `a` `notes/` `RET`, `;` to enter,
`a` `today.md` `RET`.
