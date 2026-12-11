# Testing this config

```sh
bin/test           # ERT, plain `emacs --batch`, no Doom needed
bin/test --cold    # the same, with autoload/ files reached only through their cookies
bin/compile-check  # byte-compile every config file; warnings fail
bin/jail-check     # macOS: run probes under agent.sb, check what the jail allows
```

Run the first three after each change. They also run in GitHub Actions on
Emacs 29 and 30 (`.github/workflows/test.yml`), all required.

Related: [the house rules](../AGENTS.md), [the jail](jail.md).

## Writing a test

Tests live in `test/<module>-test.el` and are picked up by name. Every
`should` sits inside `ert-info` with a string of the form "X should Y":

```elisp
(ert-deftest +ai--llama-model-ids/extracts-symbols ()
  (ert-info ("model-ids should intern every data[].id")
    (should (equal '(qwopus-coder gpt-oss-20b)
                   (+ai--llama-model-ids
                    '((data . (((id . "qwopus-coder")) ((id . "gpt-oss-20b"))))))))))
```

Several cases of one function go through `pcase-dolist`, the message built
per case:

```elisp
(ert-deftest +tasks--schedule-text/shows-the-dates-a-task-has ()
  (pcase-dolist (`(,scheduled ,deadline ,expected)
                 '((nil nil "")
                   ("<2026-12-14 Mon>" nil "12-14")
                   (nil "<2026-12-20 Sun>" "!12-20")))
    (ert-info ((format "schedule-text of scheduled %S, deadline %S should be %S" scheduled deadline expected))
      (should (equal expected (+tasks--schedule-text scheduled deadline))))))
```

The runner has no selector. To watch a few tests, filter the output by name:

```sh
emacs --batch -Q -l test/run.el 2>&1 | grep -E 'schedule-text|^Ran '
```

## What each run loads

| run | loads | catches |
|---|---|---|
| `bin/test` (`test/run.el`) | every file under `modules/my/` except `packages.el` and the ones in `+test-unloadable` | wrong behaviour |
| `bin/test --cold` (`test/cold.el`) | `config.el` files, plus the loaddefs Emacs generates from the `autoload/` cookies, as Doom would | a function without a cookie; a variable an autoload file defines but `config.el` reads |
| `bin/compile-check` | every config file through the byte compiler, the bodies of `after!`, `use-package!`, `add-hook!` and `defadvice!` included | wrong arity, malformed forms, obsolete functions, typos |

The stubs that make this possible outside Doom:

- `test/doom-stubs.el`: no-op `after!`, `map!`, `use-package!`, so config
  files load.
- `test/compile-stubs.el`: keeps the bodies of those macros, so the compile
  check compiles them.
- `+test--defined` loads a file ahead of a test that stubs what it defines,
  for the cold run.

`test/run.el` turns native-comp trampolines off, so tests that stub
primitives (`message`, `read-string`, `call-process`) need no working native
compiler. Your Emacs still does for its own native compilation.

## What is covered

The pure functions: `+snippets--*`, `+dape--*`, `+avy--eval-*`,
`+ai--annotate-*`, `+ai--flymake-*`, `+ai--llama-model-ids`,
`+github-explorer--*`, `+tasks--*`, `+ai-trust--*`, `+ai--jail*`.

Beyond those:

- the tasks tests drive real git in temp repos, for worktrees and `done`;
- `test/tasks-plan-test.el` tests the plan gate with `PLAN.md` fixtures in
  temp worktrees;
- `test/tasks-projects-test.el` renders the Projects agenda over temp
  projects.

## The Doom job

A third CI job runs `doom sync` and `doom doctor` against a fresh Doom
checkout. It is the only check that sees `map!`, package recipes and
`init.el`, and is allowed to fail until it has proven itself.

## The jail

Two layers, since Seatbelt only exists on a Mac:

| check | runs | proves |
|---|---|---|
| ERT (`test/ai-jail-test.el`) | anywhere | the arguments the jail is started with, and, as Emacs regexps, which paths the profile's name rules match |
| `bin/jail-check` | macOS | what Seatbelt enforces |

Run `bin/jail-check` after editing `agent.sb`. Each probe prints a line:

```
ok   - AGENTS.md should not be writable
FAIL - pi sessions should be writable (was denied)
```
