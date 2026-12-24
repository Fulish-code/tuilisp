# Contributing to TUILISP

Bug reports, fixes and examples are welcome. For a large change, open an issue first so that the
design can be discussed. TUILISP is before 1.0 and its API may still change.

## Setting up

You need [SBCL](https://www.sbcl.org) and [Quicklisp](https://www.quicklisp.org) installed in
`~/quicklisp`; see [docs/install.md](docs/install.md). From the project directory:

```sh
sbcl --non-interactive --load scripts/run-tests.lisp < /dev/null       # the core
sbcl --non-interactive --load scripts/run-app-tests.lisp < /dev/null   # tuilisp-app and the examples
```

(On Windows PowerShell, leave out `< /dev/null`.) Both must pass. CI runs the core tests on SBCL
(Linux and Windows), CCL and ECL, and the application tests on SBCL.

## Rules of the code

- **The core stays portable.** `tuilisp` (`src/`) is ANSI Common Lisp with no dependencies: read
  [the portability rule](docs/api-policy.md#the-portability-rule) before using anything else.
- **Behaviour follows Ratatui** v0.30.2: the same input should produce the same buffer. Say so when a
  change differs on purpose ([docs/from-ratatui.md](docs/from-ratatui.md)).
- **Tests come with the change**, in `tests/` (FiveAM). Widgets are tested on the test backend.
- **Every exported symbol has a docstring** (the test suite checks it). After changing exported
  symbols or their docstrings, regenerate the reference manual with
  `sbcl --non-interactive --load scripts/gen-reference.lisp`.
- **Names** follow the [API policy](docs/api-policy.md).

## Examples and screenshots

The pictures of the README are generated from the examples. If a change alters what they draw, run

```sh
sbcl --non-interactive --load scripts/screenshots.lisp
```

and commit the updated files of `docs/images/`.

## Commits

Small commits, each passing the tests, with a subject in English that says what it does. By
contributing you agree that your work is released under the [MIT license](LICENSE).
