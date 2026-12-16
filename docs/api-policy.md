# API policy: versioning, deprecation and naming

This page says what counts as the public API of TUILISP, how version numbers change, how things are
removed and how names are chosen. It takes effect with version 1.0.0. Until then (the current
versions are 0.x), anything may change in any release; the history is in the git tags.

Contents: [public API](#what-is-public-api) · [versioning](#versioning) · [deprecation](#deprecation) ·
[naming conventions](#naming-conventions) · [portability](#the-portability-rule)

## What is public API

The public API is the set of **exported symbols** of these packages, as listed in
[reference.md](reference.md) (generated from the packages, so it is the definitive list):

| System | Package | Exports |
|---|---|---|
| `tuilisp` | `tuilisp` | the core: geometry, layout, styles, text, the buffer, backends, the terminal, events, the widgets, the macros and the application protocol |
| `tuilisp-ansi` | `tuilisp-ansi` | the real-terminal backend |
| `tuilisp-app` | `tuilisp-app` | the application loop, the message queue and inspection |
| `tuilisp-mezzano` | `tuilisp-mezzano` | the Mezzano window backend |

For an exported symbol the public contract is its documented behaviour: the lambda list (or the
arguments of a constructor), the values it returns, the conditions it signals and the meaning of its
docstring. Every exported symbol has a docstring, and the test suite fails if one of the core does not.
The observable behaviour of the widgets, the layout and the buffer follows Ratatui 0.30.2; a
difference from Ratatui that is not listed in [ratatui-notes.md](ratatui-notes.md) is a bug.

Not public, whatever the version:

- Symbols that are not exported, including everything you reach with `::`, the `%`-prefixed
  constructors of structures and the internal macros and helpers (for example `with-debug-output`).
- The slots of structures and classes, except through their exported accessors.
- Printed representations (`print-object`) and the exact text of docstrings and error messages.
- The generated data in `src/*-data.lisp` (tables of Unicode widths, palettes, the world map) and the
  generator scripts in `scripts/`.
- The packages and systems of the tests (`tuilisp/tests`, `tuilisp-app/tests`, ...), `examples/`,
  `tools/`, and the internal modules named only in comments.
- Performance, apart from what the documentation of a function promises.

## Versioning

Versions are `MAJOR.MINOR.PATCH` as in [Semantic Versioning 2.0](https://semver.org):

- **PATCH**: bug fixes that make behaviour agree with the documentation or with Ratatui, performance
  work, documentation, internal changes. No change to the public API.
- **MINOR**: new exported symbols and new keyword arguments, new widgets and options, support for a
  newer Ratatui reference version where the behaviour differences are additions or corrections,
  deprecations. Code that worked on `1.N` works on `1.M` for `M > N`.
- **MAJOR**: removal of an exported symbol, a change of a lambda list or of a documented result that
  can break callers, a change of the portability baseline.

The git tag `vX.Y.Z` is the release; the version in the `.asd` files must agree with it. The systems are
versioned independently, but `tuilisp-ansi`, `tuilisp-app` and `tuilisp-mezzano` depend on `tuilisp` of
the same major version. A major version of `tuilisp` therefore is a major version of the systems that
build on it.

## Deprecation

Nothing public is removed without notice:

1. In a minor release the symbol is marked deprecated. Its docstring starts with
   `Deprecated since X.Y: use NAME instead.`, [reference.md](reference.md) shows it, and the release
   notes of the tag list it. The behaviour does not change.
2. It stays for at least that whole minor release series and the next minor release, so that anyone
   who upgrades one minor version at a time sees the notice.
3. It is removed only in the next **major** release, and the release notes say what replaced it.

There is no run-time warning helper: the notice is in the documentation. If one is added, it will be
plain ANSI Common Lisp (`warn` with a `style-warning`, once per symbol) so that the core stays portable;
a `deprecated` declaration is not used because the ones that exist belong to a single implementation.
Functions that Ratatui itself has deprecated are not ported (see
[from-ratatui.md](from-ratatui.md)), so Ratatui deprecations do not become TUILISP ones.

## Naming conventions

These are the conventions the existing code follows. New names follow them; the list was checked
against the exported symbols of `tuilisp` (1099 symbols at 0.10.0).

| Convention | Examples |
|---|---|
| Names are lowercase with hyphens; a type, its predicate, its accessors and its operations share a prefix | `rect`, `rect-p`, `rect-width`, `rect-inner` |
| A value type that is small and immutable has a constructor with the type's name | `rect`, `pos`, `size`, `offset`, `span`, `line`, `style`, `buffer`, `cell`, `layout`, `rgb`, `indexed`, `key-event` |
| Widgets and states have `make-` constructors with keyword arguments (43 of them) | `make-list-widget`, `make-table`, `make-gauge`, `make-list-state`. `paragraph` is the exception: it is a plain constructor with keywords, like the value types |
| `TYPE-with` returns a copy with some parts replaced (the builder methods of Ratatui) | `block-with`, `paragraph-with`, `list-widget-with`, `layout-with`, `style-with` |
| `copy-TYPE` is the copy of a mutable state | `copy-list-state`, `copy-table-state` |
| `TYPE-p` is the predicate (names ending in `-p` are predicates, 96 of them, including ones such as `rect-empty-p`) | `rect-p`, `key-event-p` |
| `TYPE-SLOT` is the accessor; read-only for immutable values, `setf`-able for states | `rect-width`, `list-state-selected` |
| `ensure-X` turns a designator into an X: a string into a text, a keyword into a style | `ensure-style`, `ensure-text`, `ensure-line`, `ensure-color`, `ensure-constraint` |
| `X-string` is Rust's `Display` and `parse-X` is `FromStr` (returns `nil` or signals a documented condition) | `color-string`, `parse-color`, `border-type-string`, `parse-border-type` |
| `X-form` gives a form that rebuilds the value | `style-form`, `span-form` |
| `X=` compares values that `equalp` does not compare as wanted | `span=`, `line=`, `buffer=`, `date=`, `event=` |
| Enumerations are keywords, with a `deftype` that lists them | `:left :center :right` (`horizontal-alignment`), `:scatter :line :bar :area` (`graph-type`) |
| Constants and constant-like tables are `+name+` | `+borders-all+`, `+u16-max+`, `+line-normal+`, `+strength-required+` |
| Special variables are `*name*` and few are exported | `*render-guard*`, `*current-app*` |
| `with-X` macros establish something and clean up, `define-X` macros define a named thing, `do-X` iterates | `with-terminal`, `with-layout`, `define-widget`, `define-app`, `define-style`, `do-rect-positions` |
| Condition names describe the situation; the base conditions are `tuilisp-error` and `solver-error`; accessors are `CONDITION-SLOT` | `terminal-too-small`, `widget-render-error`, `buffer-index-error-message` |
| A name that clashes with Common Lisp is given a suffix or a longer name, never shadowed | `pos` (not `position`), `block-widget`, `list-widget`, `canvas-line`, `world-map`, `reset-style` |
| Arguments: the object first (`(render widget area buffer)`, `(fg x :red)`), then the rest; options are keywords | |
| Operators become named functions | `rect-offset`, `rect-subtract-offset`, `offset-negate` |
| The application loop functions are in `tuilisp-app` and named `app-...`; the methods you define are in `tuilisp` | `app-update`, `app-view` (generic functions of the core), `app-send`, `app-screen` (`tuilisp-app`) |

Two things that look like exceptions are not: `make-block` builds the block widget while
`bordered-block` is the shortcut for `Block::bordered`; and `test-backend` functions are in the core
(not a separate system) because the tests of the library itself use them.

## The portability rule

The core system `tuilisp` is portable ANSI Common Lisp with **no dependencies**, so that it also runs on
CCL, ECL and Mezzano:

- No `sb-*`, `ccl:` or `ext:` symbols and no implementation-specific reader conditionals in `src/`.
- No implementation-specific character names (`#\Escape` is written with `code-char`), and
  unusual characters are built from codes, so the files load the same under any external format.
- No threads, no sockets, no foreign calls, no operating system access in the core. Anything that needs
  them goes into another system: threads in `tuilisp-app` (Bordeaux-Threads), the terminal in
  `tuilisp-ansi` (CFFI), the Mezzano window in `tuilisp-mezzano`.
- Unicode data comes from tables generated from the Unicode data files, never from the Lisp
  implementation, so widths and graphemes are the same everywhere.
- Printing is implementation independent: `print-object` methods use the internal macro
  `with-debug-output`, which fixes the printer variables.
- The test framework (FiveAM) is used by the tests only.

A change to a core file that breaks the rule is a bug, and a new feature that needs more than the rule
allows goes into a new system. The test suite is meant to pass on SBCL, CCL and ECL (the plan for
1.0). A CI workflow for SBCL (Linux and Windows), CCL and ECL is in `.github/workflows/ci.yml`; the core suite has been run locally on SBCL, CCL and ECL.

`version` reads the version number from ASDF when ASDF is loaded and returns `nil` otherwise (a system such as
Mezzano may load the sources without it). Everything else in the core follows the rule.
