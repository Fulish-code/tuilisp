# SQLite explorer

A terminal explorer for SQLite databases, built on [TUILISP](../../README.md). Tables and views are
on the left; the data or the schema of the chosen one, or the result of a query, on the right; a
line of SQL below, with editing keys and a history.

![The explorer showing the result of a query](../../docs/images/sqlite-explorer.svg)

## Requirements

- SBCL and Quicklisp, as for the library.
- The `sqlite3` command-line program, version 3.37 or newer. On Linux it is usually a package
  called `sqlite3`; for Windows it is in the "sqlite-tools" archive of
  <https://www.sqlite.org/download.html>. It is looked for in this order: `--sqlite3 PROGRAM`, the
  `TUILISP_SQLITE3` environment variable, the `PATH`.

## Running

From the root of the repository:

```sh
sqlite3 bookshop.db < apps/sqlite-explorer/sample/sample.sql    # a sample database
sbcl --script apps/sqlite-explorer/run.lisp bookshop.db
```

In PowerShell, make the sample with
`Get-Content apps/sqlite-explorer/sample/sample.sql -Raw -Encoding utf8 | sqlite3 bookshop.db`
(set `$OutputEncoding` to UTF-8 first to keep the non-Latin names).

| Option | Meaning |
|---|---|
| `--write` | Open the database for writing. It is read-only by default. |
| `--no-mouse` | Leave the mouse to the terminal, to select text as usual. |
| `--sqlite3 PROGRAM` | The sqlite3 to run. |
| `--limit ROWS` | The most rows of a result that are shown (500). |
| `--query SQL` | Run a statement as soon as it opens. |
| `--history FILE` | Where the SQL you run is remembered for the next time. |
| `--no-history` | Do not remember it. |
| `--help` | Say what the options are and leave. |

From a REPL where ASDF can find both directories: `(ql:quickload "tuilisp-sqlite")`, then
`(tuilisp-sqlite:run "bookshop.db")`.

## Keys

| Where | Keys |
|---|---|
| Anywhere | Tab and Shift+Tab move the focus, Ctrl+C quits |
| Anywhere | Ctrl+P opens a command palette: every table by name, and what the other keys do |
| Mouse | A click chooses a table, a cell or the SQL line; the wheel moves what it is over |
| SQL line, with `--write` | A statement that deletes, updates, drops or alters asks first |
| Tables and results | `1` data, `2` schema, `r` reload, `:` go to the SQL line, `?` show the keys, `q` quit |
| Tables | Up/Down choose a table, Enter goes to its rows |
| Results | Enter shows the whole value of the cell, with its line breaks; Esc closes it |
| Results | `0` and `$` go to the first and the last column |
| Results | `v` shows the whole row, one column under the other |
| Results | `/` keeps the rows that hold a text, in any column and any case; Enter keeps it, Esc clears it |
| Results | `o` orders the rows that were read by the selected column: ascending, descending, as read |
| Schema | the columns, then the SQL of the table or view, of its indexes and of its triggers |
| Results | `e` writes the rows to a new CSV file in the current directory, `E` to a JSON file |
| Results and schema | Arrows (or `h` `j` `k` `l`) move and scroll, PageUp/PageDown, Home/End, Esc back to the tables |
| SQL line | Enter runs, Up/Down history, Left/Right (Ctrl: by word), Home/End or Ctrl+A/E, Ctrl+U/K/W erase, Esc leaves |

The SQL you run is kept in `tuilisp/sqlite-history` under your XDG data directory, the newest 500
lines. Use `--no-history` if statements may hold something private.

## Safety

- sqlite3 is started with a list of arguments, not through a shell, and with `-safe`, which disables
  `ATTACH`, `VACUUM INTO`, extensions and everything that reaches other files or programs.
- SQL goes to its standard input as a single line that starts with `;`, so it can never be a
  dot-command.
- A file that does not begin as a SQLite database is refused: recent versions of sqlite3 would run a
  text file as a script.
- A read-only database is opened with `-readonly`, and only a single `SELECT`, `VALUES`, `WITH`,
  `EXPLAIN` or `PRAGMA` statement is accepted.
- A statement is stopped after ten seconds, and a result is cut at the row limit.

## Limitations

- A statement runs while the screen waits for it.
- Blobs are shown as text.
- A query with no rows shows no column names, because sqlite3 does not report them.
- Each statement is a new sqlite3 process: there are no transactions across statements, and
  temporary tables do not last.

## Code

| File | Contents |
|---|---|
| `src/database.lisp` | The interface to a database; another driver would implement it |
| `src/sqlite3.lisp`, `src/json.lisp` | The driver over the sqlite3 program and the reader of its output |
| `src/history.lisp` | The SQL history kept between runs |
| `src/app.lisp` | The application |
| `src/ask.lisp`, `src/commands.lisp`, `src/mouse.lisp` | Asking before data is lost, the command palette, the mouse |
| `src/detail.lisp` | The window over the screen that shows a long text |
| `src/sort.lisp` | Ordering the rows of a result |
| `src/export.lisp` | Writing a result as CSV or JSON |

## Tests

```sh
sbcl --non-interactive --load apps/sqlite-explorer/run-tests.lisp
```

The tests of the driver are skipped when sqlite3 is not found.
