# Architecture

Yogi is a Common Lisp system, `yogi`, defined in `yogi.asd`. It is split
into a part that knows nothing of GTK, a part that any window needs, and
a part that draws with GTK.

## Layout

```
code/
  yogi.lisp        entry point, YOGI:MAIN
  core/            no GTK; plain data and logic
  workbench/       what any window needs, with no GTK
  ui/
    gtk/           GTK4 and libadwaita
tests/
  core/            mirrors code/core
  workbench/       mirrors code/workbench
  ui/
    gtk/           mirrors code/ui/gtk
  harness/         test helpers
data/              version and graphics
```

Every file is its own package, named `yogi/core/<file>`,
`yogi/workbench/<file>` or `yogi/ui/gtk/<file>`.

`yogi.asd` defines `yogi` and `yogi-tests` is in `yogi-tests.asd`; both are
package-inferred, so what a file imports in its `defpackage` is what it
depends on, and there is no list of files. Dependencies run one way, so
the files of `core` and `workbench` load without GTK. `tests/layers.lisp`
keeps it so. `scripts/file-map.lisp` prints what each file takes from.

## Core

| File              | Holds                                                       |
| ----------------- | ----------------------------------------------------------- |
| files             | paths, listings, file operations and search, text files     |
| text              | the text store: a rope with lazy leaves, lines, files       |
| decoration        | ranges over a text that move with its changes               |
| lisp-lexer        | Lisp read a line at a time, from the state before it        |
| markdown-lexer    | Markdown read a line at a time                              |
| highlight         | lexers, and the states of lines kept for a window           |
| fill              | filling paragraphs and breaking lines at a column           |
| dired             | the directory buffer, sizes and times, thumbnails           |
| process           | background jobs; commands run as root with doas             |
| regex             | a small regex engine and globs; text search and replace     |
| completion        | fuzzy matching and scoring                                  |
| buffer            | what a pane shows: its text, markers, undo and work         |
| kill              | the kill ring: kills, yanks, and the clipboard's copy       |
| find              | matches of a query in a buffer; replace as one change       |
| quick-open        | recent files and project files for Quick Open, matched      |
| mode              | modes, and settings of a mode and of a buffer               |
| history           | a tree of values: visited places, changes for undo          |
| keymap            | keys, commands and named keymaps                            |
| undo              | what a piece of code did, kept so it can be taken back      |
| extension         | the registry: define, use, switch on and off, fetch         |
| layout            | where yogi writes: data, state, cache, never config         |
| logfile           | the messages, written to a rotated log file                 |
| mrepl             | REPL engine: backends, worker thread, debugger, history     |
| mrepl-remote      | a backend that evaluates in another SBCL, spawned or not    |
| agent             | code/agent: the wire and the server the other SBCL runs     |
| terminal          | terminal screen: cells, scrollback, escape sequences        |
| terminal-keys     | keys and pastes as a terminal sends them (xterm)            |
| pty               | a program on a pseudo terminal: spawn, size, hang up        |
| terminal-session  | a shell, its reader thread and its screen                   |
| custom            | every setting, state or config                              |
| lisp              | Lisp scan, eval, completion; paredit, comments as edits     |
| rect              | rectangles of text, as spans and edits                      |
| basket            | items and baskets: places, nested, derived; row flattening  |
| search-basket     | the search as a basket: inputs, job, hits, replace          |
| basket-buffer     | the special buffer of each basket, with a keymap of its own |
| rail              | the entries of the rail, each with the basket it shows      |
| projects          | the project that is open, the recent ones, pinned projects  |
| scribe-basket     | Scribe: the tree under a root, the start section, files     |
| buffers-basket    | the open buffers: general, projects and contexts            |
| extensions-basket | the extensions as a basket                                  |
| yogit             | source control: runs git, finds repositories, the basket    |
| about             | the version of yogi and the Lisp that runs it               |

## Workbench

One package per file. For the Emacs file each one stands for, see
[Files and Emacs](#files-and-emacs).

| File        | Holds                                                       |
| ----------- | ----------------------------------------------------------- |
| pane        | pane state, what a toolkit draws, opening and listing       |
| frame       | the panes of a window: split, close, the focus, the rail    |
| status-line | segments, echo and notices                                  |
| prompt      | a question at the bottom: keys, text, completion            |
| special     | next, previous, open, leave, refresh of a special buffer    |
| providers   | the Command Palette: a provider per prefix, its buffer      |
| find        | find bar state: query, matches, replace; keys               |
| quick-open  | Quick Open: root, list, `C-x C-f`, `C-x C-d`                |
| faces       | Nord colors, themes, icons, token and decoration colors     |
| startup     | user `config.lisp`; favorites, history, `M-x` lists         |
| dired       | mark and file commands and keys; sizes, times, settings     |
| buffer      | show, open, save, close buffers; window of a big text       |
| editor      | editor state, motions, edits, kills, fill, clipboard        |
| lisp-mode   | Lisp colors, eval, completion, indent; paredit, comments    |
| rect        | rectangle selection; the `C-x r` commands                   |
| menu        | menu items; the Scribe page's actions                       |
| basket      | basket pages as state; item actions; bookmarks; projects    |
| landing     | what each view of the rail lands on; `C-x v`, `C-Tab`       |
| yogit       | commands of Yogit, the source control view                  |
| minibuffer  | the Command Palette: typing, completion, going to a place   |
| search      | commands of the Search view                                 |
| extensions  | commands that list, switch, fetch and remove extensions     |
| dock        | the tabs of the bottom panel; `` C-` `` shows or hides it   |
| instances   | the several of a kind in a tab: titles, groups, the current |

## GTK UI

| File            | Holds                                                    |
| --------------- | -------------------------------------------------------- |
| window          | the window: shell, body, sidebar and main area           |
| header          | the title bar: menus, nav, Command Palette, controls     |
| frame           | widgets of one or two panes                              |
| pane-view       | widgets of one pane, a subclass of `pane`                |
| dired           | dired keys on a window; rows and thumbnail grid          |
| minibuffer      | breadcrumbs, the entry of the Command Palette            |
| minibuffer-list | favorites, history and `M-x` under the minibuffer        |
| keys            | claimed keys, key handlers, the keys that cycle panes    |
| field-keys      | Emacs keys in a text entry and in a text view            |
| basket          | renderer of every basket: sections, rows, rail, new file |
| status-line     | status line widgets, echo, bell                          |
| prompt          | the entry of a prompt at the bottom                      |
| dock            | the bottom panel: line to drag, tabs, pages of the tabs  |
| instances       | the list of instances beside a tab, with + and close     |
| mrepl           | the MREPL tab: transcript, prompt, keys, the debugger    |
| terminal        | the Terminal tab: screen, colors, keys, copy and paste   |
| find            | the find bar widgets; match tags in the text             |
| menu            | context, three dot and menu bar menus, with their keys   |
| buffer          | GtkSourceView of a buffer; big text window, scroll bar   |
| editor          | GTK methods of the editor generics; key hookup           |
| coloring        | colors the lines on show, from lexer and decorations     |
| rect            | the shade of a rectangle                                 |
| search-view     | page of a file search: entry and hits                    |
| search-panel    | hits in the Search basket, and its commands              |
| faces           | yogi's icons in GTK; CSS on top of the GTK theme         |
| about           | the about text, said on the status line                  |

## Flow

A key press goes to a keymap, which names a command. Commands are
defined with `define-command` and take a view, frame or minibuffer list as their
context. A command asks the directory buffer to move, and the view
redraws from what it holds. The view keeps no copy of a place, a history
or a setting.

## Panes

A frame holds one pane or two. Each pane shows a buffer, and browses a
directory buffer, which has its own place, history and marks. One pane
is active; keys, sidebar and header act on it.

## Buffers

A pane shows a buffer, and a buffer has a kind:

- directory: the listing
- messages: a log of what yogi reported
- text: a file, edited in a GtkSourceView
- search: what a search for files found

The Buffers view in the rail lists the open buffers and replaces the
tabs that were planned for the top of the window. It has three sections:

| Section  | Holds                                                    |
| -------- | -------------------------------------------------------- |
| General  | buffers in no project, with the ones that have no path   |
| Projects | a subsection for each project that has a buffer open     |
| Contexts | a subsection for each context, whether it has one or not |

A file or a directory is in a project when it is under the root of one,
and in a context when it is under one of its roots, so a buffer may be in a
project and in contexts, and shows in each. The project that is open and
the context that is active are marked with a blue count and are open; the
other contexts are shut until opened. A section that is shut or empty drops
to the bottom of the pane, and General stays on top.

A buffer holds its text and the markers in it. The text changes only
through `buffer-replace`, which moves the markers, keeps the change for
undo and calls the change hooks, so that whatever shows the text is told,
whoever made the change. An editor is what shows a buffer, with a cursor
and a mark of its own, both markers of the buffer, so any number of
editors can show one buffer. Each editor has a GtkSource buffer that
copies the text: typing in it goes to the buffer first, from its
`insert-text` and `delete-range` signals, and a change from anywhere else
is put in it by a change hook. Undo is the buffer's, so the GtkSource
buffers keep none. It is a tree of change groups: undo steps back, redo
steps forward on the newest branch, and a change after an undo adds a
branch, so nothing taken back is lost.

Kills and yanks go through the kill ring, which is global to the session.
A kill puts the text on the ring, and the ring on the clipboard of the
desktop. A yank puts in the newest entry, or first takes onto the ring
what another program put on the clipboard since, so the two never differ.
M-y after a yank replaces the text with the entry before it.

A text is in a mode, as in Emacs: Text, Markdown and Lisp built on it, Lisp
Interaction for the scratch buffer, and Config for the config file, built
on Lisp. The last mode defined whose test a buffer passes is its mode,
unless one was chosen. A mode has a keymap, which is tried before the
keys of every text, hooks that run after each change of its buffers, and
values for settings. A setting is the buffer's own value, else its mode's
(or the mode's it is built on), else the one for all. Tab width, indent
width, tabs or spaces, word wrap, line numbers, auto fill and the fill
column are settings of this kind, and the view reads them for each editor.

A buffer keeps its decorations: ranges of a kind, with data and a gravity
at each end, that move as the text changes. A buffer counts its changes
and keeps the last ones, so that work done on a text as it was is moved to
what it is. Colors of syntax are not decorations. A mode names a lexer,
which reads a line from the state the line before left, and the
highlighter of the buffer keeps the state at the start of each line, so
that the lines on show are read alone, with those before them read at
most once. An edit forgets the states after its line. Lines longer than
`:max-colored-line` are left plain, and a text with a line longer than
`:max-wrapped-line` is not wrapped. The coloring of the view colors the
lines on show, with a margin, and again as the pane scrolls.

A text over `*slice-threshold*` characters is not copied whole into the
GtkSource buffer, which would take seconds and gigabytes. The buffer
holds a window of lines, the ones on show with `*slice-margin*` lines
about them, and the rope stays the one store. Offsets are mapped between
the text and the window, edits go to the rope first as for any text, and
the window moves as the pane scrolls near its edge, from an idle step,
not in the signal of the scroll. The scroll bar counts the lines of the
whole text, and floats over the editor, seen only while it scrolls. A
window has no line numbers, as they would be those of the window; the
status line tells the line and the column of the cursor, as it does for any
text. A window is colored as a whole text is, for the lines on show.

A line over `*slice-line-limit*` characters is cut in the window: the view
has its start and a marker, `...[N more characters]`, that cannot be edited,
and the rest of the line stays in the rope. The offsets of the view are then
not those of the text less where the window starts, so every offset goes
through `slice-local` and `slice-global`, which know the cuts, and a change
that touches a cut makes the window again.

Hard wrapping is the setting `:auto-fill`, and soft wrapping `:word-wrap`.
The `fill` file works on a string and says what to replace: a paragraph at
the cursor for `M-q`, or the blanks to break at when a space is typed past
the fill column. What a paragraph is, and where a line may be broken,
depends on `:fill-style`: Lisp breaks only whole line comments and the
docstrings of definitions, and Markdown never breaks code, headings or
tables, and keeps the marks of lists and quotes.

## Search

The Search view of the sidebar looks in file contents, as text or regex,
under the project or a directory, and can replace. It runs as a job in
`core/regex`. Matches are handed over in batches, never one widget call per
file from the thread.

## Doas

`core/process` holds a password while doas is on. File operations run their
programs through it, on a terminal of their own, as doas reads its
password there. Only the operations of dired use it.

## Background work

A buffer can have a job: work on a thread of its own, such as listing a
directory or searching. A buffer has one job at a time; starting another
cancels the one before. What a job finds is handed to the main thread
through one dispatcher, which queues them for a timer on the main thread,
so a buffer is only touched from that thread, and a cancelled job hands
over nothing more. Directories are listed this way too: the window lists
on a thread, then lets the directory buffer move with the listing at
hand.

## Files and Emacs

The files of `workbench` and `ui/gtk` are grouped as Emacs groups its own,
with one package per file. A name that both directories have is the same
thing twice: the state in `workbench`, the widgets in `ui/gtk`.

| File          | Emacs          | Took the place of, in `workbench`       |
| ------------- | -------------- | --------------------------------------- |
| `pane`        | `window.c`     | `pane`                                  |
| `frame`       | `window.c`     | `frame`                                 |
| `status-line` | `modeline`     | `echo`, `modeline`                      |
| `prompt`      | `minibuf.c`    | `minibuffer` of the bottom              |
| `minibuffer`  | `minibuf.c`    | `location`, the Command Palette         |
| `faces`       | `faces.c`      | `palette`, `theme`, `icons`, `coloring` |
| `startup`     | `startup.el`   | `config`, `lookup`                      |
| `dired`       | `dired.el`     | `dired`, `listing`                      |
| `buffer`      | `buffer.c`     | `buffer`, `slice`                       |
| `lisp-mode`   | `lisp-mode.el` | `lisp-mode`, `lisp-edit-view`           |
| `rect`        | `rect.el`      | `rectangle`                             |
| `basket`      | `bookmark.el`  | `basket`, `project`                     |
| `menu`        | `menu.c`       | `menu`                                  |
| `search`      | `grep.el`      | `search`                                |
| `editor`      | `simple.el`    | `editor`                                |

## Addendum

How the rope compares with the text stores of VS Code (a piece tree) and
Emacs (a gap buffer). Ranked from the designs, not from benchmarks.

| Dimension             | Ours             | VS Code        | Emacs          |
| --------------------- | ---------------- | -------------- | -------------- |
| Open a huge file      | 1st, reads none  | 2nd, loads all | 3rd, loads all |
| Snapshot, undo, save  | 1st, free        | 2nd            | 3rd            |
| Edit at point         | 2nd, O(log n)    | 2nd, O(log n)  | 1st, O(1)      |
| Jump far, then edit   | 1st              | 1st            | 3rd, moves gap |
| Line or offset lookup | 1st, node counts | 1st, same      | 3rd, scans     |
| Very long lines       | 1st, sliced      | 3rd            | 3rd            |
| Memory per character  | 3rd, 4 bytes     | 2nd, 2 bytes   | 1st, UTF-8     |
| Maturity              | 3rd, new         | 1st            | 1st            |
