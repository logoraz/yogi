# Architecture

Yogi is a Common Lisp system, `yogi`, defined in `yogi.asd`. It is split
into a part that knows nothing of GTK, a part that any window needs, and
a part that draws with GTK.

## Layout

```
code/
  yogi.lisp        entry point, YOGI:MAIN
  core/            no GTK; plain data and logic
  view/            what any window needs, with no GTK
    gtk/           GTK4 and libadwaita
tests/
  core/            mirrors code/core
  view/            mirrors code/view
    gtk/           mirrors code/view/gtk
  harness/         test helpers
data/              version and graphics
```

Every file is its own package, named `yogi/core/<file>`,
`yogi/view/<file>` or `yogi/view/gtk/<file>`.

`yogi.asd` defines `yogi`, `yogi/core`, `yogi/view`, `yogi/view/gtk` and
`yogi/tests`. Dependencies run one way, so `yogi/core` and `yogi/view`
load without GTK.

## Core

| File       | Holds                                                    |
| ---------- | -------------------------------------------------------- |
| files      | paths, listings, file operations and search, text files  |
| text       | the text store: a rope with lazy leaves, lines, files    |
| decoration | ranges over a text that move with its changes            |
| lisp-lexer | Lisp read a line at a time, from the state before it     |
| markdown-lexer | Markdown read a line at a time                       |
| highlight  | lexers, and the states of lines kept for a window        |
| fill       | filling paragraphs and breaking lines at a column        |
| dired      | the directory buffer, sizes and times, thumbnails        |
| process    | background jobs; commands run as root with doas          |
| regex      | a small regex engine and globs; text search and replace  |
| completion | fuzzy matching and scoring                               |
| buffer     | what a pane shows: its text, markers, undo and work      |
| kill       | the kill ring: kills, yanks, and the clipboard's copy    |
| mode       | modes, and settings of a mode and of a buffer            |
| history    | a tree of values: visited places, changes for undo       |
| keymap     | keys, commands and named keymaps                         |
| custom     | every setting, state or config                           |
| lisp       | Lisp scan, eval, completion; paredit, comments as edits  |
| rect       | rectangles of text, as spans and edits                   |
| basket     | items and baskets: places, nested, derived; row flattening |
| search-basket | the search as a basket: inputs, job, hits, replace    |
| rail       | the baskets of the rail: project, buffers, extensions    |
| about      | the version of yogi and the Lisp that runs it            |

## View

| File       | Holds                                                    |
| ---------- | -------------------------------------------------------- |
| palette    | Nord colors                                              |
| theme      | themes: colors by role, inheriting, extra CSS            |
| pane       | state of one pane, its generics, the actions on it       |
| frame      | panes, the active one, split, close, frame keys          |
| echelon    | the segments of the echelon: file icon, access, name, cursor, lines on the left, jobs and modes on the right, as text and icon names, and the notices |
| minibuffer | prompts and their completion, over generics              |
| config     | `config.lisp` of the user, in `yogi-user`                |
| icons      | the names and drawings of yogi's icons                   |
| listing    | icon names, size and time texts, listing settings        |
| lookup     | favorites, history and `M-x` as lists of text            |
| dired      | mark and file operation commands and keys                |
| buffer     | show, open, save and close buffers; their commands       |
| editor     | editor state, motions, edits, kills, fill, clipboard     |
| coloring   | the colors of tokens and decorations, by name            |
| lisp-mode  | Lisp colors, eval, completion and indent                 |
| lisp-edit-view | paredit keys and comment lines                       |
| rectangle  | rectangle selection and the C-x r commands               |
| menu       | the items of the menus, the welcome page's actions       |
| basket     | pages of baskets as state; item actions; bookmarks       |
| location   | the address bar: typing, completion, go to a place       |
| project    | open and close a project; make files in it               |
| search     | the commands of the Search view                          |
| slice      | the window of lines a big text is shown through          |

## View GTK

| File          | Holds                                             |
| ------------- | ------------------------------------------------- |
| window        | the window and its titlebar                       |
| frame         | the widgets of one or two panes                   |
| browser-view  | the widgets of one pane, a subclass of `pane`     |
| listing       | rows and the thumbnail grid                       |
| dired         | the dired keys, hooked to a window                |
| location      | breadcrumbs, address entry, completion            |
| history-view  | the controls button and the list under the address bar: favorites, history, `M-x` |
| basket-view   | one renderer for every basket: list, tree, fields |
| rail          | the view buttons beside the sidebar, one per basket |
| echelon       | the widgets of the echelon, the bell and its notices |
| menu-bar      | File, Edit, View and Help, with the keys of each item |
| buffer-view   | the GtkSourceView of a buffer, shown in a pane; for a big text, the window and the scroll bar of the whole |
| editor        | GTK methods of the editor generics, key hookup    |
| coloring      | colors the lines on show, from lexer and decorations |
| rectangle-view | the shade of a rectangle                          |
| search-view   | the page of a file search: entry and hits         |
| search-panel  | how hits look in the Search basket, its commands  |
| welcome-view  | the page to begin on: open file, directory, project |
| project-view  | the new entry row of the Project basket, commands |
| minibuffer    | the widgets of the prompt, and its key hookup     |
| context-menu  | the right click menu, as a popover                |
| settings-menu | the three dot menu                                |
| icons         | installs yogi's icons in GTK                      |
| style         | CSS on top of the GTK theme                       |

## Flow

A key press goes to a keymap, which names a command. Commands are
defined with `define-command` and take a view, frame or popup as their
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
tabs that were planned for the top of the window.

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
GtkSource buffer, which would take seconds and gigabytes. The buffer holds
a window of lines, the ones on show with `*slice-margin*` lines about them,
and the rope stays the one store. Offsets are mapped between the text and
the window, edits go to the rope first as for any text, and the window moves
as the pane scrolls near its edge, from an idle step, not in the signal
of the scroll. The scroll bar counts the lines of the whole text, and floats
over the editor, seen only while it scrolls. A window has no line numbers,
as they would be those of the window; the echelon tells the line and
the column of the cursor, as it does for any text. A window is colored as a whole text is, for the lines on show.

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

## Planned for 0.2.0

The plan is in `docs/todo/refactor.md`. `code/view/gtk` becomes 14 files,
grouped as Emacs groups them, with one package per file. Each splits into
the state in `view` and the widgets in `view/gtk`.

| New file    | Emacs          | Takes from today                     |
| ----------- | -------------- | ------------------------------------ |
| `window`    | `window.c`     | `window`, `frame`, `browser-view`    |
| `echelon`   | `minibuf.c`    | `echelon`, `minibuffer`              |
| `faces`     | `faces.c`      | `palette`, `theme`, `style`, `icons` |
| `menu`      | `menu.c`       | `context-menu`, `settings-menu`      |
| `dired`     | `dired.el`     | `dired`, `listing`                   |
| `location`  | none           | `location`, `history-view`           |
| `basket`    | `bookmark.el`  | `basket-view`, `project-view`        |
|             |                | `rail`                               |
| `search`    | `grep.el`      | `search-view`, `search-panel`        |
| `buffer`    | `buffer.c`     | `buffer-view`, `welcome-view`        |
| `editor`    | `simple.el`    | `editor`                             |
| `lisp-mode` | `lisp-mode.el` | `lisp-mode`, `lisp-edit-view`        |
| `rect`      | `rect.el`      | `rectangle-view`                     |
| `startup`   | `startup.el`   | `config`                             |
| `about`     | `version.el`   | `about`                              |
