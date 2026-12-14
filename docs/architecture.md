# Architecture

Yogi is a Common Lisp system, `yogi`, defined in `yogi.asd`. It is split
into a part that knows nothing of GTK and a part that draws.

## Layout

```
code/
  yogi.lisp        entry point, YOGI:MAIN
  base/            no GTK; plain data and logic
  view/            GTK4 and libadwaita
tests/
  base/            mirrors code/base
  view/            mirrors code/view
  harness/         test helpers
data/              version and graphics
```

Every file is its own package, named `yogi/base/<file>` or
`yogi/view/<file>`.

## Base

| File          | Holds                                        |
|---------------|----------------------------------------------|
| paths         | paths as native strings                      |
| files         | what a directory holds, in listing order     |
| format        | sizes and times as text                      |
| history       | visited places, kept as a tree               |
| browser       | the current place and its history            |
| basket        | favorites, bookmarks and drives              |
| operations    | copy, move, trash, delete                    |
| doas          | running commands as root, with a password    |
| thumbnails    | cached pictures, made in worker threads      |
| settings      | every setting, state or config               |
| keymap        | keys, commands and named keymaps             |
| lisp          | Lisp scan, eval and completion in the image  |
| rectangle     | rectangles of text, as spans and edits       |
| lisp-edit     | paredit and comments, as edits               |
| fuzzy         | fuzzy matching and scoring                   |
| jobs          | background work, results handed to one thread|
| search        | file search by name, near directories first  |
| regex         | a small regex engine and globs               |
| grep          | text search and replace in files             |
| project       | project roots by markers, tree rows of a root |
| buffer        | what a pane shows, and the work it has going |

## View

| File          | Holds                                             |
| ------------- | ------------------------------------------------- |
| window        | the window and its titlebar                       |
| frame         | one pane or two, and which is active              |
| browser-view  | the widgets of one pane                           |
| listing       | rows and the thumbnail grid                       |
| dired         | mark and file operation keys                      |
| location      | breadcrumbs, address entry, completion            |
| history-view  | the controls button and the list under the address bar: favorites, history, `M-x` |
| palette       | Nord colors                                       |
| theme         | themes: colors by role, inheriting, extra CSS     |
| config        | `config.lisp` of the user, in `yogi-user`         |
| basket-view   | the favorites sidebar                             |
| rail          | the view buttons beside the sidebar               |
| echo          | the status line along the bottom                  |
| buffer-view   | text and messages in a pane, the Buffers list     |
| editor        | Emacs keys in a text buffer                       |
| lisp-mode     | Lisp colors, eval, completion and indent          |
| rectangle-view | rectangle selection and the C-x r commands        |
| lisp-edit-view | paredit keys and comment lines                    |
| search-view   | the page of a file search: entry and hits         |
| search-panel  | the Search view of the sidebar: text, replace     |
| shelf-view    | lists in the sidebar                              |
| welcome-view  | the page to begin on: open file, directory, project |
| project-view  | the Project tree in the sidebar, root, commands   |
| minibuffer    | questions asked in the status line                |
| context-menu  | the right click menu                              |
| settings-menu | the three dot menu                                |
| icons         | yogi's own symbolic icons                         |
| style         | CSS on top of the GTK theme                       |

## Flow

A key press goes to a keymap, which names a command. Commands are
defined with `define-command` and take a view, frame or popup as their
context. A command asks the browser to move, and the view redraws from
what the browser holds. The view keeps no copy of a place, a history or
a setting.

## Panes

A frame holds one pane or two. Each pane has its own browser, history
and marks. One pane is active; keys, sidebar and header act on it.

## Buffers

A pane shows a buffer, and a buffer has a kind:

- directory: the listing
- messages: a log of what yogi reported
- text: a file, edited in a GtkSourceView
- search: what a search for files found

The Buffers view in the rail lists the open buffers and replaces the
tabs that were planned for the top of the window.

## Search

The Search view of the sidebar looks in file contents, as text or regex,
under the project or a directory, and can replace. It runs as a job in
`base/grep`. Matches are handed over in batches, never one widget call per
file from the thread.

## Doas

`base/doas` holds a password while doas is on. File operations run their
programs through it, on a terminal of their own, as doas reads its
password there. Only the operations of dired use it.

## Background work

A buffer can have a job: work on a thread of its own, such as listing a
directory or searching. A buffer has one job at a time; starting another
cancels the one before. What a job finds is handed to the main thread
through one dispatcher, which queues them for a timer on the main thread,
so a buffer is only touched from that thread, and a cancelled job hands
over nothing more. Directories are listed this way
too: the window lists on a thread, then lets the browser move with the
listing at hand.
