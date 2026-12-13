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
| thumbnails    | cached pictures, made in worker threads      |
| settings      | every setting, state or config               |
| keymap        | keys, commands and named keymaps             |
| fuzzy         | fuzzy matching and scoring                   |

## View

| File          | Holds                                             |
| ------------- | ------------------------------------------------- |
| window        | the window and its titlebar                       |
| frame         | one pane or two, and which is active              |
| browser-view  | the widgets of one pane                           |
| listing       | rows and the thumbnail grid                       |
| dired         | mark and file operation keys                      |
| location      | breadcrumbs, address entry, completion            |
| history-view  | the list under the address bar: history and `M-x` |
| palette       | Nord colors                                       |
| basket-view   | the favorites sidebar                             |
| rail          | the view buttons beside the sidebar               |
| echo          | the status line along the bottom                  |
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

## Buffers (plan)

Today every pane is a directory listing. The plan is that a pane shows
a buffer, and a buffer has a kind:

- directory: the listing that exists now
- messages: a log of what yogi reported
- text: a small editor, later

The Buffers view in the rail lists the open buffers and replaces the
tabs that were planned for the top of the window. The Search view will
reuse the fuzzy matcher.
