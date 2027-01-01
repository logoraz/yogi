# Keybindings

Keys are as in Emacs: `C-` is Control, `M-` is Alt. Any of them can be
changed in `~/.config/yogi/config.lisp` with `define-key`; see the
[README](../README.md#configuration).

## General

| Key                    | Does                                          |
| ---------------------- | --------------------------------------------- |
| `M-x`                  | command palette                               |
| `C-l`                  | type a location                               |
| `Tab`                  | other pane; history in the minibuffer         |
| `C-x 3`                | split into two panes                          |
| `C-x 0`                | close the pane                                |
| `C-x o`                | focus: pane, dock, sidebar (also in the dock) |
| `C-x l`                | focus the dock                                |
| ``C-` ``               | show or hide the dock                         |
| `C-PageDown` `C-PageUp` | next, previous terminal or MREPL, all round   |
| `C-x b`                | focus the sidebar (basket)                    |
| `C-x v` + letter       | jump to a rail view: d s b p g e              |
| `C-x v v`              | show the page of the view in the sidebar      |
| `C-Tab` `C-S-Tab`      | next, previous view of the rail               |
| `C-x w`                | focus the active pane                         |
| `C-x a`                | focus the minibuffer                          |
| `F9`                   | toggle the sidebar                            |
| `C-x Right` `C-x Left` | next, previous buffer of its kind             |
| `C-x x s`              | the scratch buffer                            |
| `C-x x n`              | a new file, in no file until saved            |
| `C-h v`                | version of yogi, Lisp, GTK                    |

## Search

| Key        | Does                                              |
| ---------- | ------------------------------------------------- |
| `M-s g`    | search text in the project                        |
| `M-s d`    | search text in this directory                     |
| `M-s f`    | search for files by name                          |
| `C-x C-f`  | Quick Open: project files, a new one, or a path   |
| `C-x C-d`  | open a file by typing its path                    |
| `C-Return` | in Quick Open: make the typed file                |
| `Tab`      | in Quick Open, on a path: complete it             |

## Projects

| Key       | Does                              |
| --------- | --------------------------------- |
| `C-x p d` | open a directory as project       |
| `C-x p p` | open a project                    |
| `C-x p c` | close the project                 |
| `C-x p a` | pin the project (kept at restart) |
| `C-x p r` | remove the project from the pins  |
| `C-x p n` | open the next pinned project      |
| `C-x p b` | open the previous pinned project  |
| `C-x p s` | choose a pinned project to open   |
| `g`       | in the sidebar: refresh the tree  |
| `F2` `r`  | in the sidebar: rename in the row |
| `.`       | in the tree: toggle dotfiles      |
| `Return`  | in the sidebar: open a pinned one |
| `k`       | in the sidebar: remove a pinned one |
| `j`       | in Buffers: open the project      |

Pinned projects are listed under Projects in the Basket section of Scribe,
and always in the Projects section of Buffers, with or without buffers.
The title bar contexts menu has Pin Project and Remove Project under a
line.

## Contexts

A context is a set of directories to work among; one is active.
Switching keeps the files and panes of the context you leave, and brings
back those of the one you go to. One that kept nothing shows its first
directory. The active context is kept when yogi is left, and comes back at
the next start, unless yogi was started on a directory.

The general Dired is the context that is there when no other is switched
to. It has no directories of its own, keeps what it had open like the
others, and is listed first under Contexts in the BASKET of the Dired view
once there is a context. The ring and the title bar menu go through it.
File Buffers, in that BASKET and in the one of Scribe, lists the files that
were opened while that context, or that project, was there.

| Where                          | Does                                  |
| ------------------------------ | ------------------------------------- |
| title bar, at the right        | shows the active context; its menu    |
|                                | switches, or makes one                |
| minibuffer menu, layers icon  | puts this directory in the active one |
| right click on a directory     | add it to the active or to a context  |
| right click on the empty part  | the same, for this directory          |

| Key       | Does                                            |
| --------- | ----------------------------------------------- |
| `C-x c n` | switch to the next context                      |
| `C-x c p` | switch to the previous context                  |
| `C-x c s` | choose a context to switch to                   |
| `C-x c c` | make a context, and switch to it                |
| `C-x c a` | put this directory in the active context        |
| `C-x c A` | put this directory in a context you choose      |

## Dired

| Key             | Does                                              |
| --------------- | ------------------------------------------------- |
| `m` `u`         | mark, unmark, and go down a line                  |
| `C-n` `C-p`     | down, up a line; in a grid, down, up its column   |
| `C-f` `C-b`     | next, previous entry; in a grid, across the row   |
| `M-<` `M->`     | first, last entry                                 |
| `d` `x`         | flag for deletion, then trash the flagged         |
| `S-Down` `S-Up` | mark a range from where it began                  |
| `Ctrl` click    | mark or unmark the entry                          |
| `Shift` click   | mark from the last click to this one              |
| `C` `R`         | copy, move marked to the other pane or a place    |
| `l` `j`         | copy, move marked, always asking where to         |
| `D` `X`         | trash, delete marked                              |
| `+`             | make a directory                                  |
| `!`             | doas on or off, for file operations               |
| `.`             | show or hide hidden files                         |
| `(`             | list or thumbnails                                |
| `C-d`           | bookmark this place                               |

## Moving and killing

| Key                     | Does                               |
| ----------------------- | ---------------------------------- |
| `C-n` `C-p` `C-f` `C-b` | move in text                       |
| `C-a` `C-e` `M-f` `M-b` | line, word                         |
| `C-k` `C-y` `C-w` `M-w` | kill, yank                         |
| `M-d` `M-BackSpace`     | kill word forward, back            |
| `M-y`                   | after a yank, the entry before     |
| `M-q`                   | fill the paragraph at the cursor   |
| `C-M-l`                 | cursor line to middle, top, bottom |

## Mark, undo and rectangles

| Key                           | Does                                    |
| ----------------------------- | --------------------------------------- |
| `C-SPC` `C-/` `C-?`           | set mark, undo, redo                    |
| `C-x C-x`                     | swap point and mark                     |
| `C-x SPC`                     | rectangle selection                     |
| `C-x r k` `d` `c` `o` `t` `y` | kill, delete, clear, open, string, yank |

## Saving

| Key               | Does            |
| ----------------- | --------------- |
| `C-x C-s` `C-x s` | save the buffer |

The palette command `delete-trailing-whitespace` deletes the spaces and tabs
at the ends of the lines, and the blank lines at the end of the text, in the
region alone when there is one. To have it done each time a text is saved, set
this in your config:

```lisp
(setf (setting :delete-trailing-whitespace-on-save) t)
```

## Find in the text

| Key                     | Does                                    |
| ----------------------- | --------------------------------------- |
| `C-s` `C-r`             | open the find bar, forward or backward  |
| `M-%`                   | open it with the replace entry          |
| `C-s` `Return`          | in the bar: next match                  |
| `C-r` `S-Return`        | in the bar: previous match              |
| `M-c` `M-w` `M-r`       | in the bar: case, whole word, regex     |
| `Tab`                   | in the bar: between Find and Replace    |
| `Return`                | in Replace: replace and go to the next  |
| `C-M-Return`            | in the bar: replace all, one undo       |
| `Escape`                | close, cursor left on the last match    |
| `C-f` `C-b` `C-a` `C-e` | in the bar: move in the entry           |
| `M-f` `M-b`             | in the bar: move by word                |
| `C-d` `C-k` `M-d`       | in the bar: delete char, line, word     |
| `C-SPC` `C-w` `C-y`     | in the bar: mark, kill the region, yank |
| `C-g`                   | in the bar: drop the mark, or close     |
| `C-/` `C-?`             | in the bar: undo, redo in the entry     |
| `Up` `Down` `M-p` `M-n` | in the bar: older, newer queries        |

## Markdown editing

| Key         | Does                                               |
| ----------- | -------------------------------------------------- |
| `Tab`       | in a table: lay it out, next cell, add a last row  |
| `S-Tab`     | in a table: lay it out, the cell before            |
| `C-c C-p`   | switch between the text and its preview            |

## Viewing images

See [the viewer](viewer.md).

| Key        | Does                                      |
| ---------- | ----------------------------------------- |
| `+` `-`    | zoom in, zoom out                         |
| `0` `1`    | fit to the pane, actual size              |
| `r` `R`    | turn right, turn left                     |
| `n` `p`    | next and previous image in the folder     |
| `q`        | close                                     |

## Lisp editing

| Key                         | Does                                 |
| --------------------------- | ------------------------------------ |
| `Tab` `Return`              | indent Lisp, new line indented       |
| `C-;` `C-x C-;`             | comment line or region, cursor stays |
| `M-;`                       | block comment the region, or undo it |
| `(` `"` `)`                 | paredit pairs; `)` closes the list   |
| `C-)` `C-}` `C-(` `C-{`     | slurp, barf forward, backward        |
| `M-(` `M-r`                 | wrap, raise a form                   |
| `C-c s` `C-c S` `C-c j`     | splice, split, join                  |
| `C-M-f` `b` `u` `d` `n` `p` | move by forms, up, down              |
| `C-M-k`                     | kill a form                          |

## Lisp evaluation

| Key       | Does                           |
| --------- | ------------------------------ |
| `C-x C-e` | evaluate the form before point |
| `C-M-x`   | evaluate the top level form    |
| `C-j`     | evaluate and print, in scratch |
| `C-M-i`   | complete the symbol            |
