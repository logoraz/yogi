# Keybindings

Keys are as in Emacs: `C-` is Control, `M-` is Alt. Any of them can be
changed in `~/.config/yogi/config.lisp` with `define-key`; see the
[README](../README.md#configuration).

## General

| Key                    | Does                                   |
| ---------------------- | -------------------------------------- |
| `M-x`                  | command palette                        |
| `C-l`                  | type a location                        |
| `Tab`                  | other pane; history in the address bar |
| `C-x 3`                | split into two panes                   |
| `C-x 0`                | close the pane                         |
| `C-c o`                | focus the sidebar                      |
| `F9`                   | toggle the sidebar                     |
| `C-x Right` `C-x Left` | next, previous buffer of its kind      |
| `C-x x s`              | the scratch buffer                     |
| `C-h v`                | version of yogi, Lisp, GTK             |

## Search

| Key     | Does                          |
| ------- | ----------------------------- |
| `M-s g` | search text in the project    |
| `M-s d` | search text in this directory |
| `M-s f` | search for files by name      |

## Projects

| Key       | Does                        |
| --------- | --------------------------- |
| `C-x p d` | open a directory as project |
| `C-x p p` | open a project              |
| `C-x p c` | close the project           |

## Dired

| Key     | Does                                |
| ------- | ----------------------------------- |
| `m` `u` | mark, unmark                        |
| `C` `R` | copy, move marked                   |
| `D` `X` | trash, delete marked                |
| `!`     | doas on or off, for file operations |
| `.`     | show or hide hidden files           |
| `(`     | list or thumbnails                  |
| `C-d`   | bookmark this place                 |

## Moving and killing

| Key                     | Does                             |
| ----------------------- | -------------------------------- |
| `C-n` `C-p` `C-f` `C-b` | move in text                     |
| `C-a` `C-e` `M-f` `M-b` | line, word                       |
| `C-k` `C-y` `C-w` `M-w` | kill, yank                       |
| `M-d` `M-BackSpace`     | kill word forward, back          |
| `M-y`                   | after a yank, the entry before   |
| `M-q`                   | fill the paragraph at the cursor |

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
