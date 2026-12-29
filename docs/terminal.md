# The terminal

`yogi/core/terminal` is the screen of a terminal, with nothing of how it
is drawn or where its text comes from. It is given what a program wrote,
as a string, and keeps the grid of cells, the lines that scrolled off,
and the cursor. It is core, not an extension, so the Terminal tab of the
dock is always there.

This is phase one. The window, the shell and the keys come after it.

## What is read

| Sequence            | Does                                           |
| ------------------- | ---------------------------------------------- |
| BEL BS HT LF CR     | bell, back, tab, line feed, return             |
| SO SI, `ESC ( 0`    | line drawing characters on and off             |
| `ESC 7`, `ESC 8`    | save and restore the cursor                    |
| `ESC D E M H c`     | index, next line, reverse, tab stop, reset     |
| `CSI A B C D E F G` | move the cursor                                |
| `CSI H f d e a`     | place the cursor                               |
| `CSI I Z g`         | tab forward, back, clear stops                 |
| `CSI J K`           | erase in the screen, in the line               |
| `CSI L M @ P X`     | insert and delete lines and cells, erase cells |
| `CSI S T`           | scroll up, down                                |
| `CSI r`             | set the scrolling region                       |
| `CSI m`             | flags, 16, 256 and 24 bit colors               |
| `CSI h l`           | modes, see below                               |
| `CSI n`, `CSI c`    | replies: status, cursor place, device          |
| `OSC 0 1 2`         | the title                                      |

Everything else is read and left alone: a sequence that is not known
does nothing, and a string ends at the bell or at ST.

## Modes

| Mode                  | Number  | Does                          |
| --------------------- | ------- | ----------------------------- |
| `:autowrap`           | `?7`    | text goes on in the next line |
| `:cursor-visible`     | `?25`   | whether the cursor is shown   |
| `:origin`             | `?6`    | places count from the region  |
| `:insert`             | `4`     | text pushes the rest right    |
| `:newline`            | `20`    | a line feed returns as well   |
| `:application-cursor` | `?1`    | recorded, for the keys        |
| `:bracketed-paste`    | `?2004` | recorded, for pasting         |

## Lines

Lines are numbered from 0, the oldest that scrolled off, to the last
line of the screen. `terminal-text` gives the text between two cells in
those numbers, and leaves the newline out where a line went on because it
was full. Lines that scrolled off keep the width they had, and the screen
is cut or filled with blanks on a resize, not made again.

## Not yet

- Alternate screen, mouse, application keypad, full screen programs
- Reflow of wrapped lines on a resize

## The shell

| Layer              | Package                     | Does                   |
| ------------------ | --------------------------- | ---------------------- |
| pty                | `yogi/core/pty`             | spawn, size, hang up   |
| terminal-session   | `yogi/core/terminal-session`| reader thread, screen  |
| terminal-keys      | `yogi/core/terminal-keys`   | keys and pastes        |
| view/terminal      | `yogi/workbench/terminal`        | cell colors as styles  |
| view/gtk/terminal  | `yogi/ui/gtk/terminal`    | the Terminal tab       |

The tab starts `$SHELL` in the directory of the active pane when it first
has a size, as `xterm-256color`. The text view shows the lines that scrolled
off and the screen; the mouse selects as in any text view.

| Key                        | Does                      |
| -------------------------- | ------------------------- |
| `C-S-c`, `C-c` with a selection | copy                 |
| `C-S-v`, `S-Insert`        | paste, bracketed if asked |
| `M-w` with a selection     | copy to the kill ring     |
| `C-y`                      | yank the kill ring        |
| `C-/`                      | undo, as `^_` does        |
| `C-?`                      | redo, in a shell that has it |
| `Return` after the shell ended | start another         |
| every other key            | goes to the shell         |

Bash has no redo, so `C-?` is sent as it is. For zsh, which has the widget
but binds no key to it in the mode of Emacs, yogi sends `C-x C-_`; bind it
in `.zshrc` with `bindkey '^X^_' redo`. The shell is the program that has
the terminal now, so it is found again as one is started from another.
`*redo-keys*` of `yogi/core/terminal-keys` says what is sent for what name.
