# The dock

The dock is the panel along the bottom of the window, as the panel of
VS Code is: a row of tabs over the page of the tab that is chosen. It is
a container that extensions add tabs to.

## Using it

| What                        | How                                       |
| --------------------------- | ----------------------------------------- |
| Show or hide it             | `` C-` ``, or View, Panel                    |
| Choose a tab                | click its title                           |
| Change its height           | drag the line over it                     |
| Show what yogi said         | `C-h e`, which shows the Messages tab     |

The window remembers whether the dock is shown, how high it is and which
tab was chosen last, in the state file, and not in the config.

## The tabs

| Tab           | Shows                                              |
| ------------- | -------------------------------------------------- |
| Output        | nothing yet                                        |
| Messages      | what yogi said, the oldest first                   |
| MREPL         | a REPL for this image, see mrepl.md                |
| Terminal      | a shell, see terminal.md                           |
| Preview       | the Markdown of the active pane as a page          |

## The preview

`C-c C-p` in a Markdown text shows the Preview tab, which draws the
text of the active pane as a page, in the colors of the theme, and keeps
it up to date as you type, without losing the place that is read. It is
drawn by WebKitGTK; without it the tab says so, and nothing else changes.
In Guix, add `webkitgtk` to the manifest. HTML typed in the text
is shown as text, and scripts do not run.

## Several of a kind

The MREPL and Terminal tabs hold several of their kind, as the terminals
of VS Code do. A list on the right of the tab names them, by group.

| Part         | Is                                                      |
| ------------ | ------------------------------------------------------- |
| Group        | a heading in capitals; a click shuts or opens it        |
| Row          | the title, "mREPL 2"; a click shows it                  |
| Split        | on a row, under the pointer; adds one beside it         |
| Trash        | on a row, under the pointer; ends it                    |

On the right of the row of tabs, while such a tab is chosen:

| Button       | Does                                                    |
| ------------ | ------------------------------------------------------- |
| **+**        | adds one to the target group                            |
| arrow        | lists the groups, with the target marked; choosing one  |
|              | makes it the target; below are the other things to add  |
| `...`        | more; for now, close all                                |

The dock always has, on the far right, a button that makes the panel as
high as the window allows, and back, and the one that closes it. Dragging
the line restores the height.

A split shows the instances side by side, as wide as each other; choosing a
row that is not shown shows it alone. A title is a prefix and a number that
is not used again once the instance is closed. Closing an MREPL stops an
evaluation that is running; closing a terminal hangs up on its shell. The
groups come from the tab: a Lisp that is spawned or connected will have a
group of its own. The list is made by `make-instances` in
`yogi/view/gtk/instances`, from a function that makes one instance, and
the model, which has no toolkit in it, is `yogi/view/instances`.

## Adding a tab

An extension adds a tab as it adds a command, with `define-dock-tab`, in
`yogi/view/dock`. A tab that has the name of one there takes its place.
What the extension adds goes when it is switched off.

```lisp
(define-dock-tab :notes "Notes" :note "No notes yet.")
(define-dock-tab :messages "Messages" :buffer #'the-messages-buffer)
(define-dock-tab :terminal "Terminal"
  :widget (lambda (frame) (make-terminal-widget frame)))
```

| Key       | Is                                                        |
| --------- | --------------------------------------------------------- |
| `:buffer` | a function with no arguments that returns the buffer      |
| `:widget` | a function of the frame that returns what the toolkit draws |
| `:note`   | what the tab says while it has nothing to show            |
