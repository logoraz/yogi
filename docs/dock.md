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
| Terminal      | nothing until the terminal extension is on         |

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
