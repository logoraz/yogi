# The preview

A text that has a preview can be shown as a page in the pane, in the place
of the text. Markdown has one. The page is read only, follows the text as
you type, and is drawn in the colors of the theme.

## Using it

The eye button, in the header next to the one that splits the panes, is dim
when the text has no preview, and has its usual color when it has. It has
the color of the accent while the pane shows the page. Its menu has three
items.

| Item         | Does                                                |
| ------------ | --------------------------------------------------- |
| Edit         | goes back to the text                               |
| Preview      | shows the page in the place of the text             |
| Print to PDF | writes the page to a PDF file beside the text       |

| Key       | Does                                                  |
| --------- | ----------------------------------------------------- |
| `C-c C-p` | switches between the text and its page                |
| `C-x k`   | in a page: goes back to the text                      |

The commands are `:preview-show`, `:preview-edit`, `:preview-toggle` and
`:preview-print`.

## Printing

The PDF is written next to the text with its name and the type `pdf`, so
`notes.md` gives `notes.pdf`. A page is printed in black on white, whatever
the theme. A text that is in no file cannot be printed.

| Setting         | Is                                                    |
| --------------- | ----------------------------------------------------- |
| `:print-prompt` | true to ask where to write it, in the address bar     |

## What draws it

WebKitGTK draws the page and prints it. Without it the pane says so, and
nothing else changes. In Guix, add `webkitgtk` to the manifest. The only
HTML typed in the text that is passed on is a picture, `<img>`, alone or
in `<p>`, `<div>` or `<center>`, with `src`, `alt`, `width`, `height` and
`align`; the rest is shown as text, and scripts do not run.

## Adding a preview

A mode adds one with `define-previewer`, as it adds its keys.

```lisp
(define-previewer :markdown
  :match (lambda (buffer) ...)    ; true for a text it is for
  :render (lambda (buffer) ...))  ; the HTML of the body of the page
```
