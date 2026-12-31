# Themes

A theme gives colors to the roles a color has in the window, and to the
kinds of token that a text is made of. Yogi starts with Nord Graphite, which
is Nord on the grays of graphite. It is written out in
`code/workbench/nord-graphite-theme.lisp`, the file to copy for a theme of
one's own.

## Making one

```lisp
(define-theme dusk
  :documentation "Nord Graphite, with a warmer accent."
  :inherit nord-graphite
  :colors (:accent :nord12 :focus "#d08770")
  :css ".status-line { font-style: italic; }"
  :enable t)

(define-syntax-theme dusk
  (:comment "#808080")
  (:heading :nord12 :bold))
```

A theme says only what is different from the theme it inherits. Without
`:inherit` it starts from Nord, which has the Polar Night for the window;
write `:inherit nord-graphite` to keep the graphite grays.

A color is a Nord color (`:nord0` to `:nord15`), CSS in hex, or, for a role,
another role, which has the color that role has.

| Themes         | Are                                                  |
| -------------- | ---------------------------------------------------- |
| `nord`         | Nord as its makers have it, the base of all others   |
| `nord-graphite`| what yogi starts with                                |

## Roles

| Role                | Colors                                          |
| ------------------- | ----------------------------------------------- |
| `accent`            | what is selected, and the accent of the window  |
| `on-accent`         | what is written on the accent                   |
| `accent-text`       | the accent as text, as in the rail              |
| `accent-hover`      | the accent of a button under the pointer        |
| `folder`, `marked`  | the icon of a folder, the rows that are marked  |
| `danger`            | the close button, and `danger-pressed`          |
| `on-danger`         | what is written on the close button             |
| `focus`             | which part of the window has the keys           |
| `handle`            | a divider or a scroll bar, held or hovered      |
| `edit`, `on-edit`   | a name typed in a listing, and its selection    |
| `window-bg`         | the window, the header and the sidebar          |
| `editor-bg`         | the text of an editor, a shade lighter          |
| `pane-bg`           | a listing, lighter still                        |
| `rail-bg`           | the rail; the window's unless a theme says      |
| `basket-bg`         | the basket; the window's unless a theme says    |
| `dock-bg`           | the dock; the window's unless a theme says      |
| `muted-text`        | the text of a hint, as in the splash            |
| `caption`           | the caption of a diff                           |
| `section-title`     | a section of a basket, the tab of the dock      |
| `sidebar-title`     | the title of a sidebar                          |
| `subsection-title`  | a part of a section                             |
| `progress`          | the bar that shows work going on                |
| `graph-line`        | the line, the dots and the head of the graph    |
| `on-graph-line`     | what is written on the head                     |
| `ref-branch`        | the branches the graph shows                    |
| `ref-remote`        | the remotes the graph shows                     |

The CSS that a theme adds may name a role as `${role}`, in lower case, and
gets the color the theme has for it: `a { color: ${accent}; }`.

## Kinds of token

A lexer gives the tokens of a line, each of a kind. A kind is made with
`define-token-kind`, as a kind of another, and a theme that does not color
a kind has it colored as the kind it is a kind of.

```lisp
(define-token-kind :lifetime :parent :keyword
  :documentation "A lifetime of Rust, as 'a.")
```

| Kind              | Is a kind of   | Made for  |
| ----------------- | -------------- | --------- |
| `comment`         |                | any       |
| `string`          |                | any       |
| `number`          |                | any       |
| `constant`        |                | any       |
| `keyword`         |                | any       |
| `function`        |                | any       |
| `type`            |                | any       |
| `operator`        |                | any       |
| `punctuation`     |                | any       |
| `preprocessor`    |                | any       |
| `namespace`       | `type`         | any       |
| `character`       | `string`       | Lisp      |
| `quote`           | `punctuation`  | Lisp      |
| `reader`          | `punctuation`  | Lisp      |
| `uninterned`      | `keyword`      | Lisp      |
| `lambda-keyword`  | `keyword`      | Lisp      |
| `special`         | `keyword`      | Lisp      |
| `definer`         | `keyword`      | Lisp      |
| `defined`         | `function`     | Lisp      |
| `package-keyword` | `namespace`    | Lisp      |
| `feature-test`    | `preprocessor` | Lisp      |
| `heading`         |                | Markdown  |
| `strong`          |                | Markdown  |
| `emphasis`        |                | Markdown  |
| `code`            |                | Markdown  |
| `markup`          |                | Markdown  |
| `fence`           | `markup`       | Markdown  |
| `link`            |                | Markdown  |
| `url`             | `link`         | Markdown  |

A theme names the kinds it colors with `define-syntax-theme`, each as the
kind, a color, and `:bold` or `:italic` if it is to be. The theme that is
asked says first, for the kind and then for the kinds it is a kind of; only
then does the theme it inherits. So a theme that names `:keyword` colors
every kind of keyword, though the theme it inherits names some of them.

A lexer of an extension needs no colors of its own: it makes its kinds as
kinds of those above, and they are colored as the theme colors those. Making
the kinds is undone when the extension is switched off.

## Not themes yet

These still have colors of their own in the code: the colors of the
terminal, the editor schemes of GtkSourceView (selection, brackets, line
numbers), the diff, the icons of the kinds of file, and the output of MREPL.
