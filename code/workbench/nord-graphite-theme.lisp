(defpackage :yogi/workbench/nord-graphite-theme
  (:use :cl)
  (:import-from :yogi/workbench/faces
                #:define-theme
                #:define-syntax-theme)
  (:documentation "The theme that yogi starts with: Nord Graphite.

It is Nord, with the grays of graphite for the surfaces in place of the
blue-gray of the Polar Night, so that the window is dark and quiet and the
Nord blues and Aurora colors are what shows. Every role of a color is
written out here, even when it is the one that Nord has, so that this file
says what the window looks like, and a theme of one's own may be made by
copying it.

The Nord palette, by the names the Nord project gives the colors:

  | Group       | Name   | Hex     | Used for here                  |
  | ----------- | ------ | ------- | ------------------------------ |
  | Polar Night | nord0  | #2e3440 | what is written on orange      |
  |             | nord1  | #3b4252 |                                |
  |             | nord2  | #434c5e |                                |
  |             | nord3  | #4c566a |                                |
  | Snow Storm  | nord4  | #d8dee9 |                                |
  |             | nord5  | #e5e9f0 |                                |
  |             | nord6  | #eceff4 | what is written on the accent  |
  | Frost       | nord7  | #8fbcbb | titles of parts of a section   |
  |             | nord8  | #88c0d0 | titles of sections, the tab    |
  |             | nord9  | #81a1c1 | the accent as text, hovering   |
  |             | nord10 | #5e81ac | the accent, the focus          |
  | Aurora      | nord11 | #bf616a | danger, rows to delete         |
  |             | nord12 | #d08770 | the graph                      |
  |             | nord13 | #ebcb8b | folders, marked rows           |
  |             | nord14 | #a3be8c | handles, editing, moved rows   |
  |             | nord15 | #b48ead | remotes                        |

The grays of graphite, from the darkest, which is the window, to the
lightest, which is a listing:

  | Gray    | Role       | Where                                    |
  | ------- | ---------- | ---------------------------------------- |
  | #181818 | window-bg  | the window, the header, the rail, the    |
  |         |            | basket, the sidebar and the dock         |
  | #1f1f1f | editor-bg  | the text of an editor                    |
  | #262626 | pane-bg    | a listing                                |

The rail, the basket and the dock have roles of their own, which are the
color of the window until a theme says another.

The colors of the kinds of token are the ones that vsclide has for a dark
theme. A kind that has none has the color of the kind it is a kind of, so
what a lexer of an extension gives needs no color here."))

(in-package :yogi/workbench/nord-graphite-theme)


;;; Code:

(define-theme nord-graphite
  :documentation "Nord, on the grays of graphite."
  :inherit nord
  :colors (;; What is selected, and what is written on it.
           :accent :nord10
           :on-accent :nord6
           :accent-text :nord9
           :accent-hover :nord9
           ;; The icon of a folder, and the rows that are marked.
           :folder :nord13
           :marked :nord13
           ;; The rows that are flagged for deletion.
           :flagged :nord11
           ;; The rows that were just moved or copied.
           :arrived :nord14
           ;; The close button.
           :danger :nord11
           :danger-pressed "#a14f57"
           :on-danger :nord6
           ;; Which part of the window has the keys, a divider or a scroll
           ;; bar that is held, and a name typed in a listing.
           :focus :nord10
           :handle :nord14
           :edit :nord14
           :on-edit :nord0
           ;; The surfaces, the darkest first.
           :window-bg "#181818"
           :editor-bg "#1f1f1f"
           :pane-bg "#262626"
           ;; The rail, the basket and the dock are as dark as the window.
           :rail-bg :window-bg
           :basket-bg :window-bg
           :dock-bg :window-bg
           ;; Text.
           :muted-text "#c0bfbc"
           :caption "#9aa7bf"
           ;; The titles of the basket and of the dock.
           :section-title :nord8
           :sidebar-title :nord14
           :subsection-title :nord7
           ;; Work going on.
           :progress :nord9
           ;; The graph of commits.
           :graph-line :nord12
           :on-graph-line :nord0
           :ref-branch :nord10
           :ref-remote :nord15
           :match :nord10
           :match-file :nord12
           :match-count :nord14)
  :enable t)

(define-syntax-theme nord-graphite
  ;; The kinds that every lexer has.
  (:comment "#707070")
  (:string "#b0c870")
  (:number "#e8b068")
  (:constant "#e8b068")
  (:keyword "#b8d0f8")
  (:function "#80a8c8")
  (:type "#f8d078")
  (:operator "#b0b0b0")
  (:punctuation "#b0b0b0")
  (:preprocessor "#e0a8e8")
  (:namespace "#b8d0f8")
  ;; Lisp.
  (:character "#e8b068")
  (:quote "#b0b0b0")
  (:reader "#b0b0b0")
  (:uninterned "#b0c8f0")
  (:lambda-keyword "#e8b068")
  (:special "#e0a8e8")
  (:definer "#e0a8e8")
  (:defined "#80a8c8")
  (:package-keyword "#f8d078")
  (:feature-test "#e0a8e8")
  ;; Markdown.
  (:heading "#e8b068" :bold)
  (:strong "#f8d078" :bold)
  (:emphasis "#e0a8e8" :italic)
  (:code "#b0c870")
  (:markup "#80a8c8")
  (:fence "#707070")
  (:link "#b8d0f8")
  (:url "#707070"))
